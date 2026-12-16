(*
 * Copyright (C) 2013 Citrix Systems Inc.
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *)

open Lwt
open OUnit

let ( |> ) a b = b a
let id x = x

let alloc_page () =
  Bigarray.Array1.create Bigarray.char Bigarray.c_layout 4096

let one_request_response () =
  let page = alloc_page () in
  let sring = Ring.Rpc.of_buf ~buf:(Cstruct.of_bigarray page) ~idx_size:1 ~name:"test" in
  let front = Ring.Rpc.Front.init ~sring in
  let back = Ring.Rpc.Back.init ~sring in

  Printf.fprintf stdout "%s\n%!" (Ring.Rpc.Back.to_string back);
  assert_equal ~msg:"more_to_do" ~printer:string_of_bool false (Ring.Rpc.Back.more_to_do back);

  let client = Lwt_ring.Front.init (fun _ -> "unknown") front in
  let server = Lwt_ring.Back.init (fun _ -> "unknown") back in

  let id = () in
  let must_notify = ref false in
  let request_th = Lwt_ring.Front.push_request_and_wait client (fun () -> must_notify := true) (fun _ -> id) in
  assert_equal ~msg:"must_notify" ~printer:string_of_bool true (!must_notify);
  Printf.fprintf stdout "%s\n%!" (Ring.Rpc.Back.to_string back);
  assert_equal ~msg:"more_to_do" ~printer:string_of_bool true (Ring.Rpc.Back.more_to_do back);

  let finished = ref false in
  Ring.Rpc.Back.ack_requests back (fun _ -> finished := true);
  assert_equal ~msg:"ack_requests" ~printer:string_of_bool true (!finished);

  Lwt_ring.Back.push_response server (fun () -> ()) (fun _ -> ());

  Printf.fprintf stdout "%s\n%!" (Ring.Rpc.Back.to_string back);

  let replied = ref false in
  Lwt_ring.Front.poll client (fun _ -> replied := true; id, ());
  assert_equal ~msg:"poll" ~printer:string_of_bool true (!replied);

  assert_equal ~msg:"more_to_do" ~printer:string_of_bool false (Ring.Rpc.Back.more_to_do back);
  Lwt.choose [ Lwt_unix.sleep 5.; request_th ]
  >>= fun () ->
  assert_equal ~msg:"is_sleeping" ~printer:string_of_bool false (Lwt.is_sleeping request_th);
  return ()

let one_request_response () = Lwt_main.run (one_request_response ())

(* Helpers for the tests below. The peer writes its producer index straight into the shared page:
   req_prod at offset 0,
   rsp_prod at offset 8. *)
let check msg expected actual = assert_equal ~msg ~printer:string_of_int expected actual

let set_req_prod buf v = Ring.unsafe_save_uint32 buf 0 v
let set_rsp_prod buf v = Ring.unsafe_save_uint32 buf 8 v

let fresh_back () =
  let buf = Cstruct.of_bigarray (alloc_page ()) in
  let sring = Ring.Rpc.of_buf ~buf ~idx_size:12 ~name:"netif-tx" in
  buf, Ring.Rpc.Back.init ~sring

let fresh_front () =
  let buf = Cstruct.of_bigarray (alloc_page ()) in
  let sring = Ring.Rpc.of_buf ~buf ~idx_size:12 ~name:"netif-rx" in
  buf, Ring.Rpc.Front.init ~sring

let consume_requests back =
  let consumed = ref 0 in
  Ring.Rpc.Back.ack_requests back (fun _ -> incr consumed);
  !consumed

let consume_responses front =
  let consumed = ref 0 in
  Ring.Rpc.Front.ack_responses front (fun _ -> incr consumed);
  !consumed

let send_requests front n =
  for _ = 1 to n do ignore (Ring.Rpc.Front.next_req_id front) done;
  Ring.Rpc.Front.push_requests front

(* Front moves req_prod backwards *)
let back_rejects_backward_req_prod () =
  let buf, back = fresh_back () in

  set_req_prod buf 5;
  check "honest requests" 5 (consume_requests back);

  set_req_prod buf 2;
  check "after going back" 0 (consume_requests back)

(* Front moves req_prod far beyond the ring *)
let back_rejects_far_ahead_req_prod () =
  let buf, back = fresh_back () in

  set_req_prod buf 0xffff_fff0;
  check "far ahead" 0 (consume_requests back)

(* Back moves rsp_prod backwards *)
let front_rejects_backward_rsp_prod () =
  let buf, front = fresh_front () in

  send_requests front 5;
  set_rsp_prod buf 5;
  check "honest responses" 5 (consume_responses front);
  check "free slots" (Ring.Rpc.Front.nr_ents front)
    (Ring.Rpc.Front.get_free_requests front);

  set_rsp_prod buf 2;
  check "after going back" 0 (consume_responses front)

(* Back moves rsp_prod far beyond the ring *)
let front_rejects_far_ahead_rsp_prod () =
  let buf, front = fresh_front () in

  set_rsp_prod buf 0xffff_fff0;
  check "far ahead" 0 (consume_responses front)

(* Front may fill the ring completely, pending = room = 256 *)
let back_takes_a_full_ring () =
  let buf, back = fresh_back () in
  let n = Ring.Rpc.Back.nr_ents back in

  set_req_prod buf n;
  check "full ring" n (consume_requests back)

(* Requests consumed but not answered still hold their slot, so the frontend may not post past them. Answering them makes room again *)
let back_counts_unanswered_requests () =
  let buf, back = fresh_back () in
  let n = Ring.Rpc.Back.nr_ents back in

  set_req_prod buf 100;
  check "unanswered" 100 (consume_requests back); (* 100 slots consumed but unanswered yet *)

  set_req_prod buf (100 + n); (* 356 requests, room = 156, pending = 256, should not consume any slots, pending > room *)
  check "over unanswered slots" 0 (consume_requests back);

  for _ = 1 to 100 do ignore (Ring.Rpc.Back.next_res_id back) done; (* answer for 100st slots *)
  check "after answering" n (consume_requests back) (* all slots should be consumed now *)

(* Back answers requests that were never sent, fewer than a ring. *)
let front_rejects_unrequested_responses () =
  let buf, front = fresh_front () in

  set_rsp_prod buf 100; (* pending = 100, sent = 0 *)
  check "unrequested" 0 (consume_responses front); (* should not accept them sent > pending *)
  check "free slots" (Ring.Rpc.Front.nr_ents front) (Ring.Rpc.Front.get_free_requests front)

let _ =
  let verbose = ref false in
  Arg.parse [
    "-verbose", Arg.Unit (fun _ -> verbose := true), "Run in verbose mode";
  ] (fun x -> Printf.fprintf stderr "Ignoring argument: %s" x)
    "Test shared memory ring code";

  let suite = "ring" >:::
              [
                "one_request_response" >:: one_request_response;
                "back_rejects_backward_req_prod" >:: back_rejects_backward_req_prod;
                "back_rejects_far_ahead_req_prod" >:: back_rejects_far_ahead_req_prod;
                "front_rejects_backward_rsp_prod" >:: front_rejects_backward_rsp_prod;
                "front_rejects_far_ahead_rsp_prod" >:: front_rejects_far_ahead_rsp_prod;
                "back_takes_a_full_ring" >:: back_takes_a_full_ring;
                "back_counts_unanswered_requests" >:: back_counts_unanswered_requests;
                "front_rejects_unrequested_responses" >:: front_rejects_unrequested_responses;
              ] in
  run_test_tt ~verbose:!verbose suite
