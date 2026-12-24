open Ocaml_utils
module RB = Ring_buffer

let check_int = Alcotest.(check int)
let check_bool = Alcotest.(check bool)
let check_list = Alcotest.(check (list int))
let check_opt = Alcotest.(check (option int))

(* Checks that a function raises Invalid_argument, without depending on the
   message. *)
let raises_invalid_arg name f =
  match f () with
  | _ -> Alcotest.failf "%s: expected Invalid_argument, no exception raised" name
  | exception Invalid_argument _ -> ()
  | exception e ->
      Alcotest.failf "%s: unexpected exception %s" name (Printexc.to_string e)

let raises_empty name f =
  match f () with
  | _ -> Alcotest.failf "%s: expected Empty, no exception raised" name
  | exception RB.Empty -> ()
  | exception e ->
      Alcotest.failf "%s: unexpected exception %s" name (Printexc.to_string e)

let range a b = List.init (b - a) (fun i -> a + i)

(* Checks that every observer of the public interface agrees with [expected],
   the contents from oldest to newest. *)
let check_contents rb expected =
  let n = List.length expected in
  check_int "length" n (RB.length rb);
  check_bool "is_empty" (n = 0) (RB.is_empty rb);
  check_bool "is_full" (n = RB.capacity rb) (RB.is_full rb);
  check_list "to_list" expected (RB.to_list rb);
  check_list "to_seq" expected (List.of_seq (RB.to_seq rb));
  check_list "fold" expected
    (List.rev (RB.fold (fun acc x -> x :: acc) [] rb));
  let seen = ref [] in
  RB.iter (fun x -> seen := x :: !seen) rb;
  check_list "iter" expected (List.rev !seen);
  List.iteri
    (fun i x ->
      check_int "get" x (RB.get rb i);
      check_opt "get_opt" (Some x) (RB.get_opt rb i))
    expected;
  check_opt "get_opt past the end" None (RB.get_opt rb n);
  check_opt "peek_opt" (List.nth_opt expected 0) (RB.peek_opt rb);
  check_opt "peek_newest_opt"
    (List.nth_opt (List.rev expected) 0)
    (RB.peek_newest_opt rb)

(* ---------- create ---------- *)

let test_create () =
  let rb = RB.create ~capacity:5 ~dummy:0 in
  check_int "capacity" 5 (RB.capacity rb);
  check_contents rb []

let test_create_zero () =
  let rb = RB.create ~capacity:0 ~dummy:0 in
  check_bool "is_empty" true (RB.is_empty rb);
  check_bool "is_full" true (RB.is_full rb);
  check_bool "try_push fails" false (RB.try_push rb 1);
  RB.push_overwrite rb 2;
  check_contents rb []

let test_create_negative () =
  raises_invalid_arg "create (-1)" (fun () ->
      RB.create ~capacity:(-1) ~dummy:0)

(* ---------- empty buffer and bounds ---------- *)

let test_empty_access () =
  let rb = RB.create ~capacity:3 ~dummy:0 in
  raises_empty "pop" (fun () -> RB.pop rb);
  raises_empty "peek" (fun () -> RB.peek rb);
  raises_empty "peek_newest" (fun () -> RB.peek_newest rb);
  raises_empty "drop" (fun () -> RB.drop rb);
  check_opt "pop_opt" None (RB.pop_opt rb);
  check_contents rb []

let test_bounds () =
  let rb = RB.of_list ~capacity:5 ~dummy:0 [ 1; 2 ] in
  raises_invalid_arg "get (-1)" (fun () -> RB.get rb (-1));
  raises_invalid_arg "get length" (fun () -> RB.get rb 2);
  raises_invalid_arg "get capacity" (fun () -> RB.get rb 5);
  check_opt "get_opt (-1)" None (RB.get_opt rb (-1));
  check_contents rb [ 1; 2 ]

(* ---------- basic behaviour ---------- *)

let test_fifo () =
  let rb = RB.create ~capacity:3 ~dummy:0 in
  List.iter (fun x -> check_bool "push" true (RB.try_push rb x)) [ 1; 2; 3 ];
  check_contents rb [ 1; 2; 3 ];
  check_int "pop 1" 1 (RB.pop rb);
  check_opt "pop 2" (Some 2) (RB.pop_opt rb);
  check_int "pop 3" 3 (RB.pop rb);
  check_contents rb []

let test_push_full () =
  let rb = RB.of_list ~dummy:0 [ 1; 2; 3 ] in
  check_bool "rejected" false (RB.try_push rb 4);
  check_contents rb [ 1; 2; 3 ]

let test_push_overwrite () =
  let rb = RB.create ~capacity:3 ~dummy:0 in
  List.iter (RB.push_overwrite rb) [ 1; 2; 3; 4; 5 ];
  check_contents rb [ 3; 4; 5 ]

let test_drop () =
  let rb = RB.of_list ~dummy:0 [ 1; 2; 3 ] in
  RB.drop rb;
  check_contents rb [ 2; 3 ]

let test_clear () =
  let rb = RB.of_list ~dummy:0 [ 1; 2; 3 ] in
  RB.clear rb;
  check_contents rb [];
  check_int "capacity unchanged" 3 (RB.capacity rb);
  check_bool "usable again" true (RB.try_push rb 4);
  check_contents rb [ 4 ]

(* ---------- conversions ---------- *)

let test_of_list () =
  let rb = RB.of_list ~dummy:0 [ 1; 2; 3 ] in
  check_int "default capacity" 3 (RB.capacity rb);
  check_contents rb [ 1; 2; 3 ];
  let rb = RB.of_list ~capacity:5 ~dummy:0 [ 1; 2 ] in
  check_int "explicit capacity" 5 (RB.capacity rb);
  check_contents rb [ 1; 2 ];
  check_contents (RB.of_list ~dummy:0 []) [];
  raises_invalid_arg "too small" (fun () ->
      RB.of_list ~capacity:1 ~dummy:0 [ 1; 2 ])

let test_of_seq () =
  let rb = RB.of_seq ~dummy:0 (List.to_seq [ 1; 2; 3 ]) in
  check_contents rb [ 1; 2; 3 ];
  let rb = RB.of_seq ~capacity:4 ~dummy:0 (Seq.return 7) in
  check_int "capacity" 4 (RB.capacity rb);
  check_contents rb [ 7 ];
  raises_invalid_arg "too small" (fun () ->
      RB.of_seq ~capacity:0 ~dummy:0 (Seq.return 1))

let test_to_seq_snapshot () =
  let rb = RB.of_list ~dummy:0 [ 1; 2; 3 ] in
  let s = RB.to_seq rb in
  RB.clear rb;
  check_list "unaffected by clear" [ 1; 2; 3 ] (List.of_seq s);
  check_list "can be traversed twice" [ 1; 2; 3 ] (List.of_seq s)

(* ---------- wrap-around ---------- *)

(* Slides a window of every possible length over every internal position. *)
let test_wrap_around () =
  for cap = 1 to 6 do
    for len = 0 to cap do
      let rb = RB.of_list ~capacity:cap ~dummy:(-1) (range 0 len) in
      for step = 0 to (3 * cap) + 2 do
        check_contents rb (range step (step + len));
        if len > 0 then begin
          check_int "pop" step (RB.pop rb);
          check_bool "push" true (RB.try_push rb (step + len))
        end
      done
    done
  done

(* ---------- memory ---------- *)

(* [weak] observes a value without keeping it alive. The allocation is done in
   a separate function so that no local variable retains the value. *)
let[@inline never] push_tracked rb weak =
  let v = Bytes.create 16 in
  Weak.set weak 0 (Some v);
  ignore (RB.try_push rb v)

let check_released name remove =
  let rb = RB.create ~capacity:4 ~dummy:Bytes.empty in
  let weak = Weak.create 1 in
  push_tracked rb weak;
  remove rb;
  Gc.full_major ();
  check_bool name false (Weak.check weak 0);
  (* The buffer itself must stay alive during the collection. *)
  ignore (Sys.opaque_identity rb)

let test_releases_references () =
  check_released "pop" (fun rb -> ignore (RB.pop rb));
  check_released "drop" RB.drop;
  check_released "clear" RB.clear

(* ---------- properties ---------- *)

(* Applies random operations to the buffer and to a model built on [Queue],
   and compares them after every step. *)
let test_random_model cap ops seed () =
  Random.init seed;
  let rb = RB.create ~capacity:cap ~dummy:(-1) in
  let model = Queue.create () in
  for i = 1 to ops do
    begin match Random.int 100 with
    | r when r < 35 ->
        let room = Queue.length model < cap in
        check_bool "try_push" room (RB.try_push rb i);
        if room then Queue.push i model
    | r when r < 55 ->
        RB.push_overwrite rb i;
        Queue.push i model;
        if Queue.length model > cap then ignore (Queue.pop model)
    | r when r < 85 ->
        check_opt "pop_opt" (Queue.take_opt model) (RB.pop_opt rb)
    | r when r < 98 ->
        if Queue.is_empty model then raises_empty "drop" (fun () -> RB.drop rb)
        else begin
          ignore (Queue.pop model);
          RB.drop rb
        end
    | _ ->
        Queue.clear model;
        RB.clear rb
    end;
    check_contents rb (List.of_seq (Queue.to_seq model))
  done

(* ---------- stress ---------- *)

let test_large () =
  let n = 1_000_000 in
  let rb = RB.create ~capacity:n ~dummy:0 in
  for i = 1 to 3 * n do
    RB.push_overwrite rb i
  done;
  check_int "length" n (RB.length rb);
  check_int "oldest" ((2 * n) + 1) (RB.peek rb);
  check_int "newest" (3 * n) (RB.peek_newest rb);
  check_int "to_list length" n (List.length (RB.to_list rb))

let () =
  Alcotest.run "Ring_buffer"
    [
      ( "create",
        [
          Alcotest.test_case "empty" `Quick test_create;
          Alcotest.test_case "zero capacity" `Quick test_create_zero;
          Alcotest.test_case "negative capacity" `Quick test_create_negative;
        ] );
      ( "errors",
        [
          Alcotest.test_case "empty buffer" `Quick test_empty_access;
          Alcotest.test_case "invalid indices" `Quick test_bounds;
        ] );
      ( "basic behaviour",
        [
          Alcotest.test_case "fifo order" `Quick test_fifo;
          Alcotest.test_case "try_push when full" `Quick test_push_full;
          Alcotest.test_case "push_overwrite" `Quick test_push_overwrite;
          Alcotest.test_case "drop" `Quick test_drop;
          Alcotest.test_case "clear" `Quick test_clear;
        ] );
      ( "conversions",
        [
          Alcotest.test_case "of_list" `Quick test_of_list;
          Alcotest.test_case "of_seq" `Quick test_of_seq;
          Alcotest.test_case "to_seq snapshot" `Quick test_to_seq_snapshot;
        ] );
      ( "wrap-around",
        [ Alcotest.test_case "sliding window" `Quick test_wrap_around ] );
      ( "memory",
        [
          Alcotest.test_case "removed values are released" `Quick
            test_releases_references;
        ] );
      ( "properties",
        [
          Alcotest.test_case "random cap=0" `Quick (test_random_model 0 100 1);
          Alcotest.test_case "random cap=1" `Quick (test_random_model 1 500 2);
          Alcotest.test_case "random cap=2" `Quick (test_random_model 2 500 3);
          Alcotest.test_case "random cap=10" `Quick
            (test_random_model 10 2_000 4);
          Alcotest.test_case "random cap=100" `Quick
            (test_random_model 100 2_000 5);
        ] );
      ("stress", [ Alcotest.test_case "large buffer" `Slow test_large ]);
    ]
