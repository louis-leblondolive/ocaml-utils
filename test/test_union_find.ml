open Ocaml_utils
module UF = Union_find

let check_int = Alcotest.(check int)
let check_bool = Alcotest.(check bool)

(* Checks that a function raises Invalid_argument, without depending on the
   message. *)
let raises_invalid_arg name f =
  match f () with
  | _ -> Alcotest.failf "%s: expected Invalid_argument, no exception raised" name
  | exception Invalid_argument _ -> ()
  | exception e ->
      Alcotest.failf "%s: unexpected exception %s" name (Printexc.to_string e)

let rec gcd a b = if b = 0 then a else gcd b (a mod b)

(* Checks the internal consistency of a structure using only its public
   interface: [count] must equal the number of distinct classes, and [size x]
   must equal the number of elements sharing the class of [x]. *)
let check_invariants uf =
  let n = UF.length uf in
  let members = Array.make n 0 in
  for i = 0 to n - 1 do
    let r = UF.find uf i in
    members.(r) <- members.(r) + 1
  done;
  let classes = Array.fold_left (fun acc m -> if m > 0 then acc + 1 else acc) 0 members in
  check_int "count = number of classes" classes (UF.count uf);
  for i = 0 to n - 1 do
    check_int "size = number of members" members.(UF.find uf i) (UF.size uf i)
  done

(* ---------- create / length / initial count ---------- *)

let test_create_empty () =
  let uf = UF.create 0 in
  check_int "length" 0 (UF.length uf);
  check_int "count" 0 (UF.count uf)

let test_create_negative () =
  raises_invalid_arg "create (-1)" (fun () -> UF.create (-1))

let test_create_singletons () =
  let n = 10 in
  let uf = UF.create n in
  check_int "length" n (UF.length uf);
  check_int "count" n (UF.count uf);
  for i = 0 to n - 1 do
    check_int "find i = i" i (UF.find uf i);
    check_int "size is 1" 1 (UF.size uf i)
  done

(* ---------- bounds ---------- *)

let test_bounds () =
  let uf = UF.create 5 in
  raises_invalid_arg "find (-1)" (fun () -> UF.find uf (-1));
  raises_invalid_arg "find 5" (fun () -> UF.find uf 5);
  raises_invalid_arg "same out of bounds" (fun () -> UF.same uf 0 5);
  raises_invalid_arg "union out of bounds" (fun () -> UF.union uf (-1) 0);
  raises_invalid_arg "try_union out of bounds" (fun () -> UF.try_union uf 0 9);
  raises_invalid_arg "size out of bounds" (fun () -> UF.size uf 5)

let test_bounds_empty () =
  let uf = UF.create 0 in
  raises_invalid_arg "find on empty structure" (fun () -> UF.find uf 0)

let test_failed_union_keeps_count () =
  let uf = UF.create 5 in
  (try ignore (UF.try_union uf 0 9) with Invalid_argument _ -> ());
  check_int "count unchanged" 5 (UF.count uf)

(* ---------- basic behaviour ---------- *)

let test_separate_initially () =
  let uf = UF.create 5 in
  check_bool "0 and 1 are separate" false (UF.same uf 0 1);
  check_bool "reflexive" true (UF.same uf 3 3)

let test_union_same () =
  let uf = UF.create 6 in
  UF.union uf 0 1;
  UF.union uf 1 2;
  check_bool "0 ~ 2 (transitivity)" true (UF.same uf 0 2);
  check_bool "2 ~ 0 (symmetry)" true (UF.same uf 2 0);
  check_bool "0 !~ 3" false (UF.same uf 0 3);
  UF.union uf 3 4;
  check_bool "two distinct classes" false (UF.same uf 0 3);
  UF.union uf 2 4;
  check_bool "classes merged" true (UF.same uf 0 3)

let test_try_union_result () =
  let uf = UF.create 4 in
  check_bool "first merge" true (UF.try_union uf 0 1);
  check_bool "already joined" false (UF.try_union uf 0 1);
  check_bool "already joined (swapped)" false (UF.try_union uf 1 0);
  check_bool "self-union" false (UF.try_union uf 2 2)

let test_find_idempotent () =
  let uf = UF.create 8 in
  List.iter (fun (a, b) -> UF.union uf a b) [ (0, 1); (2, 3); (1, 3); (4, 5) ];
  for i = 0 to 7 do
    let r = UF.find uf i in
    check_int "find (find x) = find x" r (UF.find uf r)
  done;
  check_int "same root within a class" (UF.find uf 0) (UF.find uf 3)

let test_count () =
  let uf = UF.create 5 in
  check_int "initial" 5 (UF.count uf);
  UF.union uf 0 1;
  check_int "after one merge" 4 (UF.count uf);
  UF.union uf 0 1;
  check_int "redundant merge" 4 (UF.count uf);
  UF.union uf 2 3;
  UF.union uf 1 3;
  check_int "after merging two classes" 2 (UF.count uf);
  UF.union uf 3 4;
  check_int "single class" 1 (UF.count uf)

let test_size () =
  let uf = UF.create 7 in
  UF.union uf 0 1;
  check_int "size 2" 2 (UF.size uf 0);
  check_int "size 2 (other member)" 2 (UF.size uf 1);
  UF.union uf 2 3;
  UF.union uf 3 4;
  check_int "size 3" 3 (UF.size uf 4);
  UF.union uf 1 2;
  check_int "size 5" 5 (UF.size uf 0);
  check_int "isolated element" 1 (UF.size uf 6);
  UF.union uf 0 0;
  check_int "self-union has no effect" 5 (UF.size uf 0)

(* ---------- hand-computed expected results ---------- *)

(* Classes: {0,1,2} {3,4} {5,6,7} {8} {9}. The edges (7,5) and (8,8) are
   redundant, so they must not merge anything. *)
let test_known_graph () =
  let uf = UF.create 10 in
  let edges = [ (0, 1); (1, 2); (3, 4); (5, 6); (6, 7); (7, 5); (8, 8) ] in
  let expected = [ true; true; true; true; true; false; false ] in
  List.iter2
    (fun (x, y) e -> check_bool "try_union result" e (UF.try_union uf x y))
    edges expected;
  check_int "count" 5 (UF.count uf);
  List.iter
    (fun (x, s) -> check_int "class size" s (UF.size uf x))
    [ (0, 3); (2, 3); (3, 2); (4, 2); (5, 3); (7, 3); (8, 1); (9, 1) ];
  check_bool "0 ~ 2" true (UF.same uf 0 2);
  check_bool "5 ~ 7" true (UF.same uf 5 7);
  check_bool "0 !~ 3" false (UF.same uf 0 3);
  check_bool "4 !~ 5" false (UF.same uf 4 5);
  check_bool "8 !~ 9" false (UF.same uf 8 9)

(* ---------- expected results known by construction ---------- *)

(* Merging i with i + m yields exactly the residue classes modulo m:
   m classes of size n / m. *)
let test_residue_classes () =
  let m = 7 and q = 20 in
  let n = m * q in
  let uf = UF.create n in
  for i = 0 to n - m - 1 do
    UF.union uf i (i + m)
  done;
  check_int "count" m (UF.count uf);
  for i = 0 to n - 1 do
    check_int "size" q (UF.size uf i);
    for j = 0 to n - 1 do
      check_bool "same iff congruent mod m" (i mod m = j mod m) (UF.same uf i j)
    done
  done

(* Merging i with (i + k) mod n yields gcd(n, k) classes of size n / gcd:
   the classes are the residues modulo the gcd. *)
let test_cyclic_shifts () =
  List.iter
    (fun (n, k) ->
      let uf = UF.create n in
      for i = 0 to n - 1 do
        UF.union uf i ((i + k) mod n)
      done;
      let g = gcd n k in
      check_int (Printf.sprintf "count (n=%d, k=%d)" n k) g (UF.count uf);
      for i = 0 to n - 1 do
        check_int "size" (n / g) (UF.size uf i);
        check_bool "same class as i mod g" true (UF.same uf i (i mod g))
      done;
      if g > 1 then check_bool "0 and 1 are separate" false (UF.same uf 0 1))
    [ (12, 8); (12, 5); (30, 12); (17, 5); (64, 48) ]

let test_all_united () =
  let n = 50 in
  let uf = UF.create n in
  for i = 1 to n - 1 do
    UF.union uf 0 i
  done;
  check_int "count" 1 (UF.count uf);
  check_int "size" n (UF.size uf (n / 2))

(* ---------- adversarial inputs (depth, stack) ---------- *)

let test_chain_forward () =
  let n = 1_000_000 in
  let uf = UF.create n in
  for i = 0 to n - 2 do
    UF.union uf (i + 1) i
  done;
  check_int "count" 1 (UF.count uf);
  check_int "size" n (UF.size uf 0);
  check_bool "endpoints" true (UF.same uf 0 (n - 1))

let test_chain_backward () =
  let n = 1_000_000 in
  let uf = UF.create n in
  for i = 0 to n - 2 do
    UF.union uf i (i + 1)
  done;
  check_int "count" 1 (UF.count uf);
  check_int "size" n (UF.size uf (n - 1));
  check_bool "endpoints" true (UF.same uf 0 (n - 1))

(* ---------- properties ---------- *)

let test_equivalence_relation () =
  let n = 12 in
  let uf = UF.create n in
  List.iter
    (fun (a, b) -> UF.union uf a b)
    [ (0, 1); (2, 3); (1, 3); (4, 5); (6, 6); (8, 9); (9, 10) ];
  for x = 0 to n - 1 do
    check_bool "reflexive" true (UF.same uf x x);
    for y = 0 to n - 1 do
      check_bool "symmetric" (UF.same uf x y) (UF.same uf y x);
      for z = 0 to n - 1 do
        if UF.same uf x y && UF.same uf y z then
          check_bool "transitive" true (UF.same uf x z)
      done
    done
  done

(* After every random operation:
   - try_union returns true iff the two elements were in different classes;
   - count decreases by one on a merge and is unchanged otherwise;
   - the merged class has the sum of the two sizes;
   - the global invariants hold.
   At the end, every pair that was ever merged must still be in the same
   class. *)
let test_random_properties n ops seed () =
  Random.init seed;
  let uf = UF.create n in
  let merged_pairs = ref [] in
  for _ = 1 to ops do
    let x = Random.int n and y = Random.int n in
    let was_same = UF.same uf x y in
    let count_before = UF.count uf in
    let size_x = UF.size uf x and size_y = UF.size uf y in
    let merged = UF.try_union uf x y in
    merged_pairs := (x, y) :: !merged_pairs;
    check_bool "try_union <=> not same before" (not was_same) merged;
    check_int "count"
      (if merged then count_before - 1 else count_before)
      (UF.count uf);
    check_bool "same after union" true (UF.same uf x y);
    check_int "size after union"
      (if merged then size_x + size_y else size_x)
      (UF.size uf x);
    check_invariants uf
  done;
  List.iter
    (fun (x, y) -> check_bool "merged pair still joined" true (UF.same uf x y))
    !merged_pairs

let () =
  Alcotest.run "Union_find"
    [
      ( "create",
        [
          Alcotest.test_case "empty" `Quick test_create_empty;
          Alcotest.test_case "negative size" `Quick test_create_negative;
          Alcotest.test_case "singletons" `Quick test_create_singletons;
        ] );
      ( "bounds",
        [
          Alcotest.test_case "invalid indices" `Quick test_bounds;
          Alcotest.test_case "empty structure" `Quick test_bounds_empty;
          Alcotest.test_case "failure leaves count untouched" `Quick
            test_failed_union_keeps_count;
        ] );
      ( "basic behaviour",
        [
          Alcotest.test_case "separate initially" `Quick test_separate_initially;
          Alcotest.test_case "union and same" `Quick test_union_same;
          Alcotest.test_case "try_union result" `Quick test_try_union_result;
          Alcotest.test_case "find is idempotent" `Quick test_find_idempotent;
          Alcotest.test_case "count" `Quick test_count;
          Alcotest.test_case "size" `Quick test_size;
        ] );
      ( "expected results",
        [
          Alcotest.test_case "known graph" `Quick test_known_graph;
          Alcotest.test_case "residue classes" `Quick test_residue_classes;
          Alcotest.test_case "cyclic shifts (gcd)" `Quick test_cyclic_shifts;
          Alcotest.test_case "merge everything" `Quick test_all_united;
        ] );
      ( "adversarial inputs",
        [
          Alcotest.test_case "chain (i+1, i)" `Slow test_chain_forward;
          Alcotest.test_case "chain (i, i+1)" `Slow test_chain_backward;
        ] );
      ( "properties",
        [
          Alcotest.test_case "equivalence relation" `Quick
            test_equivalence_relation;
          Alcotest.test_case "random n=1" `Quick (test_random_properties 1 50 1);
          Alcotest.test_case "random n=2" `Quick (test_random_properties 2 50 2);
          Alcotest.test_case "random n=10" `Quick
            (test_random_properties 10 500 3);
          Alcotest.test_case "random n=100" `Quick
            (test_random_properties 100 2_000 4);
        ] );
    ]
