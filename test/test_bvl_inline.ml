(* Tests for BVL Inline Optimization
   Tests the bvl_inline module *)

open Bvl
open Bvl_inline

(* Test utilities *)
let test_name = ref ""
let tests_run = ref 0
let tests_passed = ref 0

let test name f =
  test_name := name;
  tests_run := !tests_run + 1;
  try
    f ();
    tests_passed := !tests_passed + 1;
    Printf.printf "Testing %s... ✓ PASSED\n%!" name
  with e ->
    Printf.printf "Testing %s... ✗ FAILED: %s\n%!" name (Printexc.to_string e)

let assert_equal expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "Expected %s but got %s"
                (string_of_exp expected) (string_of_exp actual))

let assert_true b msg =
  if not b then failwith msg

let assert_false b msg =
  if b then failwith msg

(* ========== Tests ========== *)

let () = Printf.printf "\n=== BVL Inline Optimization Tests ===\n\n"

(* is_small Tests *)
let () = Printf.printf "is_small Function:\n"

let () = test "is_small var with budget" (fun () ->
  assert_true (is_small 0 (Var 0)) "Var should be small with budget 0"
)

let () = test "is_small if with enough budget" (fun () ->
  let exp = If (Var 0, Var 1, Var 2) in
  assert_true (is_small 3 exp) "If should be small with budget 3"
)

let () = test "is_small if with insufficient budget" (fun () ->
  let exp = If (Var 0, Var 1, Var 2) in
  assert_false (is_small 0 exp) "If should not be small with budget 0"
)

let () = test "is_small call is never small" (fun () ->
  let exp = Call (0, Some 1, [Var 0]) in
  assert_false (is_small 100 exp) "Call should never be small"
)

let () = test "is_small let" (fun () ->
  let exp = Let ([Var 0], Var 1) in
  assert_true (is_small 2 exp) "Let should be small with budget 2"
)

(* is_rec Tests *)
let () = Printf.printf "\nis_rec Function:\n"

let () = test "is_rec var is not recursive" (fun () ->
  assert_false (is_rec 1 (Var 0)) "Var is not recursive"
)

let () = test "is_rec call to same location" (fun () ->
  let exp = Call (0, Some 5, [Var 0]) in
  assert_true (is_rec 5 exp) "Call to same location is recursive"
)

let () = test "is_rec call to different location" (fun () ->
  let exp = Call (0, Some 5, [Var 0]) in
  assert_false (is_rec 3 exp) "Call to different location is not recursive"
)

let () = test "is_rec nested in if" (fun () ->
  let exp = If (Var 0, Call (0, Some 5, [Var 1]), Var 2) in
  assert_true (is_rec 5 exp) "Recursive call in If branch should be detected"
)

let () = test "is_rec in let bindings" (fun () ->
  let exp = Let ([Call (0, Some 10, [Var 0])], Var 0) in
  assert_true (is_rec 10 exp) "Recursive call in Let binding should be detected"
)

(* must_inline Tests *)
let () = Printf.printf "\nmust_inline Function:\n"

let () = test "must_inline small non-recursive" (fun () ->
  let exp = Var 0 in
  assert_true (must_inline 5 10 exp) "Small non-recursive expression should inline"
)

let () = test "must_inline recursive expression" (fun () ->
  let exp = Call (0, Some 5, [Var 0]) in
  assert_false (must_inline 5 10 exp) "Recursive expression should not inline"
)

let () = test "must_inline large expression" (fun () ->
  let exp = If (Var 0, If (Var 1, Var 2, Var 3), Var 4) in
  assert_false (must_inline 5 1 exp) "Large expression should not inline"
)

(* remove_ticks Tests *)
let () = Printf.printf "\nremove_ticks Function:\n"

let () = test "remove_ticks var" (fun () ->
  let exp = Var 5 in
  assert_equal (Var 5) (remove_ticks_sing exp)
)

let () = test "remove_ticks tick" (fun () ->
  let exp = Tick (Var 0) in
  assert_equal (Var 0) (remove_ticks_sing exp)
)

let () = test "remove_ticks nested ticks" (fun () ->
  let exp = Tick (Tick (Tick (Var 0))) in
  assert_equal (Var 0) (remove_ticks_sing exp)
)

let () = test "remove_ticks if" (fun () ->
  let exp = If (Tick (Var 0), Var 1, Tick (Var 2)) in
  let result = remove_ticks_sing exp in
  assert_equal (If (Var 0, Var 1, Var 2)) result
)

let () = test "remove_ticks call resets ticks" (fun () ->
  let exp = Call (5, Some 10, [Var 0]) in
  let result = remove_ticks_sing exp in
  assert_equal (Call (0, Some 10, [Var 0])) result
)

(* var_list Tests *)
let () = Printf.printf "\nvar_list Function:\n"

let () = test "var_list empty" (fun () ->
  assert_true (var_list 0 []) "Empty list should match"
)

let () = test "var_list sequential" (fun () ->
  let exps = [Var 0; Var 1; Var 2] in
  assert_true (var_list 0 exps) "Sequential vars should match"
)

let () = test "var_list non-sequential" (fun () ->
  let exps = [Var 0; Var 2; Var 3] in
  assert_false (var_list 0 exps) "Non-sequential vars should not match"
)

let () = test "var_list with non-var" (fun () ->
  let exps = [Var 0; Op (ClosLang.IntOp (ClosLang.Const 5), [])] in
  assert_false (var_list 0 exps) "List with non-Var should not match"
)

let () = test "var_list starting at offset" (fun () ->
  let exps = [Var 5; Var 6; Var 7] in
  assert_true (var_list 5 exps) "Sequential vars starting at 5 should match"
)

(* dest_op Tests *)
let () = Printf.printf "\ndest_op Function:\n"

let () = test "dest_op matching pattern" (fun () ->
  let args = [Var 0; Var 1] in
  let exp = Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 1]) in
  match dest_op exp args with
  | Some _ -> ()
  | None -> failwith "Should extract op from matching pattern"
)

let () = test "dest_op non-matching pattern" (fun () ->
  let args = [Var 0; Var 1] in
  let exp = Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 2]) in
  match dest_op exp args with
  | Some _ -> failwith "Should not extract op from non-matching pattern"
  | None -> ()
)

let () = test "dest_op non-op expression" (fun () ->
  let args = [Var 0] in
  let exp = Var 0 in
  match dest_op exp args with
  | Some _ -> failwith "Should not extract op from non-Op expression"
  | None -> ()
)

(* let_op Tests *)
let () = Printf.printf "\nlet_op Function:\n"

let () = test "let_op optimization applies" (fun () ->
  (* Let [Var 0; Var 1] (Op Add [Var 0; Var 1]) -> Op Add [Var 0; Var 1] *)
  let exp = Let ([Var 0; Var 1], Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 1])) in
  let result = let_op_one exp in
  match result with
  | Op (ClosLang.IntOp ClosLang.Add, _) -> ()
  | _ -> failwith "Expected Op after let_op optimization"
)

let () = test "let_op no optimization" (fun () ->
  (* Let [Var 0] (Op Add [Var 0; Var 2]) - pattern doesn't match *)
  let exp = Let ([Var 0], Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 2])) in
  let result = let_op_one exp in
  match result with
  | Let _ -> ()
  | _ -> failwith "Expected Let when optimization doesn't apply"
)

let () = test "let_op preserves other expressions" (fun () ->
  let exp = Var 5 in
  assert_equal (Var 5) (let_op_one exp)
)

let () = test "let_op recursively processes" (fun () ->
  let exp = If (Let ([Var 0], Var 0), Tick (Var 1), Var 2) in
  let result = let_op_one exp in
  match result with
  | If _ -> ()
  | _ -> failwith "Expected If after processing"
)

(* tick_inline Tests *)
let () = Printf.printf "\ntick_inline Function:\n"

module IntMap = Map.Make(Int)

let () = test "tick_inline no inlining" (fun () ->
  let cs = IntMap.empty in
  let exp = Var 0 in
  assert_equal (Var 0) (tick_inline_sing cs exp)
)

let () = test "tick_inline call with no match" (fun () ->
  let cs = IntMap.empty in
  let exp = Call (0, Some 5, [Var 0]) in
  assert_equal (Call (0, Some 5, [Var 0])) (tick_inline_sing cs exp)
)

let () = test "tick_inline call with match" (fun () ->
  let cs = IntMap.add 5 (Var 10) IntMap.empty in
  let exp = Call (0, Some 5, [Var 0]) in
  let result = tick_inline_sing cs exp in
  assert_equal (Tick (Var 10)) result
)

let () = test "tick_inline recursively processes" (fun () ->
  let cs = IntMap.add 5 (Var 10) IntMap.empty in
  let exp = If (Call (0, Some 5, [Var 0]), Var 1, Var 2) in
  let result = tick_inline_sing cs exp in
  match result with
  | If (Tick (Var 10), Var 1, Var 2) -> ()
  | _ -> failwith "Expected inlined call in If condition"
)

(* compile_prog Tests *)
let () = Printf.printf "\ncompile_prog Function:\n"

let () = test "compile_prog empty" (fun () ->
  let (_cs, result) = compile_prog 5 false 0 [] in
  if result <> [] then failwith "Expected empty result"
)

let () = test "compile_prog single function" (fun () ->
  let prog = [(1, 1, Var 0)] in
  let (_cs, result) = compile_prog 5 false 0 prog in
  if List.length result <> 1 then failwith "Expected single function"
)

let () = test "compile_prog removes ticks" (fun () ->
  let prog = [(1, 1, Tick (Tick (Var 0)))] in
  let (_cs, result) = compile_prog 5 false 0 prog in
  match result with
  | [(1, 1, Var 0)] -> ()
  | _ -> failwith "Expected ticks to be removed"
)

(* ========== Summary ========== *)

let () =
  Printf.printf "\n=== All Tests Complete ===\n";
  Printf.printf "Passed: %d/%d\n" !tests_passed !tests_run;
  if !tests_passed <> !tests_run then exit 1
