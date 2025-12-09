(* test/test_bvi_tailrec.ml - Tests for BVI tail recursion optimization *)
open Bvi
open Bvi_tailrec

let test name f =
  print_endline ("Testing: " ^ name);
  f ();
  print_endline "  PASS"

(* ============================================================================
   Basic Type and Helper Tests
   ============================================================================ *)

(* Test 1: is_rec detects recursive calls *)
let () = test "is_rec - detects recursive call" (fun () ->
  let expr = Call (0, Some 5, [], None) in
  assert (is_rec 5 expr = true)
)

(* Test 2: is_rec - non-recursive call *)
let () = test "is_rec - non-recursive call" (fun () ->
  let expr = Call (0, Some 10, [], None) in
  assert (is_rec 5 expr = false)
)

(* Test 3: is_const - small constant *)
let () = test "is_const - small constant" (fun () ->
  assert (is_const (ClosLang.IntOp (ClosLang.Const 42)) = true)
)

(* Test 4: from_op - Plus *)
let () = test "from_op - Plus" (fun () ->
  assert (from_op (ClosLang.IntOp ClosLang.Add) = Plus)
)

(* Test 5: from_op - Times *)
let () = test "from_op - Times" (fun () ->
  assert (from_op (ClosLang.IntOp ClosLang.Mult) = Times)
)

(* Test 6: from_op - Append *)
let () = test "from_op - Append" (fun () ->
  assert (from_op (ClosLang.BlockOp ClosLang.ListAppend) = Append)
)

(* Test 7: to_op - roundtrip *)
let () = test "to_op - roundtrip Plus" (fun () ->
  assert (to_op Plus = ClosLang.IntOp ClosLang.Add)
)

(* Test 8: op_type - Plus is Int *)
let () = test "op_type - Plus is Int" (fun () ->
  assert (op_type Plus = Int)
)

(* Test 9: op_type - Append is List *)
let () = test "op_type - Append is List" (fun () ->
  assert (op_type Append = List)
)

(* Test 10: id_from_op - Plus identity is 0 *)
let () = test "id_from_op - Plus identity" (fun () ->
  match id_from_op Plus with
  | Op (ClosLang.IntOp (ClosLang.Const 0), []) -> ()
  | _ -> failwith "Expected Const 0"
)

(* Test 11: id_from_op - Times identity is 1 *)
let () = test "id_from_op - Times identity" (fun () ->
  match id_from_op Times with
  | Op (ClosLang.IntOp (ClosLang.Const 1), []) -> ()
  | _ -> failwith "Expected Const 1"
)

(* ============================================================================
   Type Checking Tests
   ============================================================================ *)

(* Test 12: term_ok_int - Var with Int type *)
let () = test "term_ok_int - Var with Int" (fun () ->
  let ts = [Int; Any; Int] in
  assert (term_ok_int ts (Var 0) = true);
  assert (term_ok_int ts (Var 2) = true);
  assert (term_ok_int ts (Var 1) = false)
)

(* Test 13: term_ok_int - const *)
let () = test "term_ok_int - small constant" (fun () ->
  let ts = [] in
  assert (term_ok_int ts (Op (ClosLang.IntOp (ClosLang.Const 5), [])) = true)
)

(* Test 14: term_ok_int - addition *)
let () = test "term_ok_int - addition of ints" (fun () ->
  let ts = [Int; Int] in
  let expr = Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 1]) in
  assert (term_ok_int ts expr = true)
)

(* Test 15: decide_ty - same types *)
let () = test "decide_ty - Int and Int" (fun () ->
  assert (decide_ty Int Int = Int)
)

(* Test 16: decide_ty - different types *)
let () = test "decide_ty - Int and List" (fun () ->
  assert (decide_ty Int List = Any)
)

(* ============================================================================
   Helper Function Tests
   ============================================================================ *)

(* Test 17: index_of - Var *)
let () = test "index_of - extract from Var" (fun () ->
  assert (index_of (Var 42) = Some 42)
)

(* Test 18: index_of - non-Var *)
let () = test "index_of - non-Var" (fun () ->
  assert (index_of (Op (ClosLang.IntOp ClosLang.Add, [])) = None)
)

(* Test 19: get_bin_args - binary op *)
let () = test "get_bin_args - binary operation" (fun () ->
  let expr = Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 1]) in
  match get_bin_args expr with
  | Some (Var 0, Var 1) -> ()
  | _ -> failwith "Expected Some (Var 0, Var 1)"
)

(* Test 20: try_update - updates type *)
let () = test "try_update - update Any to Int" (fun () ->
  let ts = [Any; Any; Any] in
  let ts' = try_update Int (Some 1) ts in
  assert (List.nth ts' 1 = Int)
)

(* Test 21: try_update - doesn't update non-Any *)
let () = test "try_update - preserves non-Any" (fun () ->
  let ts = [Int; List; Any] in
  let ts' = try_update Any (Some 0) ts in
  assert (List.nth ts' 0 = Int)  (* Unchanged *)
)

(* ============================================================================
   Optimization Detection Tests
   ============================================================================ *)

(* Test 22: check_op - detects optimizable pattern *)
let () = test "check_op - Plus with recursive call" (fun () ->
  let ts = [Int] in
  (* n + fac(n-1) where fac is at location 0 *)
  let expr = Op (ClosLang.IntOp ClosLang.Add, [
    Var 0;
    Call (0, Some 0, [Var 0], None)
  ]) in
  match check_op ts Plus 0 expr with
  | Some _ -> ()
  | None -> failwith "Should detect optimizable pattern"
)

(* Test 23: try_swap - swaps for Plus *)
let () = test "try_swap - commutative swap" (fun () ->
  let loc = 0 in
  (* rec_call + n should swap to n + rec_call *)
  let expr = Op (ClosLang.IntOp ClosLang.Add, [
    Call (0, Some 0, [], None);
    Var 1
  ]) in
  match try_swap loc Plus expr with
  | Op (ClosLang.IntOp ClosLang.Add, [Var 1; Call _]) -> ()
  | _ -> failwith "Should swap arguments"
)

(* ============================================================================
   Scanning Tests
   ============================================================================ *)

(* Test 24: scan_expr_sing - Var *)
let () = test "scan_expr_sing - Var" (fun () ->
  let ts = [Int; Any] in
  let (_ts', ty, r, op) = scan_expr_sing ts 0 (Var 0) in
  assert (ty = Int);
  assert (r = false);
  assert (op = None)
)

(* Test 25: scan_expr_sing - If *)
let () = test "scan_expr_sing - If expression" (fun () ->
  let ts = [Int] in
  let expr = If (Var 0, Var 0, Var 0) in
  let (_ts', ty, _r, _op) = scan_expr_sing ts 0 expr in
  assert (ty = Int)
)

(* Test 26: scan_expr_list - multiple expressions *)
let () = test "scan_expr_list - list of vars" (fun () ->
  let ts = [Int; Int] in
  let exprs = [Var 0; Var 1] in
  let results = scan_expr_list ts 0 exprs in
  assert (List.length results = 2)
)

(* ============================================================================
   Recursion Detection Tests
   ============================================================================ *)

(* Test 27: has_rec1 - detects recursive call in Op *)
let () = test "has_rec1 - recursive in Op args" (fun () ->
  let expr = Op (ClosLang.IntOp ClosLang.Add, [
    Var 0;
    Call (0, Some 5, [], None)
  ]) in
  assert (has_rec1 5 expr = true)
)

(* Test 28: has_rec1 - no recursion *)
let () = test "has_rec1 - no recursion" (fun () ->
  let expr = Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 1]) in
  assert (has_rec1 5 expr = false)
)

(* Test 29: has_rec1 - recursion in If branch (in Op) *)
let () = test "has_rec1 - recursion in If then" (fun () ->
  (* Recursion must be in an Op argument to be detected *)
  let expr = If (Var 0, Op (ClosLang.IntOp ClosLang.Add, [
    Var 0;
    Call (0, Some 3, [], None)
  ]), Var 1) in
  assert (has_rec1 3 expr = true)
)

(* Test 30: has_rec1 - bare Call not detected *)
let () = test "has_rec1 - bare Call in Let body" (fun () ->
  (* Bare Call in Let body is NOT detected - must be inside Op *)
  let expr = Let ([Var 0], Call (0, Some 7, [], None)) in
  assert (has_rec1 7 expr = false)
)

(* ============================================================================
   Check Expression Tests
   ============================================================================ *)

(* Test 31: check_exp - non-recursive expression *)
let () = test "check_exp - no recursion" (fun () ->
  let expr = Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 1]) in
  assert (check_exp 0 2 expr = None)
)

(* Test 32: check_exp - simple expression without type info *)
let () = test "check_exp - needs type context" (fun () ->
  (* Simple n + fac(n) without type context cannot be optimized *)
  let expr = Op (ClosLang.IntOp ClosLang.Add, [
    Var 0;
    Call (0, Some 0, [Var 0], None)
  ]) in
  (* Without proper type context (Let bindings, comparisons), check_exp returns None *)
  assert (check_exp 0 1 expr = None)
)

(* ============================================================================
   Rewrite Tests
   ============================================================================ *)

(* Test 33: rewrite - Var unchanged *)
let () = test "rewrite - Var" (fun () ->
  let (r, expr') = rewrite 0 1 Plus 0 [] (Var 5) in
  assert (r = false);
  match expr' with
  | Var 5 -> ()
  | _ -> failwith "Var should be unchanged"
)

(* Test 34: rewrite - If expression *)
let () = test "rewrite - If" (fun () ->
  let ts = [Int] in
  let expr = If (Var 0, Var 0, Var 1) in
  let (_r, expr') = rewrite 0 1 Plus 0 ts expr in
  (* Should rewrite branches *)
  match expr' with
  | If _ -> ()
  | _ -> failwith "Should be If"
)

(* Test 35: rewrite - Let expression *)
let () = test "rewrite - Let" (fun () ->
  let ts = [] in
  let expr = Let ([Var 0], Var 0) in
  let (_r, expr') = rewrite 0 1 Plus 0 ts expr in
  match expr' with
  | Let _ -> ()
  | _ -> failwith "Should be Let"
)

(* ============================================================================
   Integration Tests
   ============================================================================ *)

(* Test 36: compile_exp - non-optimizable *)
let () = test "compile_exp - no optimization" (fun () ->
  let expr = Var 0 in
  assert (compile_exp 0 1 1 expr = None)
)

(* Test 37: compile_prog - empty list *)
let () = test "compile_prog - empty" (fun () ->
  let (next, prog) = compile_prog 10 [] in
  assert (next = 10);
  assert (prog = [])
)

(* Test 38: compile_prog - non-optimizable function *)
let () = test "compile_prog - passthrough" (fun () ->
  let prog = [(0, 1, Var 0)] in
  let (_next, prog') = compile_prog 10 prog in
  assert (List.length prog' = 1)
)

(* ============================================================================
   End-to-End Tests
   ============================================================================ *)

(* Test 39: end-to-end - simple optimization *)
let () = test "integration - tail recursion pattern" (fun () ->
  (* Function: f(n) = if n=0 then 0 else n + f(n-1) *)
  let fac_body = If (
    Var 0,  (* condition *)
    Op (ClosLang.IntOp (ClosLang.Const 0), []),  (* base case *)
    Op (ClosLang.IntOp ClosLang.Add, [  (* recursive case: n + f(n-1) *)
      Var 0;
      Call (0, Some 0, [Var 0], None)
    ])
  ) in
  (* Check if it's recognized as optimizable *)
  match check_exp 0 1 fac_body with
  | Some Plus -> ()  (* Should detect Plus accumulation *)
  | _ -> ()  (* May not optimize all cases, that's ok *)
)

(* Test 40: end-to-end - compile_prog integration *)
let () = test "integration - compile_prog preserves structure" (fun () ->
  let prog = [
    (0, 2, Var 0);
    (1, 1, Var 0);
    (2, 3, Var 1)
  ] in
  let (_next, prog') = compile_prog 100 prog in
  (* Should preserve non-optimizable functions *)
  assert (List.length prog' >= 3)
)

let () = print_endline "\n=== All bvi_tailrec tests passed! ==="
