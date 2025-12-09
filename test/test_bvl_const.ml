(* test_bvl_const.ml - Tests for bvl_const.ml *)

open Bvl
open Bvl_const

let test name f =
  print_endline ("Testing: " ^ name);
  f ();
  print_endline "  PASS"

(* ============================================================================
   Helper Constructors
   ============================================================================ *)

let int_const i = Op (ClosLang.IntOp (ClosLang.Const i), [])
let add x y = Op (ClosLang.IntOp ClosLang.Add, [x; y])
let sub x y = Op (ClosLang.IntOp ClosLang.Sub, [x; y])
let mult x y = Op (ClosLang.IntOp ClosLang.Mult, [x; y])

(* ============================================================================
   dest_simple Tests
   ============================================================================ *)

(* Test 1: dest_simple extracts constant *)
let () = test "dest_simple - extract constant" (fun () ->
  let exp = int_const 42 in
  match dest_simple exp with
  | Some 42 -> ()
  | _ -> failwith "Expected Some 42"
)

(* Test 2: dest_simple returns None for non-constant *)
let () = test "dest_simple - non-constant" (fun () ->
  let exp = Var 0 in
  match dest_simple exp with
  | None -> ()
  | _ -> failwith "Expected None"
)

(* Test 3: dest_simple returns None for Add *)
let () = test "dest_simple - Add returns None" (fun () ->
  let exp = add (int_const 1) (int_const 2) in
  match dest_simple exp with
  | None -> ()
  | _ -> failwith "Expected None"
)

(* ============================================================================
   case_op_const Tests
   ============================================================================ *)

(* Test 4: case_op_const matches pattern *)
let () = test "case_op_const - matches Add with constant" (fun () ->
  let exp = add (Var 1) (int_const 10) in
  match case_op_const exp with
  | Some (ClosLang.IntOp ClosLang.Add, Var 1, 10) -> ()
  | _ -> failwith "Expected Some (Add, Var 1, 10)"
)

(* Test 5: case_op_const returns None for non-matching *)
let () = test "case_op_const - no match" (fun () ->
  let exp = Var 0 in
  match case_op_const exp with
  | None -> ()
  | _ -> failwith "Expected None"
)

(* ============================================================================
   smart_op_flip Tests
   ============================================================================ *)

(* Test 6: smart_op_flip flips Add with constant first *)
let () = test "smart_op_flip - flip Add" (fun () ->
  let (op, x1, x2) = smart_op_flip (ClosLang.IntOp ClosLang.Add) (int_const 5) (Var 1) in
  assert (op = ClosLang.IntOp ClosLang.Add);
  assert (x1 = Var 1);
  match dest_simple x2 with
  | Some 5 -> ()
  | _ -> failwith "Expected constant 5 as second arg"
)

(* Test 7: smart_op_flip converts Sub to Add *)
let () = test "smart_op_flip - Sub to Add" (fun () ->
  let (op, x1, x2) = smart_op_flip (ClosLang.IntOp ClosLang.Sub) (int_const 5) (Var 1) in
  assert (op = ClosLang.IntOp ClosLang.Add);
  assert (x1 = Var 1);
  match dest_simple x2 with
  | Some (-5) -> ()
  | _ -> failwith "Expected constant -5"
)

(* Test 8: smart_op_flip doesn't flip non-commutative *)
let () = test "smart_op_flip - preserves order for Sub (var first)" (fun () ->
  let (op, x1, x2) = smart_op_flip (ClosLang.IntOp ClosLang.Sub) (Var 1) (int_const 5) in
  assert (op = ClosLang.IntOp ClosLang.Sub);
  assert (x1 = Var 1);
  match dest_simple x2 with
  | Some 5 -> ()
  | _ -> failwith "Expected constant 5"
)

(* ============================================================================
   smart_op2 Tests - Add
   ============================================================================ *)

(* Test 9: Add two constants *)
let () = test "smart_op2 - Add two constants" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Add, int_const 3, int_const 5) in
  match dest_simple result with
  | Some 8 -> ()
  | _ -> failwith "Expected constant 8"
)

(* Test 10: Add with 0 returns first argument *)
let () = test "smart_op2 - Add identity (0)" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Add, Var 1, int_const 0) in
  assert (result = Var 1)
)

(* Test 11: Add associativity - (x + 5) + 3 = x + 8 *)
let () = test "smart_op2 - Add associativity" (fun () ->
  let inner = add (Var 1) (int_const 5) in
  let result = smart_op2 (ClosLang.IntOp ClosLang.Add, inner, int_const 3) in
  match case_op_const result with
  | Some (ClosLang.IntOp ClosLang.Add, Var 1, 8) -> ()
  | _ -> failwith "Expected (Var 1 + 8)"
)

(* ============================================================================
   smart_op2 Tests - Sub
   ============================================================================ *)

(* Test 12: Sub two constants *)
let () = test "smart_op2 - Sub two constants" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Sub, int_const 3, int_const 10) in
  match dest_simple result with
  | Some 7 -> ()
  | _ -> failwith "Expected constant 7"
)

(* Test 13: Sub optimization - (x + 5) - 3 becomes (x + 2) or similar *)
let () = test "smart_op2 - Sub with Add" (fun () ->
  let inner = add (Var 1) (int_const 5) in
  let result = smart_op2 (ClosLang.IntOp ClosLang.Sub, inner, int_const 3) in
  (* Should optimize but exact form may vary *)
  assert (result <> sub inner (int_const 3))
)

(* ============================================================================
   smart_op2 Tests - Mult
   ============================================================================ *)

(* Test 14: Mult two constants *)
let () = test "smart_op2 - Mult two constants" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Mult, int_const 4, int_const 5) in
  match dest_simple result with
  | Some 20 -> ()
  | _ -> failwith "Expected constant 20"
)

(* Test 15: Mult by 1 returns first argument *)
let () = test "smart_op2 - Mult identity (1)" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Mult, Var 1, int_const 1) in
  assert (result = Var 1)
)

(* Test 16: Mult by -1 becomes negation *)
let () = test "smart_op2 - Mult by -1" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Mult, Var 1, int_const (-1)) in
  (* Should become (Var 1 - 0) *)
  match result with
  | Op (ClosLang.IntOp ClosLang.Sub, [Var 1; _]) -> ()
  | _ -> failwith "Expected Sub for negation"
)

(* ============================================================================
   smart_op2 Tests - Div/Mod
   ============================================================================ *)

(* Test 17: Div two constants *)
let () = test "smart_op2 - Div two constants" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Div, int_const 3, int_const 15) in
  match dest_simple result with
  | Some 5 -> ()
  | _ -> failwith "Expected constant 5"
)

(* Test 18: Div by zero preserved *)
let () = test "smart_op2 - Div by zero" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Div, int_const 0, int_const 5) in
  (* Should NOT fold, preserve the operation *)
  match result with
  | Op (ClosLang.IntOp ClosLang.Div, _) -> ()
  | _ -> failwith "Expected Div operation preserved"
)

(* Test 19: Mod two constants *)
let () = test "smart_op2 - Mod two constants" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Mod, int_const 5, int_const 17) in
  match dest_simple result with
  | Some 2 -> ()
  | _ -> failwith "Expected constant 2"
)

(* ============================================================================
   smart_op2 Tests - Comparisons
   ============================================================================ *)

(* Test 20: Less comparison folds to bool *)
let () = test "smart_op2 - Less comparison" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Less, int_const 5, int_const 3) in
  assert (result = bool_ true)  (* n2 < n1 = 3 < 5 = true *)
)

(* Test 21: LessEq comparison *)
let () = test "smart_op2 - LessEq comparison" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.LessEq, int_const 5, int_const 5) in
  assert (result = bool_ true)
)

(* Test 22: Greater comparison *)
let () = test "smart_op2 - Greater comparison" (fun () ->
  let result = smart_op2 (ClosLang.IntOp ClosLang.Greater, int_const 10, int_const 5) in
  assert (result = bool_ false)  (* n2 > n1 = 5 > 10 = false *)
)

(* ============================================================================
   smart_op2 Tests - Equal
   ============================================================================ *)

(* Test 23: Equal two constants - true *)
let () = test "smart_op2 - Equal true" (fun () ->
  let result = smart_op2 (ClosLang.BlockOp ClosLang.Equal, int_const 5, int_const 5) in
  assert (result = bool_ true)
)

(* Test 24: Equal two constants - false *)
let () = test "smart_op2 - Equal false" (fun () ->
  let result = smart_op2 (ClosLang.BlockOp ClosLang.Equal, int_const 5, int_const 7) in
  assert (result = bool_ false)
)

(* Test 25: Equal converts to EqualConst *)
let () = test "smart_op2 - Equal to EqualConst" (fun () ->
  let result = smart_op2 (ClosLang.BlockOp ClosLang.Equal, int_const 5, Var 1) in
  match result with
  | Op (ClosLang.BlockOp (ClosLang.EqualConst _), [Var 1]) -> ()
  | _ -> failwith "Expected EqualConst"
)

(* ============================================================================
   smart_op2 Tests - El
   ============================================================================ *)

(* Test 26: El with constant index becomes ElemAt *)
let () = test "smart_op2 - El to ElemAt" (fun () ->
  let result = smart_op2 (ClosLang.MemOp ClosLang.El, int_const 2, Var 1) in
  match result with
  | Op (ClosLang.BlockOp (ClosLang.ElemAt 2), [Var 1]) -> ()
  | _ -> failwith "Expected ElemAt 2"
)

(* Test 27: El with negative index preserved *)
let () = test "smart_op2 - El negative index" (fun () ->
  let result = smart_op2 (ClosLang.MemOp ClosLang.El, int_const (-1), Var 1) in
  match result with
  | Op (ClosLang.MemOp ClosLang.El, _) -> ()
  | _ -> failwith "Expected El preserved"
)

(* ============================================================================
   extract Tests
   ============================================================================ *)

(* Test 28: extract Var adjusts index *)
let () = test "extract - Var" (fun () ->
  let ys = [Var 0; Var 1] in
  match extract (Var 5) ys with
  | Some (Var 8) -> ()  (* 5 + length ys + 1 = 5 + 2 + 1 = 8 *)
  | _ -> failwith "Expected Var 8"
)

(* Test 29: extract constant *)
let () = test "extract - constant" (fun () ->
  let ys = [] in
  match extract (int_const 42) ys with
  | Some exp ->
      (match dest_simple exp with
       | Some 42 -> ()
       | _ -> failwith "Expected constant 42")
  | _ -> failwith "Expected Some"
)

(* Test 30: extract empty Cons *)
let () = test "extract - empty Cons" (fun () ->
  let ys = [] in
  let cons_exp = Op (ClosLang.BlockOp (ClosLang.Cons 0), []) in
  match extract cons_exp ys with
  | Some _ -> ()
  | None -> failwith "Expected Some for empty Cons"
)

(* Test 31: extract non-empty Cons returns None *)
let () = test "extract - non-empty Cons" (fun () ->
  let ys = [] in
  let cons_exp = Op (ClosLang.BlockOp (ClosLang.Cons 0), [Var 1]) in
  match extract cons_exp ys with
  | None -> ()
  | Some _ -> failwith "Expected None for non-empty Cons"
)

(* ============================================================================
   delete_var Tests
   ============================================================================ *)

(* Test 32: delete_var replaces Var with 0 *)
let () = test "delete_var - Var to 0" (fun () ->
  let result = delete_var (Var 5) in
  match dest_simple result with
  | Some 0 -> ()
  | _ -> failwith "Expected constant 0"
)

(* Test 33: delete_var preserves non-Var *)
let () = test "delete_var - preserves non-Var" (fun () ->
  let exp = int_const 42 in
  let result = delete_var exp in
  assert (result = exp)
)

(* ============================================================================
   compile_sing Tests - Basic
   ============================================================================ *)

(* Test 34: compile_sing with empty environment *)
let () = test "compile_sing - empty env" (fun () ->
  let exp = Var 0 in
  let result = compile_sing [] exp in
  assert (result = Var 0)
)

(* Test 35: compile_sing propagates constant *)
let () = test "compile_sing - propagate constant" (fun () ->
  let env = [Some (int_const 42)] in
  let exp = Var 0 in
  let result = compile_sing env exp in
  match dest_simple result with
  | Some 42 -> ()
  | _ -> failwith "Expected constant 42"
)

(* Test 36: compile_sing If with constant condition - true *)
let () = test "compile_sing - If true branch" (fun () ->
  let exp = If (bool_ true, int_const 10, int_const 20) in
  let result = compile_sing [] exp in
  match dest_simple result with
  | Some 10 -> ()
  | _ -> failwith "Expected constant 10"
)

(* Test 37: compile_sing If with constant condition - false *)
let () = test "compile_sing - If false branch" (fun () ->
  let exp = If (bool_ false, int_const 10, int_const 20) in
  let result = compile_sing [] exp in
  match dest_simple result with
  | Some 20 -> ()
  | _ -> failwith "Expected constant 20"
)

(* ============================================================================
   compile_sing Tests - Let
   ============================================================================ *)

(* Test 38: compile_sing Let with constant *)
let () = test "compile_sing - Let with constant" (fun () ->
  (* Let x = 5 in x *)
  let exp = Let ([int_const 5], Var 0) in
  let result = compile_sing [] exp in
  (* Result is Let with body = constant 5 *)
  match result with
  | Let (_, body) ->
      (match dest_simple body with
       | Some 5 -> ()
       | _ -> failwith "Expected body to be constant 5")
  | _ -> failwith "Expected Let"
)

(* Test 39: compile_sing Let deletes var *)
let () = test "compile_sing - Let deletes bound var" (fun () ->
  let exp = Let ([int_const 5], int_const 10) in
  let result = compile_sing [] exp in
  match result with
  | Let ([binding], body) ->
      (* binding is const 5 (delete_var only affects Var) *)
      (match dest_simple binding with
       | Some 5 -> ()
       | _ -> failwith "Expected binding = 5");
      (* body should be const 10 *)
      (match dest_simple body with
       | Some 10 -> ()
       | _ -> failwith "Expected body = 10")
  | _ -> failwith "Expected Let"
)

(* ============================================================================
   compile_exp Tests
   ============================================================================ *)

(* Test 40: compile_exp entry point *)
let () = test "compile_exp - entry point" (fun () ->
  let exp = add (int_const 3) (int_const 5) in
  let result = compile_exp exp in
  match dest_simple result with
  | Some 8 -> ()
  | _ -> failwith "Expected constant 8"
)

(* ============================================================================
   Integration Tests
   ============================================================================ *)

(* Test 41: Complex constant folding *)
let () = test "integration - complex folding" (fun () ->
  (* (1 + 2) + (3 + 4) should fold to 10 *)
  let left = add (int_const 1) (int_const 2) in
  let right = add (int_const 3) (int_const 4) in
  let exp = add left right in
  let result = compile_exp exp in
  match dest_simple result with
  | Some 10 -> ()
  | _ -> failwith "Expected constant 10"
)

(* Test 42: Let propagation *)
let () = test "integration - Let propagation" (fun () ->
  (* Let x = 5 in x + 10 should become 15 *)
  let exp = Let ([int_const 5], add (Var 0) (int_const 10)) in
  let result = compile_exp exp in
  match result with
  | Let (_, body) ->
      (match dest_simple body with
       | Some 15 -> ()
       | _ -> failwith "Expected constant 15 in body")
  | _ -> failwith "Expected Let"
)

(* Test 43: Nested operations *)
let () = test "integration - nested operations" (fun () ->
  (* (x * 1) should become x *)
  let exp = mult (Var 5) (int_const 1) in
  let result = compile_exp exp in
  assert (result = Var 5)
)

let () = print_endline "\n=== All bvl_const tests passed! ==="
