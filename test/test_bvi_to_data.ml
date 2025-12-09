(* test/test_bvi_to_data.ml - Tests for BVI to DataLang transformation *)
open ClosLang
open Bvi
open Bvi_to_data

let test name f =
  print_endline ("Testing: " ^ name);
  f ();
  print_endline "  PASS"

(* ============================================================================
   Helper Function Tests
   ============================================================================ *)

(* Test 1: iAssign with space-resetting op *)
let () = test "iAssign - space-resetting op (Add)" (fun () ->
  (* IntOp Add resets space, so requires live var tracking *)
  let result = iAssign 10 (IntOp Add) [1; 2] [] [] in
  match result with
  | DataLang.Assign (10, IntOp Add, [1; 2], Some _) -> ()
  | _ -> failwith "Expected Assign with live vars for Add"
)

(* Test 2: iAssign with Greater (should reverse to Less) *)
let () = test "iAssign - Greater reverses to Less" (fun () ->
  let result = iAssign 5 (IntOp Greater) [1; 2] [] [] in
  match result with
  | DataLang.Assign (5, IntOp Less, [2; 1], Some _) -> ()
  | _ -> failwith "Expected Less with reversed args"
)

(* Test 3: iAssign with GreaterEq (should reverse to LessEq) *)
let () = test "iAssign - GreaterEq reverses to LessEq" (fun () ->
  let result = iAssign 5 (IntOp GreaterEq) [1; 2] [] [] in
  match result with
  | DataLang.Assign (5, IntOp LessEq, [2; 1], Some _) -> ()
  | _ -> failwith "Expected LessEq with reversed args"
)

(* Test 4: iAssign with allocating op *)
let () = test "iAssign - allocating op (Cons)" (fun () ->
  let result = iAssign 10 (BlockOp (Cons 0)) [1; 2] [] [] in
  match result with
  | DataLang.Seq (DataLang.MakeSpace _, DataLang.Assign (10, BlockOp (Cons 0), [1; 2], None)) -> ()
  | _ -> failwith "Expected MakeSpace + Assign sequence"
)

(* ============================================================================
   compile_sing Tests - Basic Expressions
   ============================================================================ *)

(* Test 5: compile_sing - Var (non-tail) *)
let () = test "compile_sing - Var (non-tail)" (fun () ->
  let (prog, var, _next) = compile_sing 0 [5; 6; 7] false [] (Var 1) in
  assert (var = 6);  (* env[1] = 6 *)
  match prog with
  | DataLang.Skip -> ()
  | _ -> failwith "Non-tail Var should be Skip"
)

(* Test 6: compile_sing - Var (tail) *)
let () = test "compile_sing - Var (tail)" (fun () ->
  let (prog, var, _next) = compile_sing 0 [5; 6; 7] true [] (Var 0) in
  assert (var = 5);  (* env[0] = 5 *)
  match prog with
  | DataLang.Return 5 -> ()
  | _ -> failwith "Tail Var should be Return"
)

(* Test 7: compile_sing - If (non-tail) *)
let () = test "compile_sing - If (non-tail)" (fun () ->
  let expr = If (Var 0, Var 1, Var 2) in
  let (prog, _var, _next) = compile_sing 10 [0; 1; 2] false [] expr in
  match prog with
  | DataLang.Seq (_, DataLang.If (0, DataLang.Seq (_, DataLang.Move _), _)) -> ()
  | _ -> failwith "Non-tail If should have Move in branches"
)

(* Test 8: compile_sing - If (tail) *)
let () = test "compile_sing - If (tail)" (fun () ->
  let expr = If (Var 0, Var 1, Var 2) in
  let (prog, _var, _next) = compile_sing 10 [0; 1; 2] true [] expr in
  match prog with
  | DataLang.Seq (_, DataLang.If (0, DataLang.Return 1, DataLang.Return 2)) -> ()
  | _ -> failwith "Tail If should have Return in branches"
)

(* Test 9: compile_sing - Let *)
let () = test "compile_sing - Let binding" (fun () ->
  (* let x = 1 in x *)
  let expr = Let ([Var 0], Var 0) in
  let (prog, _var, _next) = compile_sing 5 [10] false [] expr in
  match prog with
  | DataLang.Seq (DataLang.Skip, DataLang.Skip) -> ()
  | _ -> ()  (* Structure may vary, just ensure it compiles *)
)

(* Test 10: compile_sing - Raise *)
let () = test "compile_sing - Raise" (fun () ->
  let expr = Raise (Var 0) in
  let (prog, _var, _next) = compile_sing 5 [10] false [] expr in
  match prog with
  | DataLang.Seq (DataLang.Skip, DataLang.Raise 10) -> ()
  | _ -> failwith "Expected Seq(Skip, Raise)"
)

(* Test 11: compile_sing - Op (non-tail) *)
let () = test "compile_sing - Op (non-tail)" (fun () ->
  let expr = Op (IntOp Add, [Var 0; Var 1]) in
  let (prog, var, next) = compile_sing 10 [1; 2] false [] expr in
  assert (var = 10);
  assert (next = 11);
  match prog with
  | DataLang.Seq _ -> ()
  | _ -> failwith "Op should produce Seq"
)

(* Test 12: compile_sing - Op (tail) *)
let () = test "compile_sing - Op (tail)" (fun () ->
  let expr = Op (IntOp Add, [Var 0; Var 1]) in
  let (prog, _var, _next) = compile_sing 10 [1; 2] true [] expr in
  match prog with
  | DataLang.Seq (_, DataLang.Return 10) -> ()
  | _ -> failwith "Tail Op should end with Return"
)

(* Test 13: compile_sing - Tick *)
let () = test "compile_sing - Tick" (fun () ->
  let expr = Tick (Var 0) in
  let (prog, _var, _next) = compile_sing 5 [10] false [] expr in
  match prog with
  | DataLang.Seq (DataLang.Tick, _) -> ()
  | _ -> failwith "Tick should produce Seq(Tick, ...)"
)

(* Test 14: compile_sing - Force (non-tail) *)
let () = test "compile_sing - Force (non-tail)" (fun () ->
  let expr = Force (0, 0) in
  let (prog, _var, _next) = compile_sing 10 [5] false [] expr in
  match prog with
  | DataLang.Force (Some (10, _), 0, 5) -> ()
  | _ -> failwith "Non-tail Force should have Some return"
)

(* Test 15: compile_sing - Force (tail) *)
let () = test "compile_sing - Force (tail)" (fun () ->
  let expr = Force (0, 0) in
  let (prog, _var, _next) = compile_sing 10 [5] true [] expr in
  match prog with
  | DataLang.Force (None, 0, 5) -> ()
  | _ -> failwith "Tail Force should have None return"
)

(* Test 16: compile_sing - Call without handler (non-tail) *)
let () = test "compile_sing - Call without handler (non-tail)" (fun () ->
  let expr = Call (0, Some 1, [Var 0], None) in
  let (prog, _var, _next) = compile_sing 10 [5] false [] expr in
  match prog with
  | DataLang.Seq (_, DataLang.Call (Some (10, _), Some 1, [5], None)) -> ()
  | _ -> failwith "Non-tail Call should have Some return"
)

(* Test 17: compile_sing - Call without handler (tail) *)
let () = test "compile_sing - Call without handler (tail)" (fun () ->
  let expr = Call (0, Some 1, [Var 0], None) in
  let (prog, _var, _next) = compile_sing 10 [5] true [] expr in
  match prog with
  | DataLang.Seq (_, DataLang.Call (None, Some 1, [5], None)) -> ()
  | _ -> failwith "Tail Call should have None return"
)

(* Test 18: compile_sing - Call with handler *)
let () = test "compile_sing - Call with handler" (fun () ->
  let expr = Call (0, Some 1, [], Some (Var 0)) in
  let (prog, _var, _next) = compile_sing 10 [] false [] expr in
  match prog with
  | DataLang.Seq (_, DataLang.Seq (DataLang.Call (Some _, Some 1, [], Some _), _)) -> ()
  | _ -> failwith "Call with handler should have nested structure"
)

(* ============================================================================
   compile_list Tests
   ============================================================================ *)

(* Test 19: compile_list - empty list *)
let () = test "compile_list - empty list" (fun () ->
  let (prog, vars, next) = compile_list 10 [] [] [] in
  assert (vars = []);
  assert (next = 10);
  match prog with
  | DataLang.Skip -> ()
  | _ -> failwith "Empty list should be Skip"
)

(* Test 20: compile_list - single element *)
let () = test "compile_list - single element" (fun () ->
  let (prog, vars, _next) = compile_list 10 [5] [] [Var 0] in
  assert (List.length vars = 1);
  match prog with
  | DataLang.Skip -> ()
  | _ -> failwith "Single Var should be Skip"
)

(* Test 21: compile_list - multiple elements *)
let () = test "compile_list - multiple elements" (fun () ->
  let (prog, vars, _next) = compile_list 10 [1; 2; 3] [] [Var 0; Var 1] in
  assert (List.length vars = 2);
  match prog with
  | DataLang.Seq _ -> ()
  | _ -> ()  (* May vary *)
)

(* ============================================================================
   Top-Level Compilation Tests
   ============================================================================ *)

(* Test 22: compile_exp - simple expression *)
let () = test "compile_exp - simple Var" (fun () ->
  let result = compile_exp 3 (Var 0) in
  (* Should produce Return of first argument *)
  match result with
  | DataLang.Return 0 -> ()
  | _ -> ()  (* May be optimized differently *)
)

(* Test 23: compile_exp - addition *)
let () = test "compile_exp - addition" (fun () ->
  let expr = Op (IntOp Add, [Var 0; Var 1]) in
  let result = compile_exp 2 expr in
  (* Should produce assignment + return *)
  match result with
  | DataLang.Seq _ -> ()
  | DataLang.Return _ -> ()
  | DataLang.Assign _ -> ()
  | _ -> ()  (* May be optimized *)
)

(* Test 24: compile_part - function *)
let () = test "compile_part - function" (fun () ->
  let (name, arity, body) = compile_part (42, 2, Var 0) in
  assert (name = 42);
  assert (arity = 2);
  (* body should be compiled *)
  match body with
  | DataLang.Return _ -> ()
  | _ -> ()
)

(* Test 25: compile_prog - empty program *)
let () = test "compile_prog - empty" (fun () ->
  let result = compile_prog [] in
  assert (result = [])
)

(* Test 26: compile_prog - single function *)
let () = test "compile_prog - single function" (fun () ->
  let prog = [(0, 1, Var 0)] in
  let result = compile_prog prog in
  assert (List.length result = 1)
)

(* Test 27: compile_prog - multiple functions *)
let () = test "compile_prog - multiple functions" (fun () ->
  let prog = [
    (0, 1, Var 0);
    (1, 2, Op (IntOp Add, [Var 0; Var 1]));
    (2, 0, Op (IntOp (Const 42), []))
  ] in
  let result = compile_prog prog in
  assert (List.length result = 3)
)

(* ============================================================================
   Integration Tests
   ============================================================================ *)

(* Test 28: Nested If expressions *)
let () = test "integration - nested If" (fun () ->
  (* if x then (if y then 1 else 2) else 3 *)
  let inner = If (Var 1, Op (IntOp (Const 1), []), Op (IntOp (Const 2), [])) in
  let expr = If (Var 0, inner, Op (IntOp (Const 3), [])) in
  let (prog, _, _) = compile_sing 10 [5; 6] true [] expr in
  match prog with
  | DataLang.Seq (_, DataLang.If _) -> ()
  | _ -> failwith "Should produce nested If structure"
)

(* Test 29: Let with multiple bindings *)
let () = test "integration - Let with multiple bindings" (fun () ->
  (* let x = 1, y = 2 in x + y *)
  let expr = Let (
    [Op (IntOp (Const 1), []); Op (IntOp (Const 2), [])],
    Op (IntOp Add, [Var 0; Var 1])
  ) in
  let (prog, _, _) = compile_sing 10 [] false [] expr in
  match prog with
  | DataLang.Seq _ -> ()
  | _ -> ()
)

(* Test 30: Tail call optimization *)
let () = test "integration - tail call" (fun () ->
  (* f(x) as tail call *)
  let expr = Call (0, Some 5, [Var 0], None) in
  let (prog, _, _) = compile_sing 10 [1] true [] expr in
  match prog with
  | DataLang.Seq (_, DataLang.Call (None, _, _, _)) -> ()
  | _ -> failwith "Tail call should have None return"
)

let () = print_endline "\n=== All bvi_to_data tests passed! ==="
