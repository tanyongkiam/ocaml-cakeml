(* test_clos_to_bvl.ml - Tests for clos_to_bvl transformation
   Tests closure conversion from closLang to BVL
*)

open Common
open ClosLang
open Clos_to_bvl

module BVL = Bvl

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
    Printf.printf "Testing %s... ✓ PASSED\n" name
  with Failure msg ->
    Printf.printf "Testing %s... ✗ FAILED: %s\n" name msg

(* ========== Helper Function Tests ========== *)

let test_clos_tag_shift_below_30 () =
  let result = clos_tag_shift 5 in
  if result = 5 then ()
  else failwith (Printf.sprintf "Expected 5, got %d" result)

let test_clos_tag_shift_at_30 () =
  let result = clos_tag_shift 30 in
  if result = 32 then ()
  else failwith (Printf.sprintf "Expected 32, got %d" result)

let test_num_stubs () =
  let result = num_stubs 5 in
  (* generic apps: 5, partial apps: 5*4/2 = 10, init: 1, force_thunk: 1 = 17 *)
  if result = 17 then ()
  else failwith (Printf.sprintf "Expected 17, got %d" result)

let test_mk_const () =
  match mk_const 42 with
  | BVL.Op (IntOp (Const 42), []) -> ()
  | _ -> failwith "Expected Op (IntOp (Const 42), [])"

let test_mk_label () =
  match mk_label 10 with
  | BVL.Op (Label 10, []) -> ()
  | _ -> failwith "Expected Op (Label 10, [])"

let test_free_let_zero () =
  let result = free_let (BVL.Var 0) 0 in
  if result = [] then ()
  else failwith "Expected empty list"

let test_free_let_two () =
  let result = free_let (BVL.Var 0) 2 in
  if List.length result = 2 then ()
  else failwith (Printf.sprintf "Expected 2 elements, got %d" (List.length result))

(* ========== Constant Compilation Tests ========== *)

let test_compile_const_int () =
  match compile_const (ConstInt 42) with
  | IntOp (Const 42) -> ()
  | _ -> failwith "Expected IntOp (Const 42)"

let test_compile_const_str () =
  match compile_const (ConstStr "hello") with
  | BlockOp (Build [Str "hello"]) -> ()
  | _ -> failwith "Expected BlockOp (Build [Str ...])"

let test_compile_const_word64 () =
  match compile_const (ConstWord64 123L) with
  | BlockOp (Build [W64 123L]) -> ()
  | _ -> failwith "Expected BlockOp (Build [W64 ...])"

let test_compile_const_cons_empty () =
  match compile_const (ConstCons (5, [])) with
  | BlockOp (Cons 5) -> ()
  | _ -> failwith "Expected BlockOp (Cons 5)"

let test_compile_const_cons_nested () =
  match compile_const (ConstCons (10, [ConstInt 1; ConstInt 2])) with
  | BlockOp (Cons 10) -> () (* 10 < 30, so no tag shift *)
  | _ -> failwith "Expected BlockOp (Cons 10)"

(* ========== Operation Compilation Tests ========== *)

let test_compile_op_cons_tag_shift () =
  match compile_op (BlockOp (Cons 5)) with
  | BlockOp (Cons 5) -> ()
  | _ -> failwith "Expected BlockOp (Cons 5)"

let test_compile_op_cons_tag_shift_above_30 () =
  match compile_op (BlockOp (Cons 30)) with
  | BlockOp (Cons 32) -> ()
  | _ -> failwith "Expected BlockOp (Cons 32)"

let test_compile_op_set_global () =
  match compile_op (GlobOp (SetGlobal 5)) with
  | GlobOp (SetGlobal 6) -> () (* 5 + num_added_globals *)
  | _ -> failwith "Expected GlobOp (SetGlobal 6)"

let test_compile_op_global () =
  match compile_op (GlobOp (Global 10)) with
  | GlobOp (Global 11) -> () (* 10 + num_added_globals *)
  | _ -> failwith "Expected GlobOp (Global 11)"

let test_compile_op_passthrough () =
  match compile_op (IntOp Add) with
  | IntOp Add -> ()
  | _ -> failwith "Expected IntOp Add"

(* ========== Expression Compilation Tests ========== *)

let test_compile_var () =
  let (result, aux) = compile_exps 5 [ClosLang.Var (NoTrace, 3)] [] in
  match result with
  | [Bvl.Var 3] ->
      if aux = [] then ()
      else failwith "Expected empty aux"
  | _ -> failwith "Expected [Bvl.Var 3]"

let test_compile_if () =
  let exp = ClosLang.If (NoTrace,
    ClosLang.Var (NoTrace, 0),
    ClosLang.Var (NoTrace, 1),
    ClosLang.Var (NoTrace, 2)) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.If (Bvl.Var 0, Bvl.Var 1, Bvl.Var 2)] -> ()
  | _ -> failwith "Expected If (Var 0, Var 1, Var 2)"

let test_compile_let () =
  let exp = ClosLang.Let (NoTrace,
    [ClosLang.Var (NoTrace, 0)],
    ClosLang.Var (NoTrace, 1)) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Let ([Bvl.Var 0], Bvl.Var 1)] -> ()
  | _ -> failwith "Expected Let ([Var 0], Var 1)"

let test_compile_raise () =
  let exp = ClosLang.Raise (NoTrace, ClosLang.Var (NoTrace, 0)) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Raise (Bvl.Var 0)] -> ()
  | _ -> failwith "Expected Raise (Var 0)"

let test_compile_tick () =
  let exp = ClosLang.Tick (NoTrace, ClosLang.Var (NoTrace, 0)) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Tick (Bvl.Var 0)] -> ()
  | _ -> failwith "Expected Tick (Var 0)"

let test_compile_handle () =
  let exp = ClosLang.Handle (NoTrace,
    ClosLang.Var (NoTrace, 0),
    ClosLang.Var (NoTrace, 1)) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Handle (Bvl.Var 0, Bvl.Var 1)] -> ()
  | _ -> failwith "Expected Handle (Var 0, Var 1)"

let test_compile_call () =
  let exp = ClosLang.Call (NoTrace, 10, 5, [ClosLang.Var (NoTrace, 0)]) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Call (10, Some 22, [Bvl.Var 0])] ->
      (* 5 + num_stubs 5 = 5 + 17 = 22 *)
      ()
  | _ -> failwith "Expected Call (10, Some 22, [Var 0])"

(* ========== Operation Handling Tests ========== *)

let test_compile_op_install () =
  let exp = ClosLang.Op (NoTrace, Install, [ClosLang.Var (NoTrace, 0)]) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Call (0, None, [Bvl.Op (Install, [Bvl.Var 0])])] -> ()
  | _ -> failwith "Expected Call with Install op"

let test_compile_op_force_thunk () =
  let exp = ClosLang.Op (NoTrace, ThunkOp ForceThunk, [ClosLang.Var (NoTrace, 0)]) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Let ([Bvl.Var 0], Bvl.Force (15, 0))] ->
      (* num_stubs 5 - 2 = 17 - 2 = 15 *)
      ()
  | _ -> failwith "Expected Let with Force"

let test_compile_op_regular () =
  let exp = ClosLang.Op (NoTrace, IntOp Add,
    [ClosLang.Var (NoTrace, 0); ClosLang.Var (NoTrace, 1)]) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Op (IntOp Add, [Bvl.Var 0; Bvl.Var 1])] -> ()
  | _ -> failwith "Expected Op (IntOp Add, ...)"

(* ========== Closure Compilation Tests ========== *)

let test_compile_fn_simple () =
  let exp = ClosLang.Fn ("f", Some 10, None, 2, ClosLang.Var (NoTrace, 0)) in
  let (result, aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Op (BlockOp (Cons _closure_tag), _)] ->
      (* Check aux has one entry *)
      if List.length aux = 1 then ()
      else failwith (Printf.sprintf "Expected 1 aux entry, got %d" (List.length aux))
  | _ -> failwith "Expected closure construction"

let test_compile_fn_with_free_vars () =
  let exp = ClosLang.Fn ("f", Some 10, Some [3; 4], 2, ClosLang.Var (NoTrace, 0)) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Op (BlockOp (Cons tag), args)] ->
      if tag = closure_tag && List.length args = 4 then ()
      else failwith (Printf.sprintf "Expected closure_tag and 4 args, got tag %d and %d args" tag (List.length args))
  | _ -> failwith "Expected closure with free vars"

let test_compile_letrec_single () =
  let exp = ClosLang.Letrec (["f"], Some 10, None,
    [(2, ClosLang.Var (NoTrace, 0))],
    ClosLang.Var (NoTrace, 0)) in
  let (result, aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Let ([Bvl.Op (BlockOp (Cons _closure_tag), _)], Bvl.Var 0)] ->
      (* Check aux has the recursive function *)
      if List.length aux >= 1 then ()
      else failwith "Expected at least 1 aux entry"
  | _ -> failwith "Expected Let with closure construction"

let test_compile_letrec_mutual () =
  let exp = ClosLang.Letrec (["f"; "g"], Some 10, None,
    [(2, ClosLang.Var (NoTrace, 0)); (3, ClosLang.Var (NoTrace, 1))],
    ClosLang.Var (NoTrace, 0)) in
  let (result, aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Let _] ->
      (* Check aux has multiple entries *)
      if List.length aux >= 2 then ()
      else failwith (Printf.sprintf "Expected at least 2 aux entries, got %d" (List.length aux))
  | _ -> failwith "Expected Let for mutual recursion"

(* ========== Application Tests ========== *)

let test_compile_app_direct () =
  let exp = ClosLang.App (NoTrace, Some 10, ClosLang.Var (NoTrace, 0),
    [ClosLang.Var (NoTrace, 1)]) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Call (0, Some 27, [Bvl.Var 1; Bvl.Var 0])] ->
      (* 10 + num_stubs 5 = 10 + 17 = 27 *)
      ()
  | _ -> failwith "Expected direct Call"

let test_compile_app_closure () =
  let exp = ClosLang.App (NoTrace, None, ClosLang.Var (NoTrace, 0),
    [ClosLang.Var (NoTrace, 1)]) in
  let (result, _aux) = compile_exps 5 [exp] [] in
  match result with
  | [Bvl.Let (_, Bvl.If _)] -> ()
  | _ -> failwith "Expected Let with If for closure call"

(* ========== Program Compilation Tests ========== *)

let test_compile_prog_empty () =
  let result = compile_prog 5 [] in
  if result = [] then ()
  else failwith "Expected empty result"

let test_compile_prog_single () =
  let prog = [(10, 2, ClosLang.Var (NoTrace, 0))] in
  let result = compile_prog 5 prog in
  match result with
  | [(27, 2, Bvl.Var 0)] ->
      (* 10 + num_stubs 5 = 10 + 17 = 27 *)
      ()
  | _ -> failwith "Expected single entry with adjusted location"

let test_compile_prog_with_aux () =
  let prog = [(10, 2, ClosLang.Fn ("f", Some 20, None, 2, ClosLang.Var (NoTrace, 0)))] in
  let result = compile_prog 5 prog in
  if List.length result >= 2 then ()
  else failwith (Printf.sprintf "Expected at least 2 entries (prog + aux), got %d" (List.length result))

(* ========== Multiple Expression Tests ========== *)

let test_compile_multiple_exps () =
  let exps = [
    ClosLang.Var (NoTrace, 0);
    ClosLang.Var (NoTrace, 1)
  ] in
  let (result, _aux) = compile_exps 5 exps [] in
  if List.length result = 2 then ()
  else failwith (Printf.sprintf "Expected 2 results, got %d" (List.length result))

(* ========== Run All Tests ========== *)

let () =
  Printf.printf "\n=== clos_to_bvl Tests ===\n\n";

  Printf.printf "Helper Functions:\n";
  test "clos_tag_shift below 30" test_clos_tag_shift_below_30;
  test "clos_tag_shift at 30" test_clos_tag_shift_at_30;
  test "num_stubs calculation" test_num_stubs;
  test "mk_const" test_mk_const;
  test "mk_label" test_mk_label;
  test "free_let with zero vars" test_free_let_zero;
  test "free_let with two vars" test_free_let_two;

  Printf.printf "\nConstant Compilation:\n";
  test "compile_const int" test_compile_const_int;
  test "compile_const str" test_compile_const_str;
  test "compile_const word64" test_compile_const_word64;
  test "compile_const cons empty" test_compile_const_cons_empty;
  test "compile_const cons nested" test_compile_const_cons_nested;

  Printf.printf "\nOperation Compilation:\n";
  test "compile_op cons tag shift" test_compile_op_cons_tag_shift;
  test "compile_op cons tag shift above 30" test_compile_op_cons_tag_shift_above_30;
  test "compile_op set_global" test_compile_op_set_global;
  test "compile_op global" test_compile_op_global;
  test "compile_op passthrough" test_compile_op_passthrough;

  Printf.printf "\nExpression Compilation:\n";
  test "compile var" test_compile_var;
  test "compile if" test_compile_if;
  test "compile let" test_compile_let;
  test "compile raise" test_compile_raise;
  test "compile tick" test_compile_tick;
  test "compile handle" test_compile_handle;
  test "compile call" test_compile_call;

  Printf.printf "\nOperation Handling:\n";
  test "compile op install" test_compile_op_install;
  test "compile op force_thunk" test_compile_op_force_thunk;
  test "compile op regular" test_compile_op_regular;

  Printf.printf "\nClosure Compilation:\n";
  test "compile fn simple" test_compile_fn_simple;
  test "compile fn with free vars" test_compile_fn_with_free_vars;
  test "compile letrec single" test_compile_letrec_single;
  test "compile letrec mutual" test_compile_letrec_mutual;

  Printf.printf "\nApplication Compilation:\n";
  test "compile app direct" test_compile_app_direct;
  test "compile app closure" test_compile_app_closure;

  Printf.printf "\nProgram Compilation:\n";
  test "compile prog empty" test_compile_prog_empty;
  test "compile prog single" test_compile_prog_single;
  test "compile prog with aux" test_compile_prog_with_aux;

  Printf.printf "\nMultiple Expressions:\n";
  test "compile multiple exps" test_compile_multiple_exps;

  Printf.printf "\n=== All Tests Complete ===\n";
  Printf.printf "Passed: %d/%d\n\n" !tests_passed !tests_run;

  if !tests_passed <> !tests_run then exit 1
