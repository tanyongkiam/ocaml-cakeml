(* test_bvl_to_bvi.ml - Tests for bvl_to_bvi transformation
   Tests BVL to BVI transformation
*)

open Bvl_to_bvi

module BVL = Bvl
module BVI = Bvi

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

let test_dest_let_with_let () =
  match dest_let (BVL.Let ([BVL.Var 0; BVL.Var 1], BVL.Var 2)) with
  | ([BVL.Var 0; BVL.Var 1], BVL.Var 2) -> ()
  | _ -> failwith "Expected ([Var 0; Var 1], Var 2)"

let test_dest_let_without_let () =
  match dest_let (BVL.Var 5) with
  | ([], BVL.Var 0) -> ()
  | _ -> failwith "Expected ([], Var 0)"

let test_compile_int_small () =
  match compile_int 42 with
  | BVI.Op (IntOp (Const 42), []) -> ()
  | _ -> failwith "Expected Op (IntOp (Const 42), [])"

let test_compile_int_large_positive () =
  let large = large_int + 1 in
  match compile_int large with
  | BVI.Op (BlockOp (Build [Int _]), []) -> ()
  | _ -> failwith "Expected Op (BlockOp (Build [Int _]), [])"

let test_compile_int_large_negative () =
  let large = -large_int - 1 in
  match compile_int large with
  | BVI.Op (BlockOp (Build [Int _]), []) -> ()
  | _ -> failwith "Expected Op (BlockOp (Build [Int _]), [])"

let test_alloc_glob_count_var () =
  let count = alloc_glob_count [BVL.Var 0] in
  if count = 0 then ()
  else failwith (Printf.sprintf "Expected 0, got %d" count)

let test_alloc_glob_count_alloc_global () =
  let count = alloc_glob_count [BVL.Op (GlobOp AllocGlobal, [])] in
  if count = 1 then ()
  else failwith (Printf.sprintf "Expected 1, got %d" count)

let test_alloc_glob_count_nested () =
  let exp = BVL.If (
    BVL.Op (GlobOp AllocGlobal, []),
    BVL.Op (GlobOp AllocGlobal, []),
    BVL.Var 0
  ) in
  let count = alloc_glob_count [exp] in
  if count = 2 then ()
  else failwith (Printf.sprintf "Expected 2, got %d" count)

(* ========== Operation Compilation Tests ========== *)

let test_compile_op_const_small () =
  match compile_op (IntOp (Const 10)) [] with
  | BVI.Op (IntOp (Const 10), []) -> ()
  | _ -> failwith "Expected Op (IntOp (Const 10), [])"

let test_compile_op_const_with_args () =
  match compile_op (IntOp (Const 10)) [BVI.Var 0] with
  | BVI.Let ([BVI.Op (IntOp (Const 0), [BVI.Var 0])], BVI.Op (IntOp (Const 10), [])) -> ()
  | _ -> failwith "Expected Let with Op"

let test_compile_op_global () =
  match compile_op (GlobOp (Global 5)) [] with
  | BVI.Op (GlobOp (Global 6), []) -> () (* n + 1 *)
  | _ -> failwith "Expected Op (GlobOp (Global 6), [])"

let test_compile_op_set_global () =
  match compile_op (GlobOp (SetGlobal 3)) [BVI.Var 0] with
  | BVI.Op (GlobOp (SetGlobal 4), [BVI.Var 0]) -> () (* n + 1 *)
  | _ -> failwith "Expected Op (GlobOp (SetGlobal 4), [Var 0])"

let test_compile_op_alloc_global () =
  match compile_op (GlobOp AllocGlobal) [BVI.Var 0] with
  | BVI.Call (0, Some loc, [BVI.Var 0], None) ->
      if loc = alloc_global_location then ()
      else failwith (Printf.sprintf "Expected loc %d, got %d" alloc_global_location loc)
  | _ -> failwith "Expected Call to alloc_global_location"

let test_compile_op_label () =
  match compile_op (Label 10) [] with
  | BVI.Op (Label loc, []) ->
      let expected = num_stubs + nss * 10 in
      if loc = expected then ()
      else failwith (Printf.sprintf "Expected %d, got %d" expected loc)
  | _ -> failwith "Expected Op (Label ...)"

let test_compile_op_passthrough () =
  match compile_op (IntOp Add) [BVI.Var 0; BVI.Var 1] with
  | BVI.Op (IntOp Add, [BVI.Var 0; BVI.Var 1]) -> ()
  | _ -> failwith "Expected Op (IntOp Add, ...)"

(* ========== Expression Compilation Tests ========== *)

let test_compile_var () =
  let (result, aux, n) = compile_exps 0 [BVL.Var 5] in
  match result with
  | [BVI.Var 5] ->
      if aux = [] && n = 0 then ()
      else failwith "Expected empty aux and n=0"
  | _ -> failwith "Expected [BVI.Var 5]"

let test_compile_if () =
  let exp = BVL.If (BVL.Var 0, BVL.Var 1, BVL.Var 2) in
  let (result, _aux, _n) = compile_exps 0 [exp] in
  match result with
  | [BVI.If (BVI.Var 0, BVI.Var 1, BVI.Var 2)] -> ()
  | _ -> failwith "Expected If (Var 0, Var 1, Var 2)"

let test_compile_let_normal () =
  let exp = BVL.Let ([BVL.Var 0], BVL.Var 1) in
  let (result, _aux, _n) = compile_exps 0 [exp] in
  match result with
  | [BVI.Let ([BVI.Var 0], BVI.Var 1)] -> ()
  | _ -> failwith "Expected Let ([Var 0], Var 1)"

let test_compile_raise () =
  let exp = BVL.Raise (BVL.Var 0) in
  let (result, _aux, _n) = compile_exps 0 [exp] in
  match result with
  | [BVI.Raise (BVI.Var 0)] -> ()
  | _ -> failwith "Expected Raise (Var 0)"

let test_compile_tick () =
  let exp = BVL.Tick (BVL.Var 0) in
  let (result, _aux, _n) = compile_exps 0 [exp] in
  match result with
  | [BVI.Tick (BVI.Var 0)] -> ()
  | _ -> failwith "Expected Tick (Var 0)"

let test_compile_force () =
  let exp = BVL.Force (5, 3) in
  let (result, _aux, _n) = compile_exps 0 [exp] in
  match result with
  | [BVI.Force (loc, 3)] ->
      let expected_loc = num_stubs + nss * 5 in
      if loc = expected_loc then ()
      else failwith (Printf.sprintf "Expected loc %d, got %d" expected_loc loc)
  | _ -> failwith "Expected Force"

let test_compile_op () =
  let exp = BVL.Op (IntOp Add, [BVL.Var 0; BVL.Var 1]) in
  let (result, _aux, _n) = compile_exps 0 [exp] in
  match result with
  | [BVI.Op (IntOp Add, [BVI.Var 0; BVI.Var 1])] -> ()
  | _ -> failwith "Expected Op (IntOp Add, [Var 0; Var 1])"

let test_compile_call_none () =
  let exp = BVL.Call (5, None, [BVL.Var 0]) in
  let (result, _aux, _n) = compile_exps 0 [exp] in
  match result with
  | [BVI.Call (5, None, [BVI.Var 0], None)] -> ()
  | _ -> failwith "Expected Call (5, None, [Var 0], None)"

let test_compile_call_some () =
  let exp = BVL.Call (5, Some 10, [BVL.Var 0]) in
  let (result, _aux, _n) = compile_exps 0 [exp] in
  match result with
  | [BVI.Call (5, Some loc, [BVI.Var 0], None)] ->
      let expected_loc = num_stubs + nss * 10 in
      if loc = expected_loc then ()
      else failwith (Printf.sprintf "Expected loc %d, got %d" expected_loc loc)
  | _ -> failwith "Expected Call with adjusted location"

(* ========== Handle Elimination Tests ========== *)

let test_compile_handle_to_call () =
  (* Handle gets merged into Call with exception handler *)
  let handler = BVL.Var 5 in
  let body = BVL.Let ([BVL.Var 1], BVL.Var 0) in
  let exp = BVL.Handle (body, handler) in
  let (result, aux, n) = compile_exps 0 [exp] in
  match result with
  | [BVI.Call (0, Some _loc, [BVI.Var 1], Some (BVI.Var 5))] ->
      (* Check that aux code was generated *)
      if List.length aux >= 1 && n >= 1 then ()
      else failwith (Printf.sprintf "Expected aux length >= 1 and n >= 1, got %d and %d" (List.length aux) n)
  | _ -> failwith "Expected Call with exception handler"

let test_compile_handle_generates_aux () =
  let handler = BVL.Var 2 in
  let body = BVL.Let ([BVL.Var 0], BVL.Var 1) in
  let exp = BVL.Handle (body, handler) in
  let (_result, aux, _n) = compile_exps 0 [exp] in
  (* Should generate auxiliary code *)
  if List.length aux > 0 then ()
  else failwith "Expected non-empty aux"

(* ========== Multiple Expression Tests ========== *)

let test_compile_multiple_exps () =
  let exps = [BVL.Var 0; BVL.Var 1; BVL.Var 2] in
  let (result, _aux, _n) = compile_exps 0 exps in
  if List.length result = 3 then ()
  else failwith (Printf.sprintf "Expected 3 results, got %d" (List.length result))

(* ========== Program Compilation Tests ========== *)

let test_compile_single_entry () =
  let entry = (5, 2, BVL.Var 0) in
  let (code, n) = compile_single 0 entry in
  match code with
  | (loc, 2, BVI.Var 0) :: _ ->
      let expected_loc = num_stubs + nss * 5 in
      if loc = expected_loc && n >= 0 then ()
      else failwith (Printf.sprintf "Expected loc %d and n >= 0, got %d and %d" expected_loc loc n)
  | _ -> failwith "Expected single entry with adjusted location"

let test_compile_list_empty () =
  let (code, n) = compile_list 0 [] in
  if code = [] && n = 0 then ()
  else failwith "Expected empty code and n=0"

let test_compile_list_multiple () =
  let entries = [
    (1, 1, BVL.Var 0);
    (2, 2, BVL.Var 1)
  ] in
  let (code, _n) = compile_list 0 entries in
  if List.length code >= 2 then ()
  else failwith (Printf.sprintf "Expected at least 2 entries, got %d" (List.length code))

let test_compile_prog () =
  let prog = [(5, 2, BVL.Var 0)] in
  let (loc, code, _n) = compile_prog 0 0 prog in
  if loc = init_globals_location && List.length code >= 1 then ()
  else failwith "Expected init_globals_location and non-empty code"

(* ========== Configuration Tests ========== *)

let test_default_config () =
  if default_config.inline_size_limit = 10 &&
     default_config.exp_cut = 1000 &&
     default_config.split_main_at_seq = true &&
     default_config.next_name1 = num_stubs + 1 &&
     default_config.next_name2 = num_stubs + 2 then ()
  else failwith "Default config values incorrect"

(* ========== Run All Tests ========== *)

let () =
  Printf.printf "\n=== bvl_to_bvi Tests ===\n\n";

  Printf.printf "Helper Functions:\n";
  test "dest_let with Let" test_dest_let_with_let;
  test "dest_let without Let" test_dest_let_without_let;
  test "compile_int small" test_compile_int_small;
  test "compile_int large positive" test_compile_int_large_positive;
  test "compile_int large negative" test_compile_int_large_negative;
  test "alloc_glob_count var" test_alloc_glob_count_var;
  test "alloc_glob_count alloc_global" test_alloc_glob_count_alloc_global;
  test "alloc_glob_count nested" test_alloc_glob_count_nested;

  Printf.printf "\nOperation Compilation:\n";
  test "compile_op const small" test_compile_op_const_small;
  test "compile_op const with args" test_compile_op_const_with_args;
  test "compile_op global" test_compile_op_global;
  test "compile_op set_global" test_compile_op_set_global;
  test "compile_op alloc_global" test_compile_op_alloc_global;
  test "compile_op label" test_compile_op_label;
  test "compile_op passthrough" test_compile_op_passthrough;

  Printf.printf "\nExpression Compilation:\n";
  test "compile var" test_compile_var;
  test "compile if" test_compile_if;
  test "compile let normal" test_compile_let_normal;
  test "compile raise" test_compile_raise;
  test "compile tick" test_compile_tick;
  test "compile force" test_compile_force;
  test "compile op" test_compile_op;
  test "compile call none" test_compile_call_none;
  test "compile call some" test_compile_call_some;

  Printf.printf "\nHandle Elimination:\n";
  test "compile handle to call" test_compile_handle_to_call;
  test "compile handle generates aux" test_compile_handle_generates_aux;

  Printf.printf "\nMultiple Expressions:\n";
  test "compile multiple exps" test_compile_multiple_exps;

  Printf.printf "\nProgram Compilation:\n";
  test "compile single entry" test_compile_single_entry;
  test "compile list empty" test_compile_list_empty;
  test "compile list multiple" test_compile_list_multiple;
  test "compile prog" test_compile_prog;

  Printf.printf "\nConfiguration:\n";
  test "default config" test_default_config;

  Printf.printf "\n=== All Tests Complete ===\n";
  Printf.printf "Passed: %d/%d\n\n" !tests_passed !tests_run;

  if !tests_passed <> !tests_run then exit 1
