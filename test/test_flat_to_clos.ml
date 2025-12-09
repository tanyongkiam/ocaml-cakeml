(* Tests for flat_to_clos transformation *)

open Common
open Flat_to_clos

(* Helper to print test results *)
let test_case name f =
  Printf.printf "Testing %s... " name;
  try
    f ();
    Printf.printf "✓ PASSED\n"
  with
  | Failure msg -> Printf.printf "✗ FAILED: %s\n" msg
  | e -> Printf.printf "✗ ERROR: %s\n" (Printexc.to_string e)

(* ========== Literal Compilation Tests ========== *)

let test_compile_lit_int () =
  let result = compile_lit NoTrace (IntLit 42) in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 42), []) -> ()
  | _ -> failwith "Expected Op (IntOp (Const 42), [])"

let test_compile_lit_string () =
  let result = compile_lit NoTrace (StrLit "hello") in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.BlockOp (ClosLang.Constant (ClosLang.ConstStr "hello")), []) -> ()
  | _ -> failwith "Expected Op (BlockOp (Constant (ConstStr \"hello\")), [])"

let test_compile_lit_char () =
  let result = compile_lit NoTrace (Char 'A') in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 65), []) -> ()
  | _ -> failwith "Expected Op (IntOp (Const 65), []) for 'A'"

let test_compile_lit_word8 () =
  let result = compile_lit NoTrace (Word8 255) in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 255), []) -> ()
  | _ -> failwith "Expected Op (IntOp (Const 255), [])"

(* ========== Helper Function Tests ========== *)

let test_findi_first () =
  let env = [Some "x"; Some "y"; Some "z"] in
  let idx = findi (Some "x") env in
  if idx = 0 then ()
  else failwith (Printf.sprintf "Expected 0, got %d" idx)

let test_findi_middle () =
  let env = [Some "x"; Some "y"; Some "z"] in
  let idx = findi (Some "y") env in
  if idx = 1 then ()
  else failwith (Printf.sprintf "Expected 1, got %d" idx)

let test_findi_last () =
  let env = [Some "x"; Some "y"; Some "z"] in
  let idx = findi (Some "z") env in
  if idx = 2 then ()
  else failwith (Printf.sprintf "Expected 2, got %d" idx)

let test_findi_not_found () =
  let env = [Some "x"; Some "y"] in
  let idx = findi (Some "w") env in
  (* Not found returns the length (continues counting through all elements) *)
  if idx = 2 then ()
  else failwith (Printf.sprintf "Expected 2 (length) for not found, got %d" idx)

let test_join_strings_both () =
  let result = join_strings "foo" "bar" in
  if result = "foo_bar" then ()
  else failwith (Printf.sprintf "Expected 'foo_bar', got '%s'" result)

let test_join_strings_empty_first () =
  let result = join_strings "" "bar" in
  if result = "bar" then ()
  else failwith (Printf.sprintf "Expected 'bar', got '%s'" result)

(* ========== Nop Detection Tests ========== *)

let test_dest_nop_word_from_int_ord () =
  (* WordFromInt W8 (Ord x) => x *)
  let fl_exp = FlatLang.App (NoTrace, FlatLang.Ord, [FlatLang.Lit (NoTrace, IntLit 65)]) in
  match dest_nop (FlatLang.WordFromInt W8) [fl_exp] with
  | Some _ -> ()
  | None -> failwith "Expected Some for WordFromInt W8 (Ord x)"

let test_dest_nop_chr_word_to_int () =
  (* Chr (WordToInt W8 x) => x *)
  let fl_exp = FlatLang.App (NoTrace, FlatLang.WordToInt W8, [FlatLang.Lit (NoTrace, Word8 65)]) in
  match dest_nop FlatLang.Chr [fl_exp] with
  | Some _ -> ()
  | None -> failwith "Expected Some for Chr (WordToInt W8 x)"

let test_dest_nop_no_match () =
  let fl_exp = FlatLang.Lit (NoTrace, IntLit 42) in
  match dest_nop FlatLang.Chr [fl_exp] with
  | None -> ()
  | Some _ -> failwith "Expected None for non-matching pattern"

(* ========== Constant Extraction Tests ========== *)

let test_dest_constant_int () =
  let cl_exp = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 42), []) in
  match dest_constant cl_exp with
  | Some (ClosLang.ConstInt 42) -> ()
  | _ -> failwith "Expected ConstInt 42"

let test_dest_constant_cons () =
  let cl_exp = ClosLang.Op (NoTrace, ClosLang.BlockOp (ClosLang.Cons 5), []) in
  match dest_constant cl_exp with
  | Some (ClosLang.ConstCons (5, [])) -> ()
  | _ -> failwith "Expected ConstCons (5, [])"

let test_dest_constant_none () =
  let cl_exp = ClosLang.Var (NoTrace, 0) in
  match dest_constant cl_exp with
  | None -> ()
  | Some _ -> failwith "Expected None for non-constant"

let test_dest_constants_all () =
  let exps = [
    ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 1), []);
    ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 2), []);
  ] in
  match dest_constants exps with
  | Some [ClosLang.ConstInt 1; ClosLang.ConstInt 2] -> ()
  | _ -> failwith "Expected Some [ConstInt 1; ConstInt 2]"

let test_dest_constants_partial () =
  let exps = [
    ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 1), []);
    ClosLang.Var (NoTrace, 0);  (* Not a constant *)
  ] in
  match dest_constants exps with
  | None -> ()
  | Some _ -> failwith "Expected None when not all are constants"

(* ========== Smart Constructor Tests ========== *)

let test_smart_cons_empty () =
  let result = smart_cons NoTrace 5 [] in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.BlockOp (ClosLang.Cons 5), []) -> ()
  | _ -> failwith "Expected Op (BlockOp (Cons 5), [])"

let test_smart_cons_non_constants () =
  let args = [ClosLang.Var (NoTrace, 0); ClosLang.Var (NoTrace, 1)] in
  let result = smart_cons NoTrace 3 args in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.BlockOp (ClosLang.Cons 3), _) -> ()
  | _ -> failwith "Expected Op (BlockOp (Cons 3), args)"

let test_smart_cons_all_constants () =
  let args = [
    ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 1), []);
    ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 2), []);
  ] in
  let result = smart_cons NoTrace 7 args in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.BlockOp (ClosLang.Constant _), []) -> ()
  | _ -> failwith "Expected constant-folded constructor"

(* ========== Compilation Tests ========== *)

let test_compile_lit_exp () =
  let fl_exp = FlatLang.Lit (NoTrace, IntLit 123) in
  let result = compile [] [fl_exp] in
  match result with
  | [ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 123), [])] -> ()
  | _ -> failwith "Expected [Op (IntOp (Const 123), [])]"

let test_compile_var_de_bruijn () =
  (* Variable "y" in environment [Some "x"; Some "y"; Some "z"] should have index 1 *)
  let fl_exp = FlatLang.Var_local (NoTrace, "y") in
  let env = [Some "x"; Some "y"; Some "z"] in
  let result = compile env [fl_exp] in
  match result with
  | [ClosLang.Var (NoTrace, 1)] -> ()
  | [ClosLang.Var (NoTrace, idx)] ->
      failwith (Printf.sprintf "Expected Var index 1, got %d" idx)
  | _ -> failwith "Expected [Var (NoTrace, 1)]"

let test_compile_con_empty () =
  let fl_exp = FlatLang.Con (NoTrace, Some (5, None), []) in
  let result = compile [] [fl_exp] in
  match result with
  | [ClosLang.Op (NoTrace, ClosLang.BlockOp (ClosLang.Cons 5), [])] -> ()
  | _ -> failwith "Expected constructor with tag 5"

let test_compile_con_tuple () =
  (* Tuple (None) has tag 0 *)
  let fl_exp = FlatLang.Con (NoTrace, None, [
    FlatLang.Lit (NoTrace, IntLit 1);
    FlatLang.Lit (NoTrace, IntLit 2);
  ]) in
  let result = compile [] [fl_exp] in
  match result with
  | [ClosLang.Op (NoTrace, ClosLang.BlockOp _, _)] -> ()
  | _ -> failwith "Expected tuple constructor"

let test_compile_fun () =
  let fl_exp = FlatLang.Fun ("f", "x", FlatLang.Var_local (NoTrace, "x")) in
  let result = compile [] [fl_exp] in
  match result with
  | [ClosLang.Fn ("f", None, None, 1, ClosLang.Var (NoTrace, 0))] -> ()
  | _ -> failwith "Expected Fn with body Var 0"

let test_compile_if () =
  let fl_exp = FlatLang.If (NoTrace,
    FlatLang.Lit (NoTrace, IntLit 1),
    FlatLang.Lit (NoTrace, IntLit 2),
    FlatLang.Lit (NoTrace, IntLit 3)
  ) in
  let result = compile [] [fl_exp] in
  match result with
  | [ClosLang.If (NoTrace, _, _, _)] -> ()
  | _ -> failwith "Expected If expression"

let test_compile_let () =
  let fl_exp = FlatLang.Let (NoTrace, Some "x",
    FlatLang.Lit (NoTrace, IntLit 42),
    FlatLang.Var_local (NoTrace, "x")
  ) in
  let result = compile [] [fl_exp] in
  match result with
  | [ClosLang.Let (NoTrace, [_], ClosLang.Var (NoTrace, 0))] -> ()
  | _ -> failwith "Expected Let with Var 0 (bound variable)"

let test_compile_raise () =
  let fl_exp = FlatLang.Raise (NoTrace, FlatLang.Lit (NoTrace, IntLit 99)) in
  let result = compile [] [fl_exp] in
  match result with
  | [ClosLang.Raise (NoTrace, _)] -> ()
  | _ -> failwith "Expected Raise"

let test_compile_handle () =
  let fl_exp = FlatLang.Handle (NoTrace,
    FlatLang.Lit (NoTrace, IntLit 1),
    [(FlatLang.Pvar "e", FlatLang.Var_local (NoTrace, "e"))]
  ) in
  let result = compile [] [fl_exp] in
  match result with
  | [ClosLang.Handle (NoTrace, _, ClosLang.Var (NoTrace, 0))] -> ()
  | _ -> failwith "Expected Handle with Var 0 (exception variable)"

(* ========== Operation Compilation Tests ========== *)

let test_compile_op_arithmetic () =
  let cl_lit1 = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 5), []) in
  let cl_lit2 = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 3), []) in

  (* Plus *)
  let result = compile_op NoTrace FlatLang.(Opn Plus) [cl_lit1; cl_lit2] in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.IntOp ClosLang.Add, _) -> ()
  | _ -> failwith "Expected Op (IntOp Add, _)"

let test_compile_op_comparison () =
  let cl_lit1 = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 5), []) in
  let cl_lit2 = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 3), []) in

  (* Less than *)
  let result = compile_op NoTrace FlatLang.(Opb Lt) [cl_lit1; cl_lit2] in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.IntOp ClosLang.Less, _) -> ()
  | _ -> failwith "Expected Op (IntOp Less, _)"

let test_compile_op_divide_with_check () =
  (* Division should generate bounds check for zero *)
  let cl_lit1 = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 10), []) in
  let cl_lit2 = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 2), []) in

  let result = compile_op NoTrace FlatLang.(Opn Divide) [cl_lit1; cl_lit2] in
  match result with
  | ClosLang.Let (NoTrace, _, ClosLang.If (NoTrace, _, ClosLang.Raise _, _)) -> ()
  | _ -> failwith "Expected Let with If checking for zero and Raise"

let test_compile_op_equality () =
  let cl_lit1 = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 5), []) in
  let cl_lit2 = ClosLang.Op (NoTrace, ClosLang.IntOp (ClosLang.Const 5), []) in

  let result = compile_op NoTrace FlatLang.Equality [cl_lit1; cl_lit2] in
  match result with
  | ClosLang.Op (NoTrace, ClosLang.BlockOp ClosLang.Equal, _) -> ()
  | _ -> failwith "Expected Op (BlockOp Equal, _)"

(* ========== Run All Tests ========== *)

let () =
  Printf.printf "\n=== Flat to Clos Tests ===\n\n";

  Printf.printf "Literal Compilation:\n";
  test_case "compile_lit_int" test_compile_lit_int;
  test_case "compile_lit_string" test_compile_lit_string;
  test_case "compile_lit_char" test_compile_lit_char;
  test_case "compile_lit_word8" test_compile_lit_word8;

  Printf.printf "\nHelper Functions:\n";
  test_case "findi_first" test_findi_first;
  test_case "findi_middle" test_findi_middle;
  test_case "findi_last" test_findi_last;
  test_case "findi_not_found" test_findi_not_found;
  test_case "join_strings_both" test_join_strings_both;
  test_case "join_strings_empty_first" test_join_strings_empty_first;

  Printf.printf "\nNop Detection:\n";
  test_case "dest_nop_word_from_int_ord" test_dest_nop_word_from_int_ord;
  test_case "dest_nop_chr_word_to_int" test_dest_nop_chr_word_to_int;
  test_case "dest_nop_no_match" test_dest_nop_no_match;

  Printf.printf "\nConstant Extraction:\n";
  test_case "dest_constant_int" test_dest_constant_int;
  test_case "dest_constant_cons" test_dest_constant_cons;
  test_case "dest_constant_none" test_dest_constant_none;
  test_case "dest_constants_all" test_dest_constants_all;
  test_case "dest_constants_partial" test_dest_constants_partial;

  Printf.printf "\nSmart Constructor:\n";
  test_case "smart_cons_empty" test_smart_cons_empty;
  test_case "smart_cons_non_constants" test_smart_cons_non_constants;
  test_case "smart_cons_all_constants" test_smart_cons_all_constants;

  Printf.printf "\nExpression Compilation:\n";
  test_case "compile_lit_exp" test_compile_lit_exp;
  test_case "compile_var_de_bruijn" test_compile_var_de_bruijn;
  test_case "compile_con_empty" test_compile_con_empty;
  test_case "compile_con_tuple" test_compile_con_tuple;
  test_case "compile_fun" test_compile_fun;
  test_case "compile_if" test_compile_if;
  test_case "compile_let" test_compile_let;
  test_case "compile_raise" test_compile_raise;
  test_case "compile_handle" test_compile_handle;

  Printf.printf "\nOperation Compilation:\n";
  test_case "compile_op_arithmetic" test_compile_op_arithmetic;
  test_case "compile_op_comparison" test_compile_op_comparison;
  test_case "compile_op_divide_with_check" test_compile_op_divide_with_check;
  test_case "compile_op_equality" test_compile_op_equality;

  Printf.printf "\n=== All Tests Complete ===\n"
