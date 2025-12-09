(* Tests for source_to_flat transformation *)

open Common
open Ast
open Namespace
open Source_to_flat

(* Helper to create empty environment *)
let empty_env = {
  c = ns_empty;
  v = ns_empty;
}

(* Helper to print test results *)
let test_case name f =
  Printf.printf "Testing %s... " name;
  try
    f ();
    Printf.printf "✓ PASSED\n"
  with
  | Failure msg -> Printf.printf "✗ FAILED: %s\n" msg
  | e -> Printf.printf "✗ ERROR: %s\n" (Printexc.to_string e)

(* ========== Pattern Compilation Tests ========== *)

let test_compile_pat_var () =
  let src_pat = Ast.Pvar "x" in
  let result = compile_pat empty_env src_pat in
  match result with
  | FlatLang.Pvar "x" -> ()
  | _ -> failwith "Expected Pvar x"

let test_compile_pat_any () =
  let src_pat = Ast.Pany in
  let result = compile_pat empty_env src_pat in
  match result with
  | FlatLang.Pany -> ()
  | _ -> failwith "Expected Pany"

let test_compile_pat_lit_int () =
  let src_pat = Ast.Plit (IntLit 42) in
  let result = compile_pat empty_env src_pat in
  match result with
  | FlatLang.Plit (IntLit 42) -> ()
  | _ -> failwith "Expected Plit (IntLit 42)"

let test_compile_pat_lit_string () =
  let src_pat = Ast.Plit (StrLit "hello") in
  let result = compile_pat empty_env src_pat in
  match result with
  | FlatLang.Plit (StrLit "hello") -> ()
  | _ -> failwith "Expected Plit (StrLit \"hello\")"

let test_compile_pat_tuple () =
  let src_pat = Ast.Pcon (None, [Ast.Pvar "x"; Ast.Pvar "y"]) in
  let result = compile_pat empty_env src_pat in
  match result with
  | FlatLang.Pcon (None, [FlatLang.Pvar "x"; FlatLang.Pvar "y"]) -> ()
  | _ -> failwith "Expected tuple pattern"

let test_compile_pat_ref () =
  let src_pat = Ast.Pref (Ast.Pvar "x") in
  let result = compile_pat empty_env src_pat in
  match result with
  | FlatLang.Pref (FlatLang.Pvar "x") -> ()
  | _ -> failwith "Expected Pref (Pvar x)"

let test_compile_pat_as () =
  let src_pat = Ast.Pas (Ast.Pvar "x", "y") in
  let result = compile_pat empty_env src_pat in
  match result with
  | FlatLang.Pas (FlatLang.Pvar "x", "y") -> ()
  | _ -> failwith "Expected Pas pattern"

let test_compile_pat_tannot () =
  let src_pat = Ast.Ptannot (Ast.Pvar "x", Atvar "a") in
  let result = compile_pat empty_env src_pat in
  match result with
  | FlatLang.Pvar "x" -> ()  (* Type annotation stripped *)
  | _ -> failwith "Expected Pvar x (type annotation should be stripped)"

(* ========== Operation Translation Tests ========== *)

let test_astOp_to_flatOp_arithmetic () =
  (* Plus *)
  (match astOp_to_flatOp (Ast.Opn Plus) with
  | FlatLang.Opn Plus -> ()
  | _ -> failwith "Plus translation failed");

  (* Minus *)
  (match astOp_to_flatOp (Ast.Opn Minus) with
  | FlatLang.Opn Minus -> ()
  | _ -> failwith "Minus translation failed");

  (* Times *)
  (match astOp_to_flatOp (Ast.Opn Times) with
  | FlatLang.Opn Times -> ()
  | _ -> failwith "Times translation failed")

let test_astOp_to_flatOp_comparison () =
  (* Less than *)
  (match astOp_to_flatOp (Ast.Opb Lt) with
  | FlatLang.Opb Lt -> ()
  | _ -> failwith "Lt translation failed");

  (* Greater than *)
  (match astOp_to_flatOp (Ast.Opb Gt) with
  | FlatLang.Opb Gt -> ()
  | _ -> failwith "Gt translation failed");

  (* Equality *)
  (match astOp_to_flatOp Ast.Equality with
  | FlatLang.Equality -> ()
  | _ -> failwith "Equality translation failed")

let test_astOp_to_flatOp_deref () =
  (* Opderef maps to El 0 *)
  match astOp_to_flatOp Ast.Opderef with
  | FlatLang.El 0 -> ()
  | _ -> failwith "Opderef should map to El 0"

let test_astOp_to_flatOp_word_ops () =
  (* Word operations *)
  (match astOp_to_flatOp (Ast.Opw (W8, Add)) with
  | FlatLang.Opw (W8, Add) -> ()
  | _ -> failwith "Opw translation failed");

  (* Shift operations *)
  (match astOp_to_flatOp (Ast.Shift (W64, Lsl, 5)) with
  | FlatLang.Shift (W64, Lsl, 5) -> ()
  | _ -> failwith "Shift translation failed")

(* ========== Variable Compilation Tests ========== *)

let test_compile_var_local () =
  let var = Local (NoTrace, "x") in
  let result = compile_var NoTrace var in
  match result with
  | FlatLang.Var_local (NoTrace, "x") -> ()
  | _ -> failwith "Expected Var_local"

let test_compile_var_global () =
  let var = Glob (NoTrace, 42) in
  let result = compile_var NoTrace var in
  match result with
  | FlatLang.App (NoTrace, FlatLang.GlobalVarLookup 42, []) -> ()
  | _ -> failwith "Expected App (GlobalVarLookup 42, [])"

(* ========== Expression Compilation Tests ========== *)

let test_compile_exp_lit () =
  let src_exp = Ast.Lit (IntLit 42) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Lit (_, IntLit 42) -> ()
  | _ -> failwith "Expected Lit (IntLit 42)"

let test_compile_exp_lit_string () =
  let src_exp = Ast.Lit (StrLit "hello") in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Lit (_, StrLit "hello") -> ()
  | _ -> failwith "Expected Lit (StrLit \"hello\")"

let test_compile_exp_var_not_found () =
  (* Variable not in environment should produce Var_local with empty name *)
  let src_exp = Ast.Var (Short "x") in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Var_local (_, "") -> ()
  | _ -> failwith "Expected Var_local with empty name for undefined variable"

let test_compile_exp_fun () =
  let src_exp = Ast.Fun ("x", Ast.Var (Short "x")) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Fun (_, "x", FlatLang.Var_local (_, "x")) -> ()
  | _ -> failwith "Expected Fun with Var_local x"

let test_compile_exp_if () =
  let src_exp = Ast.If (
    Ast.Lit (IntLit 1),
    Ast.Lit (IntLit 2),
    Ast.Lit (IntLit 3)
  ) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.If (_,
      FlatLang.Lit (_, IntLit 1),
      FlatLang.Lit (_, IntLit 2),
      FlatLang.Lit (_, IntLit 3)) -> ()
  | _ -> failwith "Expected If with three Lit expressions"

let test_compile_exp_let_some () =
  let src_exp = Ast.Let (Some "x", Ast.Lit (IntLit 1), Ast.Var (Short "x")) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Let (_, Some "x", FlatLang.Lit (_, IntLit 1), FlatLang.Var_local (_, "x")) -> ()
  | _ -> failwith "Expected Let Some with Lit and Var_local"

let test_compile_exp_let_none () =
  (* Let None is sequencing: e1; e2 *)
  let src_exp = Ast.Let (None, Ast.Lit (IntLit 1), Ast.Lit (IntLit 2)) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Let (_, None, FlatLang.Lit (_, IntLit 1), FlatLang.Lit (_, IntLit 2)) -> ()
  | _ -> failwith "Expected Let None (sequencing)"

let test_compile_exp_raise () =
  let src_exp = Ast.Raise (Ast.Lit (IntLit 42)) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Raise (_, FlatLang.Lit (_, IntLit 42)) -> ()
  | _ -> failwith "Expected Raise with Lit"

let test_compile_exp_tuple () =
  let src_exp = Ast.Con (None, [Ast.Lit (IntLit 1); Ast.Lit (IntLit 2)]) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Con (_, None, [FlatLang.Lit (_, IntLit 1); FlatLang.Lit (_, IntLit 2)]) -> ()
  | _ -> failwith "Expected tuple Con"

let test_compile_exp_log_and () =
  let src_exp = Ast.Log (And, Ast.Lit (IntLit 1), Ast.Lit (IntLit 2)) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.If (_, FlatLang.Lit (_, IntLit 1), FlatLang.Lit (_, IntLit 2), _) -> ()
  | _ -> failwith "Expected And to desugar to If"

let test_compile_exp_log_or () =
  let src_exp = Ast.Log (Or, Ast.Lit (IntLit 1), Ast.Lit (IntLit 2)) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.If (_, FlatLang.Lit (_, IntLit 1), _, FlatLang.Lit (_, IntLit 2)) -> ()
  | _ -> failwith "Expected Or to desugar to If"

let test_compile_exp_tannot () =
  (* Type annotations should be stripped *)
  let src_exp = Ast.Tannot (Ast.Lit (IntLit 42), Atvar "a") in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Lit (_, IntLit 42) -> ()
  | _ -> failwith "Expected type annotation to be stripped"

let test_compile_exp_lannot () =
  (* Location annotations should be stripped *)
  let src_exp = Ast.Lannot (Ast.Lit (IntLit 42), ()) in
  let result = compile_exp [] empty_env src_exp in
  match result with
  | FlatLang.Lit (_, IntLit 42) -> ()
  | _ -> failwith "Expected location annotation to be stripped"

(* ========== Run All Tests ========== *)

let () =
  Printf.printf "\n=== Source to Flat Tests ===\n\n";

  Printf.printf "Pattern Compilation:\n";
  test_case "compile_pat_var" test_compile_pat_var;
  test_case "compile_pat_any" test_compile_pat_any;
  test_case "compile_pat_lit_int" test_compile_pat_lit_int;
  test_case "compile_pat_lit_string" test_compile_pat_lit_string;
  test_case "compile_pat_tuple" test_compile_pat_tuple;
  test_case "compile_pat_ref" test_compile_pat_ref;
  test_case "compile_pat_as" test_compile_pat_as;
  test_case "compile_pat_tannot" test_compile_pat_tannot;

  Printf.printf "\nOperation Translation:\n";
  test_case "astOp_to_flatOp_arithmetic" test_astOp_to_flatOp_arithmetic;
  test_case "astOp_to_flatOp_comparison" test_astOp_to_flatOp_comparison;
  test_case "astOp_to_flatOp_deref" test_astOp_to_flatOp_deref;
  test_case "astOp_to_flatOp_word_ops" test_astOp_to_flatOp_word_ops;

  Printf.printf "\nVariable Compilation:\n";
  test_case "compile_var_local" test_compile_var_local;
  test_case "compile_var_global" test_compile_var_global;

  Printf.printf "\nExpression Compilation:\n";
  test_case "compile_exp_lit" test_compile_exp_lit;
  test_case "compile_exp_lit_string" test_compile_exp_lit_string;
  test_case "compile_exp_var_not_found" test_compile_exp_var_not_found;
  test_case "compile_exp_fun" test_compile_exp_fun;
  test_case "compile_exp_if" test_compile_exp_if;
  test_case "compile_exp_let_some" test_compile_exp_let_some;
  test_case "compile_exp_let_none" test_compile_exp_let_none;
  test_case "compile_exp_raise" test_compile_exp_raise;
  test_case "compile_exp_tuple" test_compile_exp_tuple;
  test_case "compile_exp_log_and" test_compile_exp_log_and;
  test_case "compile_exp_log_or" test_compile_exp_log_or;
  test_case "compile_exp_tannot" test_compile_exp_tannot;
  test_case "compile_exp_lannot" test_compile_exp_lannot;

  Printf.printf "\n=== All Tests Complete ===\n"
