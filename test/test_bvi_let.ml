(* Tests for BVI Let Optimization
   Tests the bvi_let module *)

open Bvi
open Bvi_let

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

let assert_equal_int expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "Expected %d but got %d" expected actual)

let assert_equal_list expected actual =
  if List.length expected <> List.length actual then
    failwith (Printf.sprintf "Expected list length %d but got %d"
                (List.length expected) (List.length actual));
  List.iter2 assert_equal expected actual

(* ========== Tests ========== *)

let () = Printf.printf "\n=== BVI Let Optimization Tests ===\n\n"

(* Extract Tests *)
let () = Printf.printf "Extract Function:\n"

let () = test "extract var" (fun () ->
  let result = extract (Var 5) [] in
  assert_equal_int 6 result
)

let () = test "extract var with ys" (fun () ->
  let result = extract (Var 3) [Var 0; Var 1] in
  assert_equal_int 6 result  (* 3 + 2 + 1 *)
)

let () = test "extract non-var" (fun () ->
  let result = extract (Op (ClosLang.IntOp (ClosLang.Const 42), [])) [] in
  assert_equal_int 0 result
)

(* Extract List Tests *)
let () = Printf.printf "\nExtract List:\n"

let () = test "extract_list empty" (fun () ->
  let result = extract_list [] in
  if result <> [] then failwith "Expected empty list"
)

let () = test "extract_list vars" (fun () ->
  let result = extract_list [Var 0; Var 1; Var 2] in
  assert_equal_int 3 (List.nth result 0);  (* 0 + 2 + 1 = 3 *)
  assert_equal_int 3 (List.nth result 1);  (* 1 + 1 + 1 = 3 *)
  assert_equal_int 3 (List.nth result 2)   (* 2 + 0 + 1 = 3 *)
)

let () = test "extract_list mixed" (fun () ->
  let result = extract_list [Var 0; Op (ClosLang.IntOp (ClosLang.Const 5), []); Var 1] in
  assert_equal_int 3 (List.nth result 0);  (* 0 + 2 + 1 *)
  assert_equal_int 0 (List.nth result 1);  (* non-var *)
  assert_equal_int 2 (List.nth result 2)   (* 1 + 0 + 1 *)
)

(* Delete Var Tests *)
let () = Printf.printf "\nDelete Var:\n"

let () = test "delete_var on var" (fun () ->
  let result = delete_var (Var 5) in
  assert_equal (Op (ClosLang.IntOp (ClosLang.Const 0), [])) result
)

let () = test "delete_var on non-var" (fun () ->
  let exp = Op (ClosLang.IntOp (ClosLang.Const 42), []) in
  let result = delete_var exp in
  assert_equal exp result
)

(* Compile Sing Tests *)
let () = Printf.printf "\nCompile Sing:\n"

let () = test "compile_sing var no env" (fun () ->
  let result = compile_sing [] 5 (Var 3) in
  assert_equal (Var 8) result  (* 3 + 5 *)
)

let () = test "compile_sing var with env" (fun () ->
  let result = compile_sing [2; 1] 5 (Var 0) in
  assert_equal (Var 2) result  (* lookup env[0] = 2, so 0 + 2 *)
)

let () = test "compile_sing if" (fun () ->
  let exp = If (Var 0, Var 1, Var 2) in
  let result = compile_sing [] 0 exp in
  assert_equal (If (Var 0, Var 1, Var 2)) result
)

let () = test "compile_sing op" (fun () ->
  let exp = Op (ClosLang.IntOp ClosLang.Add, [Var 0; Var 1]) in
  let result = compile_sing [] 0 exp in
  assert_equal exp result
)

let () = test "compile_sing raise" (fun () ->
  let exp = Raise (Var 0) in
  let result = compile_sing [] 0 exp in
  assert_equal exp result
)

let () = test "compile_sing tick" (fun () ->
  let exp = Tick (Var 0) in
  let result = compile_sing [] 0 exp in
  assert_equal exp result
)

let () = test "compile_sing force no env" (fun () ->
  let result = compile_sing [] 5 (Force (10, 2)) in
  assert_equal (Force (10, 7)) result  (* 2 + 5 *)
)

let () = test "compile_sing force with env" (fun () ->
  let result = compile_sing [3] 5 (Force (10, 0)) in
  assert_equal (Force (10, 3)) result  (* lookup env[0] = 3, so 0 + 3 *)
)

let () = test "compile_sing call" (fun () ->
  let exp = Call (0, Some 5, [Var 0; Var 1], None) in
  let result = compile_sing [] 0 exp in
  assert_equal exp result
)

let () = test "compile_sing call with handler" (fun () ->
  let exp = Call (0, Some 5, [Var 0], Some (Var 1)) in
  let result = compile_sing [] 0 exp in
  (* Handler gets compiled with 0::env *)
  let expected = Call (0, Some 5, [Var 0], Some (Var 1)) in
  assert_equal expected result
)

(* Let Optimization Tests *)
let () = Printf.printf "\nLet Optimization:\n"

let () = test "let empty bindings" (fun () ->
  let exp = Let ([], Var 0) in
  let result = compile_sing [] 0 exp in
  assert_equal (Var 0) result
)

let () = test "let tail position optimization" (fun () ->
  (* Let [e1; e2] (Var 1) should become Let [e1] e2 *)
  let exp = Let ([Op (ClosLang.IntOp (ClosLang.Const 1), []);
                  Op (ClosLang.IntOp (ClosLang.Const 2), [])],
                 Var 1) in
  let result = compile_sing [] 0 exp in
  match result with
  | Let ([_], Op (ClosLang.IntOp (ClosLang.Const 2), [])) -> ()
  | _ -> failwith "Expected tail position optimization"
)

let () = test "let var propagation" (fun () ->
  (* Let [Var 0] (Var 0) - tail position optimization applies *)
  (* Since body is Var k where k = 0, it moves last exp to tail position *)
  let exp = Let ([Var 0], Var 0) in
  let result = compile_sing [] 0 exp in
  match result with
  | Let ([], Var 0) -> ()  (* Empty bindings, Var 0 in tail position *)
  | _ -> failwith "Expected tail position optimization"
)

let () = test "let var deletion" (fun () ->
  (* Let [Var 0] (Var 1) - not tail position, so delete var and propagate *)
  let exp = Let ([Var 0], Var 1) in
  let result = compile_sing [] 0 exp in
  match result with
  | Let ([Op (ClosLang.IntOp (ClosLang.Const 0), [])], _) -> ()
  | _ -> failwith "Expected var to be deleted"
)

(* Compile List Tests *)
let () = Printf.printf "\nCompile List:\n"

let () = test "compile_list empty" (fun () ->
  let result = compile_list [] 0 [] in
  if result <> [] then failwith "Expected empty list"
)

let () = test "compile_list single" (fun () ->
  let result = compile_list [] 0 [Var 0] in
  assert_equal_list [Var 0] result
)

let () = test "compile_list multiple" (fun () ->
  let result = compile_list [] 0 [Var 0; Var 1; Var 2] in
  assert_equal_list [Var 0; Var 1; Var 2] result
)

(* Compile Tests *)
let () = Printf.printf "\nCompile:\n"

let () = test "compile empty" (fun () ->
  let result = compile [] 0 [] in
  if result <> [] then failwith "Expected empty list"
)

let () = test "compile single" (fun () ->
  let result = compile [] 0 [Var 0] in
  assert_equal_list [Var 0] result
)

let () = test "compile multiple" (fun () ->
  let result = compile [] 0 [Var 0; Var 1] in
  assert_equal_list [Var 0; Var 1] result
)

(* Compile Exp Tests *)
let () = Printf.printf "\nCompile Exp:\n"

let () = test "compile_exp var" (fun () ->
  let result = compile_exp (Var 0) in
  assert_equal (Var 0) result
)

let () = test "compile_exp let" (fun () ->
  let exp = Let ([Var 0; Var 1], Var 1) in
  let result = compile_exp exp in
  (* Should optimize to Let [Var 0] (Var 1) *)
  match result with
  | Let _ -> ()
  | _ -> failwith "Expected Let expression"
)

let () = test "compile_exp complex" (fun () ->
  let exp = If (Var 0,
                Let ([Var 1], Var 0),
                Var 2) in
  let result = compile_exp exp in
  match result with
  | If _ -> ()
  | _ -> failwith "Expected If expression"
)

(* ========== Summary ========== *)

let () =
  Printf.printf "\n=== All Tests Complete ===\n";
  Printf.printf "Passed: %d/%d\n" !tests_passed !tests_run;
  if !tests_passed <> !tests_run then exit 1
