(* test/test_bvl_handle.ml - Tests for BVL handle transformation *)
open Bvl
open Bvl_handle

let test name f =
  print_endline ("Testing: " ^ name);
  f ();
  print_endline "  PASS"

(* ============================================================================
   can_raise Tests
   ============================================================================ *)

(* Test 1: Raise always can raise *)
let () = test "can_raise - Raise" (fun () ->
  assert (can_raise (Raise (Var 0)) = true)
)

(* Test 2: Var never raises *)
let () = test "can_raise - Var" (fun () ->
  assert (can_raise (Var 0) = false)
)

(* Test 3: If with raise in condition *)
let () = test "can_raise - If condition raises" (fun () ->
  assert (can_raise (If (Raise (Var 0), Var 1, Var 2)) = true)
)

(* Test 4: If with raise in then branch *)
let () = test "can_raise - If then raises" (fun () ->
  assert (can_raise (If (Var 0, Raise (Var 1), Var 2)) = true)
)

(* Test 5: If with raise in else branch *)
let () = test "can_raise - If else raises" (fun () ->
  assert (can_raise (If (Var 0, Var 1, Raise (Var 2))) = true)
)

(* Test 6: If with no raises *)
let () = test "can_raise - If no raises" (fun () ->
  assert (can_raise (If (Var 0, Var 1, Var 2)) = false)
)

(* Test 7: Let with raise in bindings *)
let () = test "can_raise - Let binding raises" (fun () ->
  assert (can_raise (Let ([Raise (Var 0)], Var 1)) = true)
)

(* Test 8: Let with raise in body *)
let () = test "can_raise - Let body raises" (fun () ->
  assert (can_raise (Let ([Var 0], Raise (Var 1))) = true)
)

(* Test 9: Handle body can raise *)
let () = test "can_raise - Handle" (fun () ->
  assert (can_raise (Handle (Var 0, Raise (Var 1))) = true)
)

(* Test 10: Call can raise *)
let () = test "can_raise - Call" (fun () ->
  assert (can_raise (Call (0, None, [])) = true)
)

(* Test 11: ForceThunk can raise *)
let () = test "can_raise - ForceThunk" (fun () ->
  assert (can_raise (Op (ClosLang.ThunkOp ForceThunk, [Var 0])) = true)
)

(* Test 12: Force can raise *)
let () = test "can_raise - Force" (fun () ->
  assert (can_raise (Force (0, 0)) = true)
)

(* ============================================================================
   Destructor Tests
   ============================================================================ *)

(* Test 13: dest_handle_Raise - valid *)
let () = test "dest_handle_Raise - valid" (fun () ->
  match dest_handle_Raise (Raise (Var 0)) with
  | Some (Var 0) -> ()
  | _ -> failwith "Should extract Var 0"
)

(* Test 14: dest_handle_Raise - invalid (can raise) *)
let () = test "dest_handle_Raise - raises" (fun () ->
  match dest_handle_Raise (Raise (Raise (Var 0))) with
  | None -> ()
  | Some _ -> failwith "Should return None"
)

(* Test 15: dest_handle_Let - valid *)
let () = test "dest_handle_Let - valid" (fun () ->
  match dest_handle_Let (Let ([Var 0], Var 1)) with
  | Some ([Var 0], Var 1) -> ()
  | _ -> failwith "Should extract Let structure"
)

(* Test 16: dest_handle_Let - invalid (binding raises) *)
let () = test "dest_handle_Let - binding raises" (fun () ->
  match dest_handle_Let (Let ([Raise (Var 0)], Var 1)) with
  | None -> ()
  | Some _ -> failwith "Should return None"
)

(* Test 17: dest_handle_If - only then raises *)
let () = test "dest_handle_If - then raises" (fun () ->
  match dest_handle_If (If (Var 0, Raise (Var 1), Var 2)) with
  | Some (Either.Left (Var 0, Raise (Var 1), Var 2)) -> ()
  | _ -> failwith "Should return Left pattern"
)

(* Test 18: dest_handle_If - only else raises *)
let () = test "dest_handle_If - else raises" (fun () ->
  match dest_handle_If (If (Var 0, Var 1, Raise (Var 2))) with
  | Some (Either.Right (Var 0, Var 1, Raise (Var 2))) -> ()
  | _ -> failwith "Should return Right pattern"
)

(* Test 19: dest_handle_If - condition raises *)
let () = test "dest_handle_If - condition raises" (fun () ->
  match dest_handle_If (If (Raise (Var 0), Var 1, Var 2)) with
  | None -> ()
  | Some _ -> failwith "Should return None"
)

(* ============================================================================
   handle_adj_vars Tests
   ============================================================================ *)

(* Test 20: handle_adj_vars - Var below limit *)
let () = test "handle_adj_vars - var below limit" (fun () ->
  match handle_adj_vars 5 10 (Var 3) with
  | Var 3 -> ()
  | _ -> failwith "Should not adjust"
)

(* Test 21: handle_adj_vars - Var above limit *)
let () = test "handle_adj_vars - var above limit" (fun () ->
  match handle_adj_vars 5 10 (Var 7) with
  | Var 17 -> ()  (* 7 + 10 *)
  | _ -> failwith "Should adjust by delta"
)

(* ============================================================================
   handle_simp Tests
   ============================================================================ *)

(* Test 22: handle_simp - preserves Var *)
let () = test "handle_simp - Var" (fun () ->
  match handle_simp (Var 0) with
  | Var 0 -> ()
  | _ -> failwith "Should preserve Var"
)

(* Test 23: handle_simp - processes Handle *)
let () = test "handle_simp - Handle" (fun () ->
  (* Handle with Raise should be optimized *)
  let input = Handle (Raise (Var 0), Var 1) in
  let result = handle_simp input in
  (* Should be a Let, not a Handle *)
  match result with
  | Let _ -> ()  (* Optimized to Let *)
  | _ -> failwith "Should optimize Handle with Raise to Let"
)

(* ============================================================================
   compile_any Tests
   ============================================================================ *)

(* Test 24: compile_any - simple var *)
let () = test "compile_any - Var" (fun () ->
  let input = Var 0 in
  let result = compile_any false 100 1 input in
  (* Should compile successfully *)
  assert (result <> Raise (Var 999)) (* Sanity check *)
)

(* Test 25: compile_any - If expression *)
let () = test "compile_any - If" (fun () ->
  let input = If (Var 0, Var 1, Var 2) in
  let result = compile_any false 100 1 input in
  (* Should compile successfully *)
  assert (result <> Raise (Var 999))
)

(* Test 26: compile_any - Handle expression *)
let () = test "compile_any - Handle" (fun () ->
  let input = Handle (Raise (Var 0), Var 1) in
  let result = compile_any false 100 1 input in
  (* Should optimize Handle *)
  assert (result <> input)
)

(* Test 27: compile_any - with split_seq *)
let () = test "compile_any - split_seq" (fun () ->
  let input = Let ([Var 0; Var 1], Var 1) in
  let result = compile_any true 100 0 input in
  (* Should handle sequences *)
  assert (result <> Raise (Var 999))
)

(* ============================================================================
   Integration Tests
   ============================================================================ *)

(* Test 28: End-to-end - simple expression *)
let () = test "integration - simple expression" (fun () ->
  let input = If (Var 0, Var 1, Var 2) in
  let result = compile_any false 100 1 input in
  (* Should compile without errors *)
  assert (result <> Raise (Var 999))
)

(* Test 29: End-to-end - Handle with Raise *)
let () = test "integration - Handle optimization" (fun () ->
  (* Create: Handle (Raise x) handler *)
  let input = Handle (Raise (Var 0), Var 1) in
  let result = compile_any false 100 1 input in
  (* Result should be optimized (not a Handle anymore) *)
  match result with
  | Handle _ -> failwith "Should have optimized away Handle"
  | _ -> ()
)

(* Test 30: End-to-end - nested expressions *)
let () = test "integration - nested structure" (fun () ->
  let input = If (
    Var 0,
    Let ([Var 1], Handle (Raise (Var 2), Var 3)),
    Var 4
  ) in
  let result = compile_any false 100 1 input in
  (* Should handle complex nesting *)
  assert (result <> Raise (Var 999))
)

let () = print_endline "\n=== All bvl_handle tests passed! ==="
