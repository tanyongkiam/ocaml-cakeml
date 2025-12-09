(* test_data_live.ml - Tests for data_live.ml *)

open Common
open ClosLang
open DataLang
open Data_live

let test name f =
  print_endline ("Testing: " ^ name);
  f ();
  print_endline "  PASS"

(* ============================================================================
   is_pure Tests
   ============================================================================ *)

(* Test 1: Pure operations return true *)
let () = test "is_pure - El is pure" (fun () ->
  assert (is_pure (MemOp El) = true)
)

let () = test "is_pure - Length is pure" (fun () ->
  assert (is_pure (MemOp Length) = true)
)

let () = test "is_pure - LengthByte is pure" (fun () ->
  assert (is_pure (MemOp LengthByte) = true)
)

(* Test 4: Impure integer operations *)
let () = test "is_pure - Add is impure" (fun () ->
  assert (is_pure (IntOp Add) = false)
)

let () = test "is_pure - Sub is impure" (fun () ->
  assert (is_pure (IntOp Sub) = false)
)

let () = test "is_pure - Mult is impure" (fun () ->
  assert (is_pure (IntOp Mult) = false)
)

(* Test 7: Comparison operations are impure *)
let () = test "is_pure - Less is impure" (fun () ->
  assert (is_pure (IntOp Less) = false)
)

(* Test 8: Block operations are impure *)
let () = test "is_pure - Cons is impure" (fun () ->
  assert (is_pure (BlockOp (Cons 0)) = false)
)

(* Test 9: Memory operations are impure *)
let () = test "is_pure - Ref is impure" (fun () ->
  assert (is_pure (MemOp Ref) = false)
)

let () = test "is_pure - Update is impure" (fun () ->
  assert (is_pure (MemOp Update) = false)
)

(* Test 11: Word64 operations are impure *)
let () = test "is_pure - WordOpw W64 is impure" (fun () ->
  assert (is_pure (WordOp (WordOpw (W64, Andw))) = false)
)

(* Test 12: FFI is impure *)
let () = test "is_pure - FFI is impure" (fun () ->
  assert (is_pure (FFI "test") = false)
)

(* ============================================================================
   compile Tests - Basic Cases
   ============================================================================ *)

(* Test 13: Skip doesn't change liveness *)
let () = test "compile - Skip" (fun () ->
  let live_in = IntSet.of_list [1; 2; 3] in
  let (prog', live_out) = compile Skip live_in in
  assert (prog' = Skip);
  assert (IntSet.equal live_out live_in)
)

(* Test 14: Return makes only return var live *)
let () = test "compile - Return" (fun () ->
  let live_in = IntSet.of_list [1; 2; 3] in
  let (prog', live_out) = compile (Return 5) live_in in
  assert (prog' = Return 5);
  assert (IntSet.equal live_out (IntSet.singleton 5))
)

(* Test 15: Raise makes only exception var live *)
let () = test "compile - Raise" (fun () ->
  let live_in = IntSet.of_list [1; 2; 3] in
  let (prog', live_out) = compile (Raise 7) live_in in
  assert (prog' = Raise 7);
  assert (IntSet.equal live_out (IntSet.singleton 7))
)

(* Test 16: Move kills dest, makes src live *)
let () = test "compile - Move" (fun () ->
  let live_in = IntSet.of_list [5; 10] in
  let (prog', live_out) = compile (Move (5, 3)) live_in in
  assert (prog' = Move (5, 3));
  (* 5 is killed, 3 must be live, 10 stays live *)
  assert (IntSet.mem 3 live_out);
  assert (IntSet.mem 10 live_out);
  assert (not (IntSet.mem 5 live_out))
)

(* Test 17: Tick doesn't change liveness *)
let () = test "compile - Tick" (fun () ->
  let live_in = IntSet.of_list [1; 2] in
  let (prog', live_out) = compile Tick live_in in
  assert (prog' = Tick);
  assert (IntSet.equal live_out live_in)
)

(* ============================================================================
   compile Tests - Dead Code Elimination
   ============================================================================ *)

(* Test 18: Dead assignment to pure op is deleted *)
let () = test "compile - dead pure assignment deleted" (fun () ->
  let live_in = IntSet.empty in
  (* Assign to var 10, which is not live, using pure operation El *)
  let (prog', live_out) = compile (Assign (10, MemOp El, [5], None)) live_in in
  (* Should be replaced with Skip *)
  assert (prog' = Skip);
  assert (IntSet.equal live_out live_in)
)

(* Test 19: Dead assignment to impure op is kept *)
let () = test "compile - dead impure assignment kept" (fun () ->
  let live_in = IntSet.empty in
  (* Assign to var 10, not live, but Add is impure *)
  let (prog', live_out) = compile (Assign (10, IntOp Add, [1; 2], None)) live_in in
  (* Should keep the assignment *)
  match prog' with
  | Assign (10, IntOp Add, [1; 2], None) ->
      (* Args 1, 2 must be live *)
      assert (IntSet.mem 1 live_out);
      assert (IntSet.mem 2 live_out)
  | _ -> failwith "Expected assignment to be kept"
)

(* Test 20: Live assignment to pure op is kept *)
let () = test "compile - live pure assignment kept" (fun () ->
  let live_in = IntSet.singleton 10 in
  (* Assign to var 10, which IS live, pure operation *)
  let (prog', live_out) = compile (Assign (10, MemOp El, [5], None)) live_in in
  (* Should keep the assignment *)
  match prog' with
  | Assign (10, MemOp El, [5], None) ->
      (* Arg 5 must be live, 10 is killed *)
      assert (IntSet.mem 5 live_out);
      assert (not (IntSet.mem 10 live_out))
  | _ -> failwith "Expected assignment to be kept"
)

(* ============================================================================
   compile Tests - Assign with live annotations
   ============================================================================ *)

(* Test 21: Assign with annotation minimizes it *)
let () = test "compile - Assign with annotation" (fun () ->
  let live_in = IntSet.of_list [1; 2] in
  let orig_names = IntSet.of_list [1; 2; 3; 4; 5] in
  let (prog', _live_out) = compile (Assign (10, IntOp Add, [6; 7], Some orig_names)) live_in in
  match prog' with
  | Assign (10, IntOp Add, [6; 7], Some names') ->
      (* names' should be intersection of orig_names and (args ∪ (live \ {10})) *)
      (* args = {6,7}, live \ {10} = {1,2}, so args ∪ (live \ {10}) = {1,2,6,7} *)
      (* intersection with {1,2,3,4,5} = {1,2} *)
      assert (IntSet.equal names' (IntSet.of_list [1; 2]))
  | _ -> failwith "Expected Assign with annotation"
)

(* ============================================================================
   compile Tests - Seq
   ============================================================================ *)

(* Test 22: Seq threads liveness backward *)
let () = test "compile - Seq backward threading" (fun () ->
  let live_final = IntSet.singleton 10 in
  (* Seq: c1 = Move(5, 3), c2 = Move(10, 5) *)
  let c1 = Move (5, 3) in
  let c2 = Move (10, 5) in
  let (_prog', live_out) = compile (Seq (c1, c2)) live_final in
  (* Working backward: *)
  (* After c2: live = {10} *)
  (* c2 = Move(10, 5) makes live = {5} (10 killed, 5 live) *)
  (* After c1: live = {5} *)
  (* c1 = Move(5, 3) makes live = {3} (5 killed, 3 live) *)
  assert (IntSet.equal live_out (IntSet.singleton 3))
)

(* ============================================================================
   compile Tests - If
   ============================================================================ *)

(* Test 23: If unions both branches and makes condition live *)
let () = test "compile - If union branches" (fun () ->
  let live_final = IntSet.empty in
  (* If(5, Move(10, 1), Move(20, 2)) *)
  let c2 = Move (10, 1) in
  let c3 = Move (20, 2) in
  let (_prog', live_out) = compile (If (5, c2, c3)) live_final in
  (* c2 makes {1} live, c3 makes {2} live *)
  (* Union = {1, 2}, plus condition 5 = {1, 2, 5} *)
  assert (IntSet.mem 1 live_out);
  assert (IntSet.mem 2 live_out);
  assert (IntSet.mem 5 live_out);
  assert (IntSet.cardinal live_out = 3)
)

(* ============================================================================
   compile Tests - MakeSpace
   ============================================================================ *)

(* Test 24: MakeSpace minimizes annotation *)
let () = test "compile - MakeSpace minimize" (fun () ->
  let live_final = IntSet.of_list [1; 2; 3] in
  let orig_names = IntSet.of_list [1; 2; 5; 6; 7] in
  let (prog', live_out) = compile (MakeSpace (10, orig_names)) live_final in
  match prog' with
  | MakeSpace (10, names') ->
      (* names' = orig_names ∩ live = {1,2,5,6,7} ∩ {1,2,3} = {1,2} *)
      assert (IntSet.equal names' (IntSet.of_list [1; 2]));
      assert (IntSet.equal live_out (IntSet.of_list [1; 2]))
  | _ -> failwith "Expected MakeSpace"
)

(* ============================================================================
   compile Tests - Call
   ============================================================================ *)

(* Test 25: Call NONE makes all args live *)
let () = test "compile - Call NONE" (fun () ->
  let live_final = IntSet.empty in
  let (prog', live_out) = compile (Call (None, Some 0, [1; 2; 3], None)) live_final in
  assert (prog' = Call (None, Some 0, [1; 2; 3], None));
  assert (IntSet.equal live_out (IntSet.of_list [1; 2; 3]))
)

(* Test 26: Call with return value minimizes annotation *)
let () = test "compile - Call with return" (fun () ->
  let live_final = IntSet.of_list [10] in
  let orig_names = IntSet.of_list [1; 2; 5; 10; 20] in
  let (prog', live_out) = compile (Call (Some (10, orig_names), Some 0, [1; 2], None)) live_final in
  match prog' with
  | Call (Some (10, names'), Some 0, [1; 2], None) ->
      (* live \ {10} = {}, orig_names ∩ {} = {} *)
      (* But args = {1,2}, so live_out = {1,2} ∪ {} = {1,2} *)
      assert (IntSet.equal names' IntSet.empty);
      assert (IntSet.equal live_out (IntSet.of_list [1; 2]))
  | _ -> failwith "Expected Call with return"
)

(* Test 27: Call with exception handler *)
let () = test "compile - Call with handler" (fun () ->
  let live_final = IntSet.empty in
  let orig_names = IntSet.of_list [1; 2; 3; 4; 5] in
  let handler = Move (20, 15) in
  let (prog', live_out) = compile (Call (Some (10, orig_names), Some 0, [1; 2], Some (20, handler))) live_final in
  match prog' with
  | Call (Some (10, _names'), Some 0, [1; 2], Some (20, _handler')) ->
      (* Handler makes {15} live (20 killed, 15 live) *)
      (* Normal makes {} live (10 killed) *)
      (* Union = {15}, intersect with orig = {}, args = {1,2} *)
      (* So live_out should include args {1,2} *)
      assert (IntSet.mem 1 live_out);
      assert (IntSet.mem 2 live_out)
  | _ -> failwith "Expected Call with handler"
)

(* ============================================================================
   compile Tests - Force
   ============================================================================ *)

(* Test 28: Force NONE makes src live *)
let () = test "compile - Force NONE" (fun () ->
  let live_final = IntSet.empty in
  let (prog', live_out) = compile (Force (None, 0, 5)) live_final in
  assert (prog' = Force (None, 0, 5));
  assert (IntSet.equal live_out (IntSet.singleton 5))
)

(* Test 29: Force with result minimizes annotation *)
let () = test "compile - Force with result" (fun () ->
  let live_final = IntSet.of_list [10] in
  let orig_names = IntSet.of_list [1; 2; 10; 20] in
  let (prog', live_out) = compile (Force (Some (10, orig_names), 0, 5)) live_final in
  match prog' with
  | Force (Some (10, names'), 0, 5) ->
      (* live \ {10} = {}, orig_names ∩ {} = {} *)
      (* Plus src = 5, so live_out = {5} *)
      assert (IntSet.equal names' IntSet.empty);
      assert (IntSet.equal live_out (IntSet.singleton 5))
  | _ -> failwith "Expected Force with result"
)

(* ============================================================================
   Integration Tests
   ============================================================================ *)

(* Test 30: Complex program with dead code *)
let () = test "integration - dead code elimination" (fun () ->
  let live_final = IntSet.singleton 50 in
  (* Program:
     1. Assign 10 = El [5]  (pure, 10 not used → should be deleted)
     2. Assign 20 = Add [1; 2] (impure, 20 not used → should be kept)
     3. Move 50 30
  *)
  let c1 = Assign (10, MemOp El, [5], None) in
  let c2 = Assign (20, IntOp Add, [1; 2], None) in
  let c3 = Move (50, 30) in
  let prog = Seq (c1, Seq (c2, c3)) in
  let (prog', _live_out) = compile prog live_final in
  (* c1 should become Skip (dead pure assignment) *)
  (* c2 should be kept (impure) *)
  match prog' with
  | Seq (Skip, Seq (Assign (20, IntOp Add, [1; 2], None), Move (50, 30))) ->
      () (* Correct! *)
  | _ ->
      (* Print what we got for debugging *)
      failwith "Expected dead pure assignment to be deleted"
)

(* Test 31: Nested If with liveness *)
let () = test "integration - nested If" (fun () ->
  let live_final = IntSet.singleton 100 in
  (* if 1 then (Move 100 10) else (if 2 then (Move 100 20) else (Move 100 30)) *)
  let inner_if = If (2, Move (100, 20), Move (100, 30)) in
  let outer_if = If (1, Move (100, 10), inner_if) in
  let (_prog', live_out) = compile outer_if live_final in
  (* Should make {1, 2, 10, 20, 30} all live *)
  assert (IntSet.mem 1 live_out);
  assert (IntSet.mem 2 live_out);
  assert (IntSet.mem 10 live_out);
  assert (IntSet.mem 20 live_out);
  assert (IntSet.mem 30 live_out)
)

(* Test 32: MakeSpace annotation minimization *)
let () = test "integration - MakeSpace in sequence" (fun () ->
  let live_final = IntSet.of_list [1; 2] in
  (* Seq (MakeSpace 10 {1,2,3,4,5}, Move(1, 10)) *)
  let c1 = MakeSpace (10, IntSet.of_list [1; 2; 3; 4; 5]) in
  let c2 = Move (1, 10) in
  let (prog', _) = compile (Seq (c1, c2)) live_final in
  match prog' with
  | Seq (MakeSpace (10, names'), Move (1, 10)) ->
      (* After c2: live = {10, 2} (1 killed, 10 live, 2 stays live) *)
      (* MakeSpace: names' = {1,2,3,4,5} ∩ {10, 2} = {2} *)
      assert (IntSet.equal names' (IntSet.singleton 2))
  | _ -> failwith "Expected Seq with MakeSpace"
)

let () = print_endline "\n=== All data_live tests passed! ==="
