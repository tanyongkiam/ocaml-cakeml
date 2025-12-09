(* test_data_simp.ml - Tests for data_simp.ml *)

open Common
open DataLang
open Data_simp

let test name f =
  print_endline ("Testing: " ^ name);
  f ();
  print_endline "  PASS"

(* ============================================================================
   pSeq Tests
   ============================================================================ *)

(* Test 1: pSeq with Skip continuation returns first *)
let () = test "pSeq - Skip continuation" (fun () ->
  let c1 = Move (1, 2) in
  let result = pSeq c1 Skip in
  assert (result = Move (1, 2))
)

(* Test 2: pSeq with non-Skip creates Seq *)
let () = test "pSeq - non-Skip continuation" (fun () ->
  let c1 = Move (1, 2) in
  let c2 = Move (3, 4) in
  let result = pSeq c1 c2 in
  match result with
  | Seq (Move (1, 2), Move (3, 4)) -> ()
  | _ -> failwith "Expected Seq"
)

(* Test 3: pSeq with Skip as first arg *)
let () = test "pSeq - Skip as first" (fun () ->
  let result = pSeq Skip (Move (1, 2)) in
  match result with
  | Seq (Skip, Move (1, 2)) -> ()
  | _ -> failwith "Expected Seq (Skip, Move)"
)

(* ============================================================================
   simp Tests - Basic Cases
   ============================================================================ *)

(* Test 4: simp Skip returns continuation *)
let () = test "simp - Skip returns continuation" (fun () ->
  let cont = Move (1, 2) in
  let result = simp Skip cont in
  assert (result = Move (1, 2))
)

(* Test 5: simp Return ignores continuation *)
let () = test "simp - Return ignores continuation" (fun () ->
  let cont = Move (1, 2) in
  let result = simp (Return 5) cont in
  assert (result = Return 5)
)

(* Test 6: simp Raise ignores continuation *)
let () = test "simp - Raise ignores continuation" (fun () ->
  let cont = Move (1, 2) in
  let result = simp (Raise 7) cont in
  assert (result = Raise 7)
)

(* Test 7: simp preserves simple statements *)
let () = test "simp - Move preserved" (fun () ->
  let result = simp (Move (1, 2)) Skip in
  assert (result = Move (1, 2))
)

(* Test 8: simp Tick preserved *)
let () = test "simp - Tick preserved" (fun () ->
  let result = simp Tick Skip in
  assert (result = Tick)
)

(* ============================================================================
   simp Tests - Seq Processing
   ============================================================================ *)

(* Test 9: Seq with Skip eliminated *)
let () = test "simp - Seq (Skip, c) eliminates Skip" (fun () ->
  let c = Move (1, 2) in
  let result = simp (Seq (Skip, c)) Skip in
  assert (result = Move (1, 2))
)

(* Test 10: Seq (Seq ...) right-associates *)
let () = test "simp - right-associates Seq" (fun () ->
  (* Seq (Seq c1 c2) c3 → Seq c1 (Seq c2 c3) *)
  let c1 = Move (1, 2) in
  let c2 = Move (3, 4) in
  let c3 = Move (5, 6) in
  let input = Seq (Seq (c1, c2), c3) in
  let result = simp input Skip in
  match result with
  | Seq (Move (1, 2), Seq (Move (3, 4), Move (5, 6))) -> ()
  | _ -> failwith "Expected right-associated Seq"
)

(* Test 11: Seq with Return causes dead code elimination *)
let () = test "simp - Seq (Return n) anything → Return n" (fun () ->
  let dead_code = Move (1, 2) in
  let input = Seq (Return 10, dead_code) in
  let result = simp input Skip in
  assert (result = Return 10)
)

(* Test 12: Seq with Raise causes dead code elimination *)
let () = test "simp - Seq (Raise n) anything → Raise n" (fun () ->
  let dead_code = Move (1, 2) in
  let input = Seq (Raise 10, dead_code) in
  let result = simp input Skip in
  assert (result = Raise 10)
)

(* Test 13: Multiple nested Skips eliminated *)
let () = test "simp - Seq (Seq (Skip, Skip), c) → c" (fun () ->
  let c = Move (1, 2) in
  let input = Seq (Seq (Skip, Skip), c) in
  let result = simp input Skip in
  assert (result = Move (1, 2))
)

(* ============================================================================
   simp Tests - If Statements
   ============================================================================ *)

(* Test 14: If branches simplified independently *)
let () = test "simp - If with Skip in branches" (fun () ->
  let then_branch = Seq (Skip, Move (1, 2)) in
  let else_branch = Seq (Skip, Move (3, 4)) in
  let input = If (5, then_branch, else_branch) in
  let result = simp input Skip in
  match result with
  | If (5, Move (1, 2), Move (3, 4)) -> ()
  | _ -> failwith "Expected simplified If"
)

(* Test 15: If with Return in branch *)
let () = test "simp - If with Return in then branch" (fun () ->
  let then_branch = Seq (Move (1, 2), Return 10) in
  let else_branch = Move (3, 4) in
  let input = If (5, then_branch, else_branch) in
  let result = simp input Skip in
  match result with
  | If (5, Seq (Move (1, 2), Return 10), Move (3, 4)) -> ()
  | _ -> failwith "Expected If with simplified branches"
)

(* Test 16: If with continuation combined correctly *)
let () = test "simp - If with non-Skip continuation" (fun () ->
  let input = If (5, Move (1, 2), Move (3, 4)) in
  let cont = Move (10, 20) in
  let result = simp input cont in
  match result with
  | Seq (If (5, Move (1, 2), Move (3, 4)), Move (10, 20)) -> ()
  | _ -> failwith "Expected Seq (If ..., cont)"
)

(* ============================================================================
   simp Tests - Call Statements
   ============================================================================ *)

(* Test 17: Call without handler preserved *)
let () = test "simp - Call without handler" (fun () ->
  let input = Call (Some (10, IntSet.empty), Some 0, [1; 2], None) in
  let result = simp input Skip in
  assert (result = Call (Some (10, IntSet.empty), Some 0, [1; 2], None))
)

(* Test 18: Call with handler - handler simplified *)
let () = test "simp - Call with handler simplified" (fun () ->
  let handler = Seq (Skip, Move (1, 2)) in
  let input = Call (Some (10, IntSet.empty), Some 0, [1; 2], Some (5, handler)) in
  let result = simp input Skip in
  match result with
  | Call (Some (10, _), Some 0, [1; 2], Some (5, Move (1, 2))) -> ()
  | _ -> failwith "Expected Call with simplified handler"
)

(* Test 19: Call with Return in handler *)
let () = test "simp - Call handler with Return" (fun () ->
  let handler = Seq (Move (1, 2), Return 99) in
  let input = Call (Some (10, IntSet.empty), Some 0, [1; 2], Some (5, handler)) in
  let result = simp input Skip in
  match result with
  | Call (Some (10, _), Some 0, [1; 2], Some (5, Seq (Move (1, 2), Return 99))) -> ()
  | _ -> failwith "Expected Call with Return in handler"
)

(* ============================================================================
   Integration Tests - Complex Examples
   ============================================================================ *)

(* Test 20: Complex nested Seq with Skips *)
let () = test "integration - nested Seq with multiple Skips" (fun () ->
  (* Seq (Seq (Skip, Seq (Skip, Move 1 2)), Move 3 4) → Seq (Move 1 2) (Move 3 4) *)
  let inner = Seq (Skip, Move (1, 2)) in
  let middle = Seq (Skip, inner) in
  let outer = Seq (middle, Move (3, 4)) in
  let result = simp outer Skip in
  match result with
  | Seq (Move (1, 2), Move (3, 4)) -> ()
  | _ -> failwith "Expected Seq without Skips"
)

(* Test 21: Dead code after Return in Seq chain *)
let () = test "integration - dead code after Return" (fun () ->
  (* Seq (Move 1 2, Seq (Return 10, Move 3 4)) → Seq (Move 1 2) (Return 10) *)
  let inner = Seq (Return 10, Move (3, 4)) in
  let outer = Seq (Move (1, 2), inner) in
  let result = simp outer Skip in
  match result with
  | Seq (Move (1, 2), Return 10) -> ()
  | _ -> failwith "Expected dead code eliminated"
)

(* Test 22: If with Skip branches and continuation *)
let () = test "integration - If Skip branches with continuation" (fun () ->
  let input = If (5, Skip, Skip) in
  let cont = Move (1, 2) in
  let result = simp input cont in
  match result with
  | Seq (If (5, Skip, Skip), Move (1, 2)) -> ()
  | _ -> failwith "Expected If with continuation"
)

(* Test 23: Deeply nested Seq right-association *)
let () = test "integration - deep Seq nesting" (fun () ->
  (* Seq (Seq (Seq c1 c2) c3) c4 → Seq c1 (Seq c2 (Seq c3 c4)) *)
  let c1 = Move (1, 2) in
  let c2 = Move (3, 4) in
  let c3 = Move (5, 6) in
  let c4 = Move (7, 8) in
  let inner = Seq (Seq (c1, c2), c3) in
  let outer = Seq (inner, c4) in
  let result = simp outer Skip in
  match result with
  | Seq (Move (1, 2), Seq (Move (3, 4), Seq (Move (5, 6), Move (7, 8)))) -> ()
  | _ -> failwith "Expected deeply right-associated Seq"
)

(* Test 24: MakeSpace preserved *)
let () = test "simp - MakeSpace preserved" (fun () ->
  let input = MakeSpace (10, IntSet.of_list [1; 2; 3]) in
  let result = simp input Skip in
  match result with
  | MakeSpace (10, _) -> ()
  | _ -> failwith "Expected MakeSpace preserved"
)

(* Test 25: Assign preserved *)
let () = test "simp - Assign preserved" (fun () ->
  let input = Assign (10, ClosLang.IntOp Add, [1; 2], None) in
  let result = simp input Skip in
  match result with
  | Assign (10, ClosLang.IntOp Add, [1; 2], None) -> ()
  | _ -> failwith "Expected Assign preserved"
)

(* Test 26: Force preserved *)
let () = test "simp - Force preserved" (fun () ->
  let input = Force (Some (10, IntSet.empty), 0, 5) in
  let result = simp input Skip in
  match result with
  | Force (Some (10, _), 0, 5) -> ()
  | _ -> failwith "Expected Force preserved"
)

(* Test 27: Example from HOL4 comments *)
let () = test "integration - HOL4 example" (fun () ->
  (* Seq (Seq Skip (Raise n)) anything_here → Raise n *)
  let inner = Seq (Skip, Raise 42) in
  let anything = Move (99, 88) in
  let input = Seq (inner, anything) in
  let result = simp input Skip in
  assert (result = Raise 42)
)

(* Test 28: Call with complex handler simplification *)
let () = test "integration - Call complex handler" (fun () ->
  let handler = Seq (Seq (Skip, Move (1, 2)), Seq (Move (3, 4), Skip)) in
  let input = Call (None, Some 0, [5; 6], Some (7, handler)) in
  let result = simp input Skip in
  match result with
  | Call (None, Some 0, [5; 6], Some (7, Seq (Move (1, 2), Move (3, 4)))) -> ()
  | _ -> failwith "Expected Call with fully simplified handler"
)

(* Test 29: If nested in Seq with continuation *)
let () = test "integration - If nested in Seq" (fun () ->
  let if_stmt = If (10, Move (1, 2), Move (3, 4)) in
  let input = Seq (Skip, if_stmt) in
  let cont = Move (20, 30) in
  let result = simp input cont in
  match result with
  | Seq (If (10, Move (1, 2), Move (3, 4)), Move (20, 30)) -> ()
  | _ -> failwith "Expected Seq (If, cont)"
)

(* Test 30: Empty continuation yields identity for non-Seq *)
let () = test "simp - non-Seq with Skip continuation" (fun () ->
  let input = Move (5, 10) in
  let result = simp input Skip in
  assert (result = Move (5, 10))
)

let () = print_endline "\n=== All data_simp tests passed! ==="
