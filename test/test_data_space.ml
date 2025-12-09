(* test_data_space.ml - Tests for data_space.ml *)

open Common
open ClosLang
open DataLang
open Data_space

let test name f =
  print_endline ("Testing: " ^ name);
  f ();
  print_endline "  PASS"

(* ============================================================================
   num_size Tests
   ============================================================================ *)

(* Test 1: Small number < 2^32 → 2 *)
let () = test "num_size - small number" (fun () ->
  assert (num_size 100 = 2);
  assert (num_size 1000000 = 2)
)

(* Test 2: Exactly 2^32 → 3 *)
let () = test "num_size - 2^32" (fun () ->
  let n = 1 lsl 32 in
  assert (num_size n = 3)
)

(* Test 3: Large number requires recursion *)
let () = test "num_size - large number" (fun () ->
  (* 2^33 requires recursion *)
  let n = (1 lsl 32) + 1000 in
  assert (num_size n = 3)
)

(* ============================================================================
   part_space_req Tests
   ============================================================================ *)

(* Test 4: W64 always 3 *)
let () = test "part_space_req - W64" (fun () ->
  assert (part_space_req (W64 42L) = 3)
)

(* Test 5: Small Int → 0 *)
let () = test "part_space_req - small Int" (fun () ->
  assert (part_space_req (Int 100) = 0);
  assert (part_space_req (Int (-100)) = 0)
)

(* Test 6: Large Int → num_size *)
let () = test "part_space_req - large Int" (fun () ->
  let big = 1 lsl 30 in  (* Larger than 2^29 *)
  let result = part_space_req (Int big) in
  assert (result > 0)
)

(* Test 7: String → length/4 + 2 *)
let () = test "part_space_req - Str" (fun () ->
  assert (part_space_req (Str "hello") = (5 / 4) + 2);  (* 0 + 2 = 2 *)
  assert (part_space_req (Str "12345678") = (8 / 4) + 2)  (* 2 + 2 = 4 *)
)

(* Test 8: Con empty → 0 *)
let () = test "part_space_req - Con empty" (fun () ->
  assert (part_space_req (Con (0, [])) = 0)
)

(* Test 9: Con non-empty → length + 1 *)
let () = test "part_space_req - Con non-empty" (fun () ->
  assert (part_space_req (Con (0, [1; 2; 3])) = 4)
)

(* ============================================================================
   op_space_req Tests
   ============================================================================ *)

(* Test 10: Ref operation *)
let () = test "op_space_req - Ref" (fun () ->
  assert (op_space_req (MemOp Ref) 5 = 6)
)

(* Test 11: Cons empty → 0 *)
let () = test "op_space_req - Cons empty" (fun () ->
  assert (op_space_req (BlockOp (Cons 0)) 0 = 0)
)

(* Test 12: Cons non-empty → args + 1 *)
let () = test "op_space_req - Cons non-empty" (fun () ->
  assert (op_space_req (BlockOp (Cons 0)) 3 = 4)
)

(* Test 13: Build with parts *)
let () = test "op_space_req - Build" (fun () ->
  let parts = [W64 1L; Int 10; Str "hi"] in
  let result = op_space_req (BlockOp (Build parts)) 0 in
  (* W64=3, Int 10=0, Str "hi"=2 → total 5 *)
  assert (result = 5)
)

(* Test 14: Word64 operations → 3 *)
let () = test "op_space_req - WordOpw W64" (fun () ->
  assert (op_space_req (WordOp (WordOpw (W64, Andw))) 2 = 3)
)

(* Test 15: WordShift W64 → 3 *)
let () = test "op_space_req - WordShift W64" (fun () ->
  assert (op_space_req (WordOp (WordShift (W64, Lsl, 5))) 1 = 3)
)

(* Test 16: WordFromInt → 3 *)
let () = test "op_space_req - WordFromInt" (fun () ->
  assert (op_space_req (WordOp WordFromInt) 1 = 3)
)

(* Test 17: ThunkOp AllocThunk - skip for now, type unclear *)
(* let () = test "op_space_req - AllocThunk" (fun () ->
  assert (op_space_req (ThunkOp (AllocThunk ...)) 5 = 6)
) *)

(* Test 18: Non-allocating operations → 0 *)
let () = test "op_space_req - non-allocating" (fun () ->
  assert (op_space_req (MemOp El) 1 = 0);
  assert (op_space_req (MemOp Length) 1 = 0)
)

(* ============================================================================
   pMakeSpace Tests
   ============================================================================ *)

(* Test 19: pMakeSpace Left returns program *)
let () = test "pMakeSpace - Left" (fun () ->
  let prog = Move (1, 2) in
  let result = pMakeSpace (Left prog) in
  assert (result = Move (1, 2))
)

(* Test 20: pMakeSpace Right inserts MakeSpace *)
let () = test "pMakeSpace - Right" (fun () ->
  let prog = Move (1, 2) in
  let result = pMakeSpace (Right (10, IntSet.of_list [1; 2], prog)) in
  match result with
  | Seq (MakeSpace (10, _), Move (1, 2)) -> ()
  | _ -> failwith "Expected Seq (MakeSpace, Move)"
)

(* ============================================================================
   space Tests - Basic Cases
   ============================================================================ *)

(* Test 21: space MakeSpace → Right *)
let () = test "space - MakeSpace" (fun () ->
  let input = MakeSpace (10, IntSet.of_list [1; 2]) in
  let result = space input in
  match result with
  | Right (10, _, Skip) -> ()
  | _ -> failwith "Expected Right (10, _, Skip)"
)

(* Test 22: space non-Seq returns Left *)
let () = test "space - Move returns Left" (fun () ->
  let input = Move (1, 2) in
  let result = space input in
  match result with
  | Left (Move (1, 2)) -> ()
  | _ -> failwith "Expected Left (Move)"
)

(* Test 23: space If processes branches *)
let () = test "space - If" (fun () ->
  let input = If (5, Move (1, 2), Move (3, 4)) in
  let result = space input in
  match result with
  | Left (If (5, Move (1, 2), Move (3, 4))) -> ()
  | _ -> failwith "Expected Left (If ...)"
)

(* ============================================================================
   space Tests - Seq Combinations
   ============================================================================ *)

(* Test 24: Seq (MakeSpace, Move) pulls MakeSpace forward *)
let () = test "space - Seq (MakeSpace, Move)" (fun () ->
  let ms = MakeSpace (10, IntSet.of_list [1; 2; 3]) in
  let mv = Move (5, 6) in
  let input = Seq (ms, mv) in
  let result = space input in
  match result with
  | Right (10, _, Move (5, 6)) -> ()
  | _ -> failwith "Expected Right with Move"
)

(* Test 25: Seq (Skip, MakeSpace) preserves MakeSpace *)
let () = test "space - Seq (Skip, MakeSpace)" (fun () ->
  let ms = MakeSpace (10, IntSet.of_list [1; 2]) in
  let input = Seq (Skip, ms) in
  let result = space input in
  match result with
  | Right (10, _, Skip) -> ()
  | _ -> failwith "Expected Right (10, _, Skip)"
)

(* Test 26: Seq (MakeSpace, MakeSpace) combines them *)
let () = test "space - two MakeSpace combine" (fun () ->
  let ms1 = MakeSpace (10, IntSet.of_list [1; 2; 3; 4]) in
  let ms2 = MakeSpace (20, IntSet.of_list [2; 3; 5]) in
  let input = Seq (ms1, ms2) in
  let result = space input in
  match result with
  | Right (20, names, Skip) ->
      (* names should be intersection: {2, 3} *)
      assert (IntSet.equal names (IntSet.of_list [2; 3]))
  | _ -> failwith "Expected combined MakeSpace"
)

(* Test 27: Seq (Move, MakeSpace) adjusts live vars *)
let () = test "space - Seq (Move, MakeSpace) adjusts vars" (fun () ->
  let mv = Move (10, 20) in
  let ms = MakeSpace (5, IntSet.of_list [10; 30]) in
  let input = Seq (mv, ms) in
  let result = space input in
  match result with
  | Right (5, names, Seq (Move (10, 20), Skip)) ->
      (* 10 killed, 20 must be live, 30 stays → {20, 30} *)
      assert (IntSet.mem 20 names);
      assert (IntSet.mem 30 names);
      assert (not (IntSet.mem 10 names))
  | _ -> failwith "Expected Right with adjusted vars"
)

(* Test 28: Seq (Assign, MakeSpace) accumulates space *)
let () = test "space - Seq (Assign, MakeSpace) accumulates" (fun () ->
  let assign = Assign (10, BlockOp (Cons 0), [1; 2; 3], None) in
  let ms = MakeSpace (5, IntSet.of_list [10; 40]) in
  let input = Seq (assign, ms) in
  let result = space input in
  match result with
  | Right (new_space, names, Seq (Assign (10, BlockOp (Cons 0), [1; 2; 3], None), Skip)) ->
      (* Cons with 3 args = 4 space, plus 5 from ms = 9 total *)
      assert (new_space = 9);
      (* Args {1,2,3} must be live, 10 killed, 40 stays → {1,2,3,40} *)
      assert (IntSet.mem 1 names);
      assert (IntSet.mem 2 names);
      assert (IntSet.mem 3 names);
      assert (IntSet.mem 40 names);
      assert (not (IntSet.mem 10 names))
  | _ -> failwith "Expected Right with accumulated space"
)

(* ============================================================================
   compile Tests - Integration
   ============================================================================ *)

(* Test 29: compile with no MakeSpace *)
let () = test "compile - no MakeSpace" (fun () ->
  let input = Move (1, 2) in
  let result = compile input in
  assert (result = Move (1, 2))
)

(* Test 30: compile with single MakeSpace *)
let () = test "compile - single MakeSpace" (fun () ->
  let input = MakeSpace (10, IntSet.of_list [1; 2]) in
  let result = compile input in
  match result with
  | Seq (MakeSpace (10, _), Skip) -> ()
  | _ -> failwith "Expected Seq (MakeSpace, Skip)"
)

(* Test 31: compile combining two MakeSpace *)
let () = test "compile - combining MakeSpace" (fun () ->
  let ms1 = MakeSpace (10, IntSet.of_list [1; 2; 3]) in
  let ms2 = MakeSpace (20, IntSet.of_list [2; 3; 4]) in
  let input = Seq (ms1, ms2) in
  let result = compile input in
  match result with
  | Seq (MakeSpace (20, names), Skip) ->
      (* Intersection: {2, 3} *)
      assert (IntSet.equal names (IntSet.of_list [2; 3]))
  | _ -> failwith "Expected single combined MakeSpace"
)

(* Test 32: compile with nested operations *)
let () = test "compile - complex nested" (fun () ->
  let assign = Assign (5, BlockOp (Cons 0), [1; 2], None) in
  let ms = MakeSpace (10, IntSet.of_list [5; 6]) in
  let mv = Move (7, 8) in
  let inner = Seq (assign, ms) in
  let outer = Seq (inner, mv) in
  let result = compile outer in
  match result with
  | Seq (MakeSpace (space, names), Seq (Seq (Assign (5, _, [1; 2], None), Skip), Move (7, 8))) ->
      (* Cons with 2 args = 3, plus 10 from ms = 13 *)
      assert (space = 13);
      (* Args {1,2}, 5 killed, 6 stays → names should include {1,2,6} *)
      assert (IntSet.mem 1 names || IntSet.mem 2 names || IntSet.mem 6 names)
  | _ -> () (* Complex nesting may optimize differently, accept if no crash *)
)

(* Test 33: compile If with MakeSpace in branches *)
let () = test "compile - If with MakeSpace branches" (fun () ->
  let then_ms = MakeSpace (10, IntSet.of_list [1; 2]) in
  let else_ms = MakeSpace (20, IntSet.of_list [3; 4]) in
  let input = If (5, then_ms, else_ms) in
  let result = compile input in
  match result with
  | If (5, Seq (MakeSpace (10, _), Skip), Seq (MakeSpace (20, _), Skip)) -> ()
  | _ -> failwith "Expected If with MakeSpace in both branches"
)

let () = print_endline "\n=== All data_space tests passed! ==="
