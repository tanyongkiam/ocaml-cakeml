(* data_space.ml - Data Space Management Optimization
   Translated from: compiler/backend/data_spaceScript.sml

   Purpose: Combines and optimizes MakeSpace operations to reduce
   allocator calls. Each MakeSpace corresponds to a memory allocation
   in later wordLang code. By lumping them together we turn several
   calls to the memory allocator into a single efficient call.

   Status: COMPLETE - Full translation from HOL4
   Completed: 2025-12-09
*)

open Common
open ClosLang
open DataLang

(* Either type for space analysis result
   Left c: program with no pending MakeSpace
   Right (k, names, c): pending MakeSpace(k, names) before program c
*)
type ('a, 'b) either = Left of 'a | Right of 'b
type space_result = (prog, int * num_set * prog) either

(* num_size - Calculate size of large integer in words

   From data_spaceScript.sml lines 15-18

   For integers that don't fit in a small representation,
   we need to allocate multiple words to store them.
*)
let rec num_size n =
  if n < (1 lsl 32) then 2
  else 1 + num_size (n / (1 lsl 32))

(* part_space_req - Space required for Build operation parts

   From data_spaceScript.sml lines 20-27

   The Build operation constructs complex values from parts.
   Each part type has different space requirements:
   - W64: always 3 words
   - Int: 0 for small ints, num_size for large
   - Str: string length / 4 + 2
   - Con: 0 for empty, length + 1 otherwise
*)
let part_space_req = function
  | W64 _ -> 3
  | Int i ->
      let abs_i = abs i in
      if abs_i < (1 lsl 29) then 0
      else num_size abs_i
  | Str s -> (String.length s / 4) + 2
  | Con (_, ns) ->
      let len = List.length ns in
      if len = 0 then 0 else len + 1

(* op_space_req - Calculate space requirement for operation

   From data_spaceScript.sml lines 29-43

   Returns the number of words that need to be allocated
   for this operation. Most operations don't allocate (return 0).
*)
let op_space_req op num_args =
  match op with
  (* Memory operations *)
  | MemOp Ref -> num_args + 1

  (* Block operations *)
  | BlockOp (Cons _) -> if num_args = 0 then 0 else num_args + 1
  | BlockOp (Build parts) ->
      List.fold_left (+) 0 (List.map part_space_req parts)

  (* Word64 operations always allocate 3 words *)
  | WordOp (WordOpw (W64, _)) -> 3
  | WordOp (WordShift (W64, _, _)) -> 3
  | WordOp WordFromInt -> 3
  | WordOp WordToInt -> 3
  | WordOp (WordFromWord false) -> 3
  | WordOp (FP_uop _) -> 3
  | WordOp (FP_bop _) -> 3
  | WordOp (FP_top _) -> 3

  (* Thunk operations *)
  | ThunkOp (AllocThunk _) -> num_args + 1

  (* Everything else doesn't allocate *)
  | _ -> 0

(* pMakeSpace - Helper to insert MakeSpace

   From data_spaceScript.sml lines 67-70

   Takes a space_result and returns a program:
   - Left c: just return c
   - Right (k, names, c): insert MakeSpace before c
*)
let pMakeSpace = function
  | Left c -> c
  | Right (k, names, c) -> Seq (MakeSpace (k, names), c)

(* space - Main optimization function - lumps MakeSpace operations

   From data_spaceScript.sml lines 72-98

   This is the core of the optimization. It analyzes the program
   and combines adjacent MakeSpace operations.

   Returns: space_result
   - Left prog: no pending MakeSpace
   - Right (k, names, prog): pending MakeSpace(k, names) before prog

   Key transformations:
   1. MakeSpace k names → Right (k, names, Skip)
   2. Seq with two MakeSpace → combine them
   3. Seq with Move/Assign before MakeSpace → pull MakeSpace forward
   4. If → process both branches independently
*)
let rec space prog =
  match prog with
  (* MakeSpace: return as pending *)
  | MakeSpace (k, names) ->
      Right (k, names, Skip)

  (* Seq: the complex case - try to combine MakeSpace operations *)
  | Seq (c1, c2) ->
      let d1 = pMakeSpace (space c1) in
      let x2 = space c2 in
      (match x2 with
       | Left c4 ->
           (* c2 has no pending MakeSpace *)
           (match c1 with
            | MakeSpace (k, names) ->
                (* c1 is MakeSpace, pull it forward *)
                Right (k, names, c4)
            | Skip ->
                (* c1 is Skip, just return c2's result *)
                Left c4
            | _ ->
                (* c1 is something else, can't optimize *)
                Left (Seq (d1, c4)))

       | Right (k2, names2, c4) ->
           (* c2 has pending MakeSpace(k2, names2) *)
           (match c1 with
            | Skip ->
                (* c1 is Skip, just use c2's MakeSpace *)
                Right (k2, names2, c4)

            | MakeSpace (_k1, names1) ->
                (* Both have MakeSpace - COMBINE THEM! *)
                (* Use k2 (from c2), intersect live vars, execute c4 *)
                Right (k2, IntSet.inter names1 names2, c4)

            | Move (dest, src) ->
                (* Move before MakeSpace - adjust live vars *)
                (* dest is killed, src must be live *)
                let names2' = IntSet.remove dest names2 in
                let names2'' = IntSet.add src names2' in
                Right (k2, names2'', Seq (Move (dest, src), c4))

            | Assign (dest, op, args, None) ->
                (* Assign before MakeSpace - accumulate space and adjust live vars *)
                let new_space = op_space_req op (List.length args) + k2 in
                let names2' = IntSet.remove dest names2 in
                let args_set = list_to_num_set args in
                let names2'' = IntSet.union args_set names2' in
                Right (new_space, names2'', Seq (Assign (dest, op, args, None), c4))

            | _ ->
                (* c1 is something else we can't optimize *)
                Left (Seq (d1, pMakeSpace x2))))

  (* If: process both branches independently *)
  | If (n, c2, c3) ->
      Left (If (n, pMakeSpace (space c2), pMakeSpace (space c3)))

  (* Everything else: no optimization possible *)
  | _ -> Left prog

(* compile - Entry point for space optimization

   From data_spaceScript.sml lines 136-138

   Apply space analysis and insert any pending MakeSpace.
*)
let compile prog =
  pMakeSpace (space prog)
