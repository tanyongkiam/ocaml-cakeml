(* data_live.ml - Liveness Analysis for DataLang
   Translated from: compiler/backend/data_liveScript.sml

   Purpose: Performs liveness analysis to determine which variables
   are live at each program point. This is critical for:
   - Minimizing live-var annotations on MakeSpace, Assign, Call
   - Identifying GC roots for garbage collector
   - Deleting dead code (assignments to unused variables)

   Status: COMPLETE - Full translation from HOL4
   Completed: 2025-12-09
*)

open Common
open ClosLang  (* for op type *)
open DataLang

(* Determine if operation is pure (has no observable side effects)

   Pure operations can be deleted if their result is not used.
   Impure operations must be kept even if result unused.

   From data_liveScript.sml lines 14-51

   NOTE: In dataLang semantics, even arithmetic operations like Add
   are considered impure because they can trigger space allocation
   and affect the heap state. This is why most operations are impure.
*)
let is_pure op =
  match op with
  (* FFI operations always have side effects *)
  | FFI _ -> false

  (* Integer operations are impure due to space tracking *)
  | IntOp Add -> false
  | IntOp Sub -> false
  | IntOp Mult -> false
  | IntOp Div -> false
  | IntOp Mod -> false
  | IntOp Less -> false
  | IntOp LessEq -> false

  (* Word64 operations allocate *)
  | WordOp (WordOpw (W64, _)) -> false
  | WordOp (WordShift (W64, _, _)) -> false
  | WordOp WordFromInt -> false
  | WordOp WordToInt -> false
  | WordOp (WordFromWord _) -> false
  | WordOp (FP_uop _) -> false
  | WordOp (FP_bop _) -> false
  | WordOp (FP_top _) -> false

  (* Block operations allocate *)
  | BlockOp (Build _) -> false
  | BlockOp (Cons _) -> false
  | BlockOp (ConsExtend _) -> false
  | BlockOp (FromList _) -> false
  | BlockOp ListAppend -> false
  | BlockOp Equal -> false

  (* Global operations have side effects *)
  | GlobOp (SetGlobal _) -> false
  | GlobOp SetGlobalsPtr -> false

  (* Memory operations have side effects or allocate *)
  | MemOp Ref -> false
  | MemOp (RefByte _) -> false
  | MemOp RefArray -> false
  | MemOp Update -> false
  | MemOp UpdateByte -> false
  | MemOp FromListByte -> false
  | MemOp (CopyByte _) -> false
  | MemOp XorByte -> false
  | MemOp ConfigGC -> false

  (* Install and thunk operations *)
  | Install -> false
  | ThunkOp _ -> false

  (* Everything else is pure (El, Length, LengthByte, etc.) *)
  | _ -> true

(* Liveness analysis and optimization

   This is a backward dataflow analysis that computes live variables
   at each program point. It also performs optimizations:
   - Deletes assignments to dead variables (if pure operation)
   - Minimizes live variable annotations on MakeSpace, Assign, Call

   From data_liveScript.sml lines 99-141

   Parameters:
   - prog: DataLang program to analyze
   - live: live variables at the END of this program (live-out set)

   Returns: (optimized_prog, live_in)
   - optimized_prog: program with dead code removed and minimal annotations
   - live_in: live variables at the START of this program

   The analysis works BACKWARD through the program:
   - Start with live-out set
   - For each statement, compute what must be live before it
   - Propagate liveness backward
*)
let rec compile prog live =
  match prog with
  (* Skip - no effect on liveness *)
  | Skip ->
      (Skip, live)

  (* Return n - only n needs to be live *)
  | Return n ->
      (Return n, IntSet.singleton n)

  (* Raise n - only n needs to be live *)
  | Raise n ->
      (Raise n, IntSet.singleton n)

  (* Move n1 n2 - n1 is killed, n2 must be live *)
  | Move (n1, n2) ->
      let live' = IntSet.remove n1 live in
      let live'' = IntSet.add n2 live' in
      (Move (n1, n2), live'')

  (* Seq c1 c2 - analyze backward: c2 then c1 *)
  | Seq (c1, c2) ->
      let (d2, l2) = compile c2 live in
      let (d1, l1) = compile c1 l2 in
      (Seq (d1, d2), l1)

  (* Tick - no effect on liveness *)
  | Tick ->
      (Tick, live)

  (* MakeSpace k names - minimize live annotation *)
  | MakeSpace (k, names) ->
      let l1 = IntSet.inter names live in
      (MakeSpace (k, l1), l1)

  (* Assign v op vs NONE - check if dead and pure *)
  | Assign (v, op, vs, None) ->
      if not (IntSet.mem v live) && is_pure op then
        (* Dead assignment to pure operation - DELETE IT! *)
        (Skip, live)
      else
        (* Keep assignment, compute live-in *)
        let live' = IntSet.remove v live in
        let l1 = list_to_num_set vs in
        let l1' = IntSet.union l1 live' in
        (Assign (v, op, vs, None), l1')

  (* Assign v op vs (SOME names) - minimize live annotation *)
  | Assign (v, op, vs, Some names) ->
      let live' = IntSet.remove v live in
      let args_live = list_to_num_set vs in
      let live_before_assign = IntSet.union args_live live' in
      let l1 = IntSet.inter names live_before_assign in
      (Assign (v, op, vs, Some l1), l1)

  (* If n c2 c3 - union of both branches, n must be live *)
  | If (n, c2, c3) ->
      let (d3, l3) = compile c3 live in
      let (d2, l2) = compile c2 live in
      let live_in = IntSet.union l2 l3 in
      let live_in' = IntSet.add n live_in in
      (If (n, d2, d3), live_in')

  (* Force NONE loc src - only src needs to be live *)
  | Force (None, loc, src) ->
      (Force (None, loc, src), IntSet.singleton src)

  (* Force (SOME (n, names)) loc src - minimize annotation *)
  | Force (Some (n, names), loc, src) ->
      let live' = IntSet.remove n live in
      let l1 = IntSet.inter names live' in
      let l2 = IntSet.add src l1 in
      (Force (Some (n, l1), loc, src), l2)

  (* Call NONE dest vs handler - all args must be live *)
  | Call (None, dest, vs, handler) ->
      (Call (None, dest, vs, handler), list_to_num_set vs)

  (* Call (SOME (n, names)) dest vs NONE - minimize annotation *)
  | Call (Some (n, names), dest, vs, None) ->
      let live' = IntSet.remove n live in
      let l1 = IntSet.inter names live' in
      let args_live = list_to_num_set vs in
      let l2 = IntSet.union args_live l1 in
      (Call (Some (n, l1), dest, vs, None), l2)

  (* Call (SOME (n, names)) dest vs (SOME (v, c)) - with handler *)
  | Call (Some (n, names), dest, vs, Some (v, c)) ->
      let (d, l3) = compile c live in
      let live_normal = IntSet.remove n live in
      let live_handler = IntSet.remove v l3 in
      let l0 = IntSet.union live_normal live_handler in
      let l1 = IntSet.inter names l0 in
      let args_live = list_to_num_set vs in
      let l2 = IntSet.union args_live l1 in
      (Call (Some (n, l1), dest, vs, Some (v, d)), l2)
