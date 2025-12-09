(* data_simp.ml - DataLang Simplification Pass
   Translated from: compiler/backend/data_simpScript.sml

   Purpose: Simplifies dataLang programs by:
   - Removing Skip statements
   - Deleting dead code after Raise/Return
   - Right-associating Seq operations

   Example:
     Seq (Seq Skip (Raise n)) anything_here
   translates into:
     Raise n

   It also right-associates Seq, e.g.
     Seq (Seq x1 x2) x3 --> Seq x1 (Seq x2 x3)

   Status: COMPLETE - Full translation from HOL4
   Completed: 2025-12-09
*)

open DataLang

(* pSeq - Smart Seq constructor

   From data_simpScript.sml lines 24-27

   If the continuation is Skip, just return the first program.
   Otherwise, create a Seq.

   This avoids creating unnecessary "Seq c Skip" statements.
*)
let pSeq c1 c2 =
  if c2 = Skip then c1
  else Seq (c1, c2)

(* simp - Main simplification function

   From data_simpScript.sml lines 29-39

   This is a right-associating simplification that works recursively
   through the program structure. It takes two arguments:
   - c1: the program to simplify
   - c: the continuation (what comes after c1)

   Key behaviors:
   - Skip: disappears, just return continuation
   - Return/Raise: dead code elimination - everything after is unreachable
   - Seq: right-associate by recursively processing
   - If: recurse into both branches with Skip continuation
   - Call with handler: recurse into handler with Skip continuation
   - Everything else: use pSeq to combine with continuation

   The function effectively transforms:
     Seq (Seq c1 c2) c3  →  Seq c1 (Seq c2 c3)
   and eliminates:
     Seq (Seq Skip c2) c3  →  Seq c2 c3
     Seq (Return n) anything  →  Return n
*)
let rec simp c1 c =
  match c1 with
  (* Skip disappears *)
  | Skip -> c

  (* Return and Raise cause dead code - ignore continuation *)
  | Return n -> Return n
  | Raise n -> Raise n

  (* Seq - right-associate by recursing *)
  | Seq (c1a, c1b) ->
      simp c1a (simp c1b c)

  (* If - recurse into both branches, then combine with continuation *)
  | If (n, c2, c3) ->
      pSeq (If (n, simp c2 Skip, simp c3 Skip)) c

  (* Call with handler - recurse into handler *)
  | Call (ret, dest, args, Some (v, handler)) ->
      pSeq (Call (ret, dest, args, Some (v, simp handler Skip))) c

  (* Everything else - use pSeq to combine with continuation *)
  | _ -> pSeq c1 c
