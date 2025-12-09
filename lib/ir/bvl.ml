(* BVL - Bytecode-Value Language
   Translated from: compiler/backend/bvlScript.sml

   Simple first-order functional language without closures.
   All operations lumped into closLang$op.
   Uses De Bruijn indices (no variable names in let-expressions).
*)

open Common
open ClosLang  (* reuses op from closLang *)

(* BVL expressions - simpler than closLang, no closures *)
type exp =
  | Var of int                              (* De Bruijn index *)
  | If of exp * exp * exp
  | Let of exp list * exp                   (* bindings, body *)
  | Raise of exp
  | Handle of exp * exp                     (* try, catch *)
  | Tick of exp                             (* cost center tick *)
  | Call of int * int option * exp list     (* ticks, optional target label, args *)
      (* If target is None, last arg must be CodePtr *)
  | Force of int * int                      (* loc for thunk eval, var holding thunk *)
  | Op of ClosLang.op * exp list            (* reuses closLang operations *)

(* Smart constructor for boolean constants *)
let bool_ b =
  Op (BlockOp (Cons (bool_to_tag b)), [])

(* Apply tick n times *)
let rec mk_tick n e =
  if n <= 0 then e
  else mk_tick (n-1) (Tick e)

(* Unit value constructor *)
let mk_unit = Op (BlockOp (Cons 0), [])

(* Element access at constant index *)
let mk_elem_at b i =
  Op (BlockOp (ElemAt i), [b])

(* ============================================================================
   Pretty Printing (for debugging)
   ============================================================================ *)

let string_of_exp = function
  | Var n -> Printf.sprintf "Var(%d)" n
  | If (_, _, _) -> "If(...)"
  | Let (es, _) -> Printf.sprintf "Let([%d bindings], ...)" (List.length es)
  | Raise _ -> "Raise(...)"
  | Handle (_, _) -> "Handle(...)"
  | Tick _ -> "Tick(...)"
  | Call (ticks, None, args) ->
      Printf.sprintf "Call(%d, indirect, [%d args])" ticks (List.length args)
  | Call (ticks, Some loc, args) ->
      Printf.sprintf "Call(%d, %d, [%d args])" ticks loc (List.length args)
  | Force (loc, var) ->
      Printf.sprintf "Force(%d, %d)" loc var
  | Op (op, args) ->
      Printf.sprintf "Op(%s, [%d args])" (ClosLang.string_of_op op) (List.length args)
