(* BVI - Bytecode-Value Intermediate Language
   Translated from: compiler/backend/bviScript.sml

   Very similar to BVL with key differences:
   - Handle merged into Call (exception handler as optional argument)
   - No Handle construct (exceptions only caught at call sites)
   - All numeric constants must fit in machine word
   - No globals state component (implemented via wide reference)
*)

open ClosLang  (* reuses op from closLang *)

(* BVI expressions - similar to BVL but Handle merged into Call *)
type exp =
  | Var of int
  | If of exp * exp * exp
  | Let of exp list * exp
  | Raise of exp
  | Tick of exp
  | Call of int * int option * exp list * exp option
      (* ticks, optional target label, args, optional exception handler *)
      (* Key difference from BVL: exception handler is part of Call *)
  | Force of int * int  (* loc for thunk eval, var holding thunk *)
  | Op of ClosLang.op * exp list  (* reuses closLang operations *)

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
  | Tick _ -> "Tick(...)"
  | Call (ticks, None, args, handler) ->
      let handler_str = match handler with Some _ -> "+handler" | None -> "" in
      Printf.sprintf "Call(%d, indirect, [%d args]%s)" ticks (List.length args) handler_str
  | Call (ticks, Some loc, args, handler) ->
      let handler_str = match handler with Some _ -> "+handler" | None -> "" in
      Printf.sprintf "Call(%d, %d, [%d args]%s)" ticks loc (List.length args) handler_str
  | Force (loc, var) ->
      Printf.sprintf "Force(%d, %d)" loc var
  | Op (op, args) ->
      Printf.sprintf "Op(%s, [%d args])" (ClosLang.string_of_op op) (List.length args)
