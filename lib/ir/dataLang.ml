(* DataLang - Last language with functional-style data abstraction
   Translated from: compiler/backend/dataLangScript.sml

   First IMPERATIVE intermediate language:
   - Operations update state rather than returning values
   - Has explicit space management (MakeSpace operation)
   - Space consumed by Ref and Cons, reset by arithmetic ops
   - MakeSpace can be moved and combined (optimization opportunity)
   - Live variable annotations for GC
*)

open Common
open ClosLang  (* reuses op from closLang *)

(* Operations that reset the space counter *)
let op_space_reset = function
  | IntOp Add | IntOp Sub | IntOp Mult | IntOp Div | IntOp Mod -> true
  | IntOp Less | IntOp LessEq | IntOp Greater | IntOp GreaterEq -> true
  | BlockOp Equal | BlockOp ListAppend | BlockOp (FromList _) -> true
  | MemOp RefArray | MemOp (RefByte _) -> true
  | BlockOp (ConsExtend _) -> true
  | MemOp (CopyByte new_flag) -> new_flag
  | MemOp ConfigGC -> true
  | FFI _ -> true
  | _ -> false

(* Operations that require live variable names *)
let op_requires_names op =
  op_space_reset op ||
  (match op with FFI _ -> true | MemOp (CopyByte _) -> true
                | MemOp XorByte -> true | Install -> true | _ -> false)

(* Programs - imperative statements (not expressions!) *)
type prog =
  | Skip
  | Move of int * int                (* dest_var, source_var *)
  | Call of (int * num_set) option *  (* optional: return var, live vars *)
            int option *               (* optional target label *)
            int list *                 (* arguments *)
            (int * prog) option        (* optional handler: var, code *)
  | Assign of int * ClosLang.op * int list * num_set option
      (* result var, operation, argument vars, optional live vars *)
  | Seq of prog * prog
  | If of int * prog * prog          (* condition var, then, else *)
  | MakeSpace of int * num_set       (* amount, live variables *)
  | Raise of int
  | Return of int
  | Tick                             (* cost center tick *)
  | Force of (int * num_set) option * int * int
      (* optional: result var + live vars, loc, var holding thunk *)

(* Apply ticks n times *)
let rec mk_ticks n e =
  if n <= 0 then e
  else mk_ticks (n-1) (Seq (Tick, e))

(* ============================================================================
   Pretty Printing (for debugging)
   ============================================================================ *)

let rec string_of_prog = function
  | Skip -> "Skip"
  | Move (dst, src) -> Printf.sprintf "Move(%d, %d)" dst src
  | Call (ret_opt, tgt_opt, args, handler_opt) ->
      let ret_str = match ret_opt with
        | Some (v, _) -> Printf.sprintf "ret=%d" v
        | None -> "no_ret" in
      let tgt_str = match tgt_opt with
        | Some loc -> string_of_int loc
        | None -> "indirect" in
      let handler_str = match handler_opt with
        | Some (v, _) -> Printf.sprintf "+handler(var=%d)" v
        | None -> "" in
      Printf.sprintf "Call(%s, %s, [%d args]%s)" ret_str tgt_str (List.length args) handler_str
  | Assign (dst, op, args, live_opt) ->
      let live_str = match live_opt with Some _ -> "+live" | None -> "" in
      Printf.sprintf "Assign(%d, %s, [%d args]%s)" dst (ClosLang.string_of_op op) (List.length args) live_str
  | Seq (p1, p2) -> Printf.sprintf "Seq(%s; %s)" (string_of_prog p1) (string_of_prog p2)
  | If (v, _, _) -> Printf.sprintf "If(%d, ...)" v
  | MakeSpace (n, _) -> Printf.sprintf "MakeSpace(%d, ...)" n
  | Raise v -> Printf.sprintf "Raise(%d)" v
  | Return v -> Printf.sprintf "Return(%d)" v
  | Tick -> "Tick"
  | Force (ret_opt, loc, var) ->
      let ret_str = match ret_opt with
        | Some (v, _) -> Printf.sprintf "ret=%d" v
        | None -> "no_ret" in
      Printf.sprintf "Force(%s, loc=%d, var=%d)" ret_str loc var
