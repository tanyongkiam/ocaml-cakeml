(* Source AST - CakeML source language
   Translated from: semantics/astScript.sml

   This is the surface syntax of CakeML programs before any compilation.
*)

open Common
open Namespace (* For id type and constructors *)

(* Module, variable, constructor, and type names *)
type mod_n = string
type var_n = string
type con_n = string
type type_n = string
type tvar_n = string

(* Identifiers - use the id type from Namespace *)
type ('m, 'n) id = ('m, 'n) Namespace.id

(* Location information *)
type locs = unit  (* Placeholder - actual CakeML has complex location tracking *)

(* Logical operations *)
type lop =
  | And
  | Or

(* Types (used in type annotations) *)
type ast_t =
  | Atvar of tvar_n              (* Type variable 'a, 'b, etc. *)
  | Atfun of ast_t * ast_t       (* Function type *)
  | Attup of ast_t list          (* Tuple type *)
  | Atapp of ast_t list * (mod_n, type_n) id  (* Type constructor application *)

(* Patterns *)
type pat =
  | Pany
  | Pvar of var_n
  | Plit of lit
  | Pcon of ((mod_n, con_n) id) option * pat list  (* None = tuple pattern *)
  | Pref of pat
  | Pas of pat * var_n           (* Pattern alias *)
  | Ptannot of pat * ast_t       (* Type annotation *)

(* Operations - full set from source language *)
type op =
  (* Operations on integers *)
  | Opn of opn
  | Opb of opb
  (* Operations on words *)
  | Opw of word_size * opw
  | Shift of word_size * shift * int
  | Equality
  | Test of test * prim_type
  (* FP operations *)
  | FP_cmp of fp_cmp
  | FP_uop of fp_uop
  | FP_bop of fp_bop
  | FP_top of fp_top
  | FpFromWord
  | FpToWord
  (* Function application *)
  | Opapp
  (* Reference operations *)
  | Opassign
  | Opref
  | Opderef
  (* Word8Array operations *)
  | Aw8alloc
  | Aw8sub
  | Aw8length
  | Aw8update
  (* Word/integer conversions *)
  | WordFromInt of word_size
  | WordToInt of word_size
  (* String/bytearray conversions *)
  | CopyStrStr
  | CopyStrAw8
  | CopyAw8Str
  | CopyAw8Aw8
  | XorAw8Str_unsafe
  (* Char operations *)
  | Ord
  | Chr
  (* String operations *)
  | Implode
  | Explode
  | Strsub
  | Strlen
  | Strcat
  (* Vector operations *)
  | VfromList
  | Vsub
  | Vlength
  (* Array operations *)
  | Aalloc
  | AallocEmpty
  | AallocFixed
  | Asub
  | Alength
  | Aupdate
  (* Unsafe array operations *)
  | Vsub_unsafe
  | Asub_unsafe
  | Aupdate_unsafe
  | Aw8sub_unsafe
  | Aw8update_unsafe
  (* Thunk operations *)
  | ThunkOp of thunk_op
  (* List operations *)
  | ListAppend
  (* Configure GC *)
  | ConfigGC
  (* FFI *)
  | FFI of string
  (* Eval primitive *)
  | Eval
  (* Get environment ID *)
  | Env_id

(* Expressions *)
type exp =
  | Raise of exp
  | Handle of exp * (pat * exp) list
  | Lit of lit
  | Con of ((mod_n, con_n) id) option * exp list  (* None = tuple *)
  | Var of (mod_n, var_n) id
  | Fun of var_n * exp
  | App of op * exp list         (* Application of primitive or function *)
  | Log of lop * exp * exp       (* Logical and/or *)
  | If of exp * exp * exp
  | Mat of exp * (pat * exp) list  (* Pattern match *)
  | Let of var_n option * exp * exp  (* None = sequencing (e1; e2) *)
  | Letrec of (var_n * var_n * exp) list * exp  (* Mutually recursive functions *)
  | Tannot of exp * ast_t        (* Type annotation *)
  | Lannot of exp * locs         (* Location annotation *)

(* Type definitions *)
type type_def = (tvar_n list * type_n * (con_n * ast_t list) list) list

(* Declarations *)
type dec =
  | Dlet of locs * pat * exp                    (* Top-level binding *)
  | Dletrec of locs * (var_n * var_n * exp) list  (* Mutually recursive functions *)
  | Dtype of locs * type_def                    (* Type definition *)
  | Dtabbrev of locs * tvar_n list * type_n * ast_t  (* Type abbreviation *)
  | Dexn of locs * con_n * ast_t list          (* Exception definition *)
  | Dmod of mod_n * dec list                   (* Module *)
  | Dlocal of dec list * dec list              (* Local declarations *)
  | Denv of tvar_n                             (* Store lexical environment *)

(* Accumulate pattern bindings *)
let rec pat_bindings p already_bound =
  match p with
  | Pany -> already_bound
  | Pvar n -> n :: already_bound
  | Plit _ -> already_bound
  | Pcon (_, ps) -> pats_bindings ps already_bound
  | Pref p' -> pat_bindings p' already_bound
  | Pas (p', i) -> pat_bindings p' (i :: already_bound)
  | Ptannot (p', _) -> pat_bindings p' already_bound

and pats_bindings ps already_bound =
  match ps with
  | [] -> already_bound
  | p :: ps' -> pats_bindings ps' (pat_bindings p already_bound)

(* Smart constructors *)

(* Sequence of expressions: [e1; e2; ...] becomes Let NONE e1 (Let NONE e2 ...) *)
let rec seqs = function
  | [] -> Con (None, [])
  | x :: xs -> Let (None, x, seqs xs)

(* Applications: Apps f [x; y; z] becomes App Opapp [App Opapp [f; x]; y]; z] *)
let rec apps f = function
  | [] -> f
  | x :: xs -> apps (App (Opapp, [f; x])) xs

(* Multiple function arguments: Funs [x; y] e becomes Fun x (Fun y e) *)
let rec funs xs e =
  match xs with
  | [] -> e
  | x :: xs' -> Fun (x, funs xs' e)

(* ============================================================================
   Pretty Printing (for debugging)
   ============================================================================ *)

let rec string_of_id string_of_m string_of_n = function
  | Short n -> string_of_n n
  | Long (m, id') -> Printf.sprintf "%s.%s" (string_of_m m) (string_of_id string_of_m string_of_n id')

let string_of_lop = function
  | And -> "And"
  | Or -> "Or"

let rec string_of_pat = function
  | Pany -> "_"
  | Pvar v -> v
  | Plit _ -> "Plit(...)"
  | Pcon (None, ps) -> Printf.sprintf "(%s)" (String.concat ", " (List.map string_of_pat ps))
  | Pcon (Some id, ps) ->
      Printf.sprintf "%s(%s)" (string_of_id (fun s -> s) (fun s -> s) id) (String.concat ", " (List.map string_of_pat ps))
  | Pref p -> Printf.sprintf "ref %s" (string_of_pat p)
  | Pas (p, v) -> Printf.sprintf "%s as %s" (string_of_pat p) v
  | Ptannot (p, _) -> Printf.sprintf "%s:..." (string_of_pat p)

let rec string_of_exp = function
  | Raise e -> Printf.sprintf "raise %s" (string_of_exp e)
  | Handle (e, _) -> Printf.sprintf "%s handle ..." (string_of_exp e)
  | Lit _ -> "Lit(...)"
  | Con (None, es) -> Printf.sprintf "(%s)" (String.concat ", " (List.map string_of_exp es))
  | Con (Some id, es) ->
      Printf.sprintf "%s(%s)" (string_of_id (fun s -> s) (fun s -> s) id) (String.concat ", " (List.map string_of_exp es))
  | Var id -> string_of_id (fun s -> s) (fun s -> s) id
  | Fun (v, _e) -> Printf.sprintf "fn %s => ..." v
  | App (Opapp, [f; x]) -> Printf.sprintf "(%s %s)" (string_of_exp f) (string_of_exp x)
  | App (_op, args) -> Printf.sprintf "App(..., [%d args])" (List.length args)
  | Log (lop, e1, e2) -> Printf.sprintf "(%s %s %s)" (string_of_exp e1) (string_of_lop lop) (string_of_exp e2)
  | If (_e1, _e2, _e3) -> "if ... then ... else ..."
  | Mat (e, _) -> Printf.sprintf "case %s of ..." (string_of_exp e)
  | Let (Some v, _e1, _e2) -> Printf.sprintf "let %s = ... in ..." v
  | Let (None, e1, _e2) -> Printf.sprintf "(%s; ...)" (string_of_exp e1)
  | Letrec (fns, _) -> Printf.sprintf "letrec [%d fns] in ..." (List.length fns)
  | Tannot (e, _) -> Printf.sprintf "%s : ..." (string_of_exp e)
  | Lannot (e, _) -> string_of_exp e
