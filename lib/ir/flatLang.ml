(* FlatLang - First intermediate language after module resolution
   Translated from: compiler/backend/flatLangScript.sml

   This language removes modules and resolves all global scoping.
   - Each value definition gets a slot in global variable store
   - Types and exceptions get unique global identifiers
   - Constructor names replaced with numbers
   - Two variable reference forms: local (by name) and global (by index)
*)

open Common
open Ast (* For var_n, con_n, mod_n, type_n types *)

(* Operations - extended from source language with GlobalVar ops and pattern match ops *)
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
  (* Note: Opderef is replaced by El below *)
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
  | Vsub_unsafe
  | Vlength
  (* Array operations *)
  | Aalloc
  | AallocFixed
  | Asub
  | Alength
  | Aupdate
  (* Unsafe array operations *)
  | Asub_unsafe
  | Aupdate_unsafe
  | Aw8sub_unsafe
  | Aw8update_unsafe
  | Aw8xor_unsafe
  (* List operations *)
  | ListAppend
  (* Configure the GC *)
  | ConfigGC
  (* Call a given foreign function *)
  | FFI of string
  (* Allocate the given number of new global variables *)
  | GlobalVarAlloc of int
  (* Initialize given global variable *)
  | GlobalVarInit of int
  (* Get the value of the given global variable *)
  | GlobalVarLookup of int
  (* Evaluate some declarations *)
  | Eval
  (* For pattern match compilation *)
  | TagLenEq of int * int  (* check tag and length *)
  | LenEq of int           (* check length only *)
  | El of int              (* element at index - replaces Opderef *)
  (* No-op step for a single value *)
  | Id
  (* Thunk operations *)
  | ThunkOp of thunk_op

(* Type identifiers *)
type ctor_id = int
type type_id = int option  (* NONE represents the exception type *)
type type_group_id = (int * (ctor_id * int) list) option

(* Patterns *)
type pat =
  | Pany
  | Pvar of var_n
  | Plit of lit
  | Pcon of (ctor_id * type_group_id) option * pat list
  | Pas of pat * var_n  (* pattern alias *)
  | Pref of pat

(* Accumulate pattern bindings *)
let rec pat_bindings p already_bound =
  match p with
  | Pany -> already_bound
  | Pvar n -> n :: already_bound
  | Plit _ -> already_bound
  | Pcon (_, ps) -> pats_bindings ps already_bound
  | Pas (p', i) -> pat_bindings p' (i :: already_bound)
  | Pref p' -> pat_bindings p' already_bound

and pats_bindings ps already_bound =
  match ps with
  | [] -> already_bound
  | p :: ps' -> pats_bindings ps' (pat_bindings p already_bound)

(* Expressions *)
type exp =
  | Raise of tra * exp
  | Handle of tra * exp * (pat * exp) list
  | Lit of tra * lit
  | Con of tra * (ctor_id * type_id) option * exp list
  | Var_local of tra * var_n  (* local variable by name *)
  | Fun of var_n * var_n * exp  (* function name, parameter, body *)
  | App of tra * op * exp list
  | If of tra * exp * exp * exp
  | Mat of tra * exp * (pat * exp) list  (* pattern match *)
  | Let of tra * var_n option * exp * exp
  | Letrec of var_n * (var_n * var_n * exp) list * exp

(* Declarations *)
type dec =
  | Dlet of exp
  (* The number is the type identity. The map records arities -> count of constructors with that arity *)
  | Dtype of int * (int, int) Hashtbl.t  (* Using hashtbl for spt (sparse tree) *)
  (* First number is exception identity, second is constructor arity *)
  | Dexn of int * int

(* Boolean type identifier *)
let bool_id = 0

(* Smart constructor for boolean constants *)
let bool_ t b =
  Con (t, Some (bool_to_tag b, Some bool_id), [])

(* Smart constructor for If - optimizes when condition is a known boolean *)
let smart_if t e p q =
  match e with
  | Con (_, Some (tag, Some id), []) when id = bool_id ->
      if tag = true_tag then p
      else if tag = false_tag then q
      else If (t, e, p, q)
  | _ -> If (t, e, p, q)

(* ============================================================================
   Pretty Printing (for debugging)
   ============================================================================ *)

let string_of_op = function
  | Opn Plus -> "Plus"
  | Opn Minus -> "Minus"
  | Opn Times -> "Times"
  | Opn Divide -> "Divide"
  | Opn Modulo -> "Modulo"
  | Opb Lt -> "Lt"
  | Opb Gt -> "Gt"
  | Opb Leq -> "Leq"
  | Opb Geq -> "Geq"
  | Opw (ws, Add) -> Printf.sprintf "WordAdd(%s)" (string_of_word_size ws)
  | Opw (ws, Sub) -> Printf.sprintf "WordSub(%s)" (string_of_word_size ws)
  | Shift (ws, sh, n) -> Printf.sprintf "Shift(%s,%s,%d)" (string_of_word_size ws) (string_of_shift sh) n
  | Equality -> "Equality"
  | Opapp -> "Opapp"
  | Opref -> "Opref"
  | Opassign -> "Opassign"
  | GlobalVarAlloc n -> Printf.sprintf "GlobalVarAlloc(%d)" n
  | GlobalVarInit n -> Printf.sprintf "GlobalVarInit(%d)" n
  | GlobalVarLookup n -> Printf.sprintf "GlobalVarLookup(%d)" n
  | FFI s -> Printf.sprintf "FFI(%s)" s
  | El n -> Printf.sprintf "El(%d)" n
  | _ -> "Op(...)"

let string_of_exp = function
  | Var_local (_, v) -> Printf.sprintf "Var_local(%s)" v
  | Lit (_, _) -> "Lit(...)"
  | App (_, op, args) -> Printf.sprintf "App(%s, [%d args])" (string_of_op op) (List.length args)
  | If (_, _, _, _) -> "If(...)"
  | Let (_, vo, _, _) -> Printf.sprintf "Let(%s, ...)" (match vo with Some v -> v | None -> "_")
  | Fun (f, x, _) -> Printf.sprintf "Fun(%s, %s, ...)" f x
  | _ -> "Exp(...)"
