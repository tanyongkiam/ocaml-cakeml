(* ClosLang - Closure language (last IL with closure values)
   Translated from: compiler/backend/closLangScript.sml

   This language is the last IL that has closure values.
   Designed for optimization of function calls.
   Uses De Bruijn indexing for variables (Var takes a number, not name).
*)

open Common

(* Constants *)
type const =
  | ConstCons of int * const list
  | ConstInt of int
  | ConstStr of string
  | ConstWord64 of int64

(* Constant parts (for building constants) *)
type const_part =
  | Con of int * int list
  | Int of int
  | Str of string
  | W64 of int64

(* Integer operations *)
type int_op =
  | Const of int
  | Add
  | Sub
  | Mult
  | Div
  | Mod
  | Less
  | LessEq
  | Greater
  | GreaterEq
  | LessConstSmall of int  (* optimized check for small constants *)

(* Word operations *)
type word_op =
  | WordOpw of word_size * opw
  | WordShift of word_size * shift * int
  | WordTest of word_size * test
  | WordFromInt
  | WordToInt
  | WordFromWord of bool
  | FP_cmp of fp_cmp
  | FP_uop of fp_uop
  | FP_bop of fp_bop
  | FP_top of fp_top

(* Block operations (data structure operations) *)
type block_op =
  | Cons of int                     (* construct block with given tag *)
  | ElemAt of int                   (* get element at constant index *)
  | TagLenEq of int * int           (* check tag and length *)
  | LenEq of int                    (* check length only *)
  | TagEq of int                    (* check tag only *)
  | LengthBlock                     (* get length of block *)
  | BoolTest of test                (* test for booleans *)
  | BoundsCheckBlock                (* bounds check for vector *)
  | ConsExtend of int               (* extend block with given tag *)
  | FromList of int                 (* convert list to packed block *)
  | ListAppend                      (* append two lists *)
  | Constant of const               (* produce constant value *)
  | Equal                           (* structural equality *)
  | EqualConst of const_part        (* equality to constant *)
  | Build of const_part list        (* build constant from parts *)

(* Global variable operations *)
type glob_op =
  | Global of int          (* load global variable *)
  | SetGlobal of int       (* assign to global variable *)
  | AllocGlobal            (* allocate new global *)
  | GlobalsPtr             (* get pointer to globals array *)
  | SetGlobalsPtr          (* set pointer to globals array *)

(* Memory operations *)
type mem_op =
  | Ref                    (* create reference/array *)
  | Update                 (* update reference/array *)
  | El                     (* read element from reference/array *)
  | Length                 (* get length of reference *)
  | LengthByte             (* get length of byte array *)
  | RefByte of bool        (* create byte array; true = immutable *)
  | RefArray               (* create array by replicating value *)
  | DerefByte              (* load byte from byte array *)
  | UpdateByte             (* update byte array *)
  | ConcatByteVec          (* concatenate byte vectors *)
  | CopyByte of bool       (* copy byte array slice; true = allocate target *)
  | FromListByte           (* list of chars to byte vector *)
  | ToListByte             (* byte vector to list of chars *)
  | LengthByteVec          (* get length of byte vector *)
  | DerefByteVec           (* load byte from byte vector *)
  | XorByte                (* xor byte vector into byte array *)
  | BoundsCheckArray       (* array bounds check *)
  | BoundsCheckByte of bool (* byte array bounds check; true = loose (<=) *)
  | ConfigGC               (* configure garbage collector *)

(* Combined operation type *)
type op =
  | Label of int           (* construct code pointer *)
  | FFI of string          (* foreign function interface call *)
  | IntOp of int_op
  | WordOp of word_op
  | BlockOp of block_op
  | GlobOp of glob_op
  | MemOp of mem_op
  | Install                (* install new code at runtime *)
  | ThunkOp of thunk_op

(* Expressions - uses De Bruijn indexing for variables *)
type exp =
  | Var of tra * int
  | If of tra * exp * exp * exp
  | Let of tra * exp list * exp    (* let bindings, body *)
  | Raise of tra * exp
  | Handle of tra * exp * exp      (* try-catch *)
  | Tick of tra * exp              (* cost center tick *)
  | Call of tra * int * int * exp list  (* ticks, location, arguments *)
  | App of tra * int option * exp * exp list  (* optional name, closure, args *)
  | Fn of string * int option * int list option * int * exp
      (* name, optional annotation, free vars, arity, body *)
  | Letrec of string list * int option * int list option * (int * exp) list * exp
      (* names, annotation, free vars, function defs, body *)
  | Op of tra * op * exp list

(* Check if expression contains Install operation *)
let rec has_install = function
  | Var _ -> false
  | If (_, e1, e2, e3) -> has_install e1 || has_install e2 || has_install e3
  | Let (_, es, e) -> has_install e || has_install_list es
  | Op (_, Install, _) -> true
  | Op (_, _, es) -> has_install_list es
  | Raise (_, e) -> has_install e
  | Tick (_, e) -> has_install e
  | Fn (_, _, _, _, e) -> has_install e
  | Handle (_, e1, e2) -> has_install e1 || has_install e2
  | Call (_, _, _, es) -> has_install_list es
  | App (_, _, e, es) -> has_install e || has_install_list es
  | Letrec (_, _, _, fns, e) ->
      List.exists (fun (_, fn_e) -> has_install fn_e) fns || has_install e

and has_install_list es =
  List.exists has_install es

(* Check if operation is pure (no side effects, no exceptions) *)
let pure_op = function
  | FFI _ -> false
  | GlobOp (SetGlobal _) -> false
  | GlobOp AllocGlobal -> false
  | MemOp (RefByte _) -> false
  | MemOp RefArray -> false
  | MemOp UpdateByte -> false
  | MemOp (CopyByte false) -> false
  | MemOp XorByte -> false
  | MemOp Ref -> false
  | MemOp Update -> false
  | Install -> false
  | ThunkOp _ -> false
  | _ -> true

(* Check if expression is pure *)
let rec pure = function
  | Var _ -> true
  | If (_, e1, e2, e3) -> pure e1 && pure e2 && pure e3
  | Let (_, es, e2) -> List.for_all pure es && pure e2
  | Raise _ -> false
  | Handle (_, e1, _) -> pure e1
  | Tick _ -> false
  | Call _ -> false
  | App _ -> false
  | Fn _ -> true
  | Letrec (_, _, _, _, x) -> pure x
  | Op (_, opn, es) -> List.for_all pure es && pure_op opn

(* Extract code labels from operations (used in proofs) *)
let assign_get_code_label = function
  | Label x -> IntSet.singleton x
  | _ -> IntSet.empty

(* Type alias for closure program: expressions + function definitions *)
type clos_prog = exp list * (int * int * exp) list

(* ============================================================================
   Pretty Printing (for debugging)
   ============================================================================ *)

let string_of_int_op = function
  | Const i -> Printf.sprintf "Const(%d)" i
  | Add -> "Add"
  | Sub -> "Sub"
  | Mult -> "Mult"
  | Div -> "Div"
  | Mod -> "Mod"
  | Less -> "Less"
  | LessEq -> "LessEq"
  | Greater -> "Greater"
  | GreaterEq -> "GreaterEq"
  | LessConstSmall n -> Printf.sprintf "LessConstSmall(%d)" n

let string_of_glob_op = function
  | Global n -> Printf.sprintf "Global(%d)" n
  | SetGlobal n -> Printf.sprintf "SetGlobal(%d)" n
  | AllocGlobal -> "AllocGlobal"
  | GlobalsPtr -> "GlobalsPtr"
  | SetGlobalsPtr -> "SetGlobalsPtr"

let string_of_op = function
  | Label n -> Printf.sprintf "Label(%d)" n
  | FFI s -> Printf.sprintf "FFI(%s)" s
  | IntOp iop -> string_of_int_op iop
  | WordOp _ -> "WordOp(...)"
  | BlockOp _ -> "BlockOp(...)"
  | GlobOp gop -> string_of_glob_op gop
  | MemOp _ -> "MemOp(...)"
  | Install -> "Install"
  | ThunkOp _ -> "ThunkOp(...)"

let string_of_exp = function
  | Var (_, n) -> Printf.sprintf "Var(%d)" n
  | If _ -> "If(...)"
  | Let (_, es, _) -> Printf.sprintf "Let([%d bindings], ...)" (List.length es)
  | Raise _ -> "Raise(...)"
  | Handle _ -> "Handle(...)"
  | Tick _ -> "Tick(...)"
  | Call (_, ticks, loc, args) ->
      Printf.sprintf "Call(%d, %d, [%d args])" ticks loc (List.length args)
  | App (_, name_opt, _, args) ->
      Printf.sprintf "App(%s, [%d args])"
        (match name_opt with Some n -> string_of_int n | None -> "_")
        (List.length args)
  | Fn (name, _, _, arity, _) ->
      Printf.sprintf "Fn(%s, arity=%d, ...)" name arity
  | Letrec (names, _, _, fns, _) ->
      Printf.sprintf "Letrec([%s], [%d fns], ...)"
        (String.concat "," names) (List.length fns)
  | Op (_, op, args) ->
      Printf.sprintf "Op(%s, [%d args])" (string_of_op op) (List.length args)
