(* Common types for CakeML compiler backend
   Translated from HOL4 definitions in:
   - semantics/astScript.sml (operation types: lit, opn, opb, etc.)
   - compiler/backend/backend_commonScript.sml (word_size, shift, etc.)

   DESIGN NOTE: Why are AST operation types (lit, opn, opb, etc.) in common.ml?

   In HOL4, these types are defined in semantics/astScript.sml and used throughout
   the backend via the "Ancestors ast" declaration. In OCaml, we face a circular
   dependency problem:

   - ast.ml needs Common types (word_size, shift, etc.)
   - IR languages (flatLang, closLang, etc.) need AST operation types
   - transform/ and optimize/ modules need both

   Solution: Place shared operation types in common.ml to break the cycle.
   This allows:
   - ast.ml to depend on common.ml for word_size, shift, etc.
   - IR languages to depend on common.ml for lit, opn, opb, etc.
   - No circular dependencies

   Name types (var_n, con_n, mod_n, type_n) remain in ast.ml where they belong.
*)

(* ============================================================================
   Basic Types from AST
   ============================================================================ *)

(* Literal constants *)
type lit =
  | IntLit of int
  | Char of char
  | StrLit of string
  | Word8 of int  (* Using int for word8, range 0-255 *)
  | Word64 of int64
  | Float64 of int64  (* Float stored as bits *)

(* Built-in binary operations on integers *)
type opn =
  | Plus
  | Minus
  | Times
  | Divide
  | Modulo

(* Built-in comparison operations *)
type opb =
  | Lt  (* < *)
  | Gt  (* > *)
  | Leq (* <= *)
  | Geq (* >= *)

(* Word operations *)
type opw =
  | Andw  (* bitwise and *)
  | Orw   (* bitwise or *)
  | Xor   (* bitwise xor *)
  | Add   (* word addition *)
  | Sub   (* word subtraction *)

(* Shift operations *)
type shift =
  | Lsl  (* logical shift left *)
  | Lsr  (* logical shift right *)
  | Asr  (* arithmetic shift right *)
  | Ror  (* rotate right *)

(* Floating-point comparisons *)
type fp_cmp =
  | FP_Less
  | FP_LessEqual
  | FP_Greater
  | FP_GreaterEqual
  | FP_Equal

(* Floating-point unary operations *)
type fp_uop =
  | FP_Abs
  | FP_Neg
  | FP_Sqrt

(* Floating-point binary operations *)
type fp_bop =
  | FP_Add
  | FP_Sub
  | FP_Mul
  | FP_Div

(* Floating-point ternary operations *)
type fp_top =
  | FP_Fma  (* fused multiply-add *)

(* Word size *)
type word_size =
  | W8   (* 8-bit words *)
  | W64  (* 64-bit words *)

(* Thunk modes *)
type thunk_mode =
  | Evaluated
  | NotEvaluated

(* Thunk operations *)
type thunk_op =
  | AllocThunk of thunk_mode
  | UpdateThunk of thunk_mode
  | ForceThunk

(* Test operations *)
type test =
  | Equal
  | Less
  | Less_alt
  | LessEq
  | LessEq_alt

(* Primitive types *)
type prim_type =
  | BoolT
  | IntT
  | CharT
  | StrT
  | WordT of word_size
  | Float64T

(* ============================================================================
   Backend Common Types
   ============================================================================ *)

(* Exception and constructor tags - must match prim_types_program *)
let bind_tag = 0
let chr_tag = 1
let div_tag = 2
let subscript_tag = 3

let false_tag = 0
let true_tag = 1

let nil_tag = 0
let cons_tag = 0

let none_tag = 0
let some_tag = 0

let tuple_tag = 0

let closure_tag = 30
let partial_app_tag = 31

let clos_tag_shift tag =
  if tag < 30 then tag else tag + 2

(* Trace of an expression through the compiler
   Used for tracking source locations through transformations *)
type tra =
  | SourceLoc of int * int * int * int  (* start_row, start_col, end_row, end_col *)
  | TraCons of tra * int
  | Union of tra * tra
  | NoTrace  (* Dead trace, do not track *)

(* Orphan trace - for expressions originating from declarations without locations *)
let orphan_trace = SourceLoc (2, 2, 1, 1)

(* Create new Cons trace, unless original is NoTrace *)
let mk_cons tr n =
  match tr with
  | NoTrace -> NoTrace
  | _ -> TraCons (tr, n)

(* Create union trace, unless either input is NoTrace *)
let mk_union tr1 tr2 =
  match tr1 with
  | NoTrace -> NoTrace
  | _ -> (match tr2 with
          | NoTrace -> NoTrace
          | _ -> Union (tr1, tr2))

let bool_to_tag b = if b then true_tag else false_tag

(* Small enough integer for certain optimizations *)
let small_enough_int i = -268435457 <= i && i <= 268435457

(* Stub counts for different compilation phases *)
let stack_num_stubs = 5
let word_num_stubs = stack_num_stubs + 1 (* raise *) + 1 (* store consts *)
let data_num_stubs = word_num_stubs + 30 (* general *) + 23 (* bignum *)
let bvl_num_stubs = data_num_stubs + 9 + 0 (* dummy to make multiple of 3 *)

let bvl_to_bvi_namespaces = 3

(* Word shift value based on word size (in bytes)
   For 32-bit: 2 (i.e., 2^2 = 4 bytes)
   For 64-bit: 3 (i.e., 2^3 = 8 bytes) *)
let word_shift_32 = 2
let word_shift_64 = 3

(* ============================================================================
   Utility Modules
   ============================================================================ *)

(* Integer sets and maps *)
module IntSet = Set.Make(struct
  type t = int
  let compare = compare
end)

module IntMap = Map.Make(struct
  type t = int
  let compare = compare
end)

(* Type aliases for clarity *)
type num_set = IntSet.t
type 'a num_map = 'a IntMap.t

(* ============================================================================
   Helper Functions
   ============================================================================ *)

(* Option helper *)
let is_some_opt = function
  | Some _ -> true
  | None -> false

let is_none_opt = function
  | None -> true
  | Some _ -> false

(* List helpers *)
let rec take n xs =
  if n <= 0 then []
  else match xs with
    | [] -> []
    | x :: xs' -> x :: take (n-1) xs'

let rec drop n xs =
  if n <= 0 then xs
  else match xs with
    | [] -> []
    | _ :: xs' -> drop (n-1) xs'

let rec replicate n x =
  if n <= 0 then []
  else x :: replicate (n-1) x

(* Integer division helpers *)
let int_div a b = a / b
let int_mod a b = a mod b

(* Update list at index *)
let rec list_update xs n x =
  match xs with
  | [] -> []
  | y :: ys ->
      if n = 0 then x :: ys
      else y :: list_update ys (n-1) x

(* Safe element access with default value - from misc/miscScript.sml *)
let rec any_el n xs default =
  match xs with
  | [] -> default
  | x :: xs' -> if n = 0 then x else any_el (n-1) xs' default

(* Convert list of numbers to num_set - for bvi_to_data *)
let list_to_num_set xs =
  List.fold_left (fun s x -> IntSet.add x s) IntSet.empty xs

(* Generate list [0, 1, ..., n-1] *)
let rec count_list n =
  if n <= 0 then []
  else count_list (n-1) @ [n-1]

(* ============================================================================
   Pretty Printing Helpers (for debugging)
   ============================================================================ *)

let rec string_of_tra = function
  | SourceLoc (sr, sc, er, ec) ->
      Printf.sprintf "SourceLoc(%d,%d,%d,%d)" sr sc er ec
  | TraCons (tr, n) ->
      Printf.sprintf "Cons(%s, %d)" (string_of_tra tr) n
  | Union (tr1, tr2) ->
      Printf.sprintf "Union(%s, %s)" (string_of_tra tr1) (string_of_tra tr2)
  | NoTrace -> "NoTrace"

let string_of_word_size = function
  | W8 -> "W8"
  | W64 -> "W64"

let string_of_shift = function
  | Lsl -> "Lsl"
  | Lsr -> "Lsr"
  | Asr -> "Asr"
  | Ror -> "Ror"

(* ============================================================================
   Re-export submodules for wrapped library access
   ============================================================================ *)
