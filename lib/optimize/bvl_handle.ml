(* lib/optimize/bvl_handle.ml - Handle transformation for BVL
   Translated from: compiler/backend/bvl_handleScript.sml

   BVL transformation that introduces a Let into each Handle body.
   This is preparation for BVL --> BVI compilation.  This phase
   also removes Handles in case the body cannot raise an exception.
*)

open Common
open Bvl
open Db_vars

(* ============================================================================
   can_raise - Determine if expression can raise an exception
   ============================================================================ *)

(* Check if expression can raise an exception *)
let rec can_raise (e : exp) : bool =
  match e with
  | Var _ -> false
  | If (x1, x2, x3) -> can_raise x1 || can_raise x2 || can_raise x3
  | Let (xs, x2) -> can_raise x2 || can_raise_list xs
  | Handle (_, x2) -> can_raise x2  (* Handle body can raise *)
  | Raise _ -> true
  | Op (ClosLang.ThunkOp ForceThunk, _) -> true
  | Op (_, xs) -> can_raise_list xs
  | Tick x -> can_raise x
  | Force _ -> true
  | Call _ -> true

and can_raise_list (xs : exp list) : bool =
  List.exists can_raise xs

(* ============================================================================
   Destructors for Handle optimization
   ============================================================================ *)

(* Try to extract Raise from expression
   Returns Some r if e = Raise r and r cannot raise, None otherwise *)
let dest_handle_Raise (e : exp) : exp option =
  match e with
  | Raise x -> if can_raise x then None else Some x
  | _ -> None

(* Try to extract Let from expression
   Returns Some (xs, x) if e = Let xs x and xs cannot raise, None otherwise *)
let dest_handle_Let (e : exp) : (exp list * exp) option =
  match e with
  | Let (xs, x) -> if can_raise_list xs then None else Some (xs, x)
  | _ -> None

(* Try to extract If from expression
   Returns pattern indicating which branches can raise:
   - Some (Left (b1, b2, b3)) if only b2 can raise
   - Some (Right (b1, b2, b3)) if only b3 can raise
   - None otherwise *)
let dest_handle_If (e : exp) : ((exp * exp * exp, exp * exp * exp) Either.t) option =
  match e with
  | If (x1, x2, x3) ->
      if can_raise x1 then None
      else
        let b2_raises = can_raise x2 in
        let b3_raises = can_raise x3 in
        if b2_raises && b3_raises then None
        else if b2_raises then Some (Either.Left (x1, x2, x3))
        else if b3_raises then Some (Either.Right (x1, x2, x3))
        else None
  | _ -> None

(* ============================================================================
   Variable adjustment for Handle bodies
   ============================================================================ *)

(* Adjust variable indices in expression
   l = limit (variables < l are unchanged)
   d = delta (variables >= l are shifted by d) *)
let rec handle_adj_vars (l : int) (d : int) (e : exp) : exp =
  match e with
  | Var v -> Var (if v < l then v else v + d)
  | If (x1, x2, x3) ->
      If (handle_adj_vars l d x1, handle_adj_vars l d x2, handle_adj_vars l d x3)
  | Let (xs, x2) ->
      Let (List.map (handle_adj_vars l d) xs, handle_adj_vars (l + List.length xs) d x2)
  | Handle (x1, x2) ->
      Handle (handle_adj_vars l d x1, handle_adj_vars (l + 1) d x2)
  | Raise x1 -> Raise (handle_adj_vars l d x1)
  | Op (op, xs) -> Op (op, List.map (handle_adj_vars l d) xs)
  | Tick x -> Tick (handle_adj_vars l d x)
  | Force (m, v) -> Force (m, if v < l then v else v + d)
  | Call (t, dest, xs) -> Call (t, dest, List.map (handle_adj_vars l d) xs)

(* ============================================================================
   Size metric for termination
   ============================================================================ *)

(* Calculate size of expression for termination metric *)
let rec handle_size (e : exp) : int =
  match e with
  | Var _ -> 1
  | If (x1, x2, x3) -> 1 + handle_size x1 + handle_size x2 + handle_size x3
  | Let (xs, x2) -> 1 + handle_size x2 + handle_size_list xs
  | Handle (x1, x2) -> 1 + 5 * (handle_size x1 + handle_size x2)
  | Raise x1 -> 1 + handle_size x1
  | Op (_, xs) -> 1 + handle_size_list xs
  | Tick x -> 1 + handle_size x
  | Force _ -> 1
  | Call (_, _, xs) -> 1 + handle_size_list xs

and handle_size_list (xs : exp list) : int =
  List.fold_left (fun acc x -> acc + 1 + handle_size x) 1 xs

(* ============================================================================
   Handle simplification
   ============================================================================ *)

(* Recursively simplify Handle constructs *)
let rec handle_simp (e : exp) : exp =
  match e with
  | Handle (x1, x2) -> make_handle x1 x2 0
  | Var v -> Var v
  | If (x1, x2, x3) -> If (handle_simp x1, handle_simp x2, handle_simp x3)
  | Let (xs, x2) -> Let (List.map handle_simp xs, handle_simp x2)
  | Raise x1 -> Raise (handle_simp x1)
  | Op (op, xs) -> Op (op, List.map handle_simp xs)
  | Tick x -> Tick (handle_simp x)
  | Force (m, n) -> Force (m, n)
  | Call (t, dest, xs) -> Call (t, dest, List.map handle_simp xs)

and make_handle (x1 : exp) (x2 : exp) (l : int) : exp =
  (* Try various optimizations based on structure of x1 *)
  match dest_handle_Raise x1 with
  | Some r ->
      (* If x1 = Raise r, optimize to Let [r] body *)
      Let ([r], handle_adj_vars 1 l (handle_simp x2))
  | None ->
      match dest_handle_Let x1 with
      | Some (xs, x) ->
          (* If x1 = Let xs x, hoist Let out *)
          Let (List.map handle_simp xs, make_handle x x2 (l + List.length xs))
      | None ->
          match dest_handle_If x1 with
          | Some (Either.Right (b1, b2, b3)) ->
              (* If only else branch can raise *)
              If (handle_simp b1, handle_simp b2, make_handle b3 x2 l)
          | Some (Either.Left (b1, b2, b3)) ->
              (* If only then branch can raise *)
              If (handle_simp b1, make_handle b2 x2 l, handle_simp b3)
          | None ->
              (* Default: keep Handle but simplify body *)
              Handle (handle_simp x1, handle_adj_vars 1 l (handle_simp x2))

(* ============================================================================
   Smart constructors
   ============================================================================ *)

(* Smart Let - avoids creating Let with empty binding list *)
let smart_let (xs : exp list) (x : exp) : exp =
  if xs = [] then x else Let (xs, x)

(* LetLet - create nested Let structure for environment reconstruction

   Generates code that extracts live variables from environment,
   then reconstructs full environment with placeholders for dead variables.
*)
let let_let (env_length : int) (fvs : IntSet.t) (body : exp) : exp =
  (* Generate list [0; 1; 2; ...; env_length-1] *)
  let xs = List.init env_length (fun i -> i) in
  (* Filter to only variables that are live (in fvs) *)
  let zs = List.filter (fun n -> IntSet.mem n fvs) xs in
  (* Create association list mapping var -> position in zs *)
  let ys = List.mapi (fun i x -> (x, i)) zs in
  (* Generate long list that maps each environment position to either:
     - Var k if variable is live (found in ys)
     - Const 0 if variable is dead (placeholder) *)
  let long_list = List.init env_length (fun n ->
    match List.assoc_opt n ys with
    | None -> Op (ClosLang.IntOp (ClosLang.Const 0), [])
    | Some k -> Var k
  ) in
  (* Bind live variables (zs are int list, map to Var expressions), then reconstruct full environment *)
  Let (List.map (fun v -> Bvl.Var v) zs, smart_let long_list body)

(* OptionalLetLet - conditionally insert LetLet based on size limit

   If size s < limit, returns expression unchanged
   Otherwise, inserts LetLet to bound the expression size for BVI compilation
*)
let optional_let_let_sing (e : exp) (env_size : int) (live : db_var_set)
    (s : int) (limit : int) (nr : bool) : (exp * db_var_set * int * bool) =
  if s < limit then
    (e, live, s, nr)
  else
    let fvs = db_to_set live in
    let flat_live = vars_from_list (IntSet.elements fvs) in
    (Let ([], let_let env_size fvs e), flat_live, 0, nr)

let optional_let_let (e : exp) (env_size : int) (live : db_var_set)
    (s : int) (limit : int) (nr : bool) : (exp list * db_var_set * int * bool) =
  let (e', live', s', nr') = optional_let_let_sing e env_size live s limit nr in
  ([e'], live', s', nr')

(* ============================================================================
   Main compilation functions
   ============================================================================ *)

(* Compile single expression
   Returns: (compiled_exp, live_vars, size, no_raise)
*)
let rec compile_sing (limit : int) (n : int) (e : exp) : (exp * db_var_set * int * bool) =
  match e with
  | Var v ->
      if v < n then
        (Var v, Db_vars.Var v, 1, true)
      else
        (Op (ClosLang.IntOp (ClosLang.Const 0), []), Empty, 1, true)

  | If (x1, x2, x3) ->
      let (x1', l1, s1, nr1) = compile_sing limit n x1 in
      let (x2', l2, s2, nr2) = compile_sing limit n x2 in
      let (x3', l3, s3, nr3) = compile_sing limit n x3 in
      optional_let_let_sing (If (x1', x2', x3')) n
        (mk_Union l1 (mk_Union l2 l3)) (s1 + s2 + s3 + 1) limit
        (nr1 && nr2 && nr3)

  | Let (xs, x2) ->
      if xs = [] then
        compile_sing limit n x2
      else
        let k = List.length xs in
        let (xs', l1, s1, nr1) = compile_list limit n xs in
        let (x2', l2, s2, nr2) = compile_sing limit (n + k) x2 in
        optional_let_let_sing (Let (xs', x2')) n
          (mk_Union l1 (Shift (k, l2))) (s1 + s2 + 1) limit (nr1 && nr2)

  | Handle (x1, x2) ->
      let (y1, l1, s1, nr1) = compile_sing limit n x1 in
      if nr1 then
        (y1, l1, s1, true)
      else
        let (y2, l2, s2, nr2) = compile_sing limit (n + 1) x2 in
        (Handle (let_let n (db_to_set l1) y1, y2),
         mk_Union l1 (Shift (1, l2)),
         s2,  (* s1 intentionally left out - doesn't contrib to BVI size *)
         nr2)

  | Raise x1 ->
      let (dx, lx, s1, _nr1) = compile_sing limit n x1 in
      optional_let_let_sing (Raise dx) n lx (s1 + 1) limit false

  | Op (op, xs) ->
      let (ys, lx, s1, nr1) = compile_list limit n xs in
      (match op with
       | ClosLang.ThunkOp ForceThunk ->
           (Op (op, ys), lx, s1 + 1, false)
       | _ ->
           optional_let_let_sing (Op (op, ys)) n lx (s1 + 1) limit nr1)

  | Tick x ->
      let (y, lx, s1, nr1) = compile_sing limit n x in
      (Tick y, lx, s1, nr1)

  | Force (m, v) ->
      if v < n then
        (Force (m, v), Db_vars.Var v, 1, false)
      else
        (Op (ClosLang.IntOp (ClosLang.Const 0), []), Empty, 1, true)

  | Call (t, dest, xs) ->
      let (ys, lx, s1, _nr1) = compile_list limit n xs in
      optional_let_let_sing (Call (t, dest, ys)) n lx (s1 + 1) limit false

and compile_list (limit : int) (n : int) (xs : exp list) : (exp list * db_var_set * int * bool) =
  match xs with
  | [] -> ([], Empty, 0, true)
  | x :: xs' ->
      let (dx, lx, s1, nr1) = compile_sing limit n x in
      let (dy, ly, s2, nr2) = compile_list limit n xs' in
      (dx :: dy, mk_Union lx ly, s1 + s2, nr1 && nr2)

(* Compile expression - entry point for single expression *)
let compile_exp (cut_size : int) (arity : int) (e : exp) : exp =
  (* Apply constant folding, then handle simplification, then compilation *)
  let e1 = Bvl_const.compile_exp e in
  let e2 = handle_simp e1 in
  let (result, _, _, _) = compile_sing cut_size arity e2 in
  result

(* ============================================================================
   Sequence compilation
   ============================================================================ *)

(* Try to destruct sequence pattern: Let [e1; e2] (Var 1) *)
let dest_Seq (e : exp) : (exp * exp) option =
  match e with
  | Let ([e1; e2], Var 1) -> Some (e1, e2)
  | _ -> None

(* Compile sequences recursively

   Sequences are represented as Let [e1; e2] (Var 1) in BVL.
   This function extracts and compiles each element of the sequence.
*)
let rec compile_seqs (cut_size : int) (e : exp) (acc : exp option) : exp =
  match dest_Seq e with
  | None ->
      let new_e = compile_exp cut_size 0 e in
      (match acc with
       | None -> new_e
       | Some rest -> Let ([new_e], Let ([], Let ([], rest))))
  | Some (e1, e2) ->
      compile_seqs cut_size e1
        (Some (compile_seqs cut_size e2 acc))

(* ============================================================================
   Top-level entry point
   ============================================================================ *)

(* Compile expression with handle optimization

   Parameters:
   - split_seq: whether to split sequences (for arity 0)
   - cut_size: size limit for LetLet insertion
   - arity: function arity (0 for top-level expressions)
   - e: expression to compile

   Returns: compiled expression with Handle optimization applied
*)
let compile_any (split_seq : bool) (cut_size : int) (arity : int) (e : exp) : exp =
  if arity = 0 && split_seq then
    compile_seqs cut_size e None
  else
    compile_exp cut_size arity e
