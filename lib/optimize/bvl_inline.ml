(* BVL Inline Optimization
   Translated from: compiler/backend/bvl_inlineScript.sml

   This module implements function inlining for the BVL (Bytecode Value Language).

   Key transformations:
   1. Inline small function bodies at call sites
   2. Remove Tick operations
   3. Optimize Let [...] (Op op [Var 0; Var 1; ...]) to Op op [...]
*)

open Bvl

(* Map from function names to (arity, body) *)
module IntMap = Map.Make(Int)

(* Check if expression is small enough to inline (budget-based) *)
let rec is_small_sing budget = function
  | Var _ -> budget >= 0
  | If (x1, x2, x3) ->
      budget >= 0 &&
      is_small_sing (budget - 1) x1 &&
      is_small_sing (budget - 1) x2 &&
      is_small_sing (budget - 1) x3
  | Let (xs, x2) ->
      budget >= 0 &&
      is_small_list (budget - 1) xs &&
      is_small_sing (budget - 1) x2
  | Raise x1 ->
      budget >= 0 && is_small_sing (budget - 1) x1
  | Handle (x1, x2) ->
      budget >= 0 &&
      is_small_sing (budget - 1) x1 &&
      is_small_sing (budget - 1) x2
  | Op (_, xs) ->
      budget >= 0 && is_small_list (budget - 1) xs
  | Tick x ->
      budget >= 0 && is_small_sing (budget - 1) x
  | Force _ -> budget >= 0
  | Call _ -> false

and is_small_list budget = function
  | [] -> true
  | x :: xs ->
      is_small_sing budget x && is_small_list budget xs

let is_small budget exp = is_small_sing budget exp

(* Check if expression contains recursive call to loc *)
let rec is_rec_sing loc = function
  | Var _ -> false
  | If (x1, x2, x3) ->
      is_rec_sing loc x1 || is_rec_sing loc x2 || is_rec_sing loc x3
  | Let (xs, x2) ->
      is_rec_list loc xs || is_rec_sing loc x2
  | Raise x1 -> is_rec_sing loc x1
  | Handle (x1, x2) ->
      is_rec_sing loc x1 || is_rec_sing loc x2
  | Op (_, xs) -> is_rec_list loc xs
  | Tick x -> is_rec_sing loc x
  | Force _ -> false
  | Call (_, Some dest, _) -> dest = loc
  | Call (_, None, _) -> false

and is_rec_list loc = function
  | [] -> false
  | x :: xs -> is_rec_sing loc x || is_rec_list loc xs

let is_rec loc exp = is_rec_sing loc exp

(* Decide whether to inline: must be small and not recursive *)
let must_inline loc budget exp =
  is_small budget exp && not (is_rec loc exp)

(* Inline function calls *)
let rec tick_inline_sing cs = function
  | Var v -> Var v
  | If (x1, x2, x3) ->
      If (tick_inline_sing cs x1,
          tick_inline_sing cs x2,
          tick_inline_sing cs x3)
  | Let (xs, x2) ->
      Let (tick_inline_list cs xs, tick_inline_sing cs x2)
  | Raise x1 ->
      Raise (tick_inline_sing cs x1)
  | Handle (x1, x2) ->
      Handle (tick_inline_sing cs x1, tick_inline_sing cs x2)
  | Op (op, xs) ->
      Op (op, tick_inline_list cs xs)
  | Tick x ->
      Tick (tick_inline_sing cs x)
  | Force (m, n) -> Force (m, n)
  | Call (ticks, Some dest, xs) ->
      (match IntMap.find_opt dest cs with
       | Some body -> Tick (tick_inline_sing cs body)
       | None -> Call (ticks, Some dest, tick_inline_list cs xs))
  | Call (ticks, None, xs) ->
      Call (ticks, None, tick_inline_list cs xs)

and tick_inline_list cs = function
  | [] -> []
  | x :: xs -> tick_inline_sing cs x :: tick_inline_list cs xs

(* Apply inlining to all functions in the list *)
let tick_inline_all limit budget cs prog =
  let rec apply_inline limit cs =
    if limit <= 0 then cs
    else
      (* Build map of functions that should be inlined *)
      let new_cs = List.fold_left (fun acc (loc, _arity, body) ->
        if must_inline loc budget body then
          IntMap.add loc body acc
        else
          acc
      ) IntMap.empty prog in
      if IntMap.is_empty new_cs then cs
      else apply_inline (limit - 1) new_cs
  in
  apply_inline limit cs

(* Main compilation with inlining *)
let tick_compile_prog limit prog =
  let budget = 5 in  (* Default budget for inlining decisions *)
  let cs = tick_inline_all limit budget IntMap.empty prog in
  let prog' = List.map (fun (loc, arity, body) ->
    (loc, arity, tick_inline_sing cs body)
  ) prog in
  (cs, prog')

(* Remove all Tick operations *)
let rec remove_ticks_sing = function
  | Var v -> Var v
  | If (x1, x2, x3) ->
      If (remove_ticks_sing x1, remove_ticks_sing x2, remove_ticks_sing x3)
  | Let (xs, x2) ->
      Let (remove_ticks_list xs, remove_ticks_sing x2)
  | Raise x1 ->
      Raise (remove_ticks_sing x1)
  | Handle (x1, x2) ->
      Handle (remove_ticks_sing x1, remove_ticks_sing x2)
  | Op (op, xs) ->
      Op (op, remove_ticks_list xs)
  | Tick x -> remove_ticks_sing x
  | Force (m, n) -> Force (m, n)
  | Call (_, dest, xs) ->
      Call (0, dest, remove_ticks_list xs)

and remove_ticks_list = function
  | [] -> []
  | x :: xs -> remove_ticks_sing x :: remove_ticks_list xs

(* Check if a list of expressions is [Var 0; Var 1; Var 2; ...] *)
let rec var_list n = function
  | [] -> true
  | Var m :: xs -> m = n && var_list (n + 1) xs
  | _ -> false

(* Extract operation from Op if arguments match var_list pattern *)
let dest_op exp args =
  match exp with
  | Op (op, xs) -> if var_list 0 xs && xs = args then Some op else None
  | _ -> None

(* Optimize Let [...] (Op op [Var 0; Var 1; ...]) to Op op [...] *)
let rec let_op_one = function
  | Var v -> Var v
  | If (x1, x2, x3) ->
      If (let_op_one x1, let_op_one x2, let_op_one x3)
  | Let (xs, x2) ->
      let xs' = let_op_list xs in
      let x2' = let_op_one x2 in
      (match dest_op x2' xs' with
       | Some op -> Op (op, xs')
       | None -> Let (xs', x2'))
  | Raise x1 ->
      Raise (let_op_one x1)
  | Handle (x1, x2) ->
      Handle (let_op_one x1, let_op_one x2)
  | Op (op, xs) ->
      Op (op, let_op_list xs)
  | Tick x -> Tick (let_op_one x)
  | Force (m, n) -> Force (m, n)
  | Call (ticks, dest, xs) ->
      Call (ticks, dest, let_op_list xs)

and let_op_list = function
  | [] -> []
  | x :: xs -> let_op_one x :: let_op_list xs

let let_op_sing x = let_op_one x

(* Apply all optimizations: remove ticks, let_op, and bvl_handle.compile_any *)
let optimise split_seq cut_size (name, arity, exp) =
  (name, arity,
   Bvl_handle.compile_any split_seq cut_size arity
     (let_op_sing (remove_ticks_sing exp)))

(* Incremental compilation *)
let compile_inc limit split_seq cut_size _cs prog =
  let (cs', prog') = tick_compile_prog limit prog in
  (cs', List.map (optimise split_seq cut_size) prog')

(* Main compilation entry point *)
let compile_prog limit split_seq cut_size prog =
  compile_inc limit split_seq cut_size IntMap.empty prog
