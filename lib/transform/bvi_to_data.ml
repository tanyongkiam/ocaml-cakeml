(* bvi_to_data.ml - BVI to DataLang Transformation
   Translated from: compiler/backend/bvi_to_dataScript.sml

   Purpose: Transforms BVI (functional language) to DataLang (imperative language)

   Key changes:
   - Expressions become statements that update state
   - Explicit space management (MakeSpace operations)
   - Live variable tracking for GC
   - Tail call optimization

   Status: IN PROGRESS
   Completed: 2025-12-09
*)

open Common
open ClosLang  (* for op *)
open Bvi
open DataLang
open Data_space

(* iAssign - Create assignment statement with proper space and live variable tracking
   From bvi_to_dataScript.sml lines 70-85 *)
let iAssign n1 op vs live env =
  if DataLang.op_requires_names op then
    (* Operations that reset space need live variable annotations *)
    let xs = Some (list_to_num_set (vs @ live @ env)) in
    (* Normalize Greater/GreaterEq to Less/LessEq by reversing arguments *)
    if op = IntOp Greater then
      DataLang.Assign (n1, IntOp Less, List.rev vs, xs)
    else if op = IntOp GreaterEq then
      DataLang.Assign (n1, IntOp LessEq, List.rev vs, xs)
    else
      DataLang.Assign (n1, op, vs, xs)
  else
    (* Operations that allocate need MakeSpace before assignment *)
    let k = op_space_req op (List.length vs) in
    if k = 0 then
      DataLang.Assign (n1, op, vs, None)
    else
      DataLang.Seq (
        DataLang.MakeSpace (k, list_to_num_set (vs @ live @ env)),
        DataLang.Assign (n1, op, vs, None)
      )

(* Mutually recursive compilation functions *)
(* compile_sing - Compile single BVI expression to DataLang program
   compile_list - Compile list of BVI expressions

   From bvi_to_dataScript.sml lines 142-201

   Parameters:
   - n: next available variable number
   - env: environment mapping variable indices to actual variable numbers
   - tail: whether this is in tail position (can become Return)
   - live: currently live variables (for GC tracking)
   - expr/exprs: BVI expression(s) to compile

   Returns: (prog, result_var, next_var)
   - prog: DataLang program
   - result_var: variable number holding result (or list of vars for compile_list)
   - next_var: next available variable number
*)

let rec compile_sing n env tail live = function
  | Var v ->
      let var = any_el v env 0 in
      if tail then
        (DataLang.Return var, var, n + 1)
      else
        (DataLang.Skip, var, max n (var + 1))

  | If (x1, x2, x3) ->
      let (c1, v1, n1) = compile_sing n env false live x1 in
      let (c2, v2, n2) = compile_sing n1 env tail live x2 in
      let (c3, v3, n3) = compile_sing n2 env tail live x3 in
      if tail then
        (DataLang.Seq (c1, DataLang.If (v1, c2, c3)), n3, n3 + 1)
      else
        (DataLang.Seq (c1, DataLang.If (v1,
           DataLang.Seq (c2, DataLang.Move (n3, v2)),
           DataLang.Seq (c3, DataLang.Move (n3, v3)))), n3, n3 + 1)

  | Let (xs, x2) ->
      let (c1, vs, n1) = compile_list n env live xs in
      let (c2, v2, n2) = compile_sing n1 (vs @ env) tail live x2 in
      (DataLang.Seq (c1, c2), v2, n2)

  | Raise x1 ->
      let (c1, v1, n1) = compile_sing n env false live x1 in
      (DataLang.Seq (c1, DataLang.Raise v1), v1, n1)

  | Op (op, xs) ->
      let (c1, vs, n1) = compile_list n env live xs in
      let c2 = DataLang.Seq (c1, iAssign n1 op (List.rev vs) live env) in
      let prog = if tail then DataLang.Seq (c2, DataLang.Return n1) else c2 in
      (prog, n1, n1 + 1)

  | Tick x1 ->
      let (c1, v1, n1) = compile_sing n env tail live x1 in
      (DataLang.Seq (DataLang.Tick, c1), v1, n1)

  | Force (loc, v) ->
      let var = any_el v env 0 in
      let ret = if tail then None
                else Some (n, list_to_num_set (live @ env)) in
      (DataLang.Force (ret, loc, var), n, max (n + 1) (var + 1))

  | Call (ticks, dest, xs, None) ->
      let (c1, vs, n1) = compile_list n env live xs in
      let ret = if tail then None
                else Some (n1, list_to_num_set (live @ env)) in
      (DataLang.Seq (c1, mk_ticks ticks (DataLang.Call (ret, dest, vs, None))),
       n1, n1 + 1)

  | Call (ticks, dest, xs, Some handler) ->
      let (c1, vs, n1) = compile_list n env live xs in
      let (c2, v, n2) = compile_sing (n1 + 1) (n1 :: env) false live handler in
      let ret = Some (n2, list_to_num_set (live @ env)) in
      let c3 = if tail then DataLang.Return n2 else DataLang.Skip in
      (DataLang.Seq (c1, mk_ticks ticks
         (DataLang.Seq (DataLang.Call (ret, dest, vs,
            Some (n1, DataLang.Seq (c2, DataLang.Move (n2, v)))), c3))),
       n2, n2 + 1)

and compile_list n env live = function
  | [] -> (DataLang.Skip, [], n)
  | [x] ->
      let (c1, v1, n1) = compile_sing n env false live x in
      (c1, [v1], n1)
  | x :: xs ->
      let (c1, v1, n1) = compile_sing n env false live x in
      let (c2, vs, n2) = compile_list n1 env (v1 :: live) xs in
      (DataLang.Seq (c1, c2), v1 :: vs, n2)

(* optimise - Apply data optimizations
   From bvi_to_dataScript.sml lines 266-268 *)
let optimise prog =
  let (prog', _) = Data_live.compile prog IntSet.empty in
  let prog'' = Data_simp.simp prog' DataLang.Skip in
  Data_space.compile prog''

(* compile_exp - Compile single BVI expression (top-level)
   From bvi_to_dataScript.sml lines 273-276 *)
let compile_exp arg_count exp =
  let (prog, _, _) = compile_sing arg_count (count_list arg_count) true [] exp in
  optimise prog

(* compile_part - Compile single function
   From bvi_to_dataScript.sml lines 278-281 *)
let compile_part (name, arg_count, exp) =
  (name, arg_count, compile_exp arg_count exp)

(* compile_prog - Compile entire program
   From bvi_to_dataScript.sml lines 283-285 *)
let compile_prog prog =
  List.map compile_part prog
