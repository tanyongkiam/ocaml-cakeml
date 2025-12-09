(* bvl_const.ml - BVL constant folding and simplification
   Translated from: compiler/backend/bvl_constScript.sml

   Purpose: Propagates simple and cheap-to-compute context-free expressions
   from Let bindings. Also performs constant folding with SmartOp.

   The most significant impact is removing each Var in a Let and replacing
   with constants, then substituting all occurrences with lookup to original.

   Status: COMPLETE - Full translation from HOL4
   Completed: 2025-12-09
*)

open Bvl

(* dest_simple - Extract integer constant from simple expression

   From bvl_constScript.sml lines 22-25

   Returns Some i if expression is Op (ClosLang.IntOp (Const i)) []
   Otherwise returns None
*)
let dest_simple = function
  | Op (ClosLang.IntOp (ClosLang.Const i), []) -> Some i
  | _ -> None

(* case_op_const - Pattern match on binary op with constant

   From bvl_constScript.sml lines 38-43

   Matches: Op op [x1; Op (ClosLang.IntOp (Const n2)) []]
   Returns: Some (op, x1, n2)
*)
let case_op_const = function
  | Op (op, [x1; Op (ClosLang.IntOp (Const n2), [])]) -> Some (op, x1, n2)
  | _ -> None

(* SmartOp_flip - Flip commutative operations to normalized form

   From bvl_constScript.sml lines 56-64

   If first argument is a constant and operation is commutative,
   flip the arguments. Also converts ClosLang.Sub to ClosLang.Add with negated constant.
*)
let smart_op_flip op x1 x2 =
  match dest_simple x1 with
  | Some i ->
      if List.mem op [ClosLang.IntOp ClosLang.Add; ClosLang.IntOp ClosLang.Mult] then
        (op, x2, x1)
      else if op = ClosLang.IntOp ClosLang.Sub then
        (ClosLang.IntOp ClosLang.Add, x2, Op (ClosLang.IntOp (Const (-i)), []))
      else
        (op, x1, x2)
  | None -> (op, x1, x2)

(* SmartOp2 - ClosLang.Constant folding for binary operations

   From bvl_constScript.sml lines 80-191

   This is the main constant folding engine. It handles:
   - ClosLang.Add: constant folding, associativity, identity (0)
   - ClosLang.Sub: constant folding, conversion to ClosLang.Add
   - ClosLang.Mult: constant folding, identity (1), negation (-1)
   - ClosLang.Div/Mod: constant folding (avoiding division by zero)
   - Comparisons: constant folding to Bool
   - ClosLang.Equal: constant folding, conversion to ClosLang.EqualConst
   - ClosLang.El: constant folding to ClosLang.ElemAt
*)
let smart_op2 (op, x1, x2) =
  (* Helper: make ClosLang.Add with constant *)
  let mk_add_const x1 c2 =
    if c2 = 0 then x1
    else Op (ClosLang.IntOp ClosLang.Add, [x1; Op (ClosLang.IntOp (Const c2), [])])
  in

  (* Helper: make ClosLang.Sub (for ClosLang.Mult by -1) *)
  let mk_sub x1 x2 =
    Op (ClosLang.IntOp ClosLang.Sub, [x1; x2])
  in

  (* ClosLang.Add constant folding *)
  let mk_add x1 x2 =
    let default = Op (ClosLang.IntOp ClosLang.Add, [x1; x2]) in
    match dest_simple x2 with
    | Some n2 ->
        (match case_op_const x1 with
         | Some (op', x11, n12) ->
             if op' = ClosLang.IntOp ClosLang.Add then
               mk_add_const x11 (n2 + n12)
             else if op' = ClosLang.IntOp ClosLang.Sub then
               Op (ClosLang.IntOp ClosLang.Sub, [x11; Op (ClosLang.IntOp (Const (n2 + n12)), [])])
             else
               default
         | None ->
             (match dest_simple x1 with
              | Some n1 -> Op (ClosLang.IntOp (Const (n2 + n1)), [])
              | None -> mk_add_const x1 n2))
    | None ->
        (match (case_op_const x1, case_op_const x2) with
         | (Some (op1, x11, n12), Some (op2, x21, n22)) ->
             if op1 = ClosLang.IntOp ClosLang.Add && op2 = ClosLang.IntOp ClosLang.Add then
               mk_add_const (Op (ClosLang.IntOp ClosLang.Add, [x11; x21])) (n22 + n12)
             else if op1 = ClosLang.IntOp ClosLang.Add && op2 = ClosLang.IntOp ClosLang.Sub then
               Op (ClosLang.IntOp ClosLang.Sub, [Op (ClosLang.IntOp ClosLang.Sub, [x11; x21]);
                               Op (ClosLang.IntOp (Const (n22 + n12)), [])])
             else if op1 = ClosLang.IntOp ClosLang.Sub && op2 = ClosLang.IntOp ClosLang.Add then
               mk_add_const (Op (ClosLang.IntOp ClosLang.Sub, [x11; x21])) (n22 + n12)
             else
               default
         | _ -> default)
  in

  (* ClosLang.Sub constant folding *)
  let mk_sub_fold x1 x2 =
    let default = Op (ClosLang.IntOp ClosLang.Sub, [x1; x2]) in
    match dest_simple x2 with
    | Some n2 ->
        (match case_op_const x1 with
         | Some (op', x11, n12) ->
             if op' = ClosLang.IntOp ClosLang.Add then
               Op (ClosLang.IntOp ClosLang.Sub, [x11; Op (ClosLang.IntOp (Const (n2 - n12)), [])])
             else if op' = ClosLang.IntOp ClosLang.Sub then
               mk_add_const x11 (n2 - n12)
             else
               default
         | None ->
             (match dest_simple x1 with
              | Some n1 -> Op (ClosLang.IntOp (Const (n2 - n1)), [])
              | None -> default))
    | None ->
        (match (case_op_const x1, case_op_const x2) with
         | (Some (op1, x11, n12), Some (op2, x21, n22)) ->
             if op1 = ClosLang.IntOp ClosLang.Add && op2 = ClosLang.IntOp ClosLang.Add then
               Op (ClosLang.IntOp ClosLang.Add, [Op (ClosLang.IntOp ClosLang.Sub, [x11; x21]);
                               Op (ClosLang.IntOp (Const (n22 - n12)), [])])
             else if op1 = ClosLang.IntOp ClosLang.Add && op2 = ClosLang.IntOp ClosLang.Sub then
               Op (ClosLang.IntOp ClosLang.Sub, [Op (ClosLang.IntOp ClosLang.Add, [x11; x21]);
                               Op (ClosLang.IntOp (Const (n22 - n12)), [])])
             else if op1 = ClosLang.IntOp ClosLang.Sub && op2 = ClosLang.IntOp ClosLang.Add then
               mk_add_const (Op (ClosLang.IntOp ClosLang.Add, [x11; x21])) (n22 - n12)
             else
               default
         | _ -> default)
  in

  (* ClosLang.Mult constant folding *)
  let mk_mul x1 x2 =
    let default = Op (ClosLang.IntOp ClosLang.Mult, [x1; x2]) in
    match dest_simple x2 with
    | Some n2 ->
        (match case_op_const x1 with
         | Some (op', x11, n12) ->
             if op' = ClosLang.IntOp ClosLang.Mult then
               Op (ClosLang.IntOp ClosLang.Mult, [x11; Op (ClosLang.IntOp (Const (n2 * n12)), [])])
             else
               default
         | None ->
             (match dest_simple x1 with
              | Some n1 -> Op (ClosLang.IntOp (Const (n2 * n1)), [])
              | None ->
                  if n2 = 1 then x1
                  else if n2 = -1 then mk_sub x1 (Op (ClosLang.IntOp (Const 0), []))
                  else default))
    | None ->
        (match (case_op_const x1, case_op_const x2) with
         | (Some (op1, x11, n12), Some (op2, x21, n22)) ->
             if op1 = ClosLang.IntOp ClosLang.Mult && op2 = ClosLang.IntOp ClosLang.Mult then
               Op (ClosLang.IntOp ClosLang.Mult, [Op (ClosLang.IntOp (Const (n22 * n12)), []);
                                Op (ClosLang.IntOp ClosLang.Mult, [x11; x21])])
             else
               default
         | _ -> default)
  in

  (* Main dispatch *)
  let default = Op (op, [x1; x2]) in
  if op = ClosLang.IntOp ClosLang.Add then
    mk_add x1 x2
  else if op = ClosLang.IntOp ClosLang.Sub then
    mk_sub_fold x1 x2
  else if op = ClosLang.IntOp ClosLang.Mult then
    mk_mul x1 x2
  else if List.mem op [ClosLang.IntOp ClosLang.Div; ClosLang.IntOp ClosLang.Mod; ClosLang.IntOp ClosLang.Less; ClosLang.IntOp ClosLang.LessEq;
                       ClosLang.IntOp ClosLang.Greater; ClosLang.IntOp ClosLang.GreaterEq] then
    (match (dest_simple x1, dest_simple x2) with
     | (Some n1, Some n2) ->
         (match op with
          | ClosLang.IntOp ClosLang.Div -> if n1 = 0 then default else Op (ClosLang.IntOp (Const (n2 / n1)), [])
          | ClosLang.IntOp ClosLang.Mod -> if n1 = 0 then default else Op (ClosLang.IntOp (Const (n2 mod n1)), [])
          | ClosLang.IntOp ClosLang.Less -> bool_ (n2 < n1)
          | ClosLang.IntOp ClosLang.LessEq -> bool_ (n2 <= n1)
          | ClosLang.IntOp ClosLang.Greater -> bool_ (n2 > n1)
          | ClosLang.IntOp ClosLang.GreaterEq -> bool_ (n2 >= n1)
          | _ -> default)
     | _ -> default)
  else if op = ClosLang.BlockOp ClosLang.Equal then
    (match (dest_simple x1, dest_simple x2) with
     | (Some i, Some j) -> bool_ (j = i)
     | (Some i, _) -> Op (ClosLang.BlockOp (EqualConst (Int i)), [x2])
     | (_, Some i) -> Op (ClosLang.BlockOp (EqualConst (Int i)), [x1])
     | _ -> default)
  else if op = ClosLang.MemOp ClosLang.El then
    (match dest_simple x1 with
     | Some i -> if i < 0 then default else Op (ClosLang.BlockOp (ElemAt i), [x2])
     | _ -> default)
  else
    default

(* dest_EqualInt - Extract integer from ClosLang.EqualConst operation

   From bvl_constScript.sml lines 208-211
*)
let dest_equal_int = function
  | ClosLang.BlockOp (EqualConst (Int i)) -> Some i
  | _ -> None

(* SmartOp1 - Smart unary operation

   From bvl_constScript.sml lines 222-230

   Folds ClosLang.EqualConst with constant argument.
*)
let smart_op1 op x =
  match dest_equal_int op with
  | None -> Op (op, [x])
  | Some i ->
      (match dest_simple x with
       | None -> Op (op, [x])
       | Some j -> bool_ (j = i))

(* SmartOp - Main smart operation dispatcher

   From bvl_constScript.sml lines 233-239

   Dispatches to SmartOp1 for unary, SmartOp2 for binary.
*)
let smart_op op xs =
  match xs with
  | [x1; x2] -> smart_op2 (smart_op_flip op x1 x2)
  | [x] -> smart_op1 op x
  | _ -> Op (op, xs)

(* extract - Extract simple expressions for Let propagation

   From bvl_constScript.sml lines 253-259

   Extracts:
   - Var n → Var (n + length ys + 1) with adjusted index
   - ClosLang.Const i → ClosLang.Const i (propagate constant)
   - ClosLang.Cons t [] → ClosLang.Cons t [] (empty constructor)
   - Everything else → None
*)
let extract exp ys =
  match exp with
  | Var n -> Some (Var (n + List.length ys + 1))
  | Op (ClosLang.IntOp (Const i), _) -> Some (Op (ClosLang.IntOp (Const i), []))
  | Op (ClosLang.BlockOp (Cons t), xs) ->
      if xs = [] then Some (Op (ClosLang.BlockOp (Cons t), [])) else None
  | _ -> None

(* extract_list - Map extract over list

   From bvl_constScript.sml lines 274-277
*)
let rec extract_list = function
  | [] -> []
  | x :: xs -> extract x xs :: extract_list xs

(* delete_var - Replace Var with constant 0

   From bvl_constScript.sml lines 279-282

   Used to mark variables that have been extracted/propagated.
*)
let delete_var = function
  | Var _ -> Op (ClosLang.IntOp (Const 0), [])
  | x -> x

(* compile_sing and compile_list - Mutually recursive compilation

   From bvl_constScript.sml lines 331-365

   Main compilation functions that:
   - Propagate simple expressions through environment
   - Apply constant folding via SmartOp
   - ClosLang.Constant-fold If expressions
   - Handle Let bindings with extraction
*)
let rec compile_sing env = function
  | Var v ->
      (match List.nth_opt env v with
       | None -> Var v
       | Some None -> Var v
       | Some (Some (Var i)) -> Var (v + i)
       | Some (Some x) -> x)

  | If (x1, x2, x3) ->
      let y1 = compile_sing env x1 in
      let y2 = compile_sing env x2 in
      let y3 = compile_sing env x3 in
      if y1 = bool_ true then y2
      else if y1 = bool_ false then y3
      else If (y1, y2, y3)

  | Let (xs, x2) ->
      let ys = compile_list env xs in
      Let (List.map delete_var ys,
           compile_sing (extract_list ys @ env) x2)

  | Handle (x1, x2) ->
      Handle (compile_sing env x1, compile_sing (None :: env) x2)

  | Raise x1 ->
      Raise (compile_sing env x1)

  | Op (op, xs) ->
      smart_op op (compile_list env xs)

  | Tick x ->
      Tick (compile_sing env x)

  | Force (loc, v) ->
      (match List.nth_opt env v with
       | None -> Force (loc, v)
       | Some None -> Force (loc, v)
       | Some (Some (Var i)) -> Force (loc, v + i)
       | Some (Some _) -> Force (loc, v))

  | Call (t, dest, xs) ->
      Call (t, dest, compile_list env xs)

and compile_list env = function
  | [] -> []
  | x :: xs -> compile_sing env x :: compile_list env xs

(* compile_exp - Entry point

   From bvl_constScript.sml lines 391-394

   Compiles a single expression with empty environment.
*)
let compile_exp x =
  match compile_list [] [x] with
  | y :: _ -> y
  | [] -> Var 0  (* impossible *)
