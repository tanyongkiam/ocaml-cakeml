(* BVI Let Optimization
   Translated from: compiler/backend/bvi_letScript.sml

   This optimization propagates variable lookups in Let bindings and moves
   expressions into tail-position when possible.

   Key transformations:
   1. Let [... ; Var ... ; ...] ... → replaces Var with constants and propagates
   2. let val x = foo ...; val y = bar x in y end → let val x = foo ... in bar x end
*)

open Bvi

(* List lookup - returns Some value at index or None if out of bounds *)
let llookup lst idx =
  if idx < 0 || idx >= List.length lst then None
  else Some (List.nth lst idx)

(* Extract variable index from Var expression
   For Var n, returns n + LENGTH ys + 1
   For other expressions, returns 0 *)
let extract exp ys =
  match exp with
  | Var n -> n + List.length ys + 1
  | _ -> 0

(* Extract list of variable indices *)
let rec extract_list = function
  | [] -> []
  | x :: xs -> extract x xs :: extract_list xs

(* Delete variable - replace Var with constant 0, keep others *)
let delete_var = function
  | Var _ -> Op (ClosLang.IntOp (ClosLang.Const 0), [])
  | x -> x

(* Main compilation function - mutually recursive with compile_sing *)
let rec compile_sing env d = function
  | Var v ->
      (match llookup env v with
       | Some n -> Var (v + n)
       | None -> Var (v + d))

  | If (x1, x2, x3) ->
      If (compile_sing env d x1,
          compile_sing env d x2,
          compile_sing env d x3)

  | Let (xs, x2) ->
      let l = List.length xs in
      if l = 0 then
        compile_sing env d x2
      else
        let k = l - 1 in
        if x2 = Var k then
          (* Move the last exp into tail-position if the body is Var k *)
          let butlast = List.filteri (fun i _ -> i < k) xs in
          let last_exp = List.nth xs k in
          let ys = compile_list env d butlast in
          let new_env = List.map (fun x -> x + k) env in
          Let (ys, compile_sing new_env (d + k) last_exp)
        else
          let ys = compile_list env d xs in
          let new_env = extract_list ys @ env in
          Let (List.map delete_var ys,
               compile_sing new_env d x2)

  | Raise x1 ->
      Raise (compile_sing env d x1)

  | Op (op, xs) ->
      Op (op, compile_list env d xs)

  | Tick x ->
      Tick (compile_sing env d x)

  | Force (loc, v) ->
      (match llookup env v with
       | Some n -> Force (loc, v + n)
       | None -> Force (loc, v + d))

  | Call (t, dest, xs, h) ->
      Call (t, dest, compile_list env d xs,
            match h with
            | None -> None
            | Some e -> Some (compile_sing (0 :: env) d e))

and compile_list env d = function
  | [] -> []
  | x :: xs -> compile_sing env d x :: compile_list env d xs

(* Compile a list of expressions (wrapper for original interface) *)
let rec compile env d = function
  | [] -> []
  | [x] -> [compile_sing env d x]
  | x :: xs -> compile env d [x] @ compile env d xs

(* Top-level compilation entry point *)
let compile_exp x =
  match compile [] 0 [x] with
  | y :: _ -> y
  | [] -> Var 0  (* impossible case *)
