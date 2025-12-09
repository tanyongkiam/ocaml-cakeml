(* Flat Pattern - Pattern matching compiler for flatLang
   Translated from: compiler/backend/flat_patternScript.sml

   NOTE: This is a SIMPLIFIED version for now. Full pattern compilation
   with decision trees will be added later. This stub allows source_to_flat
   to compile.
*)

open Common
open FlatLang

(* Configuration for pattern matching *)
type config = {
  pat_heuristic : int;  (* Pattern compilation heuristic *)
}

(* Initialize configuration *)
let init_config ph = { pat_heuristic = ph }

(* Sum of character ordinates in a string *)
let rec sum_string_ords i str =
  if i < String.length str then
    (Char.code str.[i] - 35) + sum_string_ords (i + 1) str
  else
    0

(* Decode a name to a number *)
let dec_name_to_num name =
  if String.length name < 2 then 0
  else if name.[0] = '.' && name.[1] = '.' then
    sum_string_ords 2 name
  else 0

(* Encode a number to a name *)
let rec enc_num_to_name i xs =
  if i < 90 then
    '.' :: '.' :: Char.chr (i + 35) :: xs
  else
    enc_num_to_name (i - 90) (Char.chr 125 :: xs)

let enc_num_to_name_str i =
  String.concat "" (List.map (String.make 1) (enc_num_to_name i []))

(* Maximum dec_name in a list *)
let rec max_dec_name = function
  | [] -> 0
  | nm :: nms -> max (dec_name_to_num nm) (max_dec_name nms)

(* Check if operation sets globals *)
let op_sets_globals = function
  | GlobalVarInit _ -> true
  | _ -> false

(* Compile pattern bindings - SIMPLIFIED version
   Full version would handle all pattern cases properly *)
let compile_pat_bindings _t _i _bindings exp =
  (* TODO: Implement full pattern binding compilation *)
  (IntMap.empty, exp)

(* Compile expression - tracks max name index and sets_globals flag
   Returns: (max_index, sets_globals, compiled_exp) *)
let rec compile_exp cfg exp =
  match exp with
  | Var_local (t, vid) ->
      (dec_name_to_num vid, false, Var_local (t, vid))

  | Raise (t, x) ->
      let (i, sg, y) = compile_exp cfg x in
      (i, sg, Raise (t, y))

  | Handle (t, x, ps) ->
      let (i, sgx, y) = compile_exp cfg x in
      let (j, sgp, _ps2) = compile_match cfg ps in
      let k = max i j + 2 in
      let nm = enc_num_to_name_str k in
      let _v = Var_local (t, nm) in
      let r = Raise (t, Var_local (t, nm)) in
      (* Simplified: should use compile_pats for decision tree *)
      let exp' = Handle (t, y, [(Pvar nm, r)]) in
      (k, sgx || sgp, exp')

  | Con (t, ts, xs) ->
      let (i, sg, ys) = compile_exps cfg (List.rev xs) in
      (i, sg, Con (t, ts, List.rev ys))

  | Fun (f, v, x) ->
      let (i, sg, y) = compile_exp cfg x in
      (i, sg, Fun (f, v, y))

  | App (t, op, xs) ->
      let (i, sg, ys) = compile_exps cfg (List.rev xs) in
      (i, sg || op_sets_globals op, App (t, op, List.rev ys))

  | Mat (t, x, ps) ->
      let (i, sgx, y) = compile_exp cfg x in
      let (j, sgp, _ps2) = compile_match cfg ps in
      let k = max i j + 2 in
      let nm = enc_num_to_name_str k in
      let _v = Var_local (t, nm) in
      let r = Raise (t, Con (t, Some (bind_tag, None), [])) in
      (* Simplified: should use compile_pats *)
      let exp' = Let (t, Some nm, y, r) in
      (k, sgx || sgp, exp')

  | Let (t, v, x1, x2) ->
      let (i, sg1, y1) = compile_exp cfg x1 in
      let (j, sg2, y2) = compile_exp cfg x2 in
      let k = match v with None -> 0 | Some vid -> dec_name_to_num vid in
      (max i (max j k), sg1 || sg2, Let (t, v, y1, y2))

  | Letrec (t, fs, x) ->
      let ys = List.map (fun (a, b, c) -> (a, b, compile_exp cfg c)) fs in
      let (i, sgx, y) = compile_exp cfg x in
      let j = List.fold_left max 0 (List.map (fun (_, _, (j, _, _)) -> j) ys) in
      let sgfs = List.exists (fun (_, _, (_, sg, _)) -> sg) ys in
      let fs2 = List.map (fun (a, b, (_, _, exp)) -> (a, b, exp)) ys in
      (max i j, sgfs || sgx, Letrec (t, fs2, y))

  | If (t, x1, x2, x3) ->
      let (i, sg1, y1) = compile_exp cfg x1 in
      let (j, sg2, y2) = compile_exp cfg x2 in
      let (k, sg3, y3) = compile_exp cfg x3 in
      (max i (max j k), sg1 || sg2 || sg3, smart_if t y1 y2 y3)

  | _ ->
      (0, false, exp)

and compile_exps cfg exps =
  match exps with
  | [] -> (0, false, [])
  | x :: xs ->
      let (i, sgx, y) = compile_exp cfg x in
      let (j, sgy, ys) = compile_exps cfg xs in
      (max i j, sgx || sgy, y :: ys)

and compile_match cfg matches =
  match matches with
  | [] -> (0, false, [])
  | (p, x) :: ps ->
      let (i, sgx, y) = compile_exp cfg x in
      let j = max_dec_name (pat_bindings p []) in
      let (k, sgp, ps2) = compile_match cfg ps in
      (max i (max j k), sgx || sgp, (p, y) :: ps2)

(* Compile a declaration *)
let compile_dec cfg = function
  | Dlet exp ->
      let (_, _, exp') = compile_exp cfg exp in
      Dlet exp'
  | Dtype (tid, amap) -> Dtype (tid, amap)
  | Dexn (n, n') -> Dexn (n, n')
