(* Flat Elim - Dead code elimination for flatLang
   Translated from: compiler/backend/flat_elimScript.sml

   Analyses code to give a next-step function as a num_set num_map.
   Closes this next-step function to give a set of reachable globals.
   Removes unreachable globals from the code.
*)

open FlatLang

module IntSet = Set.Make(Int)
module IntMap = Map.Make(Int)

(* ============================================================================
   ANALYSIS FUNCTIONS
   ============================================================================ *)

(* is_hidden exp = true means there is no direct execution of GlobalVarLookup *)
let rec is_hidden = function
  | Raise (_, e) -> is_hidden e
  | Handle (_, _, _) -> false  (* exception handler *)
  | Lit (_, _) -> true  (* literal *)
  | Con (_, _, es) -> List.for_all is_hidden es  (* constructor *)
  | Var_local (_, _) -> true  (* local var *)
  | Fun (_, _, _) -> true  (* function abstraction *)
  | App (_, Opapp, _) -> false  (* function application *)
  | App (_, GlobalVarInit _, [e]) -> is_hidden e  (* GlobalVarInit *)
  | App (_, GlobalVarLookup _, [_]) -> false  (* GlobalVarLookup *)
  | If (_, e1, e2, e3) -> is_hidden e1 && is_hidden e2 && is_hidden e3
  | Mat (_, e1, [(_, e2)]) -> is_hidden e1 && is_hidden e2  (* SINGLE pattern match *)
  | Let (_, _, e1, e2) -> is_hidden e1 && is_hidden e2
  | Letrec (_, _, e) -> is_hidden e
  | _ -> false

(* Check if pattern is total (always matches) *)
let rec total_pat = function
  | Pany -> true
  | Pvar _ -> true
  | Pcon (None, xs) -> List.for_all total_pat xs
  | Pas (p, _) -> total_pat p
  | _ -> false

(* Check if expression is pure (does not make visible changes other than writing to globals) *)
let rec is_pure = function
  | Handle (_, e, _) -> is_pure e
  | Lit (_, _) -> true
  | Con (_, _, es) -> List.for_all is_pure es
  | Var_local (_, _) -> true
  | Fun (_, _, _) -> true
  | App (_, GlobalVarInit _, es) -> List.for_all is_pure es
  | If (_, e1, e2, e3) -> is_pure e1 && is_pure e2 && is_pure e3
  | Mat (_, e1, pes) ->
      is_pure e1 &&
      List.for_all (fun (_, e) -> is_pure e) pes &&
      List.exists (fun (p, _) -> total_pat p) pes
  | Let (_, _, e1, e2) -> is_pure e1 && is_pure e2
  | Letrec (_, _, e) -> is_pure e
  | _ -> false

(* Check if expression has Eval operation *)
let rec has_eval = function
  | App (_, Eval, _) -> true
  | App (_, _, es) -> has_eval_list es
  | Mat (_, e, pes) -> has_eval e || has_eval_pats pes
  | Letrec (_, funs, e) -> has_eval e || has_eval_funs funs
  | Raise (_, e) -> has_eval e
  | Handle (_, e, pes) -> has_eval e || has_eval_pats pes
  | Con (_, _, es) -> has_eval_list es
  | Fun (_, _, e) -> has_eval e
  | If (_, e1, e2, e3) -> has_eval e1 || has_eval e2 || has_eval e3
  | Let (_, _, e1, e2) -> has_eval e1 || has_eval e2
  | _ -> false

and has_eval_list = function
  | [] -> false
  | e :: es -> has_eval e || has_eval_list es

and has_eval_pats = function
  | [] -> false
  | (_, e) :: pes -> has_eval e || has_eval_pats pes

and has_eval_funs = function
  | [] -> false
  | (_, _, e) :: fs -> has_eval e || has_eval_funs fs

(* Extract global variable number from GlobalVarInit *)
let dest_global_var_init = function
  | GlobalVarInit n -> Some n
  | _ -> None

(* Extract global variable number from GlobalVarLookup *)
let dest_global_var_lookup = function
  | GlobalVarLookup n -> Some n
  | _ -> None

(* Find all GlobalVarInit locations in expression *)
let rec find_loc = function
  | Raise (_, er) -> find_loc er
  | Handle (_, eh, p_es) ->
      IntSet.union (find_loc eh) (find_loc_list (List.map snd p_es))
  | Lit (_, _) -> IntSet.empty
  | Con (_, _, es) -> find_loc_list es
  | Var_local (_, _) -> IntSet.empty
  | Fun (_, _, ef) -> find_loc ef
  | App (_, op, es) ->
      (match dest_global_var_init op with
       | Some n -> IntSet.add n (find_loc_list es)
       | None -> find_loc_list es)
  | If (_, ei1, ei2, ei3) ->
      IntSet.union (find_loc ei1) (IntSet.union (find_loc ei2) (find_loc ei3))
  | Mat (_, em, p_es) ->
      IntSet.union (find_loc em) (find_loc_list (List.map snd p_es))
  | Let (_, _, el1, el2) -> IntSet.union (find_loc el1) (find_loc el2)
  | Letrec (_, vv_es, elr1) ->
      IntSet.union (find_loc_list (List.map (fun (_, _, e) -> e) vv_es)) (find_loc elr1)

and find_loc_list = function
  | [] -> IntSet.empty
  | e :: es -> IntSet.union (find_loc e) (find_loc_list es)

(* Find all GlobalVarLookup locations in expression *)
let rec find_lookups = function
  | Raise (_, er) -> find_lookups er
  | Handle (_, eh, p_es) ->
      IntSet.union (find_lookups eh) (find_lookups_list (List.map snd p_es))
  | Lit (_, _) -> IntSet.empty
  | Con (_, _, es) -> find_lookups_list es
  | Var_local (_, _) -> IntSet.empty
  | Fun (_, _, ef) -> find_lookups ef
  | App (_, op, es) ->
      (match dest_global_var_lookup op with
       | Some n -> IntSet.add n (find_lookups_list es)
       | None -> find_lookups_list es)
  | If (_, ei1, ei2, ei3) ->
      IntSet.union (find_lookups ei1)
        (IntSet.union (find_lookups ei2) (find_lookups ei3))
  | Mat (_, em, p_es) ->
      IntSet.union (find_lookups em) (find_lookups_list (List.map snd p_es))
  | Let (_, _, el1, el2) ->
      IntSet.union (find_lookups el1) (find_lookups el2)
  | Letrec (_, vv_es, elr1) ->
      IntSet.union (find_lookups_list (List.map (fun (_, _, e) -> e) vv_es)) (find_lookups elr1)

and find_lookups_list = function
  | [] -> IntSet.empty
  | e :: es -> IntSet.union (find_lookups e) (find_lookups_list es)

(* Helper: map a function over a set to create a map *)
let map_set (f : int -> 'a) (s : IntSet.t) : 'a IntMap.t =
  IntSet.fold (fun k acc -> IntMap.add k (f k) acc) s IntMap.empty

(* Analyse expression to find reachable set and transition map *)
let analyse_exp e =
  let locs = find_loc e in
  let lookups = find_lookups e in
  if is_pure e then
    if is_hidden e then
      (IntSet.empty, map_set (fun _ -> lookups) locs)
    else
      (locs, map_set (fun _ -> lookups) locs)
  else
    let all_locs = IntSet.union locs lookups in
    (all_locs, map_set (fun _ -> IntSet.empty) all_locs)

(* Union two code analysis results *)
let code_analysis_union (r1, t1) (r2, t2) =
  let union_map = IntMap.merge
    (fun _k v1 v2 ->
      match v1, v2 with
      | Some s1, Some s2 -> Some (IntSet.union s1 s2)
      | Some s, None | None, Some s -> Some s
      | None, None -> None)
    t1 t2
  in
  (IntSet.union r1 r2, union_map)

(* Analyse list of declarations *)
let rec analyse_code = function
  | [] -> (IntSet.empty, IntMap.empty)
  | Dlet e :: cs ->
      code_analysis_union (analyse_exp e) (analyse_code cs)
  | _ :: cs -> analyse_code cs

(* ============================================================================
   REMOVAL FUNCTIONS
   ============================================================================ *)

(* Closure operation on spt (set of reachable nodes from transition map) *)
let closure_spt (roots : IntSet.t) (trans : IntSet.t IntMap.t) : IntSet.t =
  let rec loop visited frontier =
    if IntSet.is_empty frontier then
      visited
    else
      let new_visited = IntSet.union visited frontier in
      (* Get all successors of frontier *)
      let new_frontier =
        IntSet.fold
          (fun node acc ->
            match IntMap.find_opt node trans with
            | None -> acc
            | Some succs ->
                (* Add successors that haven't been visited *)
                IntSet.union acc (IntSet.diff succs new_visited))
          frontier
          IntSet.empty
      in
      loop new_visited new_frontier
  in
  loop IntSet.empty roots

(* Decide whether to keep a declaration *)
let keep reachable = function
  | Dlet e ->
      (* If none of the global variables that e may assign to are reachable,
         then e is candidate for removal UNLESS e is not pure (has side-effects) *)
      let locs = find_loc e in
      let inter = IntSet.inter locs reachable in
      if IntSet.is_empty inter then not (is_pure e) else true
  | _ -> true  (* Not a Dlet (Dtype/Dexn), so keep *)

(* Remove unreachable code *)
let remove_unreachable reachable l =
  List.filter (keep reachable) l

(* Check if declaration has Eval *)
let has_eval_dec = function
  | Dlet e -> has_eval e
  | _ -> false

(* Main entry point: remove unreachable code from program *)
let remove_flat_prog code =
  (* If any declaration has Eval, don't eliminate anything *)
  if List.exists has_eval_dec code then
    code
  else
    let (r, t) = analyse_code code in
    let reachable = closure_spt r t in
    remove_unreachable reachable code
