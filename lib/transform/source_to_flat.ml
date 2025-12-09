(* source_to_flat.ml - Translate CakeML source to flatLang
   Translated from: compiler/backend/source_to_flatScript.sml

   This is the compiler phase that translates the CakeML source language into
   flatLang. The translator keeps two mappings: one for module paths to indices
   into the global environment, and another for module paths to constructor IDs.
   All variable references are replaced with global references to the genv index
   if they are in the mappings.
*)

(* Import modules from libraries *)
open Common     (* tra, IntMap, lit, etc. *)
open Ast        (* Source AST types *)
open Namespace  (* Namespace functions and types *)
open FlatLang   (* FlatLang types and functions *)

(* ========== Types ========== *)

(* Use type_group_id from FlatLang *)
type type_group_id = FlatLang.type_group_id
type ctor_id = FlatLang.ctor_id

(* Variable names can be either global (by index) or local (by name) *)
type var_name =
  | Glob of tra * int
  | Local of tra * string

(* Environment tracks constructors and variables via namespaces *)
type environment = {
  c : (mod_n, con_n, ctor_id * type_group_id) namespace;
  v : (mod_n, var_n, var_name) namespace;
}

(* Environment generation store for incremental compilation *)
type environment_generation_store = {
  next : int;
  generation : int;
  envs : environment IntMap.t;
}

(* Environment store for multiple generations *)
type environment_store = {
  next : int;
  env_gens : (environment IntMap.t) IntMap.t;
}

(* Indices for variables, types, and exceptions *)
type next_indices = {
  vidx : int;
  tidx : int;
  eidx : int;
}

(* Overall configuration *)
type config = {
  next : next_indices;
  mod_env : environment;
  pattern_cfg : Flat_pattern.config;
  envs : environment_store;
}

(* ========== Basic Compilation Functions ========== *)

(* Compile variable reference to flatLang *)
let compile_var t = function
  | Glob (_, i) -> App (t, GlobalVarLookup i, [])
  | Local (_, s) -> Var_local (t, s)

(* Compile pattern from source to flatLang *)
let rec compile_pat env = function
  | Ast.Pvar v -> Pvar v
  | Ast.Pany -> Pany
  | Ast.Plit l -> Plit l
  | Ast.Pcon (id, ps) ->
      let tag_opt = match id with
        | None -> None
        | Some id' ->
            match ns_lookup env.c id' with
            | None -> None
            | Some x -> Some x
      in
      Pcon (tag_opt, List.map (compile_pat env) ps)
  | Ast.Pref p -> Pref (compile_pat env p)
  | Ast.Pas (p, i) -> Pas (compile_pat env p, i)
  | Ast.Ptannot (p, _) -> compile_pat env p

(* Create pattern tuple bindings for pattern variables *)
let pat_tups t vars =
  let rec aux idx = function
    | [] -> []
    | x::xs ->
        let len = List.length xs in
        let t' = mk_cons t (len + 1) in
        (x, Local (t', x)) :: aux (idx + 1) xs
  in
  aux 0 vars

(* ========== Operation Translation ========== *)

(* Translate AST operations to flatLang operations *)
let astOp_to_flatOp = function
  | Ast.Opn opn -> Opn opn
  | Ast.Opb opb -> Opb opb
  | Ast.Opw (word_size, opw) -> Opw (word_size, opw)
  | Ast.Shift (word_size, shift, num) -> Shift (word_size, shift, num)
  | Ast.FP_cmp cmp -> FP_cmp cmp
  | Ast.FP_uop uop -> FP_uop uop
  | Ast.FP_bop bop -> FP_bop bop
  | Ast.FP_top t_op -> FP_top t_op
  | Ast.FpFromWord -> FpFromWord
  | Ast.FpToWord -> FpToWord
  | Ast.Equality -> Equality
  | Ast.Test (test, test_ty) -> Test (test, test_ty)
  | Ast.Opapp -> Opapp
  | Ast.Opassign -> Opassign
  | Ast.Opref -> Opref
  | Ast.Opderef -> El 0  (* Deref maps to El 0 *)
  | Ast.Aw8alloc -> Aw8alloc
  | Ast.Aw8sub -> Aw8sub
  | Ast.Aw8length -> Aw8length
  | Ast.Aw8update -> Aw8update
  | Ast.WordFromInt word_size -> WordFromInt word_size
  | Ast.WordToInt word_size -> WordToInt word_size
  | Ast.CopyStrStr -> CopyStrStr
  | Ast.CopyStrAw8 -> CopyStrAw8
  | Ast.CopyAw8Str -> CopyAw8Str
  | Ast.CopyAw8Aw8 -> CopyAw8Aw8
  | Ast.XorAw8Str_unsafe -> Aw8xor_unsafe
  | Ast.Ord -> Ord
  | Ast.Chr -> Chr
  | Ast.Implode -> Implode
  | Ast.Explode -> Explode
  | Ast.Strsub -> Strsub
  | Ast.Strlen -> Strlen
  | Ast.Strcat -> Strcat
  | Ast.VfromList -> VfromList
  | Ast.Vsub -> Vsub
  | Ast.Vsub_unsafe -> Vsub_unsafe
  | Ast.Vlength -> Vlength
  | Ast.Aalloc -> Aalloc
  | Ast.AallocFixed -> AallocFixed
  | Ast.Asub -> Asub
  | Ast.Alength -> Alength
  | Ast.Aupdate -> Aupdate
  | Ast.Asub_unsafe -> Asub_unsafe
  | Ast.Aupdate_unsafe -> Aupdate_unsafe
  | Ast.Aw8sub_unsafe -> Aw8sub_unsafe
  | Ast.Aw8update_unsafe -> Aw8update_unsafe
  | Ast.ListAppend -> ListAppend
  | Ast.ConfigGC -> ConfigGC
  | Ast.FFI string -> FFI string
  | Ast.Eval -> Eval
  | Ast.ThunkOp t -> ThunkOp t
  | _ -> ConfigGC  (* Default fallback *)

(* Extract type group ID without full constructor info *)
let type_group_id_type = function
  | None -> None
  | Some (cn, None) -> Some (cn, None)
  | Some (cn, Some (ty_id, _ctors)) -> Some (cn, Some ty_id)

(* ========== Name Joining Helpers ========== *)

let str_sep = "_"

(* Join all names with separator *)
let rec join_all_names_aux xs ys =
  match xs with
  | [] -> ys
  | x::xs' ->
      match ys with
      | [] -> join_all_names_aux xs' [x]
      | _ -> join_all_names_aux xs' (x :: str_sep :: ys)

let join_all_names = function
  | [x] -> x
  | xs -> String.concat "" (List.rev (join_all_names_aux xs []))

(* ========== Main Expression Compilation ========== *)

(* Mutually recursive compilation functions for expressions, lists, patterns, and functions *)
let rec compile_exp (t : string list) (env : environment) : Ast.exp -> exp = function
  | Ast.Raise e ->
      Raise (NoTrace, compile_exp t env e)

  | Ast.Handle (e, pes) ->
      Handle (NoTrace, compile_exp t env e, compile_pes t env pes)

  | Ast.Lit l ->
      Lit (NoTrace, l)

  | Ast.Con (cn, es) ->
      let tag_opt = match cn with
        | None -> None
        | Some id ->
            match ns_lookup env.c id with
            | None -> None
            | Some x -> type_group_id_type (Some x)
      in
      Con (NoTrace, tag_opt, compile_exps t env es)

  | Ast.Var x ->
      (match ns_lookup env.v x with
      | None -> Var_local (NoTrace, "")  (* Can't happen *)
      | Some var -> compile_var NoTrace var)

  | Ast.Fun (x, e) ->
      let new_env = { env with v = ns_bind x (Local (NoTrace, x)) env.v } in
      Fun (join_all_names t, x, compile_exp t new_env e)

  | Ast.App (op, es) ->
      (* Special case: AallocEmpty *)
      if op = Ast.AallocEmpty then
        let compiled_es = compile_exps t env es in
        let alloc_exp = App (NoTrace, Aalloc,
          [Lit (NoTrace, IntLit 0); Lit (NoTrace, IntLit 0)]) in
        List.fold_right
          (fun e acc -> Let (NoTrace, None, e, acc))
          (List.rev compiled_es)
          alloc_exp

      (* Special case: Eval *)
      else if op = Ast.Eval then
        Mat (NoTrace,
          Con (NoTrace, None, compile_exps t env es),
          [(Pcon (None, [Pany; Pany; Pany;
                                  Pany; Pvar "bytes"; Pvar "words"]),
            Let (NoTrace, None,
              App (NoTrace, Eval,
                [Var_local (NoTrace, "bytes"); Var_local (NoTrace, "words")]),
              Let (NoTrace, Some "r",
                App (NoTrace, GlobalVarLookup 0, []),
                App (NoTrace, El 0, [Var_local (NoTrace, "r")]))))])

      (* Special case: Env_id *)
      else if op = Ast.Env_id then
        (match es with
        | [_] ->
            (match compile_exps t env es with
            | x::_ -> x
            | [] -> Var_local (NoTrace, ""))  (* Can't happen *)
        | _ -> App (NoTrace, El 0, compile_exps t env es))

      (* Normal application *)
      else
        App (NoTrace, astOp_to_flatOp op, compile_exps t env es)

  | Ast.Log (lop, e1, e2) ->
      (match lop with
      | Ast.And ->
          If (NoTrace,
            compile_exp t env e1,
            compile_exp t env e2,
            bool_ NoTrace false)
      | Ast.Or ->
          If (NoTrace,
            compile_exp t env e1,
            bool_ NoTrace true,
            compile_exp t env e2))

  | Ast.If (e1, e2, e3) ->
      If (NoTrace,
        compile_exp t env e1,
        compile_exp t env e2,
        compile_exp t env e3)

  | Ast.Mat (e, pes) ->
      Mat (NoTrace, compile_exp t env e, compile_pes t env pes)

  | Ast.Let (Some x, e1, e2) ->
      let new_env = { env with v = ns_bind x (Local (NoTrace, x)) env.v } in
      Let (NoTrace, Some x,
        compile_exp (x::t) env e1,
        compile_exp t new_env e2)

  | Ast.Let (None, e1, e2) ->
      Let (NoTrace, None,
        compile_exp t env e1,
        compile_exp t env e2)

  | Ast.Letrec (funs, e) ->
      let fun_names = List.map (fun (f, _, _) -> f) funs in
      let new_bindings = List.map (fun x -> (x, Local (NoTrace, x))) fun_names in
      let new_env = { env with v = ns_bind_list new_bindings env.v } in
      Letrec (join_all_names t,
        compile_funs t new_env funs,
        compile_exp t new_env e)

  | Ast.Tannot (e, _) ->
      compile_exp t env e

  | Ast.Lannot (e, _) ->
      compile_exp t env e

and compile_exps t env = function
  | [] -> []
  | e::es -> compile_exp t env e :: compile_exps t env es

and compile_pes t env = function
  | [] -> []
  | (p, e)::pes ->
      let pbs = Ast.pat_bindings p [] in
      let pts = pat_tups NoTrace pbs in
      let new_env = { env with v = ns_bind_list pts env.v } in
      (compile_pat env p, compile_exp t new_env e) :: compile_pes t env pes

and compile_funs t env = function
  | [] -> []
  | (f, x, e)::funs ->
      let new_env = { env with v = ns_bind x (Local (NoTrace, x)) env.v } in
      (f, x, compile_exp (f::t) new_env e) :: compile_funs t env funs

(* ========== Declaration Compilation Helpers ========== *)

(* Orphan trace marker *)
let om_tra = TraCons (orphan_trace, 1)

(* Allocate definitions with global indices *)
let rec alloc_defs n next = function
  | [] -> []
  | x::xs -> (x, Glob (om_tra, next)) :: alloc_defs (n + 1) (next + 1) xs

(* Make variable list initialization expressions *)
let rec make_varls n _t idx = function
  | [] -> Con (NoTrace, None, [])
  | [x] -> App (NoTrace, GlobalVarInit idx, [Var_local (NoTrace, x)])
  | x::xs ->
      Let (NoTrace, None,
        App (NoTrace, GlobalVarInit idx, [Var_local (NoTrace, x)]),
        make_varls (n + 1) NoTrace (idx + 1) xs)

(* ========== Environment Operations ========== *)

let empty_env = {
  v = ns_empty;
  c = ns_empty;
}

let extend_env e1 e2 = {
  v = ns_append e1.v e2.v;
  c = ns_append e1.c e2.c;
}

let lift_env mn e = {
  v = ns_lift mn e.v;
  c = ns_lift mn e.c;
}

(* ========== Tag Allocation ========== *)

(* Lookup and increment in a map *)
let lookup_inc i t =
  match IntMap.find_opt i t with
  | None -> (0, IntMap.add i 1 t)
  | Some n -> (n, IntMap.add i (n + 1) t)

(* Allocate tags for constructors *)
let rec alloc_tags1 = function
  | [] -> (ns_empty, IntMap.empty, [])
  | (cn, ts)::ctors ->
      let (ns, cids, tag_list) = alloc_tags1 ctors in
      let arity = List.length ts in
      let (tag, new_cids) = lookup_inc arity cids in
      (ns_bind cn tag ns, new_cids, (tag, arity) :: tag_list)

let alloc_tags tid ctors =
  let (con_ns, cid_spt, tag_list) = alloc_tags1 (List.rev ctors) in
  let data = Some (tid, List.rev tag_list) in
  (* Convert IntMap to Hashtbl for FlatLang.Dtype *)
  let ht = Hashtbl.create (IntMap.cardinal cid_spt) in
  IntMap.iter (fun k v -> Hashtbl.add ht k v) cid_spt;
  (ns_map (fun tag -> (tag, data)) con_ns, ht)

(* Environment ID tuple for incremental compilation *)
let env_id_tuple gen id =
  Con (NoTrace, None, [
    Lit (NoTrace, IntLit gen);
    Lit (NoTrace, IntLit id)
  ])

(* ========== Declaration Compilation ========== *)

(* Compile declarations - main workhorse function *)
let rec compile_decs (t : string list) n next env (envs : environment_generation_store) = function
  | [] -> (n, next, empty_env, envs, [])

  | [Ast.Dlet (_locs, p, e)] ->
      let n' = n + 4 in
      let xs = List.rev (Ast.pat_bindings p []) in
      let e' = compile_exp (List.rev_append xs t) env e in
      let l = List.length xs in
      let n'' = n' + l in
      let new_env = {
        v = alist_to_ns (alloc_defs n' next.vidx xs);
        c = ns_empty;
      } in
      (n'', { next with vidx = next.vidx + l }, new_env, envs,
       [Dlet (Mat (NoTrace, e',
         [(compile_pat env p, make_varls 0 NoTrace next.vidx xs)]))])

  | [Ast.Dletrec (_locs, funs)] ->
      let fun_names = List.map (fun (f, _, _) -> f) funs in
      let new_bindings = List.map (fun x -> (x, Local (NoTrace, x))) fun_names in
      let new_v = ns_bind_list new_bindings env.v in
      let flat_funs = compile_funs t { env with v = new_v } funs in
      let n' = n + 1 in
      let rev_fun_names = List.rev fun_names in
      let env' = {
        v = alist_to_ns (alloc_defs n' next.vidx rev_fun_names);
        c = ns_empty;
      } in
      (n' + List.length funs, { next with vidx = next.vidx + List.length funs },
       env', envs,
       [Dlet (Letrec (join_all_names t, flat_funs,
         make_varls 0 NoTrace next.vidx rev_fun_names))])

  | [Ast.Dtype (_locs, type_def)] ->
      let new_env = List.mapi (fun tid (_tvs, _tn, constrs) ->
        alloc_tags (next.tidx + tid) constrs) type_def in
      let c_ns = List.fold_left (fun acc (l, _cids) ->
        ns_append l acc) ns_empty new_env in
      (n, { next with tidx = next.tidx + List.length type_def },
       { v = ns_empty; c = c_ns },
       envs,
       List.mapi (fun i (_ns, cids) ->
         Dtype (next.tidx + i, cids)) new_env)

  | [Ast.Dtabbrev (_locs, _tvs, _tn, _t)] ->
      (n, next, empty_env, envs, [])

  | [Ast.Dexn (_locs, cn, ts)] ->
      (n, { next with eidx = next.eidx + 1 },
       { v = ns_empty; c = ns_sing cn (next.eidx, None) },
       envs,
       [Dexn (next.eidx, List.length ts)])

  | [Ast.Dmod (mn, ds)] ->
      let (n', next', new_env, envs', ds') = compile_decs (mn::t) n next env envs ds in
      (n', next', lift_env mn new_env, envs', ds')

  | [Ast.Dlocal (lds, ds)] ->
      let (n', next1, new_env1, envs', lds') = compile_decs t n next env envs lds in
      let (n'', next2, new_env2, envs'', ds') =
        compile_decs t n' next1 (extend_env new_env1 env) envs' ds in
      (n'', next2, new_env2, envs'', lds' @ ds')

  | [Ast.Denv nenv] ->
      (n + 1, { next with vidx = next.vidx + 1 },
       { v = ns_bind nenv (Glob (NoTrace, next.vidx)) ns_empty; c = ns_empty },
       { envs with
         next = envs.next + 1;
         envs = IntMap.add envs.next env envs.envs },
       [Dlet (App (NoTrace, GlobalVarInit next.vidx,
         [env_id_tuple envs.generation envs.next]))])

  | d::ds ->
      let (n', next1, new_env1, envs1, d') = compile_decs t n next env envs [d] in
      let (n'', next2, new_env2, envs2, ds') =
        compile_decs t n' next1 (extend_env new_env1 env) envs1 ds in
      (n'', next2, extend_env new_env2 new_env1, envs2, d' @ ds')

(* ========== Top-Level Compilation ========== *)

let empty_config = {
  next = { vidx = 0; tidx = 0; eidx = 0 };
  mod_env = empty_env;
  pattern_cfg = Flat_pattern.init_config 0;
  envs = { next = 0; env_gens = IntMap.empty };
}

let compile_flat pcfg =
  fun prog ->
    let prog' = Flat_elim.remove_flat_prog prog in
    List.map (Flat_pattern.compile_dec pcfg) prog'

let glob_alloc next c =
  Dlet (
    Let (om_tra, None,
      App (om_tra, GlobalVarAlloc (next.vidx - c.next.vidx), []),
      Con (om_tra, None, [])))

let alloc_env_ref =
  Dlet (
    App (NoTrace, GlobalVarInit 0,
      [App (NoTrace, Opref, [Con (NoTrace, None, [])])]))

let compile_prog c p =
  let next = { c.next with vidx = c.next.vidx + 1 } in
  let envs = { next = 0; generation = c.envs.next; envs = IntMap.empty } in
  let (_n, next', e, gen, p') = compile_decs [] 1 next c.mod_env envs p in
  let envs2 = {
    next = c.envs.next + 1;
    env_gens = IntMap.add c.envs.next gen.envs c.envs.env_gens;
  } in
  ({ c with next = next'; envs = envs2; mod_env = e },
   glob_alloc next' c :: alloc_env_ref :: p')

let lookup_env_id env_id envs =
  match IntMap.find_opt (fst env_id) envs.env_gens with
  | None -> empty_env
  | Some gen ->
      match IntMap.find_opt (snd env_id) gen with
      | None -> empty_env
      | Some env -> env

let store_env_id gen id =
  Dlet (
    Let (NoTrace, Some "r",
      App (NoTrace, GlobalVarLookup 0, []),
      App (NoTrace, Opassign,
        [Var_local (NoTrace, "r"); env_id_tuple gen id])))

let inc_compile_prog env_id c p =
  let env = lookup_env_id env_id c.envs in
  let envs = { next = 0; generation = c.envs.next; envs = IntMap.empty } in
  let (_n, next', e, gen, p') = compile_decs [] 1 c.next env envs p in
  let gen_envs = IntMap.add gen.next (extend_env e env) gen.envs in
  let envs2 = {
    next = c.envs.next + 1;
    env_gens = IntMap.add c.envs.next gen_envs c.envs.env_gens;
  } in
  ({ c with next = next'; envs = envs2 },
   glob_alloc next' c :: p' @ [store_env_id gen.generation gen.next])

let compile c p =
  let (c', p') = compile_prog c p in
  let p'' = compile_flat c'.pattern_cfg p' in
  (c', p'')

let inc_compile env_id c p =
  let (c', p') = inc_compile_prog env_id c p in
  let p'' = List.map (Flat_pattern.compile_dec c'.pattern_cfg) p' in
  (c', p'')
