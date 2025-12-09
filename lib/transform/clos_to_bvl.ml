(* clos_to_bvl.ml - Closure conversion from closLang to BVL
   Translated from: compiler/backend/clos_to_bvlScript.sml

   This phase performs closure conversion:
   - Converts closures to first-order code table
   - All functions become table entries with explicit closure parameters
   - Generates application stubs for generic and partial application
   - Implements hash-consing for constant optimization
   - Full recursive closure handling with environment extraction

   Configuration simplified to just max_app parameter.
   Optimization passes (mti, known, call) are separate modules.
*)

open Common

module CL = ClosLang
module BVL = Bvl

(* ========== Configuration ========== *)

(* Simplified config - just track max_app *)
type config = {
  max_app : int;  (* Maximum arity for direct application *)
}

let default_config = { max_app = 5 }

(* ========== Constants ========== *)

let num_added_globals = 1

(* Number of stub functions generated *)
let num_stubs max_app =
  (* generic apps *) max_app +
  (* partial apps *) (max_app * (max_app - 1) / 2) +
  (* jump table init *) 1 +
  (* force_thunk stub *) 1

(* ========== Helper Functions ========== *)

(* Shift tags to avoid conflicts with closure tags *)
let clos_tag_shift tag =
  if tag < 30 then tag else tag + 2

(* Create constant expression *)
let mk_const n = BVL.Op (CL.IntOp (CL.Const n), [])

(* Create label expression *)
let mk_label n = BVL.Op (CL.Label n, [])

(* Create element access: base[index] *)
let mk_el index base = BVL.Op (CL.MemOp CL.El, [index; base])

(* Create element access from closure at given offset *)
let mk_elem_at cl offset =
  BVL.Op (CL.MemOp CL.El, [mk_const offset; cl])

(* Extract free variables from closure *)
let free_let cl n =
  if n = 0 then []
  else
    let rec helper i =
      if i >= n then []
      else mk_elem_at cl (i + 2) :: helper (i + 1)
    in
    helper 0

(* Create unit value: Op (BlockOp (Cons 0)) [] *)
let mk_unit = BVL.Op (CL.BlockOp (CL.Cons 0), [])

(* Create tick expression - FUNPOW Tick n e *)
let mk_tick n e =
  let rec helper i exp =
    if i <= 0 then exp else helper (i - 1) (BVL.Tick exp)
  in
  helper n e

(* Generic application function location *)
let generic_app_fn_location n = n + 2

(* Partial application function location *)
let partial_app_fn_location max_app tot prev =
  max_app + (tot * (tot - 1) / 2) + prev + 2

(* Partial application function location code (expression version) *)
let partial_app_fn_location_code max_app tot_exp prev_exp =
  BVL.Let (
    [BVL.Op (CL.IntOp CL.Mult, [tot_exp; BVL.Op (CL.IntOp CL.Sub, [tot_exp; mk_const 1])])],
    BVL.Let (
      [BVL.Op (CL.IntOp CL.Div, [BVL.Var 0; mk_const 2])],
      BVL.Op (CL.IntOp CL.Add, [
        mk_const (max_app + 2);
        BVL.Op (CL.IntOp CL.Add, [BVL.Var 0; prev_exp])
      ])
    )
  )

(* Partial application label table location *)
let partial_app_label_table_loc = 0

(* Build binary search jump table *)
let rec jump_list n xs =
  let l = List.length xs in
  if l = 0 then BVL.Op (CL.IntOp (CL.Const 0), [])
  else if l = 1 then List.hd xs
  else
    let k = l / 2 in
    let ys = List.filteri (fun i _ -> i < k) xs in
    let zs = List.filteri (fun i _ -> i >= k) xs in
    let lt =
      if n + l < 1000000 && n + k < 1000000 then
        BVL.Op (CL.IntOp (CL.LessConstSmall (n + k)), [BVL.Var 0])
      else
        BVL.Op (CL.IntOp CL.Less, [mk_const (n + k); BVL.Var 0])
    in
    BVL.If (lt, jump_list n ys, jump_list (n + k) zs)

(* Jump: dispatch on value x to one of xs branches *)
let jump x xs = BVL.Let ([x], jump_list 0 xs)

(* ========== Constant Compilation with Hash-Consing ========== *)

(* Hash table prime for constant hash-consing *)
let prime = 999983

(* Block parts for constants *)
type block_part =
  | Int of int
  | Str of string
  | W64 of int64
  | Con of int * int list  (* tag * indices *)

(* Compute hash of a block part *)
let part_hash = function
  | Int i -> abs i mod prime
  | Str s ->
      let sum_ords = String.fold_left (fun acc c -> acc + Char.code c) 0 s in
      (String.length s + 3 * sum_ords) mod prime
  | W64 w -> (17 + Int64.to_int (Int64.logand w (Int64.of_int max_int))) mod prime
  | Con (t, ns) -> (18 + 5 * t + 7 * List.fold_left (+) 0 ns) mod prime

(* Type for hash-consing auxiliary data *)
type aux_map = (block_part * int) list IntMap.t

(* Add a part to the hash table, returning (next_n, part_index, aux, acc)
   - n: next available index
   - p: part to add
   - aux: hash map of parts
   - acc: accumulator of parts in reverse order *)
let add_part n p aux acc =
  let h = part_hash p in
  match IntMap.find_opt h aux with
  | None ->
      (* New hash bucket *)
      (n + 1, n, IntMap.add h [(p, n)] aux, p :: acc)
  | Some bucket ->
      (* Existing bucket - check if part already exists *)
      match List.assoc_opt p bucket with
      | None ->
          (* Part not in bucket - add it *)
          (n + 1, n, IntMap.add h ((p, n) :: bucket) aux, p :: acc)
      | Some k ->
          (* Part already exists - reuse index *)
          (n, k, aux, acc)

(* Flatten constant into hash-consed parts *)
let rec add_parts const n aux acc =
  match const with
  | CL.ConstInt i -> add_part n (Int i) aux acc
  | CL.ConstStr s -> add_part n (Str s) aux acc
  | CL.ConstWord64 w -> add_part n (W64 w) aux acc
  | CL.ConstCons (t, cs) ->
      let (n', rs, aux', acc') = add_parts_list cs n aux acc in
      add_part n' (Con (clos_tag_shift t, rs)) aux' acc'

and add_parts_list consts n aux acc =
  match consts with
  | [] -> (n, [], aux, acc)
  | c :: cs ->
      let (n', r, aux', acc') = add_parts c n aux acc in
      let (n'', rs, aux'', acc'') = add_parts_list cs n' aux' acc' in
      (n'', r :: rs, aux'', acc'')

(* Convert block_part to CakeML part for Build instruction *)
let block_part_to_cakeml = function
  | Int i -> CL.Int i
  | Str s -> CL.Str s
  | W64 w -> CL.W64 w
  | Con (t, ns) -> CL.Con (t, ns)

(* Compile constant with hash-consing *)
let compile_const const =
  match const with
  | CL.ConstInt i -> CL.IntOp (CL.Const i)
  | CL.ConstStr s -> CL.BlockOp (CL.Build [CL.Str s])
  | CL.ConstWord64 w -> CL.BlockOp (CL.Build [CL.W64 w])
  | CL.ConstCons (t, []) ->
      (* Empty constructor - just use Cons *)
      CL.BlockOp (CL.Cons (clos_tag_shift t))
  | CL.ConstCons (t, cs) ->
      (* Non-empty constructor - flatten and hash-cons *)
      let (_n, rs, _aux, acc) = add_parts_list cs 0 IntMap.empty [] in
      let top_con = Con (clos_tag_shift t, rs) in
      let all_parts = top_con :: acc in
      let parts_cakeml = List.map block_part_to_cakeml (List.rev all_parts) in
      CL.BlockOp (CL.Build parts_cakeml)

(* ========== Operation Compilation ========== *)

let compile_op = function
  | CL.BlockOp (CL.Cons tag) -> CL.BlockOp (CL.Cons (clos_tag_shift tag))
  | CL.BlockOp (CL.ConsExtend tag) -> CL.BlockOp (CL.ConsExtend (clos_tag_shift tag))
  | CL.BlockOp (CL.TagEq tag) -> CL.BlockOp (CL.TagEq (clos_tag_shift tag))
  | CL.BlockOp (CL.TagLenEq (tag, a)) -> CL.BlockOp (CL.TagLenEq (clos_tag_shift tag, a))
  | CL.BlockOp (CL.FromList tag) -> CL.BlockOp (CL.FromList (clos_tag_shift tag))
  | CL.MemOp CL.LengthByteVec -> CL.MemOp CL.LengthByte
  | CL.MemOp CL.DerefByteVec -> CL.MemOp CL.DerefByte
  | CL.GlobOp (CL.SetGlobal n) -> CL.GlobOp (CL.SetGlobal (n + num_added_globals))
  | CL.GlobOp (CL.Global n) -> CL.GlobOp (CL.Global (n + num_added_globals))
  | CL.BlockOp (CL.Constant c) -> compile_const c
  | op -> op

(* ========== Closure Call Generation ========== *)

(* Generate closure call with arity check *)
let mk_cl_call cl args =
  let num_args = List.length args in
  BVL.If (
    BVL.Op (CL.BlockOp (CL.EqualConst (CL.Int (num_args - 1))), [mk_elem_at cl 1]),
    BVL.Call (num_args - 1, None, args @ [cl] @ [mk_elem_at cl 0]),
    (* Use generic application stub *)
    BVL.Call (0, Some (generic_app_fn_location (num_args - 1)), args @ [cl])
  )

(* ========== Recursive Closure Handling ========== *)

(* Generate code for recursive closure case
   Extracts closure environment and binds arguments + free variables *)
let code_for_recc_case n num_args exp =
  (num_args + 1,
   BVL.Let ([mk_elem_at (BVL.Var num_args) 2],
     BVL.Let (
       List.init num_args (fun a -> BVL.Var (a + 1)) @
       List.init n (fun i -> mk_elem_at (BVL.Var 0) i),
       exp
     )
   ))

let rec build_aux i pairs aux =
  match pairs with
  | [] -> (i, aux)
  | (arity, exp) :: rest ->
      build_aux (i + 2) rest ((i, (arity, exp)) :: aux)

(* Create closure wrapper for recursive function
   Extracts environment, creates closure, updates reference *)
let recc_let n num_args i =
  BVL.Let ([mk_elem_at (BVL.Var 0) 2],
    BVL.Let ([BVL.Op (CL.BlockOp (CL.Cons closure_tag),
                [BVL.Var 0; mk_const (num_args - 1); mk_label n])],
      BVL.Let ([BVL.Op (CL.MemOp CL.Update, [BVL.Var 0; mk_const i; BVL.Var 1])],
        BVL.Var 1)))

let rec recc_lets n nargs k rest =
  if k = 0 then rest
  else
    let k' = k - 1 in
    BVL.Let ([recc_let (n + 2 * k') (List.hd nargs) k'],
      recc_lets n (List.tl nargs) k' rest)

let recc_let0 n num_args i =
  BVL.Let ([BVL.Op (CL.BlockOp (CL.Cons closure_tag),
              [BVL.Var 0; mk_const (num_args - 1); mk_label n])],
    BVL.Let ([BVL.Op (CL.MemOp CL.Update, [BVL.Var 0; mk_const i; BVL.Var 1])],
      BVL.Var 1))

let build_recc_lets nargs vs n1 fns_l c3 =
  let rev_nargs = List.rev nargs in
  BVL.Let ([BVL.Let ([BVL.Op (CL.MemOp CL.Ref,
                        List.rev (List.map (fun _ -> mk_const 0) nargs @
                                 List.map (fun v -> BVL.Var v) vs))],
             recc_let0 (n1 + 2 * (fns_l - 1)) (List.hd rev_nargs) (fns_l - 1))],
    recc_lets n1 (List.tl rev_nargs) (fns_l - 1) c3)

(* ========== Main Compilation ========== *)

(* Compile closLang expressions to BVL
   Returns: (compiled_exps, aux_functions)
   aux_functions is list of (location, (arity, body)) *)
let rec compile_exps max_app exps aux =
  match exps with
  | [] -> ([], aux)

  | [CL.Var (_t, v)] ->
      ([BVL.Var v], aux)

  | [CL.If (_t, x1, x2, x3)] ->
      let (c1, aux1) = compile_exps max_app [x1] aux in
      let (c2, aux2) = compile_exps max_app [x2] aux1 in
      let (c3, aux3) = compile_exps max_app [x3] aux2 in
      ([BVL.If (List.hd c1, List.hd c2, List.hd c3)], aux3)

  | [CL.Let (_t, xs, x2)] ->
      let (c1, aux1) = compile_exps max_app xs aux in
      let (c2, aux2) = compile_exps max_app [x2] aux1 in
      ([BVL.Let (c1, List.hd c2)], aux2)

  | [CL.Raise (_t, x1)] ->
      let (c1, aux1) = compile_exps max_app [x1] aux in
      ([BVL.Raise (List.hd c1)], aux1)

  | [CL.Tick (_t, x1)] ->
      let (c1, aux1) = compile_exps max_app [x1] aux in
      ([BVL.Tick (List.hd c1)], aux1)

  | [CL.Op (_t, op, xs)] ->
      let (c1, aux1) = compile_exps max_app xs aux in
      (match op with
       | CL.Install ->
           ([BVL.Call (0, None, [BVL.Op (CL.Install, c1)])], aux1)
       | CL.ThunkOp ForceThunk ->
           ([BVL.Let (c1, BVL.Force (num_stubs max_app - 2, 0))], aux1)
       | _ ->
           ([BVL.Op (compile_op op, c1)], aux1))

  | [CL.App (_t, loc_opt, x1, xs2)] ->
      let (c1, aux1) = compile_exps max_app [x1] aux in
      let (c2, aux2) = compile_exps max_app xs2 aux1 in
      (match loc_opt with
       | None ->
           (* Closure call with arity check *)
           ([BVL.Let (c2 @ c1, mk_cl_call (BVL.Var (List.length c2)) (List.init (List.length c2) (fun i -> BVL.Var i)))], aux2)
       | Some loc ->
           (* Direct call to known location *)
           ([BVL.Call (List.length c2 - 1, Some (loc + num_stubs max_app), c2 @ c1)], aux2))

  | [CL.Fn (_t, loc_opt, vs_opt, num_args, x1)] ->
      let loc = match loc_opt with None -> 0 | Some n -> n in
      let vs = match vs_opt with None -> [] | Some v -> v in
      let (c1, aux1) = compile_exps max_app [x1] aux in
      let c2 =
        BVL.Let (List.init num_args (fun i -> BVL.Var i) @ free_let (BVL.Var num_args) (List.length vs),
          List.hd c1)
      in
      let closure =
        BVL.Op (CL.BlockOp (CL.Cons closure_tag),
          List.rev (mk_label (loc + num_stubs max_app) :: mk_const (num_args - 1) :: List.map (fun v -> BVL.Var v) vs))
      in
      ([closure], (loc + num_stubs max_app, (num_args + 1, c2)) :: aux1)

  | [CL.Letrec (_t, loc_opt, vsopt, fns, x1)] ->
      let loc = match loc_opt with None -> 0 | Some n -> n in
      let vs = match vsopt with None -> [] | Some x -> x in
      (match fns with
       | [] -> compile_exps max_app [x1] aux
       | [(num_args, exp)] ->
           (* Single recursive function *)
           let (c1, aux1) = compile_exps max_app [exp] aux in
           let c3 = BVL.Let (List.init num_args (fun i -> BVL.Var i) @
                            [BVL.Var num_args] @
                            free_let (BVL.Var num_args) (List.length vs),
                     List.hd c1) in
           let (c2, aux2) = compile_exps max_app [x1] ((loc + num_stubs max_app, (num_args + 1, c3)) :: aux1) in
           let c4 =
             BVL.Op (CL.BlockOp (CL.Cons closure_tag),
               List.rev (mk_label (loc + num_stubs max_app) :: mk_const (num_args - 1) :: List.map (fun v -> BVL.Var v) vs))
           in
           ([BVL.Let ([c4], List.hd c2)], aux2)
       | _ ->
           (* Multiple mutually recursive functions *)
           let fns_l = List.length fns in
           let l = fns_l + List.length vs in
           let (cs, aux1) = compile_exps max_app (List.map snd fns) aux in
           let cs1 = List.map2 (code_for_recc_case l) (List.map fst fns) cs in
           let (_n2, aux2) = build_aux (loc + num_stubs max_app) cs1 aux1 in
           let (c3, aux3) = compile_exps max_app [x1] aux2 in
           let c4 = build_recc_lets (List.map fst fns) vs (loc + num_stubs max_app) fns_l (List.hd c3) in
           ([c4], aux3))

  | [CL.Handle (_t, x1, x2)] ->
      let (c1, aux1) = compile_exps max_app [x1] aux in
      let (c2, aux2) = compile_exps max_app [x2] aux1 in
      ([BVL.Handle (List.hd c1, List.hd c2)], aux2)

  | [CL.Call (_t, ticks, dest, xs)] ->
      let (c1, aux1) = compile_exps max_app xs aux in
      ([BVL.Call (ticks, Some (dest + num_stubs max_app), c1)], aux1)

  | x :: y :: xs ->
      let (c1, aux1) = compile_exps max_app [x] aux in
      let (c2, aux2) = compile_exps max_app (y :: xs) aux1 in
      (c1 @ c2, aux2)

(* Compile program: list of (location, args, expression) *)
let compile_prog max_app prog =
  let exps = List.map (fun (_, _, e) -> e) prog in
  let (new_exps, aux) = compile_exps max_app exps [] in
  let aux_flat = List.map (fun (loc, (args, exp)) -> (loc, args, exp)) aux in
  List.map2 (fun (loc, args, _) exp -> (loc + num_stubs max_app, args, exp)) prog new_exps @ aux_flat

(* ========== Stub Generation ========== *)

(* Generate generic application stub for n arguments
   Takes n+1 arguments (n args + closure)
   Handles over-application, exact application, and partial application *)
let generate_generic_app max_app n =
  (* The number of arguments remaining - 1 *)
  BVL.Let ([BVL.Op (CL.IntOp CL.Sub, [mk_const (n + 1); mk_elem_at (BVL.Var (n + 1)) 1])],
    BVL.If (
      BVL.Op (CL.IntOp CL.Less, [mk_const 0; BVL.Var 0]),
      (* Over application - need to make multiple calls *)
      (let genlist_helper num_args =
        BVL.Let ([BVL.Call (
          num_args,
          None,
          (List.init (num_args + 1) (fun arg -> BVL.Var (arg + 2 + n - num_args))) @
          [BVL.Var (n + 3)] @
          [mk_elem_at (BVL.Var (n + 3)) 0]
        )],
        mk_cl_call (BVL.Var 0) (List.init (n - num_args) (fun i -> BVL.Var (i + 3))))
      in
      jump
        (mk_elem_at (BVL.Var (n + 2)) 1)
        (List.init max_app genlist_helper)),
      (* Partial application *)
      mk_tick n (
        BVL.If (
          BVL.Op (CL.BlockOp (CL.TagEq closure_tag), [BVL.Var (n + 2)]),
          (* Partial application of a normal closure *)
          BVL.Op (CL.BlockOp (CL.Cons partial_app_tag),
            List.rev (
              mk_el
                (BVL.Op (CL.GlobOp (CL.Global 0), []))
                (partial_app_fn_location_code max_app
                  (mk_elem_at (BVL.Var (n + 2)) 1)
                  (mk_const n)) ::
              BVL.Var 0 ::
              BVL.Var (n + 2) ::
              List.init (n + 1) (fun i -> BVL.Var (i + 1))
            )
          ),
          (* Partial application of a partially applied closure *)
          BVL.Let ([BVL.Op (CL.IntOp CL.Sub, [mk_const 3; BVL.Op (CL.BlockOp CL.LengthBlock, [BVL.Var (n + 2)])])],
            BVL.Op (CL.BlockOp (CL.ConsExtend partial_app_tag),
              List.rev (
                BVL.Var (n + 3) ::
                mk_const 3 ::
                BVL.Var 0 ::
                BVL.Op (CL.IntOp CL.Add, [BVL.Var 0; mk_const (n + 4)]) ::
                mk_el
                  (BVL.Op (CL.GlobOp (CL.Global 0), []))
                  (partial_app_fn_location_code max_app
                    (BVL.Op (CL.IntOp CL.Add, [BVL.Var 0; BVL.Op (CL.IntOp CL.Add, [mk_const (n + 1); BVL.Var 1])]))
                    (BVL.Op (CL.IntOp CL.Add, [BVL.Var 1; mk_const n]))) ::
                BVL.Var 1 ::
                mk_elem_at (BVL.Var (n + 3)) 2 ::
                List.init (n + 1) (fun this_arg -> BVL.Var (this_arg + 2))
              )
            )
          )
        )
      )
    )
  )

(* Generate partial application closure completion function
   For a function expecting total_args, which has already seen prev_args *)
let generate_partial_app_closure_fn total_args prev_args =
  BVL.Let ([mk_elem_at (BVL.Var (total_args - prev_args)) 2],
    BVL.Call (
      0,
      None,
      List.init (total_args - prev_args) (fun this_arg -> BVL.Var (this_arg + 1)) @
      List.init (prev_args + 1) (fun prev_arg ->
        mk_elem_at (BVL.Var (total_args - prev_args + 1)) (prev_arg + 3)) @
      [BVL.Var 0] @
      [mk_elem_at (BVL.Var 0) 0]
    )
  )

(* Force thunk evaluation *)
let force_thunk_code =
  BVL.If (
    BVL.Op (CL.BlockOp (CL.EqualConst (CL.Int 0)), [mk_elem_at (BVL.Var 1) 1]),
    BVL.Let ([BVL.Call (0, None, [mk_unit; BVL.Var 1; mk_elem_at (BVL.Var 1) 0])],
      BVL.Let ([BVL.Op (CL.ThunkOp (Common.UpdateThunk Common.Evaluated), [BVL.Var 0; BVL.Var 1])],
        BVL.Var 1)),
    BVL.Let ([BVL.Call (0, Some 0, [mk_unit; BVL.Var 1])],
      BVL.Let ([BVL.Op (CL.ThunkOp (Common.UpdateThunk Common.Evaluated), [BVL.Var 0; BVL.Var 1])],
        BVL.Var 1))
  )

(* Initialize globals with partial app jump table *)
let init_globals max_app start_loc =
  BVL.Let ([BVL.Op (CL.GlobOp CL.AllocGlobal, [BVL.Op (CL.IntOp (CL.Const 1), [])])],
    BVL.Let ([BVL.Op (CL.GlobOp (CL.SetGlobal partial_app_label_table_loc),
      [BVL.Op (CL.BlockOp (CL.Cons tuple_tag),
        List.rev (
          List.concat (
            List.init max_app (fun tot ->
              List.init tot (fun prev ->
                mk_label (partial_app_fn_location max_app tot prev)
              )
            )
          )
        )
      )])],
      (* Expect the real start of the program in code location 3 *)
      BVL.Call (0, Some start_loc, [])
    )
  )

(* Generate all runtime stubs *)
let generate_stubs max_app =
  (* Generic application stubs for 0..max_app-1 arguments *)
  let generic_apps =
    List.init max_app (fun n ->
      (generic_app_fn_location n, n + 1, generate_generic_app max_app n)
    )
  in
  (* Partial application completion stubs *)
  let partial_apps =
    List.concat (
      List.init max_app (fun tot ->
        List.init tot (fun prev ->
          (partial_app_fn_location max_app tot prev,
           tot - prev + 1,
           generate_partial_app_closure_fn tot prev)
        )
      )
    )
  in
  (* Force thunk stub *)
  let force_thunk = [(1, 1, force_thunk_code)] in

  generic_apps @ partial_apps @ force_thunk

(* Compile with config *)
let compile_with_config config prog =
  compile_prog config.max_app prog

(* Top-level compile with default config *)
let compile prog =
  compile_with_config default_config prog
