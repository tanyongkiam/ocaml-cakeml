(* bvl_to_bvi.ml - BVL to BVI transformation
   Translated from: compiler/backend/bvl_to_bviScript.sml

   This phase transforms BVL programs into BVI programs:
   - Handle is merged into Call with optional exception handler
   - Large integers are split into smaller constants
   - Some operations expand to stub calls
   - Location numbers are adjusted by offset

   SIMPLIFICATIONS (see SIMPLIFICATIONS.md):
   - Inlining pass stubbed (bvl_inline)
   - Tail recursion optimization stubbed (bvi_tailrec)
   - Let optimization stubbed (bvi_let$compile_exp)
   - Stub code generation simplified (stubs just declared, not generated)
*)

open ClosLang  (* BVL reuses ClosLang operations, which opens Common *)

module BVL = Bvl
module BVI = Bvi

(* ========== Constants ========== *)

(* Number of stubs - matches backend_common$bvl_num_stubs *)
let num_stubs = 8

(* Namespace multiplier for location adjustment *)
let nss = 2  (* bvl_to_bvi_namespaces *)

(* Large integer threshold - integers outside this range need special handling *)
let large_int = 268435457  (* 2^28 - 1 *)

(* Stub locations - sequential offsets from data_num_stubs *)
let alloc_global_location = Common.data_num_stubs
let copy_globals_location = alloc_global_location + 1
let init_globals_location = copy_globals_location + 1
let list_length_location = init_globals_location + 1
let from_list_byte_location = list_length_location + 1
let to_list_byte_location = from_list_byte_location + 1
let sum_list_length_location = to_list_byte_location + 1
let concat_byte_location = sum_list_length_location + 1

(* ========== Helper Functions ========== *)

(* Extract Let components, or return default *)
let dest_let = function
  | BVL.Let (xs, b) -> (xs, b)
  | _ -> ([], BVL.Var 0)

(* Compile integer constant - split large integers *)
let compile_int i =
  if i >= -large_int && i <= large_int then
    BVI.Op (IntOp (Const i), [])
  else
    (* Large integer - use Build with Int part *)
    BVI.Op (BlockOp (Build [Int i]), [])

(* Count AllocGlobal operations in expression *)
let rec alloc_glob_count = function
  | [] -> 0
  | [BVL.Var _] -> 0
  | [BVL.If (x, y, z)] ->
      alloc_glob_count [x] + alloc_glob_count [y] + alloc_glob_count [z]
  | [BVL.Handle (x, y)] ->
      alloc_glob_count [x] + alloc_glob_count [y]
  | [BVL.Tick x] -> alloc_glob_count [x]
  | [BVL.Force (_, _)] -> 0
  | [BVL.Raise x] -> alloc_glob_count [x]
  | [BVL.Let (xs, x)] -> alloc_glob_count (x :: xs)
  | [BVL.Call (_, _, xs)] -> alloc_glob_count xs
  | [BVL.Op (GlobOp AllocGlobal, xs)] -> 1 + alloc_glob_count xs
  | [BVL.Op (_, xs)] -> alloc_glob_count xs
  | x :: y :: xs -> alloc_glob_count [x] + alloc_glob_count (y :: xs)

(* Auxiliary code generation - applies bvi_let optimization *)
type aux_code = (int * int * BVI.exp) list

let compile_aux (k, args, p) : aux_code =
  let optimized_p = Bvi_let.compile_exp p in
  [(num_stubs + nss * k + 1, args, optimized_p)]

(* Auxiliary code appending *)
let append_aux aux1 aux2 = aux1 @ aux2

(* ========== Operation Compilation ========== *)

(* Operation compilation with stub expansion *)
let compile_op op c1 =
  match op with
  | IntOp (Const i) ->
      (match c1 with
       | [] -> compile_int i
       | _ -> BVI.Let ([BVI.Op (IntOp (Const 0), c1)], compile_int i))

  | GlobOp (Global n) ->
      if c1 = [] then
        BVI.Op (GlobOp (Global (n + 1)), [])
      else
        BVI.Let (c1, BVI.Op (MemOp El, [
          BVI.Op (IntOp Add, [BVI.Op (IntOp (Const 2), []); BVI.Var 0]);
          BVI.Op (GlobOp GlobalsPtr, [])
        ]))

  | GlobOp (SetGlobal n) ->
      BVI.Op (GlobOp (SetGlobal (n + 1)), c1)

  | GlobOp AllocGlobal ->
      BVI.Call (0, Some alloc_global_location, c1, None)

  | BlockOp (FromList n) ->
      let c1' = if c1 = [] then [BVI.Op (IntOp (Const 0), [])] else c1 in
      BVI.Let (c1',
        BVI.Op (BlockOp (FromList n), [
          BVI.Var 0;
          BVI.Call (0, Some list_length_location,
            [BVI.Var 0; BVI.Op (IntOp (Const 0), [])], None)
        ]))

  | Label l ->
      BVI.Op (Label (num_stubs + nss * l), c1)

  | BlockOp (Build ps) ->
      BVI.Op (BlockOp (Build ps), c1)

  | BlockOp (EqualConst p) ->
      BVI.Op (BlockOp (EqualConst p), c1)

  | Install ->
      let c1' = if List.length c1 <> 2 then
                  [BVI.Let (c1, BVI.Op (IntOp (Const 0), []));
                   BVI.Op (IntOp (Const 0), [])]
                else c1 in
      BVI.Let (c1',
        BVI.Op (Install, [
          BVI.Call (0, Some list_length_location,
            [BVI.Var 0; BVI.Op (IntOp (Const 0), [])], None);
          BVI.Call (0, Some list_length_location,
            [BVI.Var 1; BVI.Op (IntOp (Const 0), [])], None);
          BVI.Var 0;
          BVI.Var 1
        ]))

  | MemOp FromListByte ->
      let c1' = if c1 = [] then [BVI.Op (IntOp (Const 0), [])] else c1 in
      BVI.Let (c1',
        BVI.Call (0, Some from_list_byte_location,
          [BVI.Var 0;
           BVI.Op (IntOp (Const 0), []);
           BVI.Op (MemOp (RefByte true),
             [BVI.Op (IntOp (Const 0), []);
              BVI.Call (0, Some list_length_location,
                [BVI.Var 0; BVI.Op (IntOp (Const 0), [])], None)])],
          None))

  | MemOp ToListByte ->
      let c1' = if c1 = [] then [BVI.Op (IntOp (Const 0), [])] else c1 in
      BVI.Let (c1',
        BVI.Call (0, Some to_list_byte_location,
          [BVI.Op (BlockOp (Cons 0), []);
           BVI.Op (MemOp LengthByte, [BVI.Var 0]);
           BVI.Var 0],
          None))

  | MemOp ConcatByteVec ->
      let c1' = if c1 = [] then [BVI.Op (IntOp (Const 0), [])] else c1 in
      BVI.Let (c1',
        BVI.Call (0, Some concat_byte_location,
          [BVI.Var 0;
           BVI.Op (IntOp (Const 0), []);
           BVI.Op (MemOp (RefByte true),
             [BVI.Op (IntOp (Const 0), []);
              BVI.Call (0, Some sum_list_length_location,
                [BVI.Var 0; BVI.Op (IntOp (Const 0), [])], None)])],
          None))

  | MemOp (CopyByte true) ->
      (* CopyByte T: allocate target then copy *)
      let c1' = if List.length c1 < 3 then
                  c1 @ List.init (3 - List.length c1) (fun _ -> BVI.Op (IntOp (Const 0), []))
                else c1 in
      BVI.Let (c1',
        BVI.Let ([BVI.Op (MemOp (RefByte true), [BVI.Op (IntOp (Const 0), []); BVI.Var 0])],
          BVI.Let ([BVI.Op (MemOp (CopyByte false),
                      [BVI.Op (IntOp (Const 0), []); BVI.Var 0;
                       BVI.Var 1; BVI.Var 2; BVI.Var 3])],
            BVI.Var 1)))

  | _ -> BVI.Op (op, c1)

(* ========== Main Compilation ========== *)

(* Compile BVL expressions to BVI
   Returns: (compiled_exps, aux_code, next_name) *)
let rec compile_exps n exps =
  match exps with
  | [] -> ([], [], n)

  | [BVL.Var v] -> ([BVI.Var v], [], n)

  | [BVL.If (x1, x2, x3)] ->
      let (c1, aux1, n1) = compile_exps n [x1] in
      let (c2, aux2, n2) = compile_exps n1 [x2] in
      let (c3, aux3, n3) = compile_exps n2 [x3] in
      ([BVI.If (List.hd c1, List.hd c2, List.hd c3)],
       append_aux aux1 (append_aux aux2 aux3), n3)

  | [BVL.Let (xs, x2)] ->
      if xs = [] then
        (* Empty Let is a marker for special compilation *)
        let (args, x0) = dest_let x2 in
        let (c1, aux1, n1) = compile_exps n args in
        let (c2, aux2, n2) = compile_exps n1 [x0] in
        let n3 = n2 + 1 in
        ([BVI.Call (0, Some (num_stubs + nss * n2 + 1), c1, None)],
         append_aux aux1 (append_aux aux2 (compile_aux (n2, List.length args, List.hd c2))),
         n3)
      else
        (* Normal Let *)
        let (c1, aux1, n1) = compile_exps n xs in
        let (c2, aux2, n2) = compile_exps n1 [x2] in
        ([BVI.Let (c1, List.hd c2)], append_aux aux1 aux2, n2)

  | [BVL.Raise x1] ->
      let (c1, aux1, n1) = compile_exps n [x1] in
      ([BVI.Raise (List.hd c1)], aux1, n1)

  | [BVL.Tick x1] ->
      let (c1, aux1, n1) = compile_exps n [x1] in
      ([BVI.Tick (List.hd c1)], aux1, n1)

  | [BVL.Force (loc, v)] ->
      ([BVI.Force (num_stubs + nss * loc, v)], [], n)

  | [BVL.Op (op, xs)] ->
      let (c1, aux1, n1) = compile_exps n xs in
      ([compile_op op c1], aux1, n1)

  | [BVL.Handle (x1, x2)] ->
      (* KEY TRANSFORMATION: Handle merged into Call with exception handler *)
      let (args, x0) = dest_let x1 in
      let (c1, aux1, n1) = compile_exps n args in
      let (c2, aux2, n2) = compile_exps n1 [x0] in
      let (c3, aux3, n3) = compile_exps n2 [x2] in
      let aux4 = compile_aux (n3, List.length args, List.hd c2) in
      let n4 = n3 + 1 in
      ([BVI.Call (0, Some (num_stubs + nss * n3 + 1), c1, Some (List.hd c3))],
       append_aux aux1 (append_aux aux2 (append_aux aux3 aux4)), n4)

  | [BVL.Call (ticks, dest, xs)] ->
      let (c1, aux1, n1) = compile_exps n xs in
      let dest' = match dest with
        | None -> None
        | Some n -> Some (num_stubs + nss * n)
      in
      ([BVI.Call (ticks, dest', c1, None)], aux1, n1)

  | x :: y :: xs ->
      let (c1, aux1, n1) = compile_exps n [x] in
      let (c2, aux2, n2) = compile_exps n1 (y :: xs) in
      (c1 @ c2, append_aux aux1 aux2, n2)

(* Compile single expression entry *)
let compile_single n (loc, args, exp) =
  let (c, aux, n1) = compile_exps n [exp] in
  ((num_stubs + nss * loc, args, List.hd c) :: aux, n1)

(* Compile list of program entries *)
let rec compile_list n = function
  | [] -> ([], n)
  | entry :: rest ->
      let (code1, n1) = compile_single n entry in
      let (code2, n2) = compile_list n1 rest in
      (code1 @ code2, n2)

(* ========== Stub Generation ========== *)

(* Helper to create BVI expressions *)
let mk_var n = BVI.Var n
let mk_const i = BVI.Op (ClosLang.IntOp (ClosLang.Const i), [])
let mk_if cond then_exp else_exp = BVI.If (cond, then_exp, else_exp)
let mk_let bindings body = BVI.Let (bindings, body)
let mk_call loc args = BVI.Call (0, Some loc, args, None)

(* AllocGlobal_code: Allocate a new global variable *)
let alloc_global_code = (1,
  mk_let [BVI.Op (ClosLang.GlobOp ClosLang.GlobalsPtr, [])]
    (mk_let [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_const 0; mk_var 0])]
      (mk_let [BVI.Op (ClosLang.IntOp ClosLang.Add, [mk_var 0; mk_var 2])]
        (mk_let [BVI.Op (ClosLang.MemOp ClosLang.Length, [mk_var 2])]
          (mk_let [BVI.Op (ClosLang.MemOp ClosLang.Update, [mk_var 1; mk_const 0; mk_var 3])]
            (mk_if (BVI.Op (ClosLang.IntOp ClosLang.Less, [mk_var 1; mk_var 2]))
              (mk_var 0)
              (mk_let [BVI.Op (ClosLang.MemOp ClosLang.RefArray, [mk_const 0; BVI.Op (ClosLang.IntOp ClosLang.Add, [mk_var 2; mk_var 2])])]
                (mk_let [BVI.Op (ClosLang.GlobOp ClosLang.SetGlobalsPtr, [mk_var 0])]
                  (mk_call copy_globals_location
                    [mk_var 1; mk_var 6; BVI.Op (ClosLang.IntOp ClosLang.Sub, [mk_const 1; mk_var 3])])))))))))

(* CopyGlobals_code: Copy globals array *)
let copy_globals_code = (3,
  mk_let [BVI.Op (ClosLang.MemOp ClosLang.Update, [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_var 2; mk_var 1]); mk_var 2; mk_var 0])]
    (mk_if (BVI.Op (ClosLang.BlockOp ClosLang.Equal, [mk_const 0; mk_var 3]))
      (mk_var 0)
      (mk_call copy_globals_location
        [mk_var 1; mk_var 2; BVI.Op (ClosLang.IntOp ClosLang.Sub, [mk_const 1; mk_var 3])])))

(* InitGlobals_code: Initialize globals array *)
let init_globals_max = 10000

let init_globals_code start n =
  let n' = min (max n 1) init_globals_max in
  (0,
   mk_let [BVI.Op (ClosLang.MemOp ClosLang.RefArray, [mk_const 0; mk_const n'])]
     (mk_let [BVI.Op (ClosLang.MemOp ClosLang.Update, [mk_const 1; mk_const 0; mk_var 0])]
       (mk_let [BVI.Op (ClosLang.GlobOp ClosLang.SetGlobalsPtr, [mk_var 1])]
         (BVI.Call (0, Some start, [], Some (mk_var 0))))))

(* ListLength_code: Recursively count list length *)
let list_length_code = (2,
  mk_if (BVI.Op (ClosLang.BlockOp (ClosLang.TagLenEq (Common.nil_tag, 0)), [mk_var 0]))
    (mk_var 1)
    (mk_call list_length_location
      [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_const 1; mk_var 0]);
       BVI.Op (ClosLang.IntOp ClosLang.Add, [mk_var 1; mk_const 1])]))

(* FromListByte_code: Convert list to byte array *)
let from_list_byte_code = (3,
  mk_if (BVI.Op (ClosLang.BlockOp (ClosLang.TagLenEq (Common.nil_tag, 0)), [mk_var 0]))
    (mk_var 2)
    (mk_let [BVI.Op (ClosLang.MemOp ClosLang.UpdateByte, [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_const 0; mk_var 0]); mk_var 1; mk_var 2])]
      (mk_call from_list_byte_location
        [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_const 1; mk_var 1]);
         BVI.Op (ClosLang.IntOp ClosLang.Add, [mk_var 2; mk_const 1]);
         mk_var 3])))

(* ToListByte_code: Convert byte array to list *)
let to_list_byte_code = (3,
  mk_if (BVI.Op (ClosLang.BlockOp (ClosLang.EqualConst (ClosLang.Int 0)), [mk_var 1]))
    (mk_var 0)
    (mk_let [BVI.Op (ClosLang.IntOp ClosLang.Sub, [mk_const 1; mk_var 1])]
      (mk_let [BVI.Op (ClosLang.MemOp ClosLang.DerefByte, [mk_var 0; mk_var 3])]
        (mk_call to_list_byte_location
          [BVI.Op (ClosLang.BlockOp (ClosLang.Cons 0), [mk_var 2; mk_var 0]);
           mk_var 1;
           mk_var 4]))))

(* SumListLength_code: Sum lengths of nested lists *)
let sum_list_length_code = (2,
  mk_if (BVI.Op (ClosLang.BlockOp (ClosLang.TagLenEq (Common.nil_tag, 0)), [mk_var 0]))
    (mk_var 1)
    (mk_call sum_list_length_location
      [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_const 1; mk_var 0]);
       BVI.Op (ClosLang.IntOp ClosLang.Add, [mk_var 1;
         BVI.Op (ClosLang.MemOp ClosLang.LengthByte, [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_const 0; mk_var 0])])])]))

(* ConcatByte_code: Concatenate byte arrays *)
let concat_byte_code = (3,
  mk_if (BVI.Op (ClosLang.BlockOp (ClosLang.TagLenEq (Common.nil_tag, 0)), [mk_var 0]))
    (mk_var 2)
    (mk_let [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_const 0; mk_var 0])]
      (mk_let [BVI.Op (ClosLang.MemOp ClosLang.LengthByte, [mk_var 0])]
        (mk_let [BVI.Op (ClosLang.MemOp (ClosLang.CopyByte false),
                  [mk_var 3; mk_var 4; mk_var 0; mk_const 0; mk_var 1])]
          (mk_call concat_byte_location
            [BVI.Op (ClosLang.MemOp ClosLang.El, [mk_const 1; mk_var 3]);
             BVI.Op (ClosLang.IntOp ClosLang.Add, [mk_var 4; mk_var 1]);
             mk_var 5])))))

(* Generate all stub functions *)
let stubs start n =
  let (alloc_arity, alloc_code) = alloc_global_code in
  let (copy_arity, copy_code) = copy_globals_code in
  let (init_arity, init_code) = init_globals_code start n in
  let (list_arity, list_code) = list_length_code in
  let (from_arity, from_code) = from_list_byte_code in
  let (to_arity, to_code) = to_list_byte_code in
  let (sum_arity, sum_code) = sum_list_length_code in
  let (concat_arity, concat_code) = concat_byte_code in
  [(alloc_global_location, alloc_arity, alloc_code);
   (copy_globals_location, copy_arity, copy_code);
   (init_globals_location, init_arity, init_code);
   (list_length_location, list_arity, list_code);
   (from_list_byte_location, from_arity, from_code);
   (to_list_byte_location, to_arity, to_code);
   (sum_list_length_location, sum_arity, sum_code);
   (concat_byte_location, concat_arity, concat_code)]

(* ========== Program Compilation ========== *)

(* Compile program with global allocation count *)
let compile_prog start n prog =
  let k = alloc_glob_count (List.map (fun (_, _, p) -> p) prog) in
  let (code, n1) = compile_list n prog in
  (init_globals_location, stubs (num_stubs + nss * start) k @ code, n1)

(* ========== Configuration ========== *)

type config = {
  inline_size_limit : int;
  exp_cut : int;
  split_main_at_seq : bool;
  next_name1 : int;
  next_name2 : int;
}

let default_config = {
  inline_size_limit = 10;
  exp_cut = 1000;
  split_main_at_seq = true;
  next_name1 = num_stubs + 1;
  next_name2 = num_stubs + 2;
}

(* ========== Top-Level Compilation ========== *)

(* Top-level compile with full optimization pipeline *)
let compile start c _names prog =
  (* Apply inlining optimization - returns (inlines, optimized_prog) *)
  let (_inlines, prog_inlined) = Bvl_inline.compile_prog
    c.inline_size_limit c.split_main_at_seq c.exp_cut prog in
  (* Compile to BVI *)
  let (loc, code, _n1) = compile_prog start 0 prog_inlined in
  (* Apply tail recursion optimization *)
  let (n2, code_opt) = Bvi_tailrec.compile_prog (num_stubs + 2) code in
  (loc, code_opt, n2)

(* Compile with default config *)
let compile_with_default prog =
  compile 0 default_config [] prog
