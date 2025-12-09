(* flat_to_clos.ml - Translate flatLang to closLang
   Translated from: compiler/backend/flat_to_closScript.sml

   This phase:
   - Converts explicit variable names to de Bruijn indices
   - Makes all division-by-zero and bounds check exceptions explicit
   - Performs simple optimizations (nop removal, constant folding)
*)

open Common

(* Module aliases for clarity *)
module FL = FlatLang
module CL = ClosLang

(* ========== Helper Functions ========== *)

(* Check if pattern list is a single Pvar *)
let dest_pat = function
  | [(FL.Pvar v, h)] -> Some (v, h)
  | _ -> None

(* Compile a literal to closLang *)
let compile_lit t = function
  | IntLit i -> CL.Op (t, CL.IntOp (CL.Const i), [])
  | Char c -> CL.Op (t, CL.IntOp (CL.Const (Char.code c)), [])
  | StrLit s -> CL.Op (t, CL.BlockOp (CL.Constant (CL.ConstStr s)), [])
  | Word8 b -> CL.Op (t, CL.IntOp (CL.Const b), [])
  | Word64 w -> CL.Op (t, CL.BlockOp (CL.Constant (CL.ConstWord64 w)), [])
  | Float64 w -> CL.Op (t, CL.BlockOp (CL.Constant (CL.ConstWord64 w)), [])

(* Helper: if xs = [x], apply f x; otherwise bind all to Var 0 *)
let arg1 xs f =
  match xs with
  | [x] -> f x
  | _ -> CL.Let (NoTrace, xs, CL.Var (NoTrace, 0))

(* Helper: if xs = [x; y], apply f x y; otherwise bind all to Var 0 *)
let arg2 xs f =
  match xs with
  | [x; y] -> f x y
  | _ -> CL.Let (NoTrace, xs, CL.Var (NoTrace, 0))

(* Join strings for function names: if x is empty, return y; else "x_y" *)
let join_strings x y =
  if String.length x = 0 then y
  else x ^ "_" ^ y

(* Find index of value in environment (returns De Bruijn index) *)
let rec findi v m =
  match m with
  | [] -> 0  (* Not found - return 0 (shouldn't happen in well-formed programs) *)
  | x :: xs ->
      if x = v then 0
      else 1 + findi v xs

(* Bounds checking helpers for byte copy operations *)
let copy_byte_str t =
  (* CopyByteStr with full bounds checking *)
  let open CL in
  If (t,
    Op (t, IntOp Less, [Op (t, IntOp (Const 0), []); Var (t, 2)]),
    Raise (t, Op (t, BlockOp (Cons subscript_tag), [])),
    If (t,
      Op (t, IntOp Less, [Op (t, IntOp (Const 0), []); Var (t, 1)]),
      Raise (t, Op (t, BlockOp (Cons subscript_tag), [])),
      If (t,
        Op (t, MemOp (BoundsCheckByte true), [
          Op (t, IntOp Add, [Var (t, 2); Var (t, 1)]);
          Var (t, 0)
        ]),
        Op (t, MemOp (CopyByte true), [Var (t, 0); Var (t, 1); Var (t, 2)]),
        Raise (t, Op (t, BlockOp (Cons subscript_tag), []))
      )
    )
  )

let copy_byte_aw8 t =
  (* CopyByteAw8 with bounds checking *)
  let open CL in
  If (t,
    Op (t, IntOp Less, [Op (t, IntOp (Const 0), []); Var (t, 2)]),
    Raise (t, Op (t, BlockOp (Cons subscript_tag), [])),
    If (t,
      Op (t, IntOp Less, [Op (t, IntOp (Const 0), []); Var (t, 1)]),
      Raise (t, Op (t, BlockOp (Cons subscript_tag), [])),
      If (t,
        Op (t, IntOp Less, [Op (t, IntOp (Const 0), []); Var (t, 0)]),
        Raise (t, Op (t, BlockOp (Cons subscript_tag), [])),
        If (t,
          Op (t, MemOp (BoundsCheckByte true), [
            Op (t, IntOp Add, [Var (t, 2); Var (t, 0)]);
            Var (t, 1)
          ]),
          Op (t, MemOp (CopyByte false), [
            Var (t, 0); Var (t, 1); Var (t, 2); Var (t, 3); Var (t, 4)
          ]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), []))
        )
      )
    )
  )

(* Detect no-op operations *)
let dest_nop op es =
  match (op, es) with
  | (FL.WordFromInt W8, [FL.App (_, FL.Ord, [x])]) -> Some x
  | (FL.Chr, [FL.App (_, FL.WordToInt W8, [x])]) -> Some x
  | _ -> None

(* Try to extract a constant from a closLang expression *)
let dest_constant = function
  | CL.Op (_, CL.BlockOp (CL.Constant c), []) -> Some c
  | CL.Op (_, CL.IntOp (CL.Const i), []) -> Some (CL.ConstInt i)
  | CL.Op (_, CL.BlockOp (CL.Cons n), []) -> Some (CL.ConstCons (n, []))
  | _ -> None

(* Try to extract constants from a list of expressions *)
let rec dest_constants = function
  | [] -> Some []
  | c :: cs ->
      match dest_constant c with
      | None -> None
      | Some x ->
          match dest_constants cs with
          | None -> None
          | Some xs -> Some (x :: xs)

(* Smart constructor: if all args are constants, create a single Constant *)
let smart_cons t tag xs =
  if xs = [] then
    CL.Op (t, CL.BlockOp (CL.Cons tag), [])
  else
    match dest_constants xs with
    | None -> CL.Op (t, CL.BlockOp (CL.Cons tag), xs)
    | Some cs -> CL.Op (t, CL.BlockOp (CL.Constant (CL.ConstCons (tag, List.rev cs))), [])

(* ========== Operation Compilation ========== *)

(* Compile flatLang operations to closLang *)
let compile_op t op xs =
  let open CL in
  match op with
  | FL.Opapp -> arg2 xs (fun x f -> App (t, None, f, [x]))

  | FL.TagLenEq (tag, n) -> Op (t, BlockOp (TagLenEq (tag, n)), xs)
  | FL.LenEq n -> Op (t, BlockOp (LenEq n), xs)

  | FL.El n -> arg1 xs (fun x -> Op (t, MemOp El, [Op (NoTrace, IntOp (Const n), []); x]))

  | FL.Ord -> arg1 xs (fun x -> x)

  | FL.Chr ->
      Let (t, xs,
        If (t,
          Op (t, IntOp Less, [Op (NoTrace, IntOp (Const 0), []); Var (t, 0)]),
          Raise (t, Op (t, BlockOp (Cons chr_tag), [])),
          If (t,
            Op (t, IntOp Less, [Var (t, 0); Op (NoTrace, IntOp (Const 255), [])]),
            Raise (t, Op (t, BlockOp (Cons chr_tag), [])),
            Var (t, 0)
          )
        )
      )

  | FL.Opassign -> arg2 xs (fun x y -> Op (t, MemOp Update, [x; Op (NoTrace, IntOp (Const 0), []); y]))
  | FL.Opref -> Op (t, MemOp Ref, xs)
  | FL.ConfigGC -> Op (t, MemOp ConfigGC, xs)

  (* Comparison operations *)
  | FL.Opb Lt -> Op (t, IntOp Less, xs)
  | FL.Opb Gt -> Op (t, IntOp Greater, xs)
  | FL.Opb Leq -> Op (t, IntOp LessEq, xs)
  | FL.Opb Geq -> Op (t, IntOp GreaterEq, xs)

  (* Arithmetic operations *)
  | FL.Opn Plus -> Op (t, IntOp Add, xs)
  | FL.Opn Minus -> Op (t, IntOp Sub, xs)
  | FL.Opn Times -> Op (t, IntOp Mult, xs)

  (* Division with explicit zero check *)
  | FL.Opn Divide ->
      Let (t, xs,
        If (t,
          Op (t, BlockOp Equal, [Var (t, 0); Op (t, IntOp (Const 0), [])]),
          Raise (t, Op (t, BlockOp (Cons div_tag), [])),
          Op (t, IntOp Div, [Var (t, 0); Var (t, 1)])
        )
      )

  (* Modulo with explicit zero check *)
  | FL.Opn Modulo ->
      Let (t, xs,
        If (t,
          Op (t, BlockOp Equal, [Var (t, 0); Op (t, IntOp (Const 0), [])]),
          Raise (t, Op (t, BlockOp (Cons div_tag), [])),
          Op (t, IntOp Mod, [Var (t, 0); Var (t, 1)])
        )
      )

  (* Global variable operations *)
  | FL.GlobalVarAlloc n ->
      Let (t, xs, Op (t, GlobOp AllocGlobal, [Op (t, IntOp (Const n), [])]))
  | FL.GlobalVarInit n -> Op (t, GlobOp (SetGlobal (n + 1)), xs)
  | FL.GlobalVarLookup n -> Op (t, GlobOp (Global (n + 1)), xs)

  | FL.Equality -> Op (t, BlockOp Equal, xs)
  | FL.FFI n -> Op (t, FFI n, xs)
  | FL.ListAppend -> Op (t, BlockOp ListAppend, xs)

  (* Vector and array length *)
  | FL.Vlength -> Op (t, BlockOp LengthBlock, xs)
  | FL.Alength -> Op (t, MemOp Length, xs)

  (* String operations *)
  | FL.Implode -> Op (t, MemOp FromListByte, xs)
  | FL.Explode -> Op (t, MemOp ToListByte, xs)
  | FL.Strlen -> Op (t, MemOp LengthByteVec, xs)
  | FL.Strcat -> Op (t, MemOp ConcatByteVec, xs)

  (* Byte copy operations with bounds checking *)
  | FL.CopyStrStr -> Let (t, xs, copy_byte_str t)
  | FL.CopyStrAw8 -> Let (t, xs, copy_byte_aw8 t)
  | FL.CopyAw8Str -> Let (t, xs, copy_byte_str t)
  | FL.CopyAw8Aw8 -> Let (t, xs, copy_byte_aw8 t)
  | FL.Aw8xor_unsafe -> Op (t, MemOp XorByte, xs)

  | FL.VfromList -> Op (t, BlockOp (FromList 0), xs)

  (* Test operations *)
  | FL.Test (test, test_ty) ->
      (match test_ty with
       | BoolT -> Op (t, BlockOp (BoolTest test), xs)
       | CharT -> Op (t, WordOp (WordTest (W8, test)), xs)
       | WordT W8 -> Op (t, WordOp (WordTest (W8, test)), xs)
       | _ -> Op (t, BlockOp Equal, xs))

  (* Word conversions *)
  | FL.WordFromInt W64 -> Op (t, WordOp WordFromInt, xs)
  | FL.WordToInt W64 -> Op (t, WordOp WordToInt, xs)
  | FL.WordFromInt W8 -> arg1 xs (fun x -> Op (t, IntOp Mod, [Op (t, IntOp (Const 256), []); x]))
  | FL.WordToInt W8 -> arg1 xs (fun x -> x)

  (* Array operations *)
  | FL.Aw8length -> Op (t, MemOp LengthByte, xs)
  | FL.AallocFixed -> Op (t, MemOp Ref, xs)

  | FL.Aalloc ->
      Let (t, xs,
        If (t,
          Op (t, IntOp Less, [Op (t, IntOp (Const 0), []); Var (t, 1)]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), [])),
          Op (t, MemOp RefArray, [Var (t, 0); Var (t, 1)])
        )
      )

  | FL.Aw8alloc ->
      Let (t, xs,
        If (t,
          Op (t, IntOp Less, [Op (t, IntOp (Const 0), []); Var (t, 1)]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), [])),
          Op (t, MemOp (RefByte false), [Var (t, 0); Var (t, 1)])
        )
      )

  (* Vector subscript with bounds check *)
  | FL.Vsub ->
      Let (t, xs,
        If (t,
          Op (t, BlockOp BoundsCheckBlock, [Var (t, 0); Var (t, 1)]),
          Op (t, MemOp El, [Var (t, 0); Var (t, 1)]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), []))
        )
      )

  | FL.Vsub_unsafe -> Op (t, MemOp El, xs)

  (* Array subscript with bounds check *)
  | FL.Asub ->
      Let (t, xs,
        If (t,
          Op (t, MemOp BoundsCheckArray, [Var (t, 0); Var (t, 1)]),
          Op (t, MemOp El, [Var (t, 0); Var (t, 1)]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), []))
        )
      )

  | FL.Asub_unsafe -> Op (t, MemOp El, xs)

  (* Array update with bounds check *)
  | FL.Aupdate ->
      Let (t, xs,
        If (t,
          Op (t, MemOp BoundsCheckArray, [Var (t, 1); Var (t, 2)]),
          Op (t, MemOp Update, [Var (t, 0); Var (t, 1); Var (t, 2)]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), []))
        )
      )

  | FL.Aupdate_unsafe -> Op (t, MemOp Update, xs)

  (* Byte array subscript with bounds check *)
  | FL.Aw8sub ->
      Let (t, xs,
        If (t,
          Op (t, MemOp (BoundsCheckByte false), [Var (t, 0); Var (t, 1)]),
          Op (t, MemOp DerefByte, [Var (t, 0); Var (t, 1)]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), []))
        )
      )

  | FL.Aw8sub_unsafe -> Op (t, MemOp DerefByte, xs)

  (* Byte array update with bounds check *)
  | FL.Aw8update ->
      Let (t, xs,
        If (t,
          Op (t, MemOp (BoundsCheckByte false), [Var (t, 1); Var (t, 2)]),
          Op (t, MemOp UpdateByte, [Var (t, 0); Var (t, 1); Var (t, 2)]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), []))
        )
      )

  | FL.Aw8update_unsafe -> Op (t, MemOp UpdateByte, xs)

  (* String subscript with bounds check *)
  | FL.Strsub ->
      Let (t, xs,
        If (t,
          Op (t, MemOp (BoundsCheckByte false), [Var (t, 0); Var (t, 1)]),
          Op (t, MemOp DerefByteVec, [Var (t, 0); Var (t, 1)]),
          Raise (t, Op (t, BlockOp (Cons subscript_tag), []))
        )
      )

  (* Floating-point operations *)
  | FL.FP_cmp c -> Op (t, WordOp (FP_cmp c), xs)
  | FL.FP_uop c -> Op (t, WordOp (FP_uop c), xs)
  | FL.FP_bop c -> Op (t, WordOp (FP_bop c), xs)
  | FL.FP_top c -> Op (t, WordOp (FP_top c), xs)

  (* Word operations *)
  | FL.Shift (x1, x2, x3) -> Op (t, WordOp (WordShift (x1, x2, x3)), xs)
  | FL.Opw (x1, x2) -> Op (t, WordOp (WordOpw (x1, x2)), xs)

  (* Special operations *)
  | FL.Eval -> Op (t, Install, xs)
  | FL.FpFromWord -> Let (NoTrace, xs, Var (NoTrace, 0))
  | FL.FpToWord -> Let (NoTrace, xs, Var (NoTrace, 0))
  | FL.ThunkOp op -> Op (t, ThunkOp op, xs)

  (* Catch-all for any remaining operations *)
  | _ -> Let (NoTrace, xs, Var (NoTrace, 0))

(* ========== Main Compilation ========== *)

(* Compile flatLang expressions to closLang
   m is the environment: list of variable names (De Bruijn indexed) *)
let rec compile m exps =
  match exps with
  | [] -> []
  | [x] -> compile_single m x
  | x :: y :: xs -> compile m [x] @ compile m (y :: xs)

and compile_single m = function
  | FL.Raise (t, e) ->
      let ce = List.hd (compile m [e]) in
      [CL.Raise (t, ce)]

  | FL.Lit (t, l) ->
      [compile_lit t l]

  | FL.Var_local (t, v) ->
      [CL.Var (t, findi (Some v) m)]

  | FL.Con (t, n, es) ->
      let tag = match n with Some (t, _) -> t | None -> 0 in
      let ces = compile m (List.rev es) in
      [smart_cons t tag ces]

  | FL.App (t, op, es) ->
      (match dest_nop op es with
       | Some e -> compile m [e]
       | None ->
           let ces = compile m (List.rev es) in
           [compile_op t op ces])

  | FL.Fun (fname, v, e) ->
      (* Use the function name directly *)
      let ce = List.hd (compile (Some v :: m) [e]) in
      [CL.Fn (fname, None, None, 1, ce)]

  | FL.If (t, x1, x2, x3) ->
      let c1 = List.hd (compile m [x1]) in
      let c2 = List.hd (compile m [x2]) in
      let c3 = List.hd (compile m [x3]) in
      [CL.If (t, c1, c2, c3)]

  | FL.Let (t, vo, e1, e2) ->
      let c1 = compile m [e1] in
      let c2 = List.hd (compile (vo :: m) [e2]) in
      [CL.Let (t, c1, c2)]

  | FL.Mat (_t, _e, _pes) ->
      (* Pattern matching should have been eliminated by flat_pattern *)
      [CL.Op (NoTrace, CL.IntOp (CL.Const 0), [])]

  | FL.Handle (t, e, pes) ->
      (match dest_pat pes with
       | Some (v, h) ->
           let ce = List.hd (compile m [e]) in
           let ch = List.hd (compile (Some v :: m) [h]) in
           [CL.Handle (t, ce, ch)]
       | None ->
           (* If pattern is not a simple Pvar, just compile the expression *)
           compile m [e])

  | FL.Letrec (_t, funs, e) ->
      let fun_names = List.map (fun (f, _, _) -> Some f) funs in
      let new_m = fun_names @ m in
      let compiled_funs = List.map (fun (f, v, x) ->
        let cx = List.hd (compile (Some v :: new_m) [x]) in
        (f, 1, cx)
      ) funs in
      let ce = List.hd (compile new_m [e]) in
      (* Extract just function names and bodies *)
      let names = List.map (fun (name, _, _) -> name) compiled_funs in
      let bodies = List.map (fun (_, arity, body) -> (arity, body)) compiled_funs in
      [CL.Letrec (names, None, None, bodies, ce)]

(* Compile declarations *)
let rec compile_decs = function
  | [] -> []
  | FL.Dlet e :: xs ->
      compile [] [e] @ compile_decs xs
  | _ :: xs ->
      compile_decs xs

(* Compile program - stub for now *)
let compile_prog xs =
  Clos_interp.attach_interpreter (compile_decs xs)

(* Incremental compilation *)
let inc_compile_decs decs =
  let xs = compile_decs decs @ compile_decs [FL.Dlet (FL.Con (NoTrace, None, []))] in
  (Clos_interp.insert_interp xs, [])
