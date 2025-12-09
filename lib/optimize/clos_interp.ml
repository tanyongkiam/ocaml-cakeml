(* Implementation of interpreter for closLang expressions written in closLang.
   Translated from compiler/backend/clos_interpScript.sml *)

open ClosLang

(* Check if operation can be interpreted *)
let can_interpret_op op len =
  match op with
  | BlockOp (Cons tag) -> len = 0 || tag < 3
  | IntOp (Const _) -> len = 0
  | GlobOp (Global _) -> len = 0
  | BlockOp (Constant _) -> len = 0
  | _ -> false

(* Check if expression can be interpreted *)
let rec can_interpret = function
  | Var _ -> true
  | If (_, e1, e2, e3) ->
      can_interpret e1 && can_interpret e2 && can_interpret e3
  | Let (_, es, e) ->
      can_interpret e && can_interpret_list es
  | Op (_, p, es) ->
      can_interpret_op p (List.length es) && can_interpret_list es
  | Raise (_, e) -> can_interpret e
  | Tick (_, e) -> can_interpret e
  | Fn _ -> false
  | Handle (_, e1, e2) ->
      can_interpret e1 && can_interpret e2
  | Call _ -> false
  | App (_, opt, e, es) ->
      opt = None && can_interpret e && can_interpret_list es && List.length es = 1
  | Letrec _ -> false

and can_interpret_list es =
  List.for_all can_interpret es

(* Check size - returns remaining budget (0 means exceeded) *)
let check_size_op k op len =
  match op with
  | BlockOp (Cons _) -> if len = 0 then k else k - 1
  | IntOp (Const _) -> k
  | GlobOp (Global _) -> k
  | _ -> k - 1

let rec check_size k = function
  | Var _ -> k
  | If (_, e1, e2, e3) ->
      let k = check_size k e1 in
      if k = 0 then 0 else
        let k = check_size k e2 in
        if k = 0 then 0 else
          check_size k e3
  | Let (_, es, e) ->
      let k = check_size_list k es in
      if k = 0 then 0 else
        check_size k e
  | Op (_, p, es) ->
      let k = check_size_op k p (List.length es) in
      if k = 0 then 0 else
        check_size_list k es
  | Raise (_, e) -> check_size k e
  | Tick (_, e) -> check_size k e
  | Fn _ -> k
  | Handle (_, e1, e2) ->
      let k = check_size k e1 in
      if k = 0 then 0 else
        check_size k e2
  | Call _ -> k
  | App (_, _, e, es) ->
      let k = check_size (k - 1) e in
      if k = 0 then 0 else
        check_size_list k es
  | Letrec _ -> k

and check_size_list k = function
  | [] -> k
  | x :: xs ->
      let k = check_size k x in
      if k = 0 then 0 else
        check_size_list k xs

(* Check if expression has non-trivial size *)
let nontrivial_size e =
  check_size 8 e = 0

(* Convert expression to constant representation *)
let to_constant_op op len cs =
  match op with
  | IntOp (Const i) -> ConstCons (1, [ConstInt i])
  | BlockOp (Constant c) -> ConstCons (1, [c])
  | GlobOp (Global n) -> ConstCons (2, [ConstInt n])
  | BlockOp (Cons tag) ->
      if len = 0 then
        ConstCons (1, [ConstCons (tag, [])])
      else
        ConstCons (tag + 5, [cs])
  | _ -> ConstInt 0

let rec to_constant = function
  | Var (_, n) -> ConstCons (0, [ConstInt n])
  | App (_, _, e, es) ->
      let e1_const = match es with
        | [] -> ConstInt 0
        | e1 :: _ -> to_constant e1
      in
      ConstCons (0, [to_constant e; e1_const])
  | If (_, e1, e2, e3) ->
      ConstCons (0, [to_constant e1; to_constant e2; to_constant e3])
  | Let (_, es, e) ->
      ConstCons (1, [to_constant_list es; to_constant e])
  | Op (_, p, es) ->
      to_constant_op p (List.length es) (to_constant_list es)
  | Raise (_, e) ->
      ConstCons (3, [to_constant e])
  | Tick (_, e) ->
      ConstCons (4, [to_constant e])
  | Handle (_, e1, e2) ->
      ConstCons (2, [to_constant e1; to_constant e2])
  | Fn _ -> ConstInt 0
  | Call _ -> ConstInt 0
  | Letrec _ -> ConstInt 0

and to_constant_list = function
  | [] -> ConstCons (0, [])
  | x :: xs -> ConstCons (0, [to_constant x; to_constant_list xs])

(* Helper functions for building interpreter expressions *)

(* Var None n *)
let v n = Var (NoTrace, n)

(* IsCase tag len: If (Op (BlockOp (TagLenEq tag len)) [V 0]) *)
let is_case tag len then_exp else_exp =
  If (NoTrace,
      Op (NoTrace, BlockOp (TagLenEq (tag, len)), [v 0]),
      then_exp,
      else_exp)

(* GetEl n x: Op (BlockOp (ElemAt n)) [x] *)
let get_el n x =
  Op (NoTrace, BlockOp (ElemAt n), [x])

(* CallInterp env x: App (App (App (Op (GlobOp (Global 0)) []) [env]) [Op (BlockOp (Cons 0)) []]) [x] *)
let call_interp env x =
  App (NoTrace, None,
       App (NoTrace, None,
            App (NoTrace, None,
                 Op (NoTrace, GlobOp (Global 0), []),
                 [env]),
            [Op (NoTrace, BlockOp (Cons 0), [])]),
       [x])

(* CallInterpList env x: App (App (App (Op (GlobOp (Global 0)) []) [env]) [Op (BlockOp (Cons 1)) []]) [x] *)
let call_interp_list env x =
  App (NoTrace, None,
       App (NoTrace, None,
            App (NoTrace, None,
                 Op (NoTrace, GlobOp (Global 0), []),
                 [env]),
            [Op (NoTrace, BlockOp (Cons 1), [])]),
       [x])

(* clos_interp_el: element access helper for interpreter *)
let clos_interp_el =
  If (NoTrace,
      Op (NoTrace, BlockOp (EqualConst (Int 0)), [v 1]),
      get_el 0 (v 0),
      App (NoTrace, None,
           App (NoTrace, None,
                v 2,
                [Op (NoTrace, IntOp Sub, [Op (NoTrace, IntOp (Const 1), []); v 1])]),
           [get_el 1 (v 0)]))

(* clos_interp_rev: reverse list helper for interpreter *)
let clos_interp_rev =
  If (NoTrace,
      Op (NoTrace, BlockOp (LenEq 0), [v 1]),
      v 0,
      App (NoTrace, None,
           App (NoTrace, None,
                v 2,
                [get_el 1 (v 1)]),
           [Op (NoTrace, BlockOp (Cons 0), [v 0; get_el 0 (v 1)])]))

(* clos_interpreter_body: main body of the interpreter *)
let clos_interpreter_body =
  If (NoTrace, v 1, (* is _list version *)
      If (NoTrace,
          Op (NoTrace, BlockOp (LenEq 0), [v 0]),
          v 0,
          Let (NoTrace,
               [call_interp (v 2) (get_el 0 (v 0));
                call_interp_list (v 2) (get_el 1 (v 0))],
               Op (NoTrace, BlockOp (Cons 0), [v 1; v 0]))),
      (* normal cases *)
      is_case 0 2 (* App *)
        (App (NoTrace, None,
              call_interp (v 2) (get_el 0 (v 0)),
              [call_interp (v 2) (get_el 1 (v 0))]))
        (is_case 1 1 (* Constant *)
           (get_el 0 (v 0))
           (is_case 2 1 (* Global *)
              (Op (NoTrace, GlobOp (Global 0), [get_el 0 (v 0)]))
              (is_case 0 1 (* Var *)
                 (Letrec ([], None, None,
                          [(1, Fn ("", None, None, 1, clos_interp_el))],
                          App (NoTrace, None,
                               App (NoTrace, None,
                                    v 0,
                                    [get_el 0 (v 1)]),
                               [v 3])))
                 (is_case 1 2 (* Let *)
                    (Let (NoTrace,
                          [call_interp_list (v 2) (get_el 0 (v 0))],
                          call_interp
                            (Op (NoTrace, BlockOp ListAppend, [v 3; v 0]))
                            (get_el 1 (v 1))))
                    (is_case 2 2 (* Handle *)
                       (Handle (NoTrace,
                                call_interp (v 2) (get_el 0 (v 0)),
                                call_interp
                                  (Op (NoTrace, BlockOp (Cons 0), [v 3; v 0]))
                                  (get_el 1 (v 1))))
                       (is_case 0 3 (* If *)
                          (If (NoTrace,
                               call_interp (v 2) (get_el 0 (v 0)),
                               call_interp (v 2) (get_el 1 (v 0)),
                               call_interp (v 2) (get_el 2 (v 0))))
                          (is_case 3 1 (* Raise *)
                             (Raise (NoTrace, call_interp (v 2) (get_el 0 (v 0))))
                             (is_case 4 1 (* Tick *)
                                (call_interp (v 2) (get_el 0 (v 0)))
                                (* Cons for non-empty payload *)
                                (Let (NoTrace,
                                     [call_interp_list (v 2) (get_el 0 (v 0))],
                                     Letrec ([], None, None,
                                             [(1, Fn ("", None, None, 1, clos_interp_rev))],
                                             Let (NoTrace,
                                                  [App (NoTrace, None,
                                                        App (NoTrace, None,
                                                             v 0,
                                                             [v 1]),
                                                        [Op (NoTrace, BlockOp (Cons 0), [])])],
                                                  Let (NoTrace,
                                                       [v 3],
                                                       is_case 5 1 (* Cons 0 *)
                                                         (Op (NoTrace, BlockOp (FromList 0), [v 1]))
                                                         (is_case 6 1 (* Cons 1 *)
                                                            (Op (NoTrace, BlockOp (FromList 1), [v 1]))
                                                            (is_case 7 1 (* Cons 2 *)
                                                               (Op (NoTrace, BlockOp (FromList 2), [v 1]))
                                                               (Op (NoTrace, BlockOp (Cons 0), []))))))))))))))))))

(* clos_interpreter: the main interpreter function *)
let clos_interpreter =
  Fn ("env", None, None, 1,
      Fn ("exp", None, None, 1,
          clos_interpreter_body))

(* opt_interp: optionally insert interpreter call *)
let opt_interp e =
  if can_interpret e && nontrivial_size e then
    Some (call_interp
            (Op (NoTrace, BlockOp (Cons 0), []))
            (Op (NoTrace, BlockOp (Constant (to_constant e)), [])))
  else
    None

(* opt_interp1: insert interpreter or keep original *)
let opt_interp1 e =
  match opt_interp e with
  | Some x -> x
  | None -> e

(* insert_interp1: insert interpreter call in Let expressions *)
let insert_interp1 e =
  match opt_interp e with
  | Some x -> x
  | None ->
      match e with
      | Let (_, ys, y) ->
          Let (NoTrace, List.map opt_interp1 ys, y)
      | _ -> e

(* compile_init: generate initialization code *)
let compile_init b =
  Let (NoTrace,
       [Op (NoTrace, GlobOp AllocGlobal, [Op (NoTrace, IntOp (Const 1), [])]);
        if b then
          Fn ("clos_interpreter", None, None, 1, clos_interpreter)
        else
          Op (NoTrace, BlockOp (Cons 0), [])],
       Op (NoTrace, GlobOp (SetGlobal 0), [Var (NoTrace, 1)]))

(* attach_interpreter: attach interpreter to program *)
let attach_interpreter xs =
  compile_init (ClosLang.has_install_list xs) :: xs

(* insert_interp: insert interpreter calls in all expressions *)
let insert_interp xs =
  List.map insert_interp1 xs
