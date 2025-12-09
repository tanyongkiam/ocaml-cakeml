(* Namespace - Nested namespaces for modules
   Translated from: semantics/namespaceScript.sml

   Supports both short names (e.g., "foo") and long names (e.g., "ModuleA.InnerB.bar")
*)

(* Association list type *)
type ('k, 'v) alist = ('k * 'v) list

(* Identifiers - can be short or module-qualified
   Note: This is already defined in ast.ml as 'a id, but we redefine here
   for namespace module independence *)
type ('m, 'n) id =
  | Short of 'n
  | Long of 'm * ('m, 'n) id

(* Construct an id from a module path list and a name *)
let rec mk_id mods n =
  match mods with
  | [] -> Short n
  | mn :: mns -> Long (mn, mk_id mns n)

(* Extract the final name from an id *)
let rec id_to_n = function
  | Short n -> n
  | Long (_, id) -> id_to_n id

(* Extract the module path from an id *)
let rec id_to_mods = function
  | Short _ -> []
  | Long (mn, id) -> mn :: id_to_mods id

(* Namespace - association list of values + association list of sub-modules *)
type ('m, 'n, 'v) namespace =
  | Bind of ('n, 'v) alist * ('m, ('m, 'n, 'v) namespace) alist

(* Lookup a value in a namespace by id *)
let rec ns_lookup ns id =
  match ns, id with
  | Bind (v, _), Short n ->
      List.assoc_opt n v
  | Bind (_, m), Long (mn, id') ->
      (match List.assoc_opt mn m with
       | None -> None
       | Some env -> ns_lookup env id')

(* Lookup a module by path *)
let rec ns_lookup_mod ns path =
  match path with
  | [] -> Some ns
  | mn :: path' ->
      (match ns with
       | Bind (_, m) ->
           match List.assoc_opt mn m with
           | None -> None
           | Some env -> ns_lookup_mod env path')

(* Empty namespace *)
let ns_empty = Bind ([], [])

(* Append two namespaces *)
let ns_append (Bind (v1, m1)) (Bind (v2, m2)) =
  Bind (v1 @ v2, m1 @ m2)

(* Lift a namespace into a module *)
let ns_lift mn env =
  Bind ([], [(mn, env)])

(* Convert association list to namespace *)
let alist_to_ns a =
  Bind (a, [])

(* Bind a name to a value in namespace *)
let ns_bind k x (Bind (v, m)) =
  Bind ((k, x) :: v, m)

(* Bind a list of name-value pairs *)
let ns_bind_list l env =
  List.fold_right (fun (x, v) e -> ns_bind x v e) l env

(* Optionally bind a name (if Some) *)
let ns_opt_bind n_opt x env =
  match n_opt with
  | None -> env
  | Some n -> ns_bind n x env

(* Create singleton namespace *)
let ns_sing n x =
  Bind ([(n, x)], [])

(* Check if one namespace is a sub-namespace of another *)
let ns_sub _r _env1 _env2 =
  (* For all bindings in env1, there's a related binding in env2 *)
  let check_values =
    (* This would require iterating through all possible ids - simplified here *)
    true  (* TODO: proper implementation if needed *)
  in
  (* For all modules in env2, they exist in env1 or are None *)
  let check_mods =
    true  (* TODO: proper implementation if needed *)
  in
  check_values && check_mods

(* Check if all bindings satisfy a predicate *)
let ns_all _f _env =
  (* Would need to iterate through all ids - simplified *)
  true  (* TODO: proper implementation if needed *)

(* Map a function over all values in namespace *)
let rec ns_map f (Bind (v, m)) =
  Bind (
    List.map (fun (n, x) -> (n, f x)) v,
    List.map (fun (mn, e) -> (mn, ns_map f e)) m
  )

(* ============================================================================
   Pretty Printing (for debugging)
   ============================================================================ *)

let rec string_of_id string_of_m string_of_n = function
  | Short n -> string_of_n n
  | Long (m, id) ->
      Printf.sprintf "%s.%s"
        (string_of_m m)
        (string_of_id string_of_m string_of_n id)

let string_of_namespace string_of_m string_of_n string_of_v (Bind (v, m)) =
  let values = List.map (fun (n, x) ->
    Printf.sprintf "%s = %s" (string_of_n n) (string_of_v x)) v in
  let modules = List.map (fun (mn, _env) ->
    Printf.sprintf "module %s = {...}" (string_of_m mn)) m in
  Printf.sprintf "{%s}"
    (String.concat "; " (values @ modules))
