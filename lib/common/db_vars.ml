(* lib/common/db_vars.ml - De Bruijn variable tracking
   Translated from: compiler/backend/db_varsScript.sml

   Minimal implementation with just what's needed for bvl_handle.
   This tracks variable usage in expressions using De Bruijn indices.
*)

open Common

(* Database variable set - tracks which variables are used *)
type db_var_set =
  | Empty
  | Var of int
  | Shift of int * db_var_set
  | Union of db_var_set * db_var_set

(* Smart constructor for Union - avoids creating trivial unions *)
let mk_Union t1 t2 =
  match t1, t2 with
  | Empty, _ -> t2
  | _, Empty -> t1
  | _, _ -> Union (t1, t2)

(* Convert db_var_set to IntSet *)
let rec db_to_set_acc (n : int) (db : db_var_set) (s : IntSet.t) : IntSet.t =
  match db with
  | Empty -> s
  | Var v ->
      if v < n then s
      else IntSet.add (v - n) s
  | Shift (k, d) -> db_to_set_acc (n + k) d s
  | Union (v1, v2) ->
      let s1 = db_to_set_acc n v1 s in
      db_to_set_acc n v2 s1

let db_to_set (db : db_var_set) : IntSet.t =
  db_to_set_acc 0 db IntSet.empty

(* Create db_var_set from list of variables *)
let vars_from_list (vs : int list) : db_var_set =
  List.fold_left (fun s1 v -> mk_Union (Var v) s1) Empty vs

(* Convert db_var_set to list of variables (for debugging) *)
let vars_to_list (db : db_var_set) : int list =
  IntSet.elements (db_to_set db)

(* Pretty printing *)
let rec string_of_db_var_set = function
  | Empty -> "Empty"
  | Var v -> Printf.sprintf "Var(%d)" v
  | Shift (k, d) -> Printf.sprintf "Shift(%d, %s)" k (string_of_db_var_set d)
  | Union (v1, v2) -> Printf.sprintf "Union(%s, %s)"
      (string_of_db_var_set v1) (string_of_db_var_set v2)
