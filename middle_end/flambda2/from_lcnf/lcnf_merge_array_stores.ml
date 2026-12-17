(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(* Lean's library takes an element out of an array before it computes the one to
   put back, as [Array.modify] does, by storing a placeholder in its place. An
   update of an array copies a path of its tree, so that store costs one copy
   for nothing: [set (set a i x) i y] is [set a i y] when the array in between
   is used for nothing else, since a store at an index does not change the size
   of the array or the other elements.

   The unchecked stores of the runtime stop the program if the index is out of
   bounds. The first store is only left out after an unchecked read of the same
   array at the same index, which would have stopped the program first: the
   index is then in bounds and neither store stops it. Without the read, the
   program would stop later than it did, or not at all if the second store is
   not reached. *)

module L = Lcnf
module Int = Numbers.Int

type array_index =
  | Nat_index
  | Usize_index

type array_access =
  | Read of array_index
  | Store of array_index

let array_access_of_extern c_name =
  match c_name with
  | "lean_array_fget" | "lean_array_fget_borrowed" -> Some (Read Nat_index)
  | "lean_array_uget" | "lean_array_uget_borrowed" -> Some (Read Usize_index)
  | "lean_array_fset" -> Some (Store Nat_index)
  | "lean_array_uset" -> Some (Store Usize_index)
  | _ -> None

let var_of_arg (arg : L.arg) =
  match arg with Var var -> Some var | Erased_arg -> None

type array_operation =
  { name : string;
    access : array_access;
    array : L.var;
    index : L.var;
    args : L.arg list
  }

(** What [value] does to an array, if it is a call of one of the unchecked
    operations on variables: both take a type, the array and the index first and
    a proof last, and a store takes the element before the proof. *)
let array_operation ~access (value : L.value) =
  match value with
  | Fap (name, args) -> (
    match access name, List.map var_of_arg args with
    | Some (Read _ as access), [None; Some array; Some index; None]
    | ( Some (Store _ as access),
        [None; Some array; Some index; Some (_ : L.var); None] ) ->
      Some { name; access; array; index; args }
    | (Some (Read _ | Store _) | None), _ -> None)
  | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _ | Uproj _
  | Sproj _ | Pap _ | Box _ | Unbox _ | Ctor_index _ | Unsupported_value _ ->
    None

(** What is known of the variables of the code of a declaration: how many times
    each is used, and, for one that is the array of a store, the variable bound
    to the result of that store and the store. As each variable is bound once,
    all its uses are in the scope of its binding. *)
type uses =
  { counts : int Int.Tbl.t;
    stored_into : (L.var * array_operation) Int.Tbl.t
  }

let count uses var = Option.value (Int.Tbl.find_opt uses.counts var) ~default:0

let use uses var = Int.Tbl.replace uses.counts var (count uses var + 1)

let use_arg uses (arg : L.arg) =
  match arg with Var var -> use uses var | Erased_arg -> ()

let use_value uses (value : L.value) =
  match value with
  | Lit _ | Erased_value | Unsupported_value _ -> ()
  | Ap (closure, args) ->
    use uses closure;
    List.iter (use_arg uses) args
  | Mk (_, args) | Plain_object (_, args) | Fap (_, args) | Pap (_, args) ->
    List.iter (use_arg uses) args
  | Oproj (_, var, _)
  | Uproj (_, var, _)
  | Sproj (_, var, _)
  | Box (_, var)
  | Unbox var
  | Ctor_index (_, var) ->
    use uses var

let rec find_uses ~access uses (c : L.code) =
  match c with
  | Let (binder, value, k) ->
    use_value uses value;
    (match array_operation ~access value with
    | Some ({ access = Store _; array; _ } as store) ->
      Int.Tbl.replace uses.stored_into array (binder.var, store)
    | Some { access = Read _; _ } | None -> ());
    find_uses ~access uses k
  | Jp (_, _, handler, k) ->
    find_uses ~access uses handler;
    find_uses ~access uses k
  | Jmp (_, args) -> List.iter (use_arg uses) args
  | Cases (var, _, alts) ->
    use uses var;
    List.iter
      (fun (alt : L.alt) ->
        match alt with Alt (_, k) | Default k -> find_uses ~access uses k)
      alts
  | Ret var -> use uses var
  | Uset (block, _, var, k) | Sset (block, _, var, k) ->
    use uses block;
    use uses var;
    find_uses ~access uses k
  | Unreach | Unsupported _ -> ()

(** An unchecked read: the array, the index and how the index is given. *)
module Read = struct
  type t = L.var * L.var * array_index

  let compare ((array1, index1, by1) : t) ((array2, index2, by2) : t) =
    let c = Int.compare array1 array2 in
    if c <> 0
    then c
    else
      let c = Int.compare index1 index2 in
      if c <> 0
      then c
      else
        match by1, by2 with
        | Nat_index, Nat_index | Usize_index, Usize_index -> 0
        | Nat_index, Usize_index -> -1
        | Usize_index, Nat_index -> 1
end

module Read_set = Set.Make (Read)

(** [read] holds the unchecked reads made where [c] runs. [redirected] maps the
    variable bound by a store that is to be made into another array to the
    variable it stores into, which is bound by a store left out, and to that
    other array. *)
let rec merge_code ~access ~uses ~redirected ~read (c : L.code) : L.code =
  let merge = merge_code ~access ~uses ~redirected in
  match c with
  | Let (binder, value, k) -> (
    let value : L.value =
      match Int.Tbl.find_opt redirected binder.var with
      | None -> value
      | Some (stored, array) -> (
        match value with
        | Fap (name, args) ->
          Fap
            ( name,
              List.map
                (fun (arg : L.arg) : L.arg ->
                  match var_of_arg arg with
                  | Some var when Int.equal var stored -> Var array
                  | Some _ | None -> arg)
                args )
        | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _
        | Uproj _ | Sproj _ | Pap _ | Box _ | Unbox _ | Ctor_index _
        | Unsupported_value _ ->
          value)
    in
    let operation = array_operation ~access value in
    let second =
      match operation with
      | Some { access = Store by; array; index; name; args = _ }
        when Read_set.mem (array, index, by) read && count uses binder.var = 1
        -> (
        match Int.Tbl.find_opt uses.stored_into binder.var with
        | Some (second, store)
          when String.equal store.name name && Int.equal store.index index ->
          Some (second, array)
        | Some _ | None -> None)
      | Some { access = Store _ | Read _; _ } | None -> None
    in
    match second with
    | Some (second, array) ->
      Int.Tbl.replace redirected second (binder.var, array);
      merge ~read k
    | None ->
      let read =
        match operation with
        | Some { access = Read by; array; index; name = _; args = _ } ->
          Read_set.add (array, index, by) read
        | Some { access = Store _; _ } | None -> read
      in
      Let (binder, value, merge ~read k))
  | Jp (jp, params, handler, k) ->
    Jp (jp, params, merge ~read handler, merge ~read k)
  | Cases (var, type_name, alts) ->
    Cases
      ( var,
        type_name,
        List.map
          (fun (alt : L.alt) : L.alt ->
            match alt with
            | Alt (ctor, k) -> Alt (ctor, merge ~read k)
            | Default k -> Default (merge ~read k))
          alts )
  | Uset (block, field, var, k) -> Uset (block, field, var, merge ~read k)
  | Sset (block, offset, var, k) -> Sset (block, offset, var, merge ~read k)
  | Jmp _ | Ret _ | Unreach | Unsupported _ -> c

let run (program : L.t) : L.t =
  let externs =
    List.fold_left
      (fun externs (decl : L.decl) ->
        match decl.body with
        | Extern c_name -> (
          match array_access_of_extern c_name with
          | Some access -> Misc.Stdlib.String.Map.add decl.name access externs
          | None -> externs)
        | Code _ | Once _ | Init _ | Import _ | Extern_unsupported _ -> externs)
      Misc.Stdlib.String.Map.empty program.decls
  in
  let access name = Misc.Stdlib.String.Map.find_opt name externs in
  let merge c =
    let uses =
      { counts = Int.Tbl.create 16; stored_into = Int.Tbl.create 16 }
    in
    find_uses ~access uses c;
    merge_code ~access ~uses ~redirected:(Int.Tbl.create 16)
      ~read:Read_set.empty c
  in
  let decls =
    List.map
      (fun (decl : L.decl) ->
        match decl.body with
        | Code c -> { decl with body = Code (merge c) }
        | Once c -> { decl with body = Once (merge c) }
        | Init _ | Import _ | Extern _ | Extern_unsupported _ -> decl)
      program.decls
  in
  { program with decls }
