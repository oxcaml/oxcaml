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

module L = Lcnf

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

let same_index (a : array_index) (b : array_index) =
  match a, b with
  | Nat_index, Nat_index | Usize_index, Usize_index -> true
  | (Nat_index | Usize_index), _ -> false

let var_of_arg (arg : L.arg) =
  match arg with Var var -> Some var | Erased_arg -> None

let arg_uses var arg =
  match var_of_arg arg with Some v when v = var -> 1 | Some _ | None -> 0

let args_uses var args =
  List.fold_left (fun uses arg -> uses + arg_uses var arg) 0 args

let var_uses var v = if v = var then 1 else 0

let value_uses var (value : L.value) =
  match value with
  | Lit _ | Erased_value | Unsupported_value _ -> 0
  | Ap (closure, args) -> var_uses var closure + args_uses var args
  | Mk (_, args) | Plain_object (_, args) | Fap (_, args) | Pap (_, args) ->
    args_uses var args
  | Oproj (_, v, _)
  | Uproj (_, v, _)
  | Sproj (_, v, _)
  | Box (_, v)
  | Unbox v
  | Ctor_index (_, v) ->
    var_uses var v

let rec code_uses var (c : L.code) =
  match c with
  | Let (_, value, k) -> value_uses var value + code_uses var k
  | Jp (_, _, handler, k) -> code_uses var handler + code_uses var k
  | Jmp (_, args) -> args_uses var args
  | Cases (v, _, alts) ->
    List.fold_left
      (fun uses (alt : L.alt) ->
        match alt with Alt (_, k) | Default k -> uses + code_uses var k)
      (var_uses var v) alts
  | Ret v -> var_uses var v
  | Uset (block, _, v, k) | Sset (block, _, v, k) ->
    var_uses var block + var_uses var v + code_uses var k
  | Unreach | Unsupported _ -> 0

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

(** [c] with its store by [first.name] at [first.index] into [stored] made in
    [first.array] instead, if it has one. *)
let rec store_into ~access ~(first : array_operation) ~stored (c : L.code) :
    L.code option =
  let store_into = store_into ~access ~first ~stored in
  match c with
  | Let (binder, value, k) -> (
    let second =
      match array_operation ~access value with
      | Some { name; access = Store _; array; index; args }
        when String.equal name first.name
             && array = stored && index = first.index ->
        Some
          (List.map
             (fun (arg : L.arg) : L.arg ->
               match var_of_arg arg with
               | Some v when v = stored -> Var first.array
               | Some _ | None -> arg)
             args)
      | Some { access = Store _ | Read _; _ } | None -> None
    in
    match second with
    | Some args -> Some (Let (binder, Fap (first.name, args), k))
    | None ->
      Option.map (fun k : L.code -> Let (binder, value, k)) (store_into k))
  | Jp (jp, params, handler, k) -> (
    match store_into handler with
    | Some handler -> Some (Jp (jp, params, handler, k))
    | None ->
      Option.map (fun k : L.code -> Jp (jp, params, handler, k)) (store_into k))
  | Cases (v, type_name, alts) ->
    (* The store is in one alternative at most, as it is the only use. *)
    let found = ref false in
    let alts =
      List.map
        (fun (alt : L.alt) : L.alt ->
          let k = match alt with Alt (_, k) | Default k -> k in
          match store_into k, alt with
          | None, _ -> alt
          | Some k, Alt (ctor, _) ->
            found := true;
            Alt (ctor, k)
          | Some k, Default _ ->
            found := true;
            Default k)
        alts
    in
    if !found then Some (Cases (v, type_name, alts)) else None
  | Uset (block, field, v, k) ->
    Option.map (fun k : L.code -> Uset (block, field, v, k)) (store_into k)
  | Sset (block, offset, v, k) ->
    Option.map (fun k : L.code -> Sset (block, offset, v, k)) (store_into k)
  | Jmp _ | Ret _ | Unreach | Unsupported _ -> None

(** [read] lists the unchecked reads that have been made where [c] runs: the
    array, the index and how the index is given. *)
let rec merge_code ~access ~read (c : L.code) : L.code =
  let merge = merge_code ~access in
  match c with
  | Let (binder, value, k) -> (
    let operation = array_operation ~access value in
    let merged =
      match operation with
      | Some ({ access = Store by; array; index; name = _; args = _ } as first)
        when List.exists
               (fun (a, i, by') -> a = array && i = index && same_index by by')
               read
             && code_uses binder.var k = 1 ->
        store_into ~access ~first ~stored:binder.var k
      | Some { access = Store _ | Read _; _ } | None -> None
    in
    match merged with
    | Some k -> merge ~read k
    | None ->
      let read =
        match operation with
        | Some { access = Read by; array; index; name = _; args = _ } ->
          (array, index, by) :: read
        | Some { access = Store _; _ } | None -> read
      in
      Let (binder, value, merge ~read k))
  | Jp (jp, params, handler, k) ->
    Jp (jp, params, merge ~read handler, merge ~read k)
  | Cases (v, type_name, alts) ->
    Cases
      ( v,
        type_name,
        List.map
          (fun (alt : L.alt) : L.alt ->
            match alt with
            | Alt (ctor, k) -> Alt (ctor, merge ~read k)
            | Default k -> Default (merge ~read k))
          alts )
  | Uset (block, field, v, k) -> Uset (block, field, v, merge ~read k)
  | Sset (block, offset, v, k) -> Sset (block, offset, v, merge ~read k)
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
  let merge c = merge_code ~access ~read:[] c in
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
