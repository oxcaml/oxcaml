(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1998 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@tested]

open! Types
open! Vicuna_value_shapes
open! Typedtree

(* There are various features in the type system that Vicuna does not support,
   including, for example, mixed records. When the externals extraction was
   outside of the compiler, failing whenever such a feature was encountered was
   perfectly fine. Inside the compiler however, when we produce .cms files,
   unsupported features of Vicuna should not stop the .cms generation. Instead,
   they will simply lead to the resulting external declaration not showing up in
   the extracted list of external declarations. *)
type unsupported_feature =
  | Mixed_records
  | Unboxed_product_records
  | Extensible_variants
  | With_null_variants
  | Unboxed_products
  | Field_of_kind_any
  | Other of string

exception Vicuna_unsupported of unsupported_feature

(* Helper utility for debugging. *)
let[@untested] _pp_type ppf ty =
  match get_desc ty with
  | Tconstr (p, _, _) -> Format_doc.fprintf ppf "constr(%a)" Path.print p
  | Tvariant _ -> Format_doc.fprintf ppf "variant"
  | Tvar { name = None; _ } -> Format_doc.fprintf ppf "var(_)"
  | Tvar { name = Some v; _ } -> Format_doc.fprintf ppf "var(%s)" v
  | _ -> Format_doc.fprintf ppf "other type"

module Subst = Map.Make (struct
  type t = Int.t

  let compare = Int.compare
end)

let identity_subst = Subst.empty

let add_subst x a s = Subst.add x a s

let lookup_subst x s = Subst.find_opt x s

(* Truncating update, if one list is longer than the other, it throws it away.
   The update assumes the keys are not overlapping (since it adds from left to
   right). *)
let rec batch_add_subst args vals subst =
  match args, vals with
  | a :: args', v :: vals' -> batch_add_subst args' vals' (add_subst a v subst)
  | _, _ -> subst

(* NOTE: The following is adapted from the `typeopt.ml`. *)

(* Expand a type, looking through ordinary synonyms, private synonyms,
   links, and [@@unboxed] types. The returned type will therefore be none
   of these cases (except in case of missing cmis). *)
let scrape_ty env ty =
  let ty = match get_desc ty with Tpoly (ty, _) -> ty | _ -> ty in
  match get_desc ty with
  | Tconstr _ -> (
    let ty' = Ctype.expand_head_opt env ty in
    match get_desc ty' with
    | Tconstr (p, _, _) -> (
      match find_unboxed_type (Env.find_type p env) with
      | Some _ -> Ctype.unwrap_until_or_null env ty'
      | None -> ty'
      | exception Not_found -> ty (* missing cmi file *))
    | _ -> ty')
  | _ -> ty

let scrape_poly env ty =
  let ty = scrape_ty env ty in
  match get_desc ty with
  | Tpoly (ty, _) ->
    (* Unreachable: [scrape_ty] has removed the [Tpoly]. *)
    get_desc ty [@untested]
  | d -> d

type classification =
  | Int (* any immediate type *)
  | Float
  | Lazy
  | Addr (* anything except a float or a lazy *)
  | Any

(* Classify a ty into a [classification]. Looks through synonyms, using
   [scrape_ty]. Returning [Any] is safe, though may skip some optimizations. *)
let classify env ty : classification =
  (* NOTE: this call is redundant, but also does not hurt.
     It is inherited from the original definition. *)
  let ty = scrape_ty env ty in
  if Ctype.is_always_gc_ignorable env ty
  then Int
  else
    (* [classify] is only called on the elements of arrays, whose shape
       [value_kind] has computed first: the cases where [value_kind] raises are
       unreachable. *)
    match get_desc ty with
    | Tvar _ | Tunivar _ -> Any
    | Tmod _ ->
      Misc.fatal_error "Vicuna_traverse_typed_tree.classify: unexpected Tmod"
      [@untested]
    | Tconstr (p, _args, _abbrev) -> (
      if Path.same p Predef.path_float
      then Float
      else if Path.same p Predef.path_lazy_t
      then Lazy
      else if
        Path.same p Predef.path_string
        || Path.same p Predef.path_bytes
        || Path.same p Predef.path_array
        || Path.same p Predef.path_iarray
        || Path.same p Predef.path_nativeint
        || Path.same p Predef.path_int32
        || Path.same p Predef.path_int64
      then Addr
      else
        try
          match (Env.find_type p env).type_kind with
          | Type_abstract _ -> Any
          | Type_record _ | Type_variant _ | Type_open -> Addr
          | Type_record_unboxed_product _ -> Any
        with Not_found ->
          (* This can happen due to e.g. missing -I options,
             causing some .cmi files to be unavailable.
             Maybe we should emit a warning. *)
          Any)
    | Tarrow _ | Ttuple _ | Tpackage _ | Tobject _ | Tnil | Tvariant _ -> Addr
    | Tlink _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Tlink"))
      [@untested]
    | Tsubst _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Tsubst"))
      [@untested]
    | Tpoly _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Tpoly"))
      [@untested]
    | Tfield _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Tfield"))
      [@untested]
    | Tunboxed_tuple _ ->
      raise (Vicuna_unsupported Unboxed_products) [@untested]
    | Tof_kind _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Tof_kind"))
      [@untested]
    | Tquote _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Tquote"))
      [@untested]
    | Tsplice _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Tsplice"))
      [@untested]
    | Tquote_eval _ ->
      raise
        (Vicuna_unsupported (Other "Unexpected type constructor Tquote_eval"))
      [@untested]
    | Trepr _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Trepr"))
      [@untested]
    | Tbox _ ->
      raise (Vicuna_unsupported (Other "Unexpected type constructor Tbox"))
      [@untested]

type can_be_float_array =
  | YesFloatArray
  | NoFloatArray
  | MaybeFloatArray

let array_type_kind env ty =
  match scrape_poly env ty with
  | Tconstr (p, [elt_ty], _)
    when Path.same p Predef.path_array || Path.same p Predef.path_iarray -> (
    match classify env elt_ty with
    (* The [else] branches only run in builds without flat float arrays. *)
    | Any ->
      if Config.flat_float_array
      then MaybeFloatArray
      else NoFloatArray [@untested]
    | Float ->
      if Config.flat_float_array
      then YesFloatArray
      else NoFloatArray [@untested]
    | Addr | Lazy -> NoFloatArray
    | Int -> NoFloatArray)
  (* Unreachable: [array_type_kind] is only called on [array] and [iarray]
     types. *)
  | Tconstr (p, [], _) when Path.same p Predef.path_floatarray [@untested] ->
    YesFloatArray [@untested]
  | _ ->
    (* This can happen with e.g. Obj.field *)
    MaybeFloatArray
    [@untested]

let rec value_kind env (subst : value_shape Subst.t) ~visited ~depth ty :
    value_shape =
  let[@inline] cannot_proceed () =
    Numbers.Int.Set.mem (get_id ty) visited || depth >= 2
  in
  let scty = scrape_ty env ty in
  match get_desc scty with
  | Tmod _ ->
    (* Unreachable: [Tmod] is not the type of values (see [Types]). *)
    Misc.fatal_error "Vicuna_traverse_typed_tree.value_kind: unexpected Tmod"
    [@untested]
  | Tconstr (p, _, _) when Path.same p Predef.path_int -> Imm
  | Tconstr (p, _, _) when Path.same p Predef.path_char -> Imm
  | Tconstr (p, _, _) when Path.same p Predef.path_unit -> Imm
  | Tconstr (p, _, _) when Path.same p Predef.path_bool -> Imm
  | Tconstr (p, _, _) when Path.same p Predef.path_float -> Double
  (* NOTE: we can add a primitive for lists *)
  | Tconstr (p, _, _) when Path.same p Predef.path_int32 -> Int32
  | Tconstr (p, _, _) when Path.same p Predef.path_int64 -> Int64
  | Tconstr (p, _, _) when Path.same p Predef.path_nativeint -> Nativeint
  | Tconstr (p, _, _) when Path.same p Predef.path_string -> String
  | Tconstr (p, _, _) when Path.same p Predef.path_bytes -> String
  | Tconstr (p, _, _) when Path.same p Predef.path_exn -> Or (Imm, Block None)
  | Tconstr (p, _, _) when Path.same p Predef.path_floatarray -> FloatArray
  | Tconstr (p, [ty'], _)
    when Path.same p Predef.path_array || Path.same p Predef.path_iarray -> (
    if cannot_proceed ()
    then Array Value
    else
      let visited = Numbers.Int.Set.add (get_id ty) visited in
      let depth = depth + 1 in
      let sh = value_kind env subst ~visited ~depth ty' in
      match array_type_kind env ty with
      | YesFloatArray -> FloatArray
      | MaybeFloatArray -> Or (FloatArray, Array sh)
      | NoFloatArray -> Array sh)
  | Tconstr (p, args, _) -> (
    if cannot_proceed ()
    then Value
    else
      match Env.find_type p env with
      | exception Not_found -> Value
      | decl -> (
        let visited = Numbers.Int.Set.add (get_id ty) visited in
        let arg_shapes =
          List.map
            (fun a -> value_kind env subst ~visited ~depth:(depth + 1) a)
            args
        in
        let subst =
          batch_add_subst (List.map get_id decl.type_params) arg_shapes subst
        in
        match decl.type_kind with
        | Type_variant (cstrs, rep, _) ->
          value_kind_variant env subst ~visited ~depth cstrs rep
        | Type_record (labels, rep, _) ->
          let depth = depth + 1 in
          value_kind_record env subst ~visited ~depth labels rep
        | Type_record_unboxed_product ([{ ld_type; _ }], _, _) ->
          (* Unreachable: [scrape_ty] has unboxed it. *)
          (let depth = depth + 1 in
           value_kind env subst ~visited ~depth ld_type)
          [@untested]
        | Type_record_unboxed_product (([] | _ :: _ :: _), _, _) ->
          raise (Vicuna_unsupported Unboxed_product_records)
        | Type_abstract _ -> Value
        | Type_open ->
          (* open types are variants so should always
             be either a block or an immediate.
          *)
          Or (Imm, Block None)))
  | Ttuple fields ->
    if cannot_proceed ()
    then Block None
    else
      let visited = Numbers.Int.Set.add (get_id ty) visited in
      let depth = depth + 1 in
      let fields =
        List.map
          (fun (_, field) -> value_kind env subst ~visited ~depth field)
          fields
      in
      Block (Some (0, fields))
  | Tvariant row ->
    (* FIXME: we could do something better here *)
    if Btype.tvariant_not_immediate row then Or (Imm, Block None) else Imm
  | Tarrow _ -> Closure
  | Tobject _ -> Obj
  | Tvar _ | Tunivar _ -> (
    if cannot_proceed ()
    then Value
    else
      match lookup_subst (get_id ty) subst with None -> Value | Some sh -> sh)
  (* Unreachable: [scrape_ty] removes [Tpoly], [get_desc] follows [Tlink]s,
     [Tsubst] only exists while copying types, and [Tfield] and [Tnil] are
     only parts of object types. *)
  | Tpoly _ ->
    raise
      (Vicuna_unsupported
         (Other
            "Unexpected type constructor Tpoly; should have been handled by \
             [scrape_ty]")) [@untested]
  | Tfield _ ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tfield"))
    [@untested]
  | Tnil ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tnil"))
    [@untested]
  | Tlink _ ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tlink"))
    [@untested]
  | Tsubst _ ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tsubst"))
    [@untested]
  | Tof_kind _ ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tof_kind"))
  | Tunboxed_tuple _ -> raise (Vicuna_unsupported Unboxed_products)
  | Tquote _ ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tquote"))
  | Tsplice _ ->
    (* Unreachable: splices only occur inside quotes, which raise above. *)
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tsplice"))
    [@untested]
  | Tquote_eval _ ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tquote_eval"))
  | Trepr _ ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Trepr"))
  | Tbox _ ->
    raise (Vicuna_unsupported (Other "Unexpected type constructor Tbox"))
  | Tpackage _ -> Block None

and value_kind_variant env subst ~visited ~depth
    (cstrs : Types.constructor_declaration list) rep =
  match rep with
  | Variant_extensible ->
    (* Unreachable: extensible types are [Type_open]. *)
    raise (Vicuna_unsupported Extensible_variants) [@untested]
  | Variant_with_null -> raise (Vicuna_unsupported With_null_variants)
  (* Unreachable: [scrape_ty] has unboxed it. *)
  | Variant_unboxed -> (
    match[@untested] cstrs with
    | [{ cd_args = Cstr_tuple [{ ca_type = ty; _ }]; _ }]
    | [{ cd_args = Cstr_record [{ ld_type = ty; _ }]; _ }] ->
      value_kind env subst ~visited ~depth ty
    | _ ->
      raise
        (Vicuna_unsupported
           (Other
              "Unboxed variant should have exactly one constructor with one \
               field")))
  | Variant_boxed layouts ->
    let depth = depth + 1 in
    let for_one_constructor (constructor : Types.constructor_declaration) ~depth
        =
      match constructor.cd_args with
      | Cstr_tuple fields ->
        let fields =
          List.map
            (fun (arg : Types.constructor_argument) ->
              value_kind env subst ~visited ~depth arg.ca_type)
            fields
        in
        fields
      | Cstr_record labels ->
        List.map
          (fun (label : Types.label_declaration) ->
            value_kind env subst ~visited ~depth label.ld_type)
          labels
    in
    if Array.for_all Types.cstr_layout_is_constant layouts
    then Imm
    else
      let _, _, consts, _, non_consts =
        List.fold_left
          (fun result constructor ->
            let idx, next_const, consts, next_tag, non_consts = result in
            if Types.cstr_layout_is_constant layouts.(idx)
            then
              let consts = next_const :: consts in
              idx + 1, next_const + 1, consts, next_tag, non_consts
            else
              let fields = for_one_constructor constructor ~depth in
              let non_consts = Block (Some (next_tag, fields)) :: non_consts in
              idx + 1, next_const, consts, next_tag + 1, non_consts)
          (0, 0, [], 0, []) cstrs
      in
      let sh =
        match non_consts with
        | [] ->
          raise
            (Vicuna_unsupported
               (Other "Expected at least one non-constant constructor"))
          [@untested]
          (* See [Array.for_all Types.cstr_layout_is_constant], above *)
        | sh :: shs ->
          let shapes = List.fold_left (fun a b -> Or (a, b)) sh shs in
          shapes
      in
      if List.length consts > 0 then Or (Imm, sh) else sh

and value_kind_record env subst ~visited ~depth
    (labels : Types.label_declaration list) rep =
  (* The type of an inline record ([Record_inlined]) can't be written, so
     it is never the type of an argument or result of an external, and
     [scrape_ty] has unboxed [Record_unboxed] records: the cases for them are
     unreachable, and so is [Record_dummy], which only exists while
     [Typedecl] checks declarations. *)
  match rep with
  | Record_mixed _ ->
    raise (Vicuna_unsupported Mixed_records)
    (* TODO: To support these, we'll need to stop calling
       [value_kind] on all fields. *)
  | Record_inlined (Null, _, _) ->
    raise (Vicuna_unsupported With_null_variants) [@untested]
  | Record_undetermined | Record_variable _
  | Record_inlined (_, (Constructor_undetermined | Constructor_variable _), _)
    ->
    raise (Vicuna_unsupported Field_of_kind_any)
  | Record_unboxed | Record_inlined (_, _, Variant_unboxed) -> (
    match[@untested] labels with
    | [{ ld_type; _ }] -> value_kind env subst ~visited ~depth ld_type
    | [] | _ :: _ :: _ ->
      raise
        (Vicuna_unsupported
           (Other "Unboxed record should have exactly one field")))
  | Record_inlined _ | Record_boxed | Record_float | Record_ufloat
  | Record_dummy _ ->
    let fields =
      List.map
        (fun (label : Types.label_declaration) ->
          value_kind env subst ~visited ~depth label.ld_type)
        labels
    in
    let non_consts =
      match rep with
      | Record_inlined (Ordinary { runtime_tag; _ }, _, _) ->
        Block (Some (runtime_tag, fields)) [@untested]
      | Record_float -> FloatArray
      | Record_boxed -> Block (Some (0, fields))
      | Record_inlined (Extension _, _, _) ->
        Block (Some (0, fields)) [@untested]
      (* Unreachable: handled above. *)
      | Record_inlined (Null, _, _) ->
        raise (Vicuna_unsupported With_null_variants) [@untested]
      | Record_unboxed ->
        raise
          (Vicuna_unsupported
             (Other "Record_unboxed should have been handled above"))
        [@untested]
      | Record_mixed _ -> raise (Vicuna_unsupported Mixed_records) [@untested]
      | Record_ufloat -> FloatArray
      | Record_dummy _ ->
        Misc.fatal_error "unexpected dummy representation" [@untested]
      | Record_undetermined | Record_variable _ ->
        Misc.fatal_error "unexpected variable representation" [@untested]
    in
    non_consts

let value_kind env ty =
  (* TODO: experiment with different depths here *)
  value_kind env identity_subst ~visited:Numbers.Int.Set.empty ~depth:(-1) ty

(* functionality on top of [value_kind] to extract shapes from typed trees *)
let shape_from_core_type (ct : Typedtree.core_type) : value_shape =
  let env' =
    Envaux.env_of_only_summary ~allow_missing_modules:true ct.ctyp_env
  in
  value_kind env' ct.ctyp_type

let rec split_external_type (ct : core_type) :
    (core_type * bool) list * core_type =
  match ct.ctyp_desc with
  | Ttyp_poly (_, ct) -> split_external_type ct
  | Ttyp_arrow (lab, arg, _, cont, _) -> (
    let args, ret = split_external_type cont in
    match lab with
    | Nolabel | Labelled _ -> (arg, false) :: args, ret
    | Optional _ -> (arg, true) :: args, ret
    | Position _ ->
      (* This is being used only to extract a shape, so being a little wrong
         in some fields is OK. *)
      let cty =
        { ctyp_desc = Ttyp_call_pos;
          ctyp_type = Predef.type_lexing_position;
          ctyp_env = ct.ctyp_env;
          ctyp_loc = Location.none;
          ctyp_attributes = []
        }
      in
      (cty, false) :: args, ret)
  | _ -> [], ct

let argument_shape (ty, opt) =
  let sh = shape_from_core_type ty in
  if opt then Or (Imm, Block (Some (0, [sh]))) else sh

let extract_external_declaration outp (v : value_description) =
  (* Based on Primitive.parse_declaration in the compiler. *)
  let cname, _native_cname =
    match v.val_prim with
    | [] ->
      (* The compiler does not allow it. *)
      Misc.fatal_errorf "Missing name at %s:%d, found %s"
        v.val_loc.loc_start.pos_fname v.val_loc.loc_start.pos_lnum
        v.val_name.txt [@untested]
    | name :: "noalloc" :: name2 :: "float" :: _ -> name, name2
    | name :: "noalloc" :: name2 :: _ -> name, name2
    | name :: name2 :: "float" :: _ -> name, name2
    | name :: "noalloc" :: _ -> name, name
    | name :: name2 :: _ -> name, name2
    | name :: _ -> name, name
  in
  (* compiler intrinsics should not show up in the external declarations *)
  if String.starts_with ~prefix:"%" cname
  then ()
  else
    (* TODO: Add support for extracting/checking the native code name. *)
    let args, ret = split_external_type v.val_desc in
    let arg_shapes = List.map argument_shape args in
    let ret_shape = shape_from_core_type ret in
    outp
      { name = cname;
        desc = { shape = Some { arguments = arg_shapes; return = ret_shape } }
      }

let extract_from_typed_tree tt =
  let open Tast_iterator in
  let externals = ref [] in
  let outp f = externals := f :: !externals in
  let iter_structure_item (it : iterator) (si : structure_item) =
    match si.str_desc with
    | Tstr_primitive prim ->
      (try extract_external_declaration outp prim
       with Vicuna_unsupported _ -> ());
      it.value_description it prim
    | _ -> default_iterator.structure_item it si
  in
  let iter =
    { Tast_iterator.default_iterator with structure_item = iter_structure_item }
  in
  iter.structure iter tt;
  !externals
