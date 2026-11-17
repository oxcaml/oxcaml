(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Inclusion checks for the core language *)

open Asttypes
open Path
open Types
open Data_types
open Mode
open Typedtree

type position = Errortrace.position = First | Second

(* Inclusion between value descriptions *)

type primitive_mismatch =
  | Name
  | Arity
  | No_alloc of position
  | Builtin
  | Effects
  | Coeffects
  | Native_name
  | Result_repr
  | Argument_repr of int
  | Elided_args
  | Layout_poly_attr

type value_mismatch =
  | Primitive_mismatch of primitive_mismatch
  | Not_a_primitive
  | Type of Errortrace.moregen_error
  | Zero_alloc of Zero_alloc.error
  | Modality of Mode.Modality.error
  | Mode of Mode.With_regionality.error

exception Dont_match of value_mismatch

type mmodes =
  | All
  | Specific :
      ((allowed * 'r) With_regionality.t * Typedtree.held_locks option) *
      ('l * allowed) With_regionality.t ->
      mmodes

let child_close_over_coercion_opt id c =
  match c with
  | None -> None
  | Some (locks, lid, loc) ->
      Some (locks,
            Longident.Ldot (Location.mkloc lid loc, Location.mknoloc id),
            loc)

let child_modes id = function
  | All -> All
  | Specific ((m0, c), m1) ->
    let c = child_close_over_coercion_opt id c in
    Specific ((m0, c), m1)

let child_modes_with_modalities id ~modalities:(moda0, moda1) = function
  | All ->
    begin match Mode.Modality.sub moda0 moda1 with
      | Ok () -> Ok All
      | Error e -> Error e
    end
  | Specific ((m0, c), m1)->
    let c = child_close_over_coercion_opt id c in
    begin match Mode.Modality.to_const_opt moda1 with
    | None ->
      (* Inferred modalities on the expected side arise only with both sides
          physically equal: [wrap_constraint_with_shape] invokes the inclusion
          check with identical modes, and expanding the same module alias on
          both sides (see [try_modtypes]) can reach here with different modes.
          Since the modalities coincide, children's modes are related whenever
          the parents' are; if the parents' are not, defer to the per-item
          checks, which take modalities and mode crossing into account. *)
      assert (moda0 == moda1);
      begin match Mode.With_regionality.submode m0 m1 with
      | Ok () -> Ok All
      | Error _ -> Ok (Specific ((m0, c), m1))
      end
    | Some moda1 ->
      let m0 = Mode.Modality.apply_left moda0 m0 in
      let m1 = Mode.Modality.Const.apply_right moda1 m1 in
      Ok (Specific ((m0, c), m1))
    end

let check_modes env ~crossing ~static ~item ?typ = function
  | All -> Ok ()
  | Specific ((m0, c), m1) ->
      let crossing = crossing () in
      let m0 =
        match c with
        | None -> m0 |> Mode.With_regionality.disallow_right
        | Some (locks, lid, loc) ->
            let m0 = Crossing.apply_left crossing m0 in
            Env.walk_locks ~env ~loc lid ~item typ (m0, locks)
      in
      let m1 = Crossing.apply_right crossing m1 in
      let m1 =
        if static then
          Mode.With_regionality.meet [
            m1;
            Mode.Staticity.of_const ~hint:Lpoly_inst Static
            |> Mode.With_regionality.max_with_monadic Staticity]
        else m1
      in
      Mode.With_regionality.submode m0 m1

let native_repr_args nra1 nra2 =
  let rec loop i nra1 nra2 =
    match nra1, nra2 with
    | [], [] -> None
    | [], _ :: _ -> assert false
    | _ :: _, [] -> assert false
    | (_, Primitive.Elided_void) :: _, (_, Primitive.Native_repr _) :: _
    | (_, Primitive.Native_repr _) :: _, (_, Primitive.Elided_void) :: _ ->
      Some Elided_args
    | (_, nr1) :: nra1, (_, nr2) :: nra2 ->
      if not (Primitive.equal_native_repr_or_elided nr1 nr2)
      then Some (Argument_repr i)
      else loop (i+1) nra1 nra2
  in
  loop 1 nra1 nra2

let primitive_descriptions pd1 pd2 =
  let open Primitive in
  if not (String.equal pd1.prim_name pd2.prim_name) then
    Some Name
  else if not (Int.equal pd1.prim_type_arity pd2.prim_type_arity) then
    Some Arity
  else if (not pd1.prim_alloc) && pd2.prim_alloc then
    Some (No_alloc First)
  else if pd1.prim_alloc && (not pd2.prim_alloc) then
    Some (No_alloc Second)
  else if not
    (Bool.equal pd1.prim_is_layout_poly
                pd2.prim_is_layout_poly) then
    Some Layout_poly_attr
  else if not (Bool.equal pd1.prim_c_builtin pd2.prim_c_builtin) then
    Some Builtin
  else if not (Primitive.equal_effects pd1.prim_effects pd2.prim_effects) then
    Some Effects
  else if not
    (Primitive.equal_coeffects
       pd1.prim_coeffects pd2.prim_coeffects) then
    Some Coeffects
  else if not (String.equal pd1.prim_native_name pd2.prim_native_name) then
    Some Native_name
  else if not
    (match pd1.prim_native_repr_res, pd2.prim_native_repr_res with
      | (_, nr1), (_, nr2) -> Primitive.equal_native_repr nr1 nr2) then
    Some Result_repr
  else
    native_repr_args pd1.prim_native_repr_args pd2.prim_native_repr_args

(* A value description [vd1] is consistent with the value description [vd2] if
   there is a context E such that [E |- vd1 <: vd2] for the ordinary subtyping.
   For values, this is the case as soon as the kind of [vd1] is a subkind of the
   [vd2] kind. *)
let value_descriptions_consistency _env vd1 vd2 =
  match (vd1.val_kind, vd2.val_kind) with
  | (Val_prim p1, Val_prim p2) -> begin
      match primitive_descriptions p1 p2 with
      | None -> Tcoerce_none
      | Some err -> raise (Dont_match (Primitive_mismatch err))
    end
  | (Val_prim _, _) ->
      (* Here we can not compute a valid coercion, because it may depend on the
         local environment of the module, which is not made available in the
         consistency check. But the coercion computed by the [*_consistency]
         functions is never used, so it's fine. We return [Tcoerce_invalid] so
         that if someone ever started using this, they'd get a loud error. *)
      Tcoerce_invalid
  | (_, Val_prim _) -> raise (Dont_match Not_a_primitive)
  | (_, _) -> Tcoerce_none

let moregeneral_lpoly env pat_lpoly subj_lpoly
    ty1 subst ty2 subst_ty2 =
  let tc_args =
    Ctype.moregeneral env true pat_lpoly subj_lpoly
      ty1 subst ty2 subst_ty2
  in
  (* We can set uninstantiated variables (given by [None]) to anything,
     including the variable at the same position.
     This way, equivalent schemes return an identity coercion. *)
  if List.length subj_lpoly = List.length tc_args &&
     List.for_all2
        (fun v v' ->
          match v, v' with
          | v, Some (Jkind.Sort.Const.Genvar v')
            when Jkind.Sort.Const.(equal (genvar v) (genvar v')) -> true
          | _, None -> true
          | _, Some _ -> false)
        subj_lpoly tc_args
  then None
  else
    (* Set uninstantiated variables to [void] *)
    let tc_args =
      List.map
        (Option.value ~default:Jkind.Sort.Const.void)
        tc_args
    in
    Some { tc_params = subj_lpoly; tc_args }

let kindtemplate_coercion_instantiates { tc_args; tc_params = _ } =
  match tc_args with
  | _ :: _ -> true
  | [] -> false

let value_descriptions_zero_alloc
    (vd1 : Types.value_description)
    (vd2 : Types.value_description) =
  let vd1_zero_alloc, prim_coercion_zero_alloc_check =
    match vd1.val_kind, Zero_alloc.get vd2.val_zero_alloc with
    | Val_prim p, Check check ->
      ( Zero_alloc.create_const
          (Check { check with arity = p.prim_type_arity }),
        Some check )
    | ( (Val_reg _ | Val_mut _ | Val_prim _ | Val_ivar _ | Val_self _ |
         Val_anc _),
        (Default_zero_alloc | Ignore_assert_all | Check _ | Assume _) ) ->
      vd1.val_zero_alloc, None
  in
  match Zero_alloc.sub vd1_zero_alloc vd2.val_zero_alloc with
  | Ok () -> prim_coercion_zero_alloc_check
  | Error e -> raise (Dont_match (Zero_alloc e))

let rec compilation_unit_of_uid = function
  | Uid.Compilation_unit comp_unit
  | Uid.Item { comp_unit; _ } ->
    Some comp_unit
  | Uid.Unboxed_version uid -> compilation_unit_of_uid uid
  | Uid.Internal | Uid.Predef _ -> None

let uid_is_from_current_unit uid =
  match compilation_unit_of_uid uid, Env.get_current_unit () with
  | Some declared_in, Some current_unit ->
    String.equal declared_in
      (Compilation_unit.full_path_as_string (Unit_info.modname current_unit))
  | None, _ | _, None -> false

(* [static] is [true] if the [module_coercion] requires a [static] argument.
   [subst_ty2] must be [lazy] of [vd2.val_type] with [subst2] applied. *)
let value_descriptions_without_modes ~loc env name
    (vd1 : Types.value_description)
    subst2 (vd2 : Types.value_description) subst_ty2
    : module_coercion * static:bool =
  Builtin_attributes.check_alerts_inclusion
    ~def:vd1.val_loc
    ~use:vd2.val_loc
    loc
    vd1.val_attributes vd2.val_attributes
    name;
  (* [vd2] does not need [subst2] applied to it, as [Subst.value_description]
     only makes relevant changes (writing [val_zero_alloc] or renumbering sort
     variables) when [Prepare_for_saving] or [Saving] / [Loading] respectively.
     These are only needed when interacting with .cmi files, not here *)
  let prim_coercion_zero_alloc_check = value_descriptions_zero_alloc vd1 vd2 in
  let val_lpoly1 = Lpoly.get_exn vd1.val_lpoly in
  let val_lpoly2 = Lpoly.get_exn vd2.val_lpoly in
  match vd1.val_kind with
  | Val_prim p1 -> begin
     assert (List.is_empty val_lpoly1);
     (* As above, only the type of [vd2] needs [subst2] applied *)
     let vd2 = { vd2 with val_type = Lazy.force subst_ty2 } in
     match vd2.val_kind with
     | Val_prim p2 -> begin
         let locality = [ Mode.Locality.global; Mode.Locality.local ] in
         let forkable = [ Mode.Forkable.forkable; Mode.Forkable.unforkable ] in
         let yielding = [ Mode.Yielding.unyielding; Mode.Yielding.yielding ] in
         List.iter (fun loc ->
          List.iter (fun fork ->
           List.iter (fun yield ->
             let ty1, _, _, _ = Ctype.instance_prim env p1 vd1.val_type in
             let ty2, mode_l2, mode_fy2, _ =
               Ctype.instance_prim env p2 vd2.val_type
             in
             let mode_f2 = Option.map fst mode_fy2 in
             let mode_y2 = Option.map snd mode_fy2 in
             Option.iter (Mode.Locality.equate_exn loc) mode_l2;
             Option.iter (Mode.Forkable.equate_exn fork) mode_f2;
             Option.iter (Mode.Yielding.equate_exn yield) mode_y2;
             match moregeneral_lpoly env val_lpoly1 val_lpoly2
                 ty1 Subst.identity ty2 (Lazy.from_val ty2) with
             | None -> ()
             | Some _ ->
              Misc.fatal_errorf
                "Primitives cannot be layout-polymorphic,@ \
                but a kind-template coercion is necessary@ \
                between primitives at %a@ and %a."
                Location.print_loc_in_lowercase vd1.val_loc
                Location.print_loc_in_lowercase vd2.val_loc
             | exception Ctype.Moregen err -> raise (Dont_match (Type err))
           ) yielding
          ) forkable
         ) locality;
         match primitive_descriptions p1 p2 with
         | None -> Tcoerce_none, ~static:false
         | Some err -> raise (Dont_match (Primitive_mismatch err))
       end
     | _ ->
        let ty1, (args1, res1), sort1 =
          Ctype.instance_prim_with_modes env p1 vd1.val_type
        in
        let tc =
          try
            moregeneral_lpoly env val_lpoly1 val_lpoly2
              ty1 Subst.identity vd2.val_type subst_ty2
            |> Option.value ~default:{ tc_params = []; tc_args = [] }
          with Ctype.Moregen err -> raise (Dont_match (Type err))
        in
        let pc_loc =
          (* Prefer a declaration from the current unit.  A foreign primitive
             or signature location may not resolve against this unit's source
             directory, so otherwise use the local inclusion site. *)
          if uid_is_from_current_unit vd1.Types.val_uid
          then vd1.Types.val_loc
          else if uid_is_from_current_unit vd2.Types.val_uid
          then vd2.Types.val_loc
          else loc
        in
        let pc =
          {pc_desc = p1; pc_type = vd2.Types.val_type;
           pc_poly_mode =
             { args = List.map (Option.map Mode.Locality.disallow_right) args1;
               res = Option.map Mode.Locality.disallow_right res1 };
           pc_poly_sort = sort1;
           pc_yielding =
             Ctype.prim_params_yielding env vd2.Types.val_type
               ~arity:p1.prim_type_arity;
           pc_zero_alloc_check = prim_coercion_zero_alloc_check;
           pc_kindtemplate = tc;
           pc_env = env;
           pc_loc;
           pc_name = name;
          }
        in
        Tcoerce_primitive pc, ~static:(kindtemplate_coercion_instantiates tc)
     end
  | _ ->
     match moregeneral_lpoly env val_lpoly1 val_lpoly2
             vd1.val_type subst2 vd2.val_type subst_ty2 with
     | exception Ctype.Moregen err -> raise (Dont_match (Type err))
     | tc -> begin
       match vd2.val_kind with
         | Val_prim _ -> raise (Dont_match Not_a_primitive)
         | _ ->
          match tc with
          | Some tc ->
            Tcoerce_kindtemplate tc,
            ~static:(kindtemplate_coercion_instantiates tc)
          | None -> Tcoerce_none, ~static:false
     end

let value_descriptions ~loc env name ~mmodes vd1 subst2 vd2 =
  (* Lazy so that the substitution is done at most once, and only if moregen
     or the crossing computation needs it. *)
  let subst_ty2 = lazy (Subst.type_expr subst2 vd2.val_type) in
  let cc, ~static =
    value_descriptions_without_modes ~loc env name
      vd1 subst2 vd2 subst_ty2
  in
  let () =
    (* The crossing must be computed on a type whose paths make sense in
       [env], so [vd2]'s type must be substituted to do so. *)
    let crossing () = Ctype.crossing_of_ty env (Lazy.force subst_ty2) in
    let modalities = vd1.val_modalities, vd2.val_modalities in
    let modes =
      match child_modes_with_modalities name ~modalities mmodes with
      | Ok modes -> modes
      | Error e -> raise (Dont_match (Modality e))
    in
    match
      check_modes env ~crossing ~static ~item:Value ~typ:vd1.val_type modes
    with
    | Ok () -> ()
    | Error e -> raise (Dont_match (Mode e))
  in
  cc

let check_modes env ?(crossing = Crossing.max) ~item ?typ =
  check_modes env ~crossing:(fun () -> crossing) ~static:false ~item ?typ

(* Inclusion between manifest types (particularly for private row types) *)

let is_absrow env ty =
  match get_desc ty with
  | Tconstr(Pident _, _, _) ->
      (* This function is checking for an abstract row on the side that is being
         included into (usually numbered with "2" in this file).  In this case,
         the abstract row variable has been substituted for an object or variant
         type. *)
      begin match get_desc (Ctype.expand_head env ty) with
      | Tobject _|Tvariant _ -> true
      | _ -> false
      end
  | _ -> false

(* Inclusion between type declarations *)

let choose ord first second =
  match ord with
  | First -> first
  | Second -> second

let choose_other ord first second =
  match ord with
  | First -> choose Second first second
  | Second -> choose First first second

(* Documents which kind of private thing would be revealed *)
type privacy_mismatch =
  | Private_type_abbreviation
  | Private_variant_type
  | Private_record_type
  | Private_record_unboxed_product_type
  | Private_extensible_variant
  | Private_row_type

type type_kind =
  | Kind_abstract
  | Kind_record
  | Kind_record_unboxed_product
  | Kind_variant
  | Kind_open

let of_kind = function
  | Type_abstract _ -> Kind_abstract
  | Type_record (_, _, _) -> Kind_record
  | Type_record_unboxed_product (_, _, _) -> Kind_record_unboxed_product
  | Type_variant (_, _, _) -> Kind_variant
  | Type_open -> Kind_open

type kind_mismatch = type_kind * type_kind

type label_mismatch =
  | Type of Errortrace.equality_error
  | Inherit of position
  | Mutability of position
  | Atomicity of position
  | Modality of Modality.equate_error

type record_change =
  (Types.label_declaration, Types.label_declaration, label_mismatch)
    Diffing_with_keys.change

type record_mismatch =
  | Label_mismatch of record_change list
  | Inlined_representation of position
  | Float_representation of position
  | Ufloat_representation of position
  | Mixed_representation of position
  | Mixed_representation_with_flat_floats of position
  | Representation_shape_mismatch

type constructor_mismatch =
  | Type of Errortrace.equality_error
  | Arity
  | Inline_record of record_change list
  | Kind of position
  | Explicit_return_type of position
  | Modality of int * Modality.equate_error
  | Fixed_representation of position
  | Immediate_representation of position
  | Constructor_representation_shape_mismatch

type extension_constructor_mismatch =
  | Constructor_privacy
  | Constructor_mismatch of Ident.t
                            * Types.extension_constructor
                            * Types.extension_constructor
                            * constructor_mismatch

type private_variant_mismatch =
  | Only_outer_closed (* It's only dangerous in one direction *)
  | Missing of position * string
  | Presence of string
  | Incompatible_types_for of string
  | Types of Errortrace.equality_error

type private_object_mismatch =
  | Missing of string
  | Types of Errortrace.equality_error

type variant_change =
  (Types.constructor_declaration * Types.constructor_representation option
     as 'cd,
   'cd, constructor_mismatch)
    Diffing_with_keys.change

type unsafe_mode_crossing_mismatch =
  | Mode_crossing_only_on of position
  | Bounds_not_equal of unsafe_mode_crossing * unsafe_mode_crossing

type type_mismatch =
  | Arity
  | Privacy of privacy_mismatch
  | Kind of kind_mismatch
  | Constraint of Errortrace.equality_error
  | Manifest of Errortrace.equality_error
  | Parameter_jkind of type_expr * Jkind.Violation.t
  | Private_variant of type_expr * type_expr * private_variant_mismatch
  | Private_object of type_expr * type_expr * private_object_mismatch
  | Variance
  | Record_mismatch of record_mismatch
  | Variant_mismatch of variant_change list
  | Unboxed_representation of position * attributes
  | Extensible_representation of position
  | With_null_representation of position
  | Fixed_representation of position
  | Jkind of Ikind.subjkind_error
  | Unsafe_mode_crossing of unsafe_mode_crossing_mismatch

type jkind_mismatch =
  | Manifest_missing
  | Manifest_mismatch

type law_mismatch =
  | Law_arity of { impl : int; intf : int }
  | Law_parameter_types of
      { parameter : string; error : Errortrace.equality_error }
  | Law_assumption_count of { impl : int; intf : int }
  | Law_clauses of { impl : Spec.expression; intf : Spec.expression }
  | Law_module_path of { path : Path.t; name : string }

module Printtyp = Printtyp.Doc

let report_modality_sub_error first second ppf e =
  let Modality.Error (ax, {left; right}) = e in
  let print_modality id ppf m =
    Printtyp.modality
      ~id:(fun ppf () -> Format_doc.pp_print_string ppf id) ax ppf m
  in
  Format_doc.fprintf ppf "%s is %a and %s is %a."
    (String.capitalize_ascii second)
    (print_modality "empty") right
    first
    (print_modality "not") left

let report_mode_sub_error ~pp got expected ppf e =
  let ({ left; right } : _ Mode.simple_error) =
    Mode.With_regionality.print_error pp e
  in
  let open Format_doc in
  let open_box = dprintf "@[<hov 2>" in
  let reopen_box = dprintf "@]@ %t" open_box in
  fprintf ppf "%t%s " open_box (String.capitalize_ascii got);
  begin match left ppf with
  | Mode -> fprintf ppf "%tbut %s " reopen_box expected
  | Mode_with_hint -> fprintf ppf ".%tHowever, %s " reopen_box expected
  end;
  ignore (right ppf);
  fprintf ppf ".@]"

let report_modality_equate_error first second ppf
  ((equate_step, sub_error) : Modality.equate_error) =
  match equate_step with
  | Left_le_right -> report_modality_sub_error first second ppf sub_error
  | Right_le_left -> report_modality_sub_error second first ppf sub_error

module Style = Misc.Style
module Fmt = Format_doc

let report_primitive_mismatch first second ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  match (err : primitive_mismatch) with
  | Name ->
      pr "The names of the primitives are not the same"
  | Arity ->
      pr "The syntactic arities of these primitives were not the same.@ \
          (They must have the same number of arrows present in the source.)"
  | No_alloc ord ->
      pr "%s primitive is %a but %s is not"
        (String.capitalize_ascii (choose ord first second))
        Style.inline_code "[@@noalloc]"
        (choose_other ord first second)
  | Builtin ->
      pr "The two primitives differ in whether they are builtins"
  | Effects ->
      pr "The two primitives have different effect annotations"
  | Coeffects ->
      pr "The two primitives have different coeffect annotations"
  | Native_name ->
      pr "The native names of the primitives are not the same"
  | Result_repr ->
      pr "The two primitives' results have different representations"
  | Argument_repr n ->
      pr "The two primitives' %d%s arguments have different representations"
        n (Misc.ordinal_suffix n)
  | Elided_args ->
      pr "The two primitives elide different arguments"
  | Layout_poly_attr ->
      pr "The two primitives have different [@@layout_poly] attributes"

let with_relevant_modes ({trace} : Errortrace.moregen_error) f =
  match Misc.last trace with
  | Some (Errortrace.Mode_mismatch { got; expected; _ })
    when List.exists Mode.With_locality.check_generic [got; expected] ->
      let types_of side =
        List.concat_map (function
          | Errortrace.Diff diff ->
            let ({ ty; expanded } : Errortrace.expanded_type) = side diff in
            [ty; expanded]
          | _ -> [])
          trace
      in
      Out_type.with_relevant_modes ~relevant:[got; expected]
        ~got:(types_of (fun (d : _ Errortrace.diff) -> d.got))
        ~expected:(types_of (fun (d : _ Errortrace.diff) -> d.expected))
        f
  | _ -> f ()

let report_value_mismatch ~pp first second env ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  pr "@ ";
  match (err : value_mismatch) with
  | Primitive_mismatch pm ->
      report_primitive_mismatch first second ppf pm
  | Not_a_primitive ->
      pr "The implementation is not a primitive."
  | Type trace ->
      let msg = Fmt.Doc.msg in
      with_relevant_modes trace (fun () ->
        Errortrace_report.moregen ~spine:true ppf Type_scheme env trace
          (msg "The type")
          (msg "is not compatible with the type"))
  | Zero_alloc e -> Zero_alloc.print_error ppf e
  | Modality e -> report_modality_sub_error first second ppf e
  | Mode e ->
      let got = first ^ " is" in
      let expected = second ^ " is" in
      report_mode_sub_error ~pp got expected ppf e

let report_type_inequality env ppf err =
  let msg = Fmt.Doc.msg in
  Errortrace_report.equality ppf Type_scheme env err
    (msg "The type")
    (msg "is not equal to the type")

let report_privacy_mismatch ppf err =
  let singular, item =
    match err with
    | Private_type_abbreviation  -> true,  "type abbreviation"
    | Private_variant_type       -> false, "variant constructor(s)"
    | Private_record_type        -> true,  "record constructor"
    | Private_record_unboxed_product_type -> true, "unboxed record constructor"
    | Private_extensible_variant -> true,  "extensible variant"
    | Private_row_type           -> true,  "row type"
  in Format_doc.fprintf ppf "%s %s would be revealed."
       (if singular then "A private" else "Private")
       item

let report_label_mismatch first second env ppf err =
  match (err : label_mismatch) with
  | Type err ->
      report_type_inequality env ppf err
  | Inherit ord ->
      Format_doc.fprintf ppf "%s is an inherit field and %s is not."
        (String.capitalize_ascii (choose ord first second))
        (choose_other ord first second)
  | Mutability ord ->
      Format_doc.fprintf ppf "%s is mutable and %s is not."
        (String.capitalize_ascii (choose ord first second))
        (choose_other ord first second)
  | Atomicity ord ->
      Format_doc.fprintf ppf "%s is atomic and %s is not."
        (String.capitalize_ascii (choose ord first second))
        (choose_other ord first second)
  | Modality err_ -> report_modality_equate_error first second ppf err_

let pp_record_diff first second prefix decl env ppf (x : record_change) =
  match x with
  | Delete cd ->
      Fmt.fprintf ppf "%aAn extra field, %a, is provided in %s %s."
        prefix x Style.inline_code (Ident.name cd.delete.ld_id) first decl
  | Insert cd ->
      Fmt.fprintf  ppf "%aA field, %a, is missing in %s %s."
        prefix x Style.inline_code (Ident.name cd.insert.ld_id) first decl
  | Change Type {got=lbl1; expected=lbl2; reason} ->
      Fmt.fprintf ppf
        "@[<hv>%aFields do not match:@;<1 2>\
         %a@ is not the same as:\
         @;<1 2>%a@ %a@]"
        prefix x
        (Style.as_inline_code Printtyp.label) lbl1
        (Style.as_inline_code Printtyp.label) lbl2
        (report_label_mismatch first second env) reason
  | Change Name n ->
      Fmt.fprintf ppf "%aFields have different names, %a and %a."
        prefix x
        Style.inline_code n.got
        Style.inline_code n.expected
  | Swap sw ->
      Fmt.fprintf ppf "%aFields %a and %a have been swapped."
        prefix x
        Style.inline_code sw.first
        Style.inline_code sw.last
  | Move {name; got; expected } ->
      Fmt.fprintf ppf
        "@[<2>%aField %a has been moved@ from@ position %d@ to %d.@]"
        prefix x Style.inline_code name expected got

let report_patch pr_diff first second decl env ppf patch =
  let nl ppf () = Fmt.fprintf ppf "@," in
  let no_prefix _ppf _ = () in
  match patch with
  | [ elt ] ->
      Fmt.fprintf ppf "@[<hv>%a@]"
        (pr_diff first second no_prefix decl env) elt
  | _ ->
      let pp_diff = pr_diff first second Diffing_with_keys.prefix decl env in
      Fmt.fprintf ppf "@[<hv>%a@]"
        (Fmt.pp_print_list ~pp_sep:nl pp_diff) patch

let report_record_mismatch first second decl env ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  match err with
  | Label_mismatch patch ->
      report_patch pp_record_diff first second decl env ppf patch
  | Inlined_representation ord ->
      pr "@[<hv>Their internal representations differ:@ %s %s %s.@]"
        (choose ord first second) decl
        "is an inlined record"
  | Float_representation ord ->
      pr "@[<hv>Their internal representations differ:@ %s %s %s.@]"
        (choose ord first second) decl
        "uses unboxed float representation"
  | Ufloat_representation ord ->
      (* CR layouts: This case should unreachable now.  But it may be reachable
         when we allow [any] types in structure declarations, using an example
         like the "unboxed float representation" one in
         [typing-unboxed-types/test.ml].  Add a test then. *)
      pr "@[<hv>Their internal representations differ:@ %s %s %s.@]"
        (choose ord first second) decl
        "uses float# representation"
  | Mixed_representation ord ->
      (* CR layouts: As above. *)
      pr "@[<hv>Their internal representations differ:@ %s %s %s.@]"
        (choose ord first second) decl
        "uses mixed representation"
  | Mixed_representation_with_flat_floats ord ->
      pr "@[<hv>Their internal representations differ:@ %s %s %s.@]"
        (choose ord first second) decl
        "uses a mixed representation where boxed floats are stored flat"
  | Representation_shape_mismatch ->
    pr "@[<hv>Their internal representations differ:@;\
        This is likely caused by a layout mismatch in a later definition.@]"

let report_constructor_mismatch first second decl env ppf err =
  let pr fmt  = Fmt.fprintf ppf fmt in
  match (err : constructor_mismatch) with
  | Type err -> report_type_inequality env ppf err
  | Arity -> pr "They have different arities."
  | Inline_record err ->
      report_patch pp_record_diff first second decl env ppf err
  | Kind ord ->
      pr "%s uses inline records and %s doesn't."
        (String.capitalize_ascii (choose ord first second))
        (choose_other ord first second)
  | Explicit_return_type ord ->
      pr "%s has explicit return type and %s doesn't."
        (String.capitalize_ascii (choose ord first second))
        (choose_other ord first second)
  | Modality (i, err) ->
      pr "Modality mismatch at argument position %i:@ %a"
        (i + 1) (report_modality_equate_error first second) err
        (* argument position is one-based; more intuitive *)
  | Fixed_representation ord ->
      (* CR rtjoa for lmaurer: Tweaked this wording *)
      pr "%s has a fixed representation and %s doesn't."
        (String.capitalize_ascii (choose ord first second))
        (choose_other ord first second);
      pr "@ @[<2>Hint: Is there a type that has a representable layout in %s@ \
          but has layout any in %s?@]"
        (choose ord first second)
        (choose_other ord first second)
  | Immediate_representation ord ->
      pr "%s is annotated with %a and %s isn't."
        (String.capitalize_ascii (choose ord first second))
        Style.inline_code "[@immediate_all_void_constructor]"
        (choose_other ord first second)
  | Constructor_representation_shape_mismatch ->
      pr "@[<hv>Their internal representations differ:@;\
          This is likely caused by a layout mismatch in a later definition.@]"

let pp_variant_diff first second prefix decl env ppf (x : variant_change) =
  match x with
  | Delete { delete = { cd_id }, _ } ->
      Fmt.fprintf ppf  "%aAn extra constructor, %a, is provided in %s %s."
        prefix x Style.inline_code (Ident.name cd_id) first decl
  | Insert { insert = { cd_id }, _ } ->
      Fmt.fprintf ppf "%aA constructor, %a, is missing in %s %s."
        prefix x Style.inline_code (Ident.name cd_id) first decl
  | Change Type {got = got, _; expected = expected, _; reason} ->
    Printtyp.wrap_printing_env ~error:true env (fun () ->
      Fmt.fprintf ppf
        "@[<hv>%aConstructors do not match:@;<1 2>\
         %a@ is not the same as:\
         @;<1 2>%a@ %a@]"
        prefix x
        (Style.as_inline_code Printtyp.constructor) got
        (Style.as_inline_code Printtyp.constructor) expected
        (report_constructor_mismatch first second decl env) reason)
  | Change Name n ->
      Fmt.fprintf ppf
        "%aConstructors have different names, %a and %a."
        prefix x
        Style.inline_code n.got
        Style.inline_code n.expected
  | Swap sw ->
      Fmt.fprintf ppf
        "%aConstructors %a and %a have been swapped."
        prefix x
        Style.inline_code sw.first
        Style.inline_code sw.last
  | Move {name; got; expected} ->
      Fmt.fprintf ppf
        "@[<2>%aConstructor %a has been moved@ from@ position %d@ to %d.@]"
        prefix x Style.inline_code name expected got

let report_extension_constructor_mismatch first second decl env ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  match (err : extension_constructor_mismatch) with
  | Constructor_privacy ->
      pr "Private extension constructor(s) would be revealed."
  | Constructor_mismatch (id, ext1, ext2, err) ->
      let constructor =
        Style.as_inline_code (Printtyp.extension_only_constructor id)
      in
      pr "@[<hv>Constructors do not match:@;<1 2>%a@ is not the same as:\
          @;<1 2>%a@ %a@]"
        constructor ext1
        constructor ext2
        (report_constructor_mismatch first second decl env) err


let report_private_variant_mismatch first second decl env ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  let pp_tag ppf x = Fmt.fprintf ppf "`%s" x in
  match (err : private_variant_mismatch) with
  | Only_outer_closed ->
      (* It's only dangerous in one direction, so we don't have a position *)
      pr "%s is private and closed, but %s is not closed"
        (String.capitalize_ascii second) first
  | Missing (ord, name) ->
      pr "The constructor %a is only present in %s %s."
        Style.inline_code name (choose ord first second) decl
  | Presence s ->
      pr "The tag %a is present in the %s %s,@ but might not be in the %s"
        (Style.as_inline_code pp_tag) s second decl first
  | Incompatible_types_for s -> pr "Types for tag `%s are incompatible" s
  | Types err ->
      report_type_inequality env ppf err

let report_private_object_mismatch env ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  match (err : private_object_mismatch) with
  | Missing s ->
      pr "The implementation is missing the method %a" Style.inline_code s
  | Types err -> report_type_inequality env ppf err

let report_kind_mismatch first second ppf (kind1, kind2) =
  let pr fmt = Fmt.fprintf ppf fmt in
  let kind_to_string = function
  | Kind_abstract -> "abstract"
  | Kind_record -> "a record"
  | Kind_record_unboxed_product -> "an unboxed record"
  | Kind_variant -> "a variant"
  | Kind_open -> "an extensible variant" in
  pr "%s is %s, but %s is %s."
    (String.capitalize_ascii first)
    (kind_to_string kind1)
    second
    (kind_to_string kind2)

let print_unsafe_mode_crossing ppf umc =
  Fmt.fprintf ppf "mod %a%a@ %a"
    Mode.Crossing.print umc.unsafe_mod_bounds.crossing
    (fun ppf externality ->
      if
        not
          (Jkind_axis.Externality.equal externality
             Jkind_axis.Externality.max)
      then Fmt.fprintf ppf "@ %a" Jkind_axis.Externality.print externality)
    umc.unsafe_mod_bounds.externality
    Jkind.With_bounds.format umc.unsafe_with_bounds

let report_unsafe_mode_crossing_mismatch first second ppf e =
  let pr fmt = Fmt.fprintf ppf fmt in
  match e with
  | Mode_crossing_only_on ord ->
    pr "%s has [%@%@unsafe_allow_any_mode_crossing], but %s does not"
      (choose ord first second)
      (choose_other ord first second)
  | Bounds_not_equal (first_umc, second_umc) ->
    (* CR layouts v2.8: It'd be nice to specifically highlight the offending axis,
       rather than printing all axes here. Internal ticket 5094. *)
    pr "Both specify [%@%@unsafe_allow_any_mode_crossing], but their \
        bounds are not equal@,\
        @[%s has:@ %a@]@ \
        @[but %s has:@ %a@]"
      first print_unsafe_mode_crossing first_umc
      second print_unsafe_mode_crossing second_umc

let report_type_mismatch first second decl env ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  match err with
  | Arity ->
      pr "They have different arities."
  | Privacy err ->
      report_privacy_mismatch ppf err
  | Kind err ->
      report_kind_mismatch first second ppf err
  | Constraint err ->
      (* This error can come from implicit parameter disagreement or from
         explicit `constraint`s.  Both affect the parameters, hence this choice
         of explanatory text *)
      pr "Their parameters differ:@,";
      report_type_inequality env ppf err
  | Manifest err ->
      report_type_inequality env ppf err
  | Parameter_jkind (ty, v) ->
      pr "The problem is in the kinds of a parameter:@,";
      Jkind.Violation.report_with_offender
        ~offender:(fun pp -> Printtyp.type_expr pp ty)
        env ppf v
  | Private_variant (_ty1, _ty2, mismatch) ->
      report_private_variant_mismatch first second decl env ppf mismatch
  | Private_object (_ty1, _ty2, mismatch) ->
      report_private_object_mismatch env ppf mismatch
  | Variance ->
      pr "Their variances do not agree."
  | Record_mismatch err ->
      report_record_mismatch first second decl env ppf err
  | Variant_mismatch err ->
      report_patch pp_variant_diff first second decl env ppf err
  | Unboxed_representation (ord, attrs) ->
      pr "Their internal representations differ:@ %s %s %s."
         (choose ord first second) decl
         "uses unboxed representation";
      if Builtin_attributes.has_unboxed attrs then
        pr "@ Hint: %s %s has [%@unboxed]. Did you mean [%@%@unboxed]?"
          (choose ord second first) decl
  | Extensible_representation ord ->
      pr "Their internal representations differ:@ %s %s %s."
         (choose ord first second) decl
         "is extensible"
  | With_null_representation ord ->
      pr "Their internal representations differ:@ %s %s %s."
         (choose ord first second) decl
         "has a constructor represented as a null pointer";
      pr "@ Hint: add [%@%@or_null] or [%@%@or_null_reexport]."
  | Fixed_representation ord ->
      pr "Their internal representations differ:@ %s %s %s."
         (choose ord first second) decl
         "has a fixed representation while the other varies"
  | Jkind v ->
      let report () =
        Ikind.report_subjkind_error_with_name ~name:first env ppf v
      in
      (match Ikind.subjkind_error_printing_env v with
       | None -> report ()
       | Some printing_env ->
         Printtyp.wrap_printing_env ~error:true printing_env report)
  | Unsafe_mode_crossing mismatch ->
    pr "They have different unsafe mode crossing behavior:@,@[<v 2>%a@]"
      (fun ppf (first, second, mismatch) ->
         report_unsafe_mode_crossing_mismatch first second ppf mismatch)
      (first, second, mismatch)

let report_law_mismatch env ~impl:decl_impl ~intf:decl_intf ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  let msg = Fmt.Doc.msg in
  let path = Style.as_inline_code Printtyp.path in
  pr "@ ";
  match err with
  | Law_arity { impl; intf } ->
      pr "The first law has %d parameter%s, but the second has %d." impl
        (if impl = 1 then "" else "s") intf
  | Law_parameter_types { parameter = x; error } ->
      Errortrace_report.equality ppf Type_scheme env error
        (Fmt.doc_printf "The parameter %a has type" Style.inline_code x)
        (msg "but it is expected to have type")
  | Law_assumption_count { impl; intf } ->
      pr "The first law has %d assumption%s, but the second has %d." impl
        (if impl = 1 then "" else "s") intf
  | Law_clauses { impl; intf } ->
      let clause decl ppf e =
        Style.as_inline_code !Oprint.out_spec ppf
          (Out_type.tree_of_law_clause decl e)
      in
      pr "@[<hov>The@ clauses@ of@ the@ two@ laws@ differ:@ %a@ is@ not@ \
          the@ same@ as@ %a.@]"
        (clause decl_impl) impl (clause decl_intf) intf
  | Law_module_path { path = p; name } ->
      pr "@[<hov>The@ first@ law@ refers@ to@ %a,@ but@ the@ second@ law@ \
          refers@ to@ %a.@ The@ two@ are@ not@ known@ to@ be@ the@ same@ \
          value.@]@ @[<2>Hint:@ consider@ referring@ to@ %a@ in@ the@ \
          second@ one.@]"
        path p Style.inline_code name path p

let report_jkind_mismatch first second ppf err =
  let pr fmt = Fmt.fprintf ppf fmt in
  pr "@ ";
  match err with
  | Manifest_missing ->
      pr "The %s is abstract, but %s is not." first second
  | Manifest_mismatch ->
      pr "Their definitions are not equal."

let compare_unsafe_mode_crossing ~env umc1 umc2 =
  match umc1, umc2 with
  | None, None -> None
  | Some _, None -> Some (Unsafe_mode_crossing (Mode_crossing_only_on First))
  | None, Some _ -> Some (Unsafe_mode_crossing (Mode_crossing_only_on Second))
  | Some umc1, Some umc2 ->
    if Jkind.equal_unsafe_mode_crossing
         ~type_equal:(Ctype.type_equal env)
         ~context:(Ctype.mk_jkind_context_always_principal env)
         env
         umc1 umc2
    then None
    else
      Some (
        Unsafe_mode_crossing (
          Bounds_not_equal (umc1, umc2)))

module Record_diffing = struct

  let compare_labels env params1 params2
        (ld1 : Types.label_declaration)
        (ld2 : Types.label_declaration) =
        let err =
          match ld1.ld_inherit, ld2.ld_inherit with
          | Inherited, Not_inherited -> Some (Inherit First)
          | Not_inherited, Inherited -> Some (Inherit Second)
          | Inherited, Inherited | Not_inherited, Not_inherited ->
          match ld1.ld_mutable, ld2.ld_mutable with
          | Immutable, Immutable -> None
          | Mutable _, Immutable -> Some (Mutability First)
          | Immutable, Mutable _ -> Some (Mutability Second)
          | Mutable { mode = m1; atomic = atomic1 },
            Mutable { mode = m2; atomic = atomic2 } ->
            begin match atomic1, atomic2 with
            | Atomic, Nonatomic -> Some (Atomicity First)
            | Nonatomic, Atomic -> Some (Atomicity Second)
            | Atomic, Atomic | Nonatomic, Nonatomic ->
                let open Mode.With_regionality.Comonadic in
                equate_exn m1 legacy;
                equate_exn m2 legacy;
                None
            end
        in
        begin match err with
        | Some err -> Some err
        | None ->
          match Modality.Const.equate ld1.ld_modalities ld2.ld_modalities with
          | Ok () ->
            let tl1 = params1 @ [ld1.ld_type] in
            let tl2 = params2 @ [ld2.ld_type] in
            begin
            (* Allow renaming: this gets called for inline records in GADT
               constructors that may have existentials. *)
            match Ctype.equal env true tl1 tl2 with
            | exception Ctype.Equality err ->
                Some (Type err : label_mismatch)
            | () -> None
            end
          | Error e -> Some (Modality e : label_mismatch)
        end

  let rec equal ~loc env params1 params2
      (labels1 : Types.label_declaration list)
      (labels2 : Types.label_declaration list) =
    match labels1, labels2 with
    | [], [] -> true
    | _ :: _ , [] | [], _ :: _ -> false
    | ld1 :: rem1, ld2 :: rem2 ->
        if Ident.name ld1.ld_id <> Ident.name ld2.ld_id
        then false
        else begin
          Builtin_attributes.check_deprecated_mutable_inclusion
            ~def:ld1.ld_loc
            ~use:ld2.ld_loc
            loc
            ld1.ld_attributes ld2.ld_attributes
            (Ident.name ld1.ld_id);
          match compare_labels env params1 params2 ld1 ld2 with
          | Some _ -> false
          (* add arguments to the parameters, cf. PR#7378 *)
          | None ->
              equal ~loc env
                (ld1.ld_type::params1) (ld2.ld_type::params2)
                rem1 rem2
        end

  module Defs = struct
    type left = Types.label_declaration
    type right = left
    type diff = label_mismatch
    type state = type_expr list * type_expr list
  end
  module Diff = Diffing_with_keys.Define(Defs)

  let update (d:Diff.change) (params1,params2 as st) =
    match d with
    | Insert _ | Change _ | Delete _ -> st
    | Keep (x,y,_) ->
        (* We need to add equality between existential type parameters
           (in inline records) *)
        x.data.ld_type::params1, y.data.ld_type::params2

  let test _loc env (params1,params2)
      ({pos; data=lbl1}: Diff.left)
      ({data=lbl2; _ }: Diff.right)
    =
    let name1, name2 = Ident.name lbl1.ld_id, Ident.name lbl2.ld_id in
    if  name1 <> name2 then
      let types_match =
        match compare_labels env params1 params2 lbl1 lbl2 with
        | Some _ -> false
        | None -> true
      in
      Error
        (Diffing_with_keys.Name {types_match; pos; got=name1; expected=name2})
    else
      match compare_labels env params1 params2 lbl1 lbl2 with
      | Some reason ->
          Error (
            Diffing_with_keys.Type {pos; got=lbl1; expected=lbl2; reason}
          )
      | None -> Ok ()

  let weight: Diff.change -> _ = function
    | Insert _ | Delete _ ->
     (* Insertion and deletion are symmetrical for definitions *)
        100
    | Keep _ -> 0
     (* [Keep] must have the smallest weight. *)
    | Change (_,_,c) ->
        (* Constraints:
           - [ Change < Insert + Delete ], otherwise [Change] are never optimal

           - [ Swap < Move ] => [ 2 Change < Insert + Delete ] =>
             [ Change < Delete ], in order to favour consecutive [Swap]s
             over [Move]s.

           - For some D and a large enough R,
                 [Delete^D Keep^R Insert^D < Change^(D+R)]
              => [ Change > (2 D)/(D+R) Delete ].
             Note that the case [D=1,R=1] is incompatible with the inequation
             above. If we choose [R = D + 1] for [D<5], we can specialize the
             inequation to [ Change > 10 / 11 Delete ]. *)
      match c with
        (* With [Type<Name with type<Name], we pick constructor with the right
           name over the one with the right type. *)
        | Diffing_with_keys.Name t ->
            if t.types_match then 98 else 99
        | Diffing_with_keys.Type _ -> 50
         (* With the uniqueness constraint on keys, the only relevant constraint
            is [Type-only change < Name change]. Indeed, names can only match at
            one position. In other words, if a [ Type ] patch is admissible, the
            only admissible patches at this position are of the form [Delete^D
            Name_change]. And with the constranit [Type_change < Name_change],
            we have [Type_change Delete^D < Delete^D Name_change]. *)

  let key (x: Defs.left) = Ident.name x.ld_id
  let diffing loc env params1 params2 cstrs_1 cstrs_2 =
    let module Compute = Diff.Simple(struct
        let key_left = key
        let key_right = key
        let update = update
        let test = test loc env
        let weight = weight
      end)
    in
    Compute.diff (params1,params2) cstrs_1 cstrs_2

  let compare ~loc env params1 params2 l r =
    if equal ~loc env params1 params2 l r then
      None
    else
      Some (diffing loc env params1 params2 l r)

  let find_mismatch_in_mixed_record_representations
      (s1 : mixed_product_shape) (s2 : mixed_product_shape)
    =
    (* It's possible for [s1] to be higher than [s2] here: see
       Note [Ignoring scannable axes in type declaration representations] *)
    if Types.equal_mixed_product_shape_up_to_scannable_axes s1 s2
    then None
    else
      let has_float_boxed_on_read fields =
        Array.exists (function
            | Float_boxed -> true
            | _ -> false)
          fields
      in
      if has_float_boxed_on_read s1
      then Some (Mixed_representation_with_flat_floats First)
      else if has_float_boxed_on_read s2
      then Some (Mixed_representation_with_flat_floats Second)
      else
        (* Before, this case was thought to be impossible. We report the first
           error when doing the inclusion check: the real culprit may be a
           layout mismatch that is actually defined later defined mutually
           recursively with this record. *)
        Some Representation_shape_mismatch

  let compare_with_representation (type rep) ~loc
        (record_form : rep record_form) env params1 params2 l r
        (rep1 : rep) (rep2 : rep) =
    if not (equal ~loc env params1 params2 l r) then
      let patch = diffing loc env params1 params2 l r in
      Some (Record_mismatch (Label_mismatch patch))
    else
      match record_form with
      | Legacy ->
        begin match rep1, rep2 with
        | Record_undetermined, Record_undetermined -> None
        | Record_undetermined, _ -> Some (Fixed_representation Second)
        | _, Record_undetermined -> Some (Fixed_representation First)

        | Record_unboxed, Record_unboxed -> None
        | Record_unboxed, _ -> Some (Unboxed_representation (First, []))
        | _, Record_unboxed -> Some (Unboxed_representation (Second, []))

        | Record_inlined _, Record_inlined _ -> None
        | Record_inlined _, _ ->
           Some (Record_mismatch (Inlined_representation First))
        | _, Record_inlined _ ->
           Some (Record_mismatch (Inlined_representation Second))

        | Record_float, Record_float -> None
        | Record_float, _ ->
           Some (Record_mismatch (Float_representation First))
        | _, Record_float ->
           Some (Record_mismatch (Float_representation Second))

        | Record_ufloat, Record_ufloat -> None
        | Record_ufloat, _ ->
           Some (Record_mismatch (Ufloat_representation First))
        | _, Record_ufloat ->
           Some (Record_mismatch (Ufloat_representation Second))

        | Record_mixed m1, Record_mixed m2 ->
            begin match
              find_mismatch_in_mixed_record_representations m1 m2
            with
            | None -> None
            | Some mismatch -> Some (Record_mismatch mismatch)
            end
        | Record_mixed _, _ ->
           Some (Record_mismatch (Mixed_representation First))
        | _, Record_mixed _ ->
           Some (Record_mismatch (Mixed_representation Second))

        | Record_boxed, Record_boxed -> None

        | Record_dummy _, _ | _, Record_dummy _ ->
          Misc.fatal_error
            "compare_with_representation: dummy record representation"
        | Record_variable _, _
        | _, Record_variable _ ->
          Misc.fatal_error
            "compare_with_representation: instantiated record representation"
        end
      | Unboxed_product ->
        begin match rep1, rep2 with
        | Record_unboxed_product_undetermined,
          Record_unboxed_product_undetermined
        | Record_unboxed_product, Record_unboxed_product ->
            None
        | Record_unboxed_product, Record_unboxed_product_undetermined ->
            Some (Fixed_representation First)
        | Record_unboxed_product_undetermined, Record_unboxed_product ->
            Some (Fixed_representation Second)
        | Record_unboxed_product_variable _, _
        | _, Record_unboxed_product_variable _ ->
            Misc.fatal_error
              "compare_with_representation: instantiated record representation"
        end
end

(* just like List.find_map, but also gives index if found *)
let rec find_map_idx f ?(off = 0) l =
  match l with
  | [] -> None
  | x :: xs -> begin
      match f x with
      | None -> find_map_idx f ~off:(off+1) xs
      | Some y -> Some (off, y)
    end

let get_error = function
  | Ok () -> None
  | Error e -> Some e

module Variant_diffing = struct

  let compare_constructor_arguments ~loc env params1 params2 arg1 arg2 =
    match arg1, arg2 with
    | Types.Cstr_tuple arg1, Types.Cstr_tuple arg2 ->
        if List.length arg1 <> List.length arg2 then
          Some (Arity : constructor_mismatch)
        else begin
          let type_and_mode (ca : Types.constructor_argument) = ca.ca_type, ca.ca_modalities in
          let arg1_tys, arg1_gfs = List.split (List.map type_and_mode arg1)
          and arg2_tys, arg2_gfs = List.split (List.map type_and_mode arg2)
          in
          (* Ctype.equal must be called on all arguments at once, cf. PR#7378 *)
          (* Allow renaming: in the GADT case, these arguments are distinct from
             type parameters (which have been unified). See also
             Note [Contravariance of type parameter jkinds]. *)
          match Ctype.equal env true (params1 @ arg1_tys) (params2 @ arg2_tys) with
          | exception Ctype.Equality err -> Some (Type err)
          | () -> List.combine arg1_gfs arg2_gfs
                  |> find_map_idx
                    (fun (x,y) -> get_error @@ Modality.Const.equate x y)
                  |> Option.map (fun (i, err) -> Modality (i, err))
        end
    | Types.Cstr_record l1, Types.Cstr_record l2 ->
        Option.map
          (fun rec_err -> Inline_record rec_err)
          (Record_diffing.compare env ~loc params1 params2 l1 l2)
    | Types.Cstr_record _, _ -> Some (Kind First : constructor_mismatch)
    | _, Types.Cstr_record _ -> Some (Kind Second : constructor_mismatch)

  let compare_constructor_shapes
        ~loc:_ _env
        (shape1 : constructor_representation option)
        (shape2 : constructor_representation option)
      : constructor_mismatch option =
    match shape1, shape2 with
    | None, None -> None
    | Some _, None -> Some (Fixed_representation First)
    | None, Some _ -> Some (Fixed_representation Second)
    | Some Constructor_immediate_all_void,
      Some Constructor_immediate_all_void -> None
    | Some Constructor_immediate_all_void, Some _ ->
        Some (Immediate_representation First)
    | Some _, Some Constructor_immediate_all_void ->
        Some (Immediate_representation Second)
    | Some shape1, Some shape2 ->
        if equal_constructor_representation_up_to_scannable_axes shape1 shape2
        then None
        else
          (* Analogous to where [find_mismatch_in_mixed_record_representations]
             returns [Representation_shape_mismatch] *)
          Some Constructor_representation_shape_mismatch

  let compare_constructors ~loc env params1 params2 res1 res2 args1 args2
        shape1 shape2 =
    let compare_args_and_shapes params1 params2 =
      match
        compare_constructor_arguments ~loc env params1 params2 args1 args2
      with
      | None -> compare_constructor_shapes ~loc env shape1 shape2
      | Some err -> Some err
    in
    match res1, res2 with
    | Some r1, Some r2 ->
        (* Allow renaming here: variables in GADT-syntax constructors are
           distinct from the variables in type parameters *)
        begin match Ctype.equal env true [r1] [r2] with
        | exception Ctype.Equality err -> Some (Type err)
              (* Pass the result types in this call to
                 [compare_constructor_arguments], so that the call to [Ctype.equal]
                 can see the entire scope of the variables *)
        | () -> compare_args_and_shapes [r1] [r2]
      end
    | Some _, None -> Some (Explicit_return_type First)
    | None, Some _ -> Some (Explicit_return_type Second)
    | None, None -> compare_args_and_shapes params1 params2

  let equal ~loc env params1 params2 cstrs1 cstrs2 =
    List.length cstrs1 = List.length cstrs2 &&
    List.for_all2 (fun ((cd1:Types.constructor_declaration), shape1)
                    ((cd2:Types.constructor_declaration), shape2) ->
        Ident.name cd1.cd_id = Ident.name cd2.cd_id
        &&
        begin
          Builtin_attributes.check_alerts_inclusion
            ~def:cd1.cd_loc
            ~use:cd2.cd_loc
            loc
            cd1.cd_attributes cd2.cd_attributes
            (Ident.name cd1.cd_id)
          ;
        match compare_constructors ~loc env params1 params2
                cd1.cd_res cd2.cd_res cd1.cd_args cd2.cd_args shape1 shape2 with
        | Some _ -> false
        | None -> true
      end) cstrs1 cstrs2

  module Defs = struct
    type left =
      Types.constructor_declaration * constructor_representation option
    type right = left
    type diff = constructor_mismatch
    type state = type_expr list * type_expr list
  end
  module D = Diffing_with_keys.Define(Defs)

  let update _ st = st

  let weight: D.change -> _ = function
    | Insert _ | Delete _ -> 100
    | Keep _ -> 0
    | Change (_,_,Diffing_with_keys.Name c) ->
        if c.types_match then 98 else 99
    | Change (_,_,Diffing_with_keys.Type _) -> 50
    (** See {!Variant_diffing.weight} for an explanation *)

  let test loc env (params1,params2)
      ({pos; data=cd1, shape1}: D.left)
      ({data=cd2, shape2; _}: D.right) =
    let name1, name2 = Ident.name cd1.cd_id, Ident.name cd2.cd_id in
    if  name1 <> name2 then
      let types_match =
        match compare_constructors ~loc env params1 params2
                cd1.cd_res cd2.cd_res cd1.cd_args cd2.cd_args shape1 shape2 with
        | Some _ -> false
        | None -> true
      in
      Error
        (Diffing_with_keys.Name {types_match; pos; got=name1; expected=name2})
    else
      match compare_constructors ~loc env params1 params2
              cd1.cd_res cd2.cd_res cd1.cd_args cd2.cd_args shape1 shape2 with
      | Some reason ->
          Error (Diffing_with_keys.Type
                   {pos; got=cd1, shape1; expected=cd2, shape2; reason})
      | None -> Ok ()

  let diffing loc env params1 params2 cstrs_1 cstrs_2 =
    let key ((x, _):Defs.left) = Ident.name x.cd_id in
    let module Compute = D.Simple(struct
        let key_left = key
        let key_right = key
        let test = test loc env
        let update = update
        let weight = weight
      end)
    in
    Compute.diff (params1,params2) cstrs_1 cstrs_2

  let compare ~loc env params1 params2 l r =
    if equal ~loc env params1 params2 l r then
      None
    else
      Some (diffing loc env params1 params2 l r)

  let compare_with_representation ~loc env params1 params2
      cstrs1 cstrs2 rep1 rep2
    =
    let shape_of_layout = function
      | Cstr_layout_known { shape; _ } -> Some shape
      | Cstr_layout_undetermined -> None
    in
    let shapes1, shapes2 =
      match rep1, rep2 with
      | Variant_boxed cstr_layouts1, Variant_boxed cstr_layouts2 ->
          Array.map shape_of_layout cstr_layouts1 |> Array.to_list,
          Array.map shape_of_layout cstr_layouts2 |> Array.to_list
      | _, _ ->
          (* Only need to compare shapes in the boxed-versus-boxed case. In
             other cases, either the comparison is doomed anyway due to
             different representations or the shapes aren't relevant. *)
          List.map (fun _ -> None) cstrs1,
          List.map (fun _ -> None) cstrs2
    in
    let cstrs_and_shapes1 = List.combine cstrs1 shapes1 in
    let cstrs_and_shapes2 = List.combine cstrs2 shapes2 in
    let err =
      compare ~loc env params1 params2 cstrs_and_shapes1 cstrs_and_shapes2
    in
    let attrs_of_only cstrs =
      match cstrs with
      | [cstr] -> cstr.Types.cd_attributes
      | _ -> []
    in
    match err, rep1, rep2 with
    | None, Variant_unboxed, Variant_unboxed
    | None, Variant_boxed _, Variant_boxed _
    | None, Variant_extensible, Variant_extensible
    | None, Variant_with_null, Variant_with_null -> None
    | Some err, _, _ ->
        Some (Variant_mismatch err)
    | None, Variant_unboxed, Variant_boxed _ ->
        Some (Unboxed_representation (First, attrs_of_only cstrs2))
    | None, Variant_boxed _, Variant_unboxed ->
        Some (Unboxed_representation (Second, attrs_of_only cstrs1))
    | None, Variant_extensible, _ ->
      Some (Extensible_representation First)
    | None, _, Variant_extensible ->
      Some (Extensible_representation Second)
    | None, Variant_with_null, _ ->
      Some (With_null_representation First)
    | None, _, Variant_with_null ->
      Some (With_null_representation Second)
end

(* Inclusion between "private" annotations *)
let privacy_mismatch env decl1 decl2 =
  match decl1.type_private, decl2.type_private with
  | Private, Public -> begin
      match decl1.type_kind, decl2.type_kind with
      | Type_record  _, Type_record  _ -> Some Private_record_type
      | Type_record_unboxed_product  _, Type_record_unboxed_product  _ ->
          Some Private_record_unboxed_product_type
      | Type_variant _, Type_variant _ -> Some Private_variant_type
      | Type_open,      Type_open      -> Some Private_extensible_variant
      | Type_abstract _, Type_abstract _
        when Option.is_some decl2.type_manifest -> begin
          match decl1.type_manifest with
          | Some ty1 -> begin
            let ty1 = Ctype.expand_head env ty1 in
            match get_desc ty1 with
            | Tvariant row when Btype.is_constr_row ~allow_ident:true
                                  (row_more row) ->
                Some Private_row_type
            | Tobject (fi, _) when Btype.is_constr_row ~allow_ident:true
                                     (snd (Ctype.flatten_fields fi)) ->
                Some Private_row_type
            | _ ->
                Some Private_type_abbreviation
            end
          | None ->
              None
        end
      | _, _ ->
          None
    end
  | _, _ ->
      None

let private_variant env row1 row2 =
    let r1, r2, pairs =
      Ctype.merge_row_fields (row_fields row1) (row_fields row2)
    in
    let row1_closed = row_closed row1 in
    let row2_closed = row_closed row2 in
    let err =
      if row2_closed && not row1_closed then Some Only_outer_closed
      else begin
        match row2_closed, Ctype.filter_row_fields false r1 with
        | true, (s, _) :: _ ->
            Some (Missing (Second, s) : private_variant_mismatch)
        | _, _ -> None
      end
    in
    if err <> None then err else
    let err =
      let missing =
        List.find_opt
          (fun (_,f) ->
             match row_field_repr f with
             | Rabsent | Reither _ -> false
             | Rpresent _ -> true)
          r2
      in
      match missing with
      | None -> None
      | Some (s, _) -> Some (Missing (First, s) : private_variant_mismatch)
    in
    if err <> None then err else
    let rec loop tl1 tl2 pairs =
      match pairs with
      | [] -> begin
          match Ctype.equal env false tl1 tl2 with
          | exception Ctype.Equality err ->
              Some (Types err : private_variant_mismatch)
          | () -> None
        end
      | (s, f1, f2) :: pairs -> begin
          match row_field_repr f1, row_field_repr f2 with
          | Rpresent to1, Rpresent to2 -> begin
              match to1, to2 with
              | Some t1, Some t2 ->
                  loop (t1 :: tl1) (t2 :: tl2) pairs
              | None, None ->
                  loop tl1 tl2 pairs
              | Some _, None | None, Some _ ->
                  Some (Incompatible_types_for s)
            end
          | Rpresent to1, Reither(const2, ts2, _) -> begin
              match to1, const2, ts2 with
              | Some t1, false, [t2] -> loop (t1 :: tl1) (t2 :: tl2) pairs
              | None, true, [] -> loop tl1 tl2 pairs
              | _, _, _ -> Some (Incompatible_types_for s)
            end
          | Rpresent _, Rabsent ->
              Some (Missing (Second, s) : private_variant_mismatch)
          | Reither(const1, ts1, _), Reither(const2, ts2, _) ->
              if const1 = const2 && List.length ts1 = List.length ts2 then
                loop (ts1 @ tl1) (ts2 @ tl2) pairs
              else
                Some (Incompatible_types_for s)
          | Reither _, Rpresent _ ->
              Some (Presence s)
          | Reither _, Rabsent ->
              Some (Missing (Second, s) : private_variant_mismatch)
          | Rabsent, (Reither _ | Rabsent) ->
              loop tl1 tl2 pairs
          | Rabsent, Rpresent _ ->
              Some (Missing (First, s) : private_variant_mismatch)
        end
    in
    loop [] [] pairs

let private_object env fields1 fields2 =
  let pairs, _miss1, miss2 = Ctype.associate_fields fields1 fields2 in
  let err =
    match miss2 with
    | [] -> None
    | (f, _, _) :: _ -> Some (Missing f)
  in
  if err <> None then err else
  let tl1, tl2 =
    List.split (List.map (fun (_,_,t1,_,t2) -> t1, t2) pairs)
  in
  begin
    match Ctype.equal env false tl1 tl2 with
    | exception Ctype.Equality err -> Some (Types err)
    | () -> None
  end

let type_manifest env ty1 ty2 priv2 kind2 =
  let ty1' = Ctype.expand_head env ty1 and ty2' = Ctype.expand_head env ty2 in
  match get_desc ty1', get_desc ty2' with
  | Tvariant row1, Tvariant row2
    when is_absrow env (row_more row2) -> begin
      assert (Ctype.is_equal env false [ty1] [row_more row2]);
      match private_variant env row1 row2 with
      | None -> None
      | Some err -> Some (Private_variant(ty1, ty2, err))
    end
  | Tobject (fi1, _), Tobject (fi2, _)
    when is_absrow env (snd (Ctype.flatten_fields fi2)) -> begin
      let (fields2,rest2) = Ctype.flatten_fields fi2 in
      let (fields1,_) = Ctype.flatten_fields fi1 in
      assert (Ctype.is_equal env false [ty1] [rest2]);
      match private_object env fields1 fields2 with
      | None -> None
      | Some err -> Some (Private_object(ty1, ty2, err))
    end
  | _ -> begin
      let is_private_abbrev_2 =
        match priv2, kind2 with
        | Private, Type_abstract _ -> begin
            (* Same checks as the [when] guards from above, inverted *)
            match get_desc ty2' with
            | Tvariant row ->
                not (is_absrow env (row_more row))
            | Tobject (fi, _) ->
                not (is_absrow env (snd (Ctype.flatten_fields fi)))
            | _ -> true
          end
        | _, _ -> false
      in
      match
        if is_private_abbrev_2 then
          Ctype.equal_private env ty1 ty2
        else
          Ctype.equal env false [ty1] [ty2]
      with
      | exception Ctype.Equality err -> Some (Manifest err)
      | () -> None
    end

(* Note [Contravariance of type parameter jkinds]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

   The goal of this function is to check whether every possible instantiation of
   decl2 is also a valid instantiation of decl1. Ideally, we would just make
   that check directly, by taking the type parameters of decl2, instantiating
   them with fresh constants (throughout the manifest/kind of decl2), and then
   unifying decl2 with an instance'd decl1. The problem with this approach is
   that it is not upstream-compatible: upstream requires that the constraints of
   decl1 and decl2 match exactly, even though this is more than is necessary for
   soundness.

   On the other hand, we really want to support contravariance of jkinds in type
   parameters, to allow something like this:

   {[
     module F (X : sig type ('a : value) t ... end) = ...
     module Array = struct type ('a : any) t ... end
     module M = F(Array)
   ]}

   This is perfectly safe -- [F] will use [X.t] only with [value]s, which is
   fine because [X.t] works with [any] type -- but requires contravariance.

   So this is our approach:

   1. Check the type parameters for equality (allowing renaming), but skipping
   any jkind checks. We must allow renaming because the decls will bind separate
   variables, and we skip the jkind checks precisely because we don't wish to
   require the jkinds be equal.

   2. Copy the two declarations. This allows us to unify parts of the copies
   without affecting the originals. We use [generic_instance_declaration]
   instead of [instance_declaration] because generic variables are not treated
   as weakly polymorphic by the pretty printer. That's the only reason to be
   generic here: levels simply don't matter in this bit.

   3. Rigidify the type parameters of decl2. We want to make sure any possible
   instantiation of decl2 is a legal instantiation of decl1, so if unification
   affects the type parameters of decl2, that's an error. (Alternative: we could
   reify instead of rigidify. But rigidify seems simpler, given that it does not
   need to extend the env.)

   (Perhaps surprisingly, rigidify does not actually make things rigid. Instead,
   it remembers the variables free in a type and then can check after a
   unification to see whether any of them changed. This check is Step 6 in this
   Note.)

   4. Unify the type parameters of decl1 and decl2. This unification can fail
   only by a jkind problem: anything else would have been caught by the equality
   check in Step 1. An outright jkind problem will raise [Unify], and this gets
   reported to the user. To format the error message well, we can safely search
   only for a [Bad_jkind] event; it has to be there somewhere. There also might
   be a jkind mismatch which causes the jkind of a variable in decl2 to be
   lowered; this gets caught by the call to [all_distinct_vars_with_original_jkinds]
   in Step 6.

   5. Check the type definitions. This includes doing all the checks on both the
   manifest and the kind. These checks use Ctype.equal. Importantly, this happens
   *after* unifying the type parameters, allowing an example like

   {[
     module M : sig
       type ('a : value) t = 'a
     end = struct
       type ('a : any) t = 'a
     end
   ]}

   A naive check that the jkind of the structure's [t] is less than that of the
   sig's [t] would fail: the structure's [t] has jkind [any] while the sig has
   jkind [value]. But it's actually all OK: because we have unified the parameters,
   the jkind of the struct will be [value], and then we'll check that [value]
   is a subjkind of [value], and the definition will be accepted.

   One worry might be about existential variables. Might they get unified? No.
   These, by definition, do not appear in the type parameters. And because all
   checks on the type definition bodies are done with [Ctype.equal], we know the
   existentials will remain untouched.

   6. Call [all_distinct_vars_with_original_jkinds]. This is the counterpart to
   Step 3 that checks that none of the type variables in decl2 needed to have
   their jkinds changed during unification.
   *)

(* A type declarations [td1] is consistent with the type declaration [td2] if
   there is a context E such E |- td1 <: td2 for the ordinary subtyping. For
   types, this is the case as soon as the two type declarations share the same
   arity and the privacy of [td1] is less than the privacy of [td2] (consider a
   context E where all type constructors are equal). *)
let type_declarations_consistency env decl1 decl2 =
  if decl1.type_arity <> decl2.type_arity then Some Arity
  else match privacy_mismatch env decl1 decl2 with
    | Some err -> Some (Privacy err)
    | None -> None

(* See Note [Contravariance of type parameter jkinds]. *)
let type_declarations ?(equality = false) ~loc env ~mark name
      decl1 path decl2 =
  Builtin_attributes.check_alerts_inclusion
    ~def:decl1.type_loc
    ~use:decl2.type_loc
    loc
    decl1.type_attributes decl2.type_attributes
    name;
  let err = type_declarations_consistency env decl1 decl2 in
  if err <> None then err else
  (* Step 1 from the Note *)
  let err =
    match Ctype.equal ~do_jkind_check:false env true
            decl1.type_params decl2.type_params with
    | exception Ctype.Equality err -> Some (Constraint err)
    | () -> None
  in
  if err <> None then err else
  (* Step 2 from the Note *)
  let decl1 = Ctype.generic_instance_declaration decl1 in
  let decl2 = Ctype.generic_instance_declaration decl2 in
  (* Step 3 from the Note *)
  let rigidity_info = Ctype.Rigidify.rigidify_list decl2.type_params in
  (* Step 4 from the Note *)
  let err =
    match
      List.iter2 (Ctype.unify env) decl1.type_params decl2.type_params
    with
      | exception Ctype.Unify err ->
        let get_jkind_violation = function
          | Errortrace.Bad_jkind (ty, v) -> Some (Parameter_jkind (ty, v))
          | _ -> None
        in
        begin match List.find_map get_jkind_violation err.trace with
        | Some _ as err -> err
        | None -> Misc.fatal_errorf_doc
                    "Unification in type_declarations failed, \
                     but not with Bad_jkind:@;<1 2>%t"
                    (fun ppf ->
                       Errortrace_report.unification ppf env err
                         (Fmt.doc_printf "The type")
                         (Fmt.doc_printf "does not unify with the type"))
        end
      | () -> None
  in
  if err <> None then err else
  let err = match (decl1.type_manifest, decl2.type_manifest) with
      (_, None) -> None
    | (Some ty1, Some ty2) ->
         type_manifest env ty1 ty2 decl2.type_private decl2.type_kind
    | (None, Some ty2) ->
        let ty1 =
          Btype.newgenty (Tconstr(path, decl2.type_params, ref Mnil))
        in
        match Ctype.equal env false [ty1] [ty2] with
        | exception Ctype.Equality err -> Some (Manifest err)
        | () -> None
  in
  if err <> None then err else
  let mark_and_compare_records record_form labels1 rep1 labels2 rep2 =
    if mark then begin
      let mark usage lbls =
        List.iter (fun lbl -> Env.mark_label_used usage lbl.Types.ld_uid) lbls
      in
      let usage : Env.label_usage =
        if decl2.type_private = Public then Env.Exported
        else Env.Exported_private
      in
      mark usage labels1;
      if equality then mark Env.Exported labels2
    end;
    Record_diffing.compare_with_representation ~loc record_form env
      decl1.type_params decl2.type_params
      labels1 labels2
      rep1 rep2
  in
  let err = match (decl1.type_kind, decl2.type_kind) with
      (_, Type_abstract _) ->
        (* No need to check jkinds if decl2 has a manifest; we've already
           checked for type equality, above. Oddly, this is not just an
           optimization; unconditionally checking jkinds causes a failure
           around recursive modules (test case: shapes/recmodules.ml).
           Richard spent several hours trying to understand what was going
           on there (after the substitution in [Typemod.check_recmodule_inclusion],
           there was a type_declaration whose [type_jkind] didn't match its
           [type_manifest]), but just skipping this check when there is a
           manifest fixes the problem. *)
        if Option.is_none decl2.type_manifest then
          (* Note that [decl2.type_jkind] is an upper bound *)
          match Ctype.check_decl_jkind env decl1 decl2.type_jkind with
           | Ok _ -> None
           | Error v -> Some (Jkind v)
        else None
    | (Type_variant (cstrs1, rep1, umc1), Type_variant (cstrs2, rep2, umc2)) -> begin
        if mark then begin
          let mark usage cstrs =
            List.iter (fun cstr ->
              Env.mark_constructor_used usage cstr.Types.cd_uid
            ) cstrs
          in
          let usage : Env.constructor_usage =
            if decl2.type_private = Public then Env.Exported
            else Env.Exported_private
          in
          mark usage cstrs1;
          if equality then mark Env.Exported cstrs2
        end;
        Misc.Stdlib.Option.first_some
          (Variant_diffing.compare_with_representation ~loc env
              decl1.type_params
              decl2.type_params
              cstrs1
              cstrs2
              rep1
              rep2)
          (fun () -> compare_unsafe_mode_crossing ~env umc1 umc2)
      end
    | (Type_record(labels1,rep1,umc1), Type_record(labels2,rep2,umc2)) -> begin
        Misc.Stdlib.Option.first_some
          (mark_and_compare_records Legacy labels1 rep1 labels2 rep2)
          (fun () -> compare_unsafe_mode_crossing ~env umc1 umc2)
      end
    | (Type_record_unboxed_product(labels1,rep1,umc1),
       Type_record_unboxed_product(labels2,rep2,umc2)) -> begin
        Misc.Stdlib.Option.first_some
          (mark_and_compare_records Unboxed_product labels1 rep1 labels2 rep2)
          (fun () -> compare_unsafe_mode_crossing ~env umc1 umc2)
      end
    | (Type_open, Type_open) -> None
    | (_, _) -> Some (Kind (of_kind decl1.type_kind, of_kind decl2.type_kind))
  in
  if err <> None then err else
  (* Step 6 from the Note *)
  match Ctype.Rigidify.all_distinct_vars_with_original_jkinds env rigidity_info with
  | Unification_failure { name; ty }
    (* This should be caught by the call to Ctype.equal above *)
    -> Misc.fatal_errorf_doc
         "Unification failure in type inclusion rigidity check:@;\
          %s unified with %a."
         (match name with None -> "_" | Some n -> "'" ^ n)
         Printtyp.type_expr ty
  | Jkind_mismatch { original_jkind; inferred_jkind; ty } ->
     let context = Ctype.mk_jkind_context_always_principal env in
     Some (Parameter_jkind
             (ty, Jkind.Violation.of_ ~context env
                    (Not_a_subjkind (Jkind.disallow_right original_jkind,
                                     Jkind.disallow_left inferred_jkind,
                                     []))))
  | All_good ->
  let no_manifest = decl2.type_manifest = None in
  let abstr = Btype.type_kind_is_abstract decl2 && no_manifest in
  (* We need to check coherence of internal and exported variance  either
     * when the export type is abstract, as there is no manifest to get
       the minimal variance from
     * when the export type is private, as the private manifest may be
       result of expansions within Ctype.equal_private, forgetting
       an explicit variance annotation in the internal type
     * when the internal type is private, but this is already included
       in the above two cases (a private type can only be exported as
       abstract or private)
     * when the internal type is open, as we do not allow changing the
       variance in that case
     * when the export type has no manifest, as its contractiveness
       annotations must be checked against the internal type *)
  let abstr' = abstr || decl2.type_private = Private in
  let need_variance =
    abstr' || no_manifest
    || decl1.type_private = Private || decl1.type_kind = Type_open
  in
  if not need_variance then None else
  let opn = decl2.type_kind = Type_open && no_manifest in
  let constrained ty = not (Btype.is_Tvar ty) in
  if List.for_all2
      (fun ty (v1,v2) ->
        let open Variance in
        let imp a b = not a || b in
        let (co1,cn1) = get_upper v1 and (co2,cn2) = get_upper v2 in
        let mnc1 = mem May_noncontractive v1 in
        let mnc2 = mem May_noncontractive v2 in
        (if abstr' then (imp co1 co2 && imp cn1 cn2 && imp mnc1 mnc2)
         else if opn || constrained ty then
           (co1 = co2 && cn1 = cn2 && mnc1 = mnc2)
         else if no_manifest then imp mnc1 mnc2
         else true) &&
        let (p1,n1,j1) = get_lower v1 and (p2,n2,j2) = get_lower v2 in
        (* Only check the lower bound for abstract types.
           For private types, the lower bound can be inferred, and
           the internal one may be wrong in the result of functors. *)
        imp abstr (imp p2 p1 && imp n2 n1 && imp j2 j1))
      decl2.type_params (List.combine decl1.type_variance decl2.type_variance)
  then None else Some Variance

(* Inclusion between extension constructors *)

let extension_constructors ~loc env ~mark id ext1 ext2 =
  if mark then begin
    let usage : Env.constructor_usage =
      if ext2.ext_private = Public then Env.Exported
      else Env.Exported_private
    in
    Env.mark_extension_used usage ext1.ext_uid
  end;
  let ty1 =
    Btype.newgenty (Tconstr(ext1.ext_type_path, ext1.ext_type_params, ref Mnil))
  in
  let ty2 =
    Btype.newgenty (Tconstr(ext2.ext_type_path, ext2.ext_type_params, ref Mnil))
  in
  let tl1 = ty1 :: ext1.ext_type_params in
  let tl2 = ty2 :: ext2.ext_type_params in
  match Ctype.equal env true tl1 tl2 with
  | exception Ctype.Equality err ->
      Some (Constructor_mismatch (id, ext1, ext2, Type err))
  | () ->
    let r =
      Variant_diffing.compare_constructors ~loc env
        ext1.ext_type_params ext2.ext_type_params
        ext1.ext_ret_type ext2.ext_ret_type
        ext1.ext_args ext2.ext_args
        (Some ext1.ext_shape) (Some ext2.ext_shape)
    in
    match r with
    | Some r -> Some (Constructor_mismatch (id, ext1, ext2, r))
    | None ->
      match ext1.ext_private, ext2.ext_private with
      | Private, Public -> Some Constructor_privacy
      | _, _ -> None

(* Inclusion between laws

   The function [law_declarations] performs the following inclusion check for
   laws: Laws must have the same number of parameters ([law_arity]). The
   parameters must have the same types ([law_parameter_types]) up to a
   consistent renaming of the type variables. The number of clauses must be the
   same, and the clauses must be the same ([law_clauses]) up to alpha renaming
   of the bound variables, and up to module-alias equivalence of the paths. *)

let law_arity (decl_impl : Types.law_declaration)
      (decl_intf : Types.law_declaration) =
  let n_impl = List.length decl_impl.law_params
  and n_intf = List.length decl_intf.law_params in
  if n_impl = n_intf then None
  else Some (Law_arity { impl = n_impl; intf = n_intf })

let law_parameter_types env (decl_impl : Types.law_declaration)
      (decl_intf : Types.law_declaration) =
  let types (decl : Types.law_declaration) = List.map snd decl.law_params in
  (* The parameter types are compared with one renaming of the type variables
     for all of them. To blame a parameter even when each type matches on its
     own but the type variables are shared differently, e.g.,
     [(x : 'a) (y : 'a)] and [(x : 'a) (y : 'b)], we compare longer and longer
     prefixes of the parameters and blame the last parameter of the first
     prefix that fails. *)
  let rec first_mismatch tys_impl tys_intf = function
    | [] ->
        Misc.fatal_error
          "Includecore.law_parameter_types: all prefixes of the parameters \
           match, but not all of them"
    | ((x, ty_impl), (_, ty_intf)) :: params ->
        let tys_impl = tys_impl @ [ty_impl] in
        let tys_intf = tys_intf @ [ty_intf] in
        match Ctype.equal env true tys_impl tys_intf with
        | () -> first_mismatch tys_impl tys_intf params
        | exception Ctype.Equality error ->
            Law_parameter_types { parameter = Ident.name x; error }
  in
  match Ctype.equal env true (types decl_impl) (types decl_intf) with
  | () -> None
  | exception Ctype.Equality _ ->
      Some
        (first_mismatch [] []
           (List.combine decl_impl.law_params decl_intf.law_params))

(* [law_module_path] improves the error message when [law_clauses] fails.
   It detects one common cause of a mismatch at the moment. Consider

   {[
     module M = struct
       let f x = x
       module N = struct law_? l (x : int) : f x = x end
     end
     module type S = sig
       val f : int -> int
       module N : sig law_? l (x : int) : f x = x end
     end
     module M' : S = M
   ]}

   This example fails type checking. The type of the module expression [M] is
   the strengthened signature

   {[
     sig
       val f : 'a -> 'a
       module N = M.N
     end
   ]}

   To compare the two [N], module inclusion expands the alias [M.N]. The
   expansion replaces the idents of the components of [M] by paths through [M]
   (see [Env.prefix_idents]). Thus, the law of [M.N] is [M.f x = x]. The law
   of [N] in [S] is [f x = x], where [f] is the ident of [val f] in [S].
   Module inclusion maps this ident to the ident of [val f] in [M]. It
   does not map the ident to the path [M.f]. Thus, [law_clauses] rejects
   the two laws. In contrast, the following is accepted

   {[
     module type S' = sig
       val f : int -> int
       module N : sig law_? l (x : int) : M.f x = x end
     end
     module M' : S' = M
   ]}

   because the law of [N] in [S'] refers to [f] through the path [M.f],
   which is the path in the law of [M.N].

   In situations such as the above, [law_module_path] returns
   [Law_module_path { path; name }] for the first path [path] of the
   implementation clause that ends in a name [name] to which the interface
   clause refers by an ident. *)
let law_module_path (clause_impl : Spec.expression)
      (clause_intf : Spec.expression) =
  let names =
    List.filter_map
      (fun ((ns : Spec.namespace), (path : Path.t)) ->
         match ns, path with
         | Value, Pident id -> Some (ns, Ident.name id)
         | Value, (Pdot _ | Papply _ | Pextra_ty _) -> None)
      (Spec.paths clause_intf)
  in
  List.find_map
    (fun (ns, (path : Path.t)) ->
       match path with
       | Pdot (_, name) when List.mem (ns, name) names ->
           Some (Law_module_path { path; name })
       | Pdot _ | Pident _ | Papply _ | Pextra_ty _ -> None)
    (Spec.paths clause_impl)

(* CR sspies: Strengthening a signature with a path [M] gives its type [t]
   the manifest [M.t], but records nothing about its value [f]. Thus, the
   comparison cannot relate the ident [f] to the path [M.f] (see
   [law_module_path]). A follow-up PR should record that [f] is [M.f] in the
   same way and compare the clauses up to these equations. *)
let law_clauses env (decl_impl : Types.law_declaration)
      (decl_intf : Types.law_declaration) =
  let same_path (ns : Spec.namespace) p1 p2 =
    let normalize =
      match ns with
      | Value -> Env.normalize_value_path None env
    in
    Path.same p1 p2 || Path.same (normalize p1) (normalize p2)
  in
  let vars =
    List.map2 (fun (x_impl, _) (x_intf, _) -> (x_impl, x_intf))
      decl_impl.law_params decl_intf.law_params
  in
  let compare_clauses impl intf =
    if Spec.alpha_equal ~same_path ~vars impl intf then None
    else
      Some (Option.value (law_module_path impl intf)
              ~default:(Law_clauses { impl; intf }))
  in
  let assumptions_impl = decl_impl.law_assumptions
  and assumptions_intf = decl_intf.law_assumptions in
  let n_impl = List.length assumptions_impl
  and n_intf = List.length assumptions_intf in
  if n_impl <> n_intf then
    Some (Law_assumption_count { impl = n_impl; intf = n_intf })
  else
    let rec first_mismatch = function
      | (assumption_impl, assumption_intf) :: assumptions ->
          begin match compare_clauses assumption_impl assumption_intf with
          | None -> first_mismatch assumptions
          | Some _ as mismatch -> mismatch
          end
      | [] ->
          compare_clauses decl_impl.law_conclusion decl_intf.law_conclusion
    in
    first_mismatch (List.combine assumptions_impl assumptions_intf)

let law_declarations ~loc env name (decl_impl : Types.law_declaration)
      (decl_intf : Types.law_declaration) =
  Builtin_attributes.check_alerts_inclusion
    ~def:decl_impl.law_loc
    ~use:decl_intf.law_loc
    loc
    decl_impl.law_attributes decl_intf.law_attributes
    name;
  let[@inline always] if_none f = function None -> f () | Some x -> Some x in
  law_arity decl_impl decl_intf
  |> if_none (fun () -> law_parameter_types env decl_impl decl_intf)
  |> if_none (fun () -> law_clauses env decl_impl decl_intf)

(* Inclusion between jkind declarations *)
let jkind_declarations ~loc env name
      (decl1 : Types.jkind_declaration) (decl2 : Types.jkind_declaration) =
  Builtin_attributes.check_alerts_inclusion
    ~def:decl1.jkind_loc
    ~use:decl2.jkind_loc
    loc
    decl1.jkind_attributes decl2.jkind_attributes
    name;
  match decl1.jkind_manifest, decl2.jkind_manifest with
  | _, None -> None
  | None, Some _ -> Some Manifest_missing
  | Some k1, Some k2 ->
    match Jkind.Const.equal env k1 k2 with
    | Ok () -> None
    | Error _ -> Some Manifest_mismatch
