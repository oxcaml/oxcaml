(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2021 OCamlPro SAS                                    *)
(*   Copyright 2014--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

module K = Flambda_kind
module MTC = More_type_creators
module TG = Type_grammar

type t =
  { defined_symbols_without_equations : Symbol.t list;
    code_age_relation : Code_age_relation.t;
    names_to_types : (Type_grammar.t * Binding_time.With_name_mode.t) Name.Map.t
  }

let create defined_symbols_without_equations code_age_relation names_to_types =
  { defined_symbols_without_equations; code_age_relation; names_to_types }

let defined_symbols_without_equations t = t.defined_symbols_without_equations

let code_age_relation t = t.code_age_relation

let names_to_types t = t.names_to_types

let [@ocamlformat "disable"] print ppf
    { defined_symbols_without_equations; code_age_relation; names_to_types } =
  Format.fprintf ppf
    "@[<hov 1>(\
        @[<hov 1>(defined_symbols_without_equations@ (%a))@]@ \
        @[<hov 1>(code_age_relation@ %a)@]@ \
        @[<hov 1>(type_equations@ %a)@]@ \
        )@]"
    (Format.pp_print_list ~pp_sep:Format.pp_print_space Symbol.print) defined_symbols_without_equations
    Code_age_relation.print code_age_relation
    (Name.Map.print (fun ppf (ty, _bt_and_mode) -> TG.print ppf ty))
    names_to_types

let predefined_exceptions symbols : t =
  let defined_symbols_without_equations = Symbol.Set.elements symbols in
  { defined_symbols_without_equations;
    code_age_relation = Code_age_relation.empty;
    names_to_types = Name.Map.empty
  }

let create_from_closure_conversion_approx ~machine_width
    (symbols : _ Value_approximation.t Symbol.Map.t) : t =
  let code_age_relation = Code_age_relation.empty in
  let defined_symbols_without_equations, names_to_types =
    Symbol.Map.fold
      (fun sym (approx : _ Value_approximation.t)
           (defined_symbols_without_equations, cached) ->
        (* Don't add useless equations *)
        match approx with
        | Unknown _ -> sym :: defined_symbols_without_equations, cached
        | Value_const _ | Value_symbol _ | Block_approximation _
        | Closure_approximation _ ->
          ( defined_symbols_without_equations,
            Name.Map.add (Name.symbol sym)
              ( MTC.from_closure_conversion_approx ~machine_width approx,
                Binding_time.With_name_mode.symbols )
              cached ))
      symbols ([], Name.Map.empty)
  in
  { defined_symbols_without_equations; code_age_relation; names_to_types }

let free_function_slots_and_value_slots
    { names_to_types;
      defined_symbols_without_equations = _;
      code_age_relation = _
    } =
  Name.Map.fold
    (fun _name (ty, _binding_time) free_names ->
      let free_names_of_ty = Type_grammar.free_names ty in
      Name_occurrences.union free_names
        (Name_occurrences.restrict_to_value_slots_and_function_slots
           free_names_of_ty))
    names_to_types Name_occurrences.empty

let ids_for_export
    { defined_symbols_without_equations; code_age_relation; names_to_types } =
  Ids_for_export.union
    (Ids_for_export.create
       ~symbols:(Symbol.Set.of_list defined_symbols_without_equations)
       ~code_ids:(Code_age_relation.all_code_ids_for_export code_age_relation)
       ())
    (Ids_for_export.ids_for_export_name_map
       (fun (typ, _binding_time_and_mode) -> Type_grammar.ids_for_export typ)
       names_to_types)

let apply_renaming
    ({ defined_symbols_without_equations; code_age_relation; names_to_types } as
     t) renaming =
  let defined_symbols_without_equations' =
    Misc.Stdlib.List.map_sharing
      (Renaming.apply_symbol renaming)
      defined_symbols_without_equations
  in
  let code_age_relation' =
    Code_age_relation.apply_renaming code_age_relation renaming
  in
  let names_to_types' =
    Renaming.apply_name_map
      (fun ((ty, binding_time_and_mode) as v) renaming ->
        let ty' = Type_grammar.apply_renaming ty renaming in
        if ty == ty' then v else ty', binding_time_and_mode)
      renaming names_to_types
  in
  if
    defined_symbols_without_equations == defined_symbols_without_equations'
    && code_age_relation == code_age_relation'
    && names_to_types == names_to_types'
  then t
  else
    { defined_symbols_without_equations = defined_symbols_without_equations';
      code_age_relation = code_age_relation';
      names_to_types = names_to_types'
    }

let merge (t1 : t) (t2 : t) : t =
  let defined_symbols_without_equations =
    t1.defined_symbols_without_equations @ t2.defined_symbols_without_equations
  in
  let code_age_relation =
    Code_age_relation.union t1.code_age_relation t2.code_age_relation
  in
  let names_to_types =
    Name.Map.disjoint_union t1.names_to_types t2.names_to_types
  in
  { defined_symbols_without_equations; code_age_relation; names_to_types }

let extract_symbol_approx env symbol find_code =
  let rec type_to_approx (ty : Type_grammar.t) : _ Value_approximation.t =
    let module VA = Value_approximation in
    match ty with
    | Value descr -> (
      let value_unknown = VA.Unknown K.value in
      match Type_descr.descr descr with
      | Unknown | Bottom -> value_unknown
      | Ok (Equals simple) ->
        Simple.pattern_match' simple
          ~const:(fun const -> VA.Value_const const)
          ~var:(fun _ ~coercion:_ -> value_unknown)
          ~symbol:(fun symbol ~coercion:_ -> VA.Value_symbol symbol)
      | Ok (No_alias { is_null = Maybe_null _; _ })
      | Ok (No_alias { non_null = Unknown | Bottom; _ }) ->
        value_unknown
      | Ok (No_alias { is_null = Not_null; non_null = Ok head }) -> (
        match head with
        | Mutable_block _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _
        | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
        | Boxed_mask _ | Boxed_nativeint _ | String _ | Array _ ->
          value_unknown
        | Closures { by_function_slot; alloc_mode = _ } -> (
          let approx_of_closures_entry ~exact function_slot closures_entry :
              _ Value_approximation.t =
            match
              TG.Closures_entry.find_function_type closures_entry ~exact
                function_slot
            with
            | Bottom | Unknown -> value_unknown
            | Ok function_type ->
              let code_id = TG.Function_type.code_id function_type in
              let code_or_meta = find_code code_id in
              Closure_approximation
                { code_id; function_slot; code = code_or_meta; symbol = None }
          in
          match TG.Row_like_for_closures.get_single_tag by_function_slot with
          | No_singleton -> value_unknown
          | Exact_closure (function_slot, closures_entry) ->
            approx_of_closures_entry ~exact:true function_slot closures_entry
          | Incomplete_closure (function_slot, closures_entry) ->
            approx_of_closures_entry ~exact:false function_slot closures_entry)
        | Variant
            { immediates = _;
              blocks = Unknown;
              extensions = _;
              is_unique = _;
              is_int = _;
              get_tag = _
            }
        | Variant
            { immediates = Unknown;
              blocks = _;
              extensions = _;
              is_unique = _;
              is_int = _;
              get_tag = _
            } ->
          value_unknown
        | Variant
            { immediates = Known imms;
              blocks = Known blocks;
              extensions = _;
              is_unique = _;
              is_int = _;
              get_tag = _
            } ->
          if TG.is_obviously_bottom imms
          then
            match TG.Row_like_for_blocks.get_singleton blocks with
            | None -> value_unknown
            | Some (tag, Scannable shape, _size, fields, alloc_mode) ->
              let tag =
                match Tag.Scannable.of_tag tag with
                | Some tag -> tag
                | None ->
                  Misc.fatal_errorf
                    "For symbol %a, the tag %a is non-scannable yet the block \
                     shape appears to be scannable"
                    Symbol.print symbol Tag.print tag
              in
              let fields =
                List.map type_to_approx
                  (TG.Product.Int_indexed.components fields)
              in
              Block_approximation (tag, shape, Array.of_list fields, alloc_mode)
            | Some (_, Float_record, _, _, _) -> value_unknown
          else if TG.Row_like_for_blocks.is_bottom blocks
          then
            match TG.must_be_singleton imms with
            | None -> value_unknown
            | Some const -> (
              match Reg_width_const.is_naked_immediate const with
              | Some naked_imm ->
                VA.Value_const (Reg_width_const.tagged_immediate naked_imm)
              | None ->
                Misc.fatal_errorf
                  "Kind of constant %a arising from type %a is %a but expected \
                   Naked_immediate, env:@ %a"
                  Reg_width_const.print const TG.print ty K.print
                  (Reg_width_const.kind const)
                  print env)
          else value_unknown))
    | Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
    | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_vec128 _
    | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ | Naked_nativeint _ ->
      Unknown (TG.kind ty)
    | Rec_info _ | Region _ -> assert false
  in
  match Name.Map.find_or_null (Name.symbol symbol) env.names_to_types with
  | This (symbol_ty, _binding_time_and_mode) -> type_to_approx symbol_ty
  | Null ->
    if List.mem symbol env.defined_symbols_without_equations
    then Value_approximation.Unknown K.value
    else Misc.fatal_errorf "Undefined symbol %a" Symbol.print symbol

exception Binding_time_resolver_failure

let binding_time_resolver resolver name =
  match resolver (Name.compilation_unit name) with
  | exception _ ->
    Misc.fatal_errorf
      "Exception in resolver (via [binding_time_resolver])@ Backtrace is: %s"
      (Printexc.raw_backtrace_to_string (Printexc.get_raw_backtrace ()))
  | None -> raise Binding_time_resolver_failure
  | Some t -> (
    match Name.Map.find_or_null name t.names_to_types with
    | Null ->
      Misc.fatal_errorf "Binding time resolver cannot find name %a in:@ %a"
        Name.print name print t
    | This (_, binding_time_and_mode) -> binding_time_and_mode)
