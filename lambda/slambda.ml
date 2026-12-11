(******************************************************************************
 *                                  OxCaml                                    *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

[@@@warning "+missing-record-field-pattern"]

open Lambda
module Fmt = Format_doc

let errf fmt = Misc.fatal_errorf ("slambda eval: " ^^ fmt)

type error =
  | Block_index_gap_overflow_possible
  | No_static_data of Compilation_unit.t
  | Unsupported_vector_in_product_array
  | Unsupported_void_in_array
  | Mixed_product_array of
      { elt_layout : Lambda.layout;
        non_scannable : Lambda.layout
      }

exception Error of Location.t * error

let raise_error ~loc e =
  raise (Error (Debuginfo.Scoped_location.to_location loc, e))
(* Check that expansion left no unresolved layouts or templates. *)

exception Found_a_splice

let rec assert_mixed_block_element_contains_no_splices : type a.
    a Lambda.mixed_block_element -> unit = function
  | Splice_variable _ -> raise Found_a_splice
  | Value vk -> assert_value_kind_contains_no_splices vk
  | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
  | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate | Void ->
    ()
  | Product elements ->
    Array.iter assert_mixed_block_element_contains_no_splices elements

and assert_mixed_block_shape_contains_no_splices shape =
  Array.iter assert_mixed_block_element_contains_no_splices shape

and assert_layout_contains_no_splices : Lambda.layout -> unit = function
  | Psplicevar _ -> raise Found_a_splice
  | Ptop | Pbottom | Punboxed_float _ | Punboxed_or_untagged_integer _
  | Punboxed_vector _ | Punboxed_mask | Pvoid ->
    ()
  | Pvalue value_kind -> assert_value_kind_contains_no_splices value_kind
  | Punboxed_product layouts ->
    List.iter assert_layout_contains_no_splices layouts

and assert_value_kind_contains_no_splices { raw_kind; nullable = _ } =
  assert_raw_value_kind_contains_no_splices raw_kind

and assert_raw_value_kind_contains_no_splices = function
  | Pvariant { consts = _; non_consts } ->
    List.iter
      (fun (_, constructor_shape) ->
        assert_constructor_shape_contains_no_splices constructor_shape)
      non_consts
  | Parrayval array_kind -> assert_array_kind_contains_no_splices array_kind
  | Pgenval | Pintval | Pboxedfloatval _ | Pboxedintval _ | Pboxedvectorval _
  | Pboxedmaskval ->
    ()

and assert_array_kind_contains_no_splices = function
  | Ptemplatearray layout -> assert_layout_contains_no_splices layout
  | Pgenarray | Paddrarray | Pgcignorableaddrarray | Pintarray | Pfloatarray
  | Punboxedfloatarray _ | Punboxedoruntaggedintarray _ | Punboxedvectorarray _
  | Punboxedmaskarray | Pgcscannableproductarray _ | Pgcignorableproductarray _
  | Punspecializedarray ->
    ()

and assert_constructor_shape_contains_no_splices = function
  | Constructor_shape_undetermined -> ()
  | Constructor_shape_uniform value_kinds ->
    List.iter assert_value_kind_contains_no_splices value_kinds
  | Constructor_shape_mixed mixed_block_shape ->
    assert_mixed_block_shape_contains_no_splices mixed_block_shape

let assert_primitive_contains_no_splices (prim : Lambda.primitive) =
  match prim with
  | Popaque layout | Pobj_magic layout ->
    assert_layout_contains_no_splices layout
  | Pget_idx (layout, _)
  | Pset_idx (layout, _)
  | Patomic_load_idx { layout }
  | Patomic_set_idx { layout; _ }
  | Patomic_exchange_idx { layout; _ }
  | Patomic_compare_exchange_idx { layout; _ }
  | Patomic_compare_set_idx { layout; _ }
  | Pget_ptr (layout, _)
  | Pset_ptr (layout, _)
  | Pget_ext_ptr (layout, _)
  | Pset_ext_ptr (layout, _)
  | Pbox (layout, _)
  | Punbox layout ->
    assert_layout_contains_no_splices layout
  | Parray_element_size_in_bytes array_kind
  | Pmakearray (array_kind, _, _)
  | Pmakearray_dynamic (array_kind, _, _)
  | Pduparray (array_kind, _)
  | Parraylength array_kind ->
    assert_array_kind_contains_no_splices array_kind
  | Parrayrefu (array_ref_kind, _, _) | Parrayrefs (array_ref_kind, _, _) ->
    assert_array_kind_contains_no_splices
      (array_kind_of_array_ref_kind array_ref_kind)
  | Parrayblit { dst_array_set_kind = array_set_kind; _ }
  | Parraysetu (array_set_kind, _)
  | Parraysets (array_set_kind, _) ->
    assert_array_kind_contains_no_splices
      (array_kind_of_array_set_kind array_set_kind)
  | Pmake_unboxed_product layouts | Punboxed_product_field (_, layouts) ->
    List.iter assert_layout_contains_no_splices layouts
  | Pmakeblock (_, _, Shape shape, _)
  | Patomic_load_mixed_field { shape; _ }
  | Patomic_set_mixed_field { shape; _ }
  | Pduprecord
      ((Record_mixed shape | Record_inlined (_, Constructor_mixed shape, _)), _)
    ->
    assert_mixed_block_shape_contains_no_splices shape
  | Pmixedfield (_, shape, _) ->
    Array.iter assert_mixed_block_element_contains_no_splices shape
  | Psetmixedfield (_, shape, _) ->
    assert_mixed_block_shape_contains_no_splices shape
  | Pmake_idx_mixed_field (shape, _, _) ->
    assert_mixed_block_shape_contains_no_splices shape
  | Pmake_idx_array (array_kind, _, element, _) ->
    assert_array_kind_contains_no_splices array_kind;
    assert_mixed_block_element_contains_no_splices element
  | Pidx_deepen (element, _) ->
    assert_mixed_block_element_contains_no_splices element
  | _ -> ()

let assert_function_contains_no_splices { Lambda.params; return; _ } =
  List.iter
    (fun { Lambda.layout; _ } -> assert_layout_contains_no_splices layout)
    params;
  assert_layout_contains_no_splices return

let rec assert_constant_contains_no_splices = function
  | Const_block (_, fields) ->
    List.iter assert_constant_contains_no_splices fields
  | Const_mixed_block (_, shape, fields) ->
    assert_mixed_block_shape_contains_no_splices shape;
    List.iter assert_constant_contains_no_splices fields
  | Const_base _ | Const_float_array _ | Const_immstring _ | Const_float_block _
  | Const_null ->
    ()

let rec assert_no_splices (lam : Lambda.lambda) =
  (match lam with
  | Lvar _ | Lmutvar _ -> ()
  | Lconst constant -> assert_constant_contains_no_splices constant
  | Lapply { ap_result_layout; _ } ->
    assert_layout_contains_no_splices ap_result_layout
  | Lfunction func -> assert_function_contains_no_splices func
  | Llet (_, layout, _, _, _, _) -> assert_layout_contains_no_splices layout
  | Lmutlet (layout, _, _, _, _) -> assert_layout_contains_no_splices layout
  | Lletrec _ -> ()
  | Lprim (prim, _, _) -> assert_primitive_contains_no_splices prim
  | Lswitch (_, _, _, layout) -> assert_layout_contains_no_splices layout
  | Lstringswitch (_, _, _, _, layout) ->
    assert_layout_contains_no_splices layout
  | Lstaticraise _ -> ()
  | Lstaticcatch (_, (_, bindings), _, _, layout) ->
    List.iter
      (fun (_, _, layout) -> assert_layout_contains_no_splices layout)
      bindings;
    assert_layout_contains_no_splices layout
  | Ltrywith (_, _, _, _, layout) -> assert_layout_contains_no_splices layout
  | Lifthenelse (_, _, _, layout) -> assert_layout_contains_no_splices layout
  | Lsequence _ | Lwhile _ | Lfor _ | Lassign _ -> ()
  | Lsend (_, _, _, _, _, _, _, layout, _) ->
    assert_layout_contains_no_splices layout
  | Levent _ | Lifused _ -> ()
  | Lregion (_, layout) -> assert_layout_contains_no_splices layout
  | Lexclave _ -> ()
  | Lkindtemplate _ | Lkindinstantiate _ | Ltemplate _ | Linstantiate _ ->
    Lambda.fatal_error_invalid_constructor lam);
  Lambda.iter_head_constructor assert_no_splices lam

module Or_missing = struct
  type 'a t =
    | Present of 'a
    | Missing
end

module Template_id = struct
  (* The owner+stamp combination is globally unique (at least within one linked
     unit). This fact is used to guarantee that the symbol names are unique. *)
  type t =
    { owner : Compilation_unit.t option;
      stamp : int;
      name : string option
    }

  let stamp = ref 0

  let create ~owner ~name =
    let t = { owner; stamp = !stamp; name } in
    incr stamp;
    t

  let print ppf t =
    Fmt.fprintf ppf "%a/%a/%i"
      (Fmt.pp_print_option Compilation_unit.print)
      t.owner
      (Fmt.pp_print_option Fmt.pp_print_string)
      t.name t.stamp

  let equal t1 t2 =
    t1.stamp = t2.stamp && Option.equal Compilation_unit.equal t1.owner t2.owner

  let hash t =
    match t.owner with
    | Some owner -> Hashtbl.hash (Compilation_unit.hash owner, t.stamp)
    | None -> t.stamp

  module Tbl = Hashtbl.Make (struct
    type nonrec t = t

    let equal = equal

    let hash = hash
  end)
end

module rec Types : sig
  type template =
    | Kind of lkindtemplate
    | Value of lfunction
        (** The parameter and return layouts have already been evaluated. *)

  type closure =
    { clo_id : Template_id.t;
      clo_template : template;
      clo_runtime_env : (Ident.t * layout) list;
      (* This value duplicates information in [clo_env], but it defines the
         order of the closure block. *)
      clo_env : Env.t
    }

  type halves =
    { slv_comptime : value Or_missing.t;
      slv_runtime : lambda
    }

  and record =
    { id : string;
      values : value Or_missing.t array
    }

  and partial =
    { papp_template : Template_id.t;
      papp_args : value Or_missing.t list
    }

  and value =
    | Vlayout of layout
    | Vrecord of record
    | Vclosure of Template_id.t
    | Vpartial of partial

  val print_closure : Fmt.formatter -> closure -> unit

  val print_value : Fmt.formatter -> value -> unit

  val print_value_or_missing : Fmt.formatter -> value Or_missing.t -> unit
end = struct
  type template =
    | Kind of lkindtemplate
    | Value of lfunction

  type closure =
    { clo_id : Template_id.t;
      clo_template : template;
      clo_runtime_env : (Ident.t * layout) list;
      clo_env : Env.t
    }

  type halves =
    { slv_comptime : value Or_missing.t;
      slv_runtime : lambda
    }

  and record =
    { id : string;
      values : value Or_missing.t array
    }

  and partial =
    { papp_template : Template_id.t;
      papp_args : value Or_missing.t list
    }

  and value =
    | Vlayout of layout
    | Vrecord of record
    | Vclosure of Template_id.t
    | Vpartial of partial

  let print_closure ppf { clo_id = _; clo_template; clo_runtime_env; clo_env } =
    let body =
      match clo_template with
      | Kind template -> Lkindtemplate template
      | Value template -> Ltemplate template
    in
    let pp_runtime_env ppf env =
      let pp_item ppf (id, layout) =
        Fmt.fprintf ppf "%a: %a"
          (Fmt.deprecated Ident.print)
          id
          (Fmt.deprecated Printlambda.layout)
          layout
      in
      Fmt.fprintf ppf "@[<hov 1>[%a]@]"
        (Fmt.pp_print_list
           ~pp_sep:(fun ppf () -> Fmt.fprintf ppf ";@ ")
           pp_item)
        env
    in
    Fmt.fprintf ppf "@[<2>(@[<hv>closure@ %a@ %a@]@ %a)@]" Env.print clo_env
      pp_runtime_env clo_runtime_env
      (Fmt.deprecated Printlambda.lambda)
      body

  let rec print_value ppf = function
    | Vlayout layout ->
      Fmt.fprintf ppf "⟪%a⟫" (Fmt.deprecated Printlambda.layout) layout
    | Vrecord { id; values } ->
      let print_fields ppf =
        Array.iter
          (fun field -> Fmt.fprintf ppf "@ %a;" print_value_or_missing field)
          values
      in
      Fmt.fprintf ppf "@[<hv 2>%s[%t@;<1 -2>]@]" id print_fields
    | Vclosure id -> Template_id.print ppf id
    | Vpartial { papp_template; papp_args } ->
      Fmt.fprintf ppf "@[<hov 2>(%a@ %a)@]" Template_id.print papp_template
        (Fmt.pp_print_list ~pp_sep:Fmt.pp_print_space print_value_or_missing)
        papp_args

  and print_value_or_missing ppf = function
    | Or_missing.Missing -> Fmt.fprintf ppf "(missing)"
    | Or_missing.Present v -> print_value ppf v
end

and Env : sig
  type t

  val empty : t

  val bind_value : t -> Ident.t -> layout -> Types.value Or_missing.t -> t

  val bind_layout : t -> Layout_ident.t -> layout -> t

  val find_value : t -> Ident.t -> Types.value Or_missing.t

  val find_layout : t -> Layout_ident.t -> layout

  (** Keep only the given idents, all of which must be bound. *)
  val restrict : t -> idents:Ident.Set.t -> sort_vars:Layout_ident.Set.t -> t

  val idents_and_layouts : t -> (Ident.t * layout) list

  (** Rename every ident to a fresh one, returning the renaming. *)
  val freshen_idents : t -> t * Ident.t Ident.Map.t

  val print : Fmt.formatter -> t -> unit
end = struct
  type t =
    { idents : (layout * Types.value Or_missing.t) Ident.Map.t;
      sort_vars : layout Layout_ident.Map.t
    }

  let empty = { idents = Ident.Map.empty; sort_vars = Layout_ident.Map.empty }

  let bind_value t id layout value =
    { t with idents = Ident.Map.add id (layout, value) t.idents }

  let bind_layout t var layout =
    { t with sort_vars = Layout_ident.Map.add var layout t.sort_vars }

  let find_value t id =
    match Ident.Map.find_opt id t.idents with
    | Some (_, value) -> value
    | None -> Or_missing.Missing

  let find_layout t var =
    match Layout_ident.Map.find_opt var t.sort_vars with
    | Some layout -> layout
    | None -> errf "no layout bound for sort variable %a" Layout_ident.print var

  let restrict t ~idents ~sort_vars =
    let idents =
      Ident.Set.fold
        (fun id restricted ->
          match Ident.Map.find_opt id t.idents with
          | Some entry -> Ident.Map.add id entry restricted
          | None -> errf "no layout bound for variable %a" Ident.print id)
        idents Ident.Map.empty
    in
    let sort_vars =
      Layout_ident.Set.fold
        (fun var restricted ->
          match Layout_ident.Map.find_opt var t.sort_vars with
          | Some layout -> Layout_ident.Map.add var layout restricted
          | None ->
            errf "no layout bound for sort variable %a" Layout_ident.print var)
        sort_vars Layout_ident.Map.empty
    in
    { idents; sort_vars }

  let idents_and_layouts t =
    Ident.Map.bindings t.idents
    |> List.map (fun (id, (layout, _)) -> id, layout)

  let freshen_idents t =
    let idents, renaming =
      Ident.Map.fold
        (fun id entry (idents, renaming) ->
          let fresh_id = Ident.rename id in
          ( Ident.Map.add fresh_id entry idents,
            Ident.Map.add id fresh_id renaming ))
        t.idents
        (Ident.Map.empty, Ident.Map.empty)
    in
    { t with idents }, renaming

  let print fmt { idents; sort_vars } =
    Fmt.fprintf fmt "@[<hv 2>{";
    Ident.Map.iter
      (fun id (_layout, value) ->
        match (value : _ Or_missing.t) with
        | Present value ->
          Fmt.fprintf fmt "@ @[<2>%a =@ %a;@]"
            (Fmt.deprecated Ident.print)
            id Types.print_value value
        | Missing -> ())
      idents;
    Layout_ident.Map.iter
      (fun id value ->
        Fmt.fprintf fmt "@ @[<2>%a =@ %a;@]"
          (Fmt.deprecated Layout_ident.print)
          id
          (Fmt.deprecated Printlambda.layout)
          value)
      sort_vars;
    Fmt.fprintf fmt "@;<1 -2>}@]";
    ()
end

module Template_store = struct
  type t = Types.closure Template_id.Tbl.t

  let empty () = Template_id.Tbl.create 10

  let add t (closure : Types.closure) =
    Template_id.Tbl.add t closure.clo_id closure

  let find_template t id = Template_id.Tbl.find_opt t id

  let print ppf t =
    if Template_id.Tbl.length t = 0
    then ()
    else begin
      Template_id.Tbl.iter
        (fun id closure ->
          Fmt.fprintf ppf "@ @[<2>(%a@ %a)@]" Template_id.print id
            Types.print_closure closure)
        t
    end
end

module Mangling : sig
  val symbol_arg_of_value : Types.value Or_missing.t -> string
end = struct
  let symbol_arg_of_value_kind_non_null = function
    | Pintval -> "immediate"
    | Pgenval | Pboxedfloatval _ | Pboxedintval _ | Pvariant _ | Parrayval _
    | Pboxedvectorval _ | Pboxedmaskval ->
      "value"

  let rec symbol_arg_of_value_kind { raw_kind; nullable } =
    let kind = symbol_arg_of_value_kind_non_null raw_kind in
    let nullable =
      match nullable with Nullable -> "_or_null" | Non_nullable -> ""
    in
    kind ^ nullable

  and symbol_arg_of_unboxed_float = function
    | Unboxed_float64 -> "float64"
    | Unboxed_float32 -> "float32"

  and symbol_arg_of_unboxed_or_untagged_integer = function
    | Unboxed_int64 -> "int64"
    | Unboxed_nativeint -> "nativeint"
    | Unboxed_int32 -> "int32"
    | Untagged_int16 -> "int16"
    | Untagged_int8 -> "int8"
    | Untagged_int -> "int"

  and symbol_arg_of_unboxed_vector = function
    | Unboxed_vec128 -> "vec128"
    | Unboxed_vec256 -> "vec256"
    | Unboxed_vec512 -> "vec512"

  and symbol_arg_of_unboxed_product layouts =
    (* CR layout poly: this should be synced up with unarize. *)
    "(" ^ String.concat "_" (List.map symbol_arg_of_layout layouts) ^ ")"

  and symbol_arg_of_layout = function
    | Pvalue vk -> symbol_arg_of_value_kind vk
    | Punboxed_float uf -> symbol_arg_of_unboxed_float uf
    | Punboxed_or_untagged_integer ui ->
      symbol_arg_of_unboxed_or_untagged_integer ui
    | Punboxed_vector uv -> symbol_arg_of_unboxed_vector uv
    | Punboxed_product layouts -> symbol_arg_of_unboxed_product layouts
    | Punboxed_mask -> "mask"
    | Pvoid -> "void"
    | Ptop | Pbottom | Psplicevar _ ->
      Misc.fatal_error "Slambda.symbol_arg_of_layout: unexpected layout"

  let rec symbol_arg_of_value (v : Types.value Or_missing.t) =
    match v with
    | Missing ->
      (* [Missing] means the value has no static part, see [make_record] for
         when we'd actually pass it as an argument. *)
      "missing"
    | Present (Vlayout l) -> symbol_arg_of_layout l
    | Present (Vrecord { id; values = _ }) -> id
    | Present (Vclosure id) -> Fmt.asprintf "%a" Template_id.print id
    | Present (Vpartial { papp_template; papp_args }) ->
      Fmt.asprintf "(%a_%s)" Template_id.print papp_template
        (String.concat "_" (List.map symbol_arg_of_value papp_args))
end

module CU_data = struct
  type t =
    { templates : Template_store.t;
      cu : Types.value Or_missing.t
    }

  type raw = t File_sections.Idx.t

  let empty () = { templates = Template_store.empty (); cu = Missing }

  let read raw ~sections = File_sections.get sections raw

  let write t ~sections = File_sections.Builder.add sections t

  let print ppf { templates; cu } =
    Fmt.fprintf ppf "@[<v 0>%a%a@]" Types.print_value_or_missing cu
      Template_store.print templates
end

(** Freshen all the idents in the given closure. This is used by instantiation
    to prevent identifiers between different instantiations or from other
    compilation units clashing with local ones. *)
let freshen_closure { Types.clo_id; clo_template; clo_runtime_env; clo_env } =
  (* This doesn't freshen the layout idents because they won't appear in the
     evaluated lambda and the closure carries its own environment so they can't
     clash with ones from outside this context. *)
  let clo_env, rename = Env.freshen_idents clo_env in
  let clo_template : Types.template =
    match clo_template with
    | Kind { ktmpl_params; ktmpl_body } ->
      Kind
        { ktmpl_params;
          ktmpl_body = Lambda.duplicate_function ~rename ktmpl_body
        }
    | Value func -> Value (Lambda.duplicate_function ~rename func)
  in
  let clo_runtime_env =
    List.map
      (fun (id, layout) -> Ident.Map.find id rename, layout)
      clo_runtime_env
  in
  { Types.clo_id; clo_template; clo_runtime_env; clo_env }

module Ctx : sig
  type t

  (** [cu_static_data] is used to look up the [CU_data.t] for a give compilation
      unit, calls to it are memoized. *)
  val create : cu_static_data:(Compilation_unit.t -> CU_data.t option) -> t

  (** Memoized fetch of the compile-time data for the given unit. *)
  val cu_static_data :
    t -> loc:scoped_location -> Compilation_unit.t -> Types.value Or_missing.t

  (** A template store, used to store the templates for the current unit. *)
  val store : t -> Template_store.t

  (** A template's closure, which is abstract because it hasn't been freshened:
      [instantiate] freshens it before evaluating it. *)
  type template

  (** Look up a template in this unit or the unit that owns it. *)
  val find_template : t -> loc:scoped_location -> Template_id.t -> template

  (** The layouts of a value template's parameters. *)
  val param_layouts : template -> layout list

  (** The function kind of a value template. *)
  val function_kind : template -> function_kind

  (** Instantiate a template. This is memoized so if this template has already
      been instantiated with these arguments it just returns the previously
      computed results, otherwise it uses [eval_apply] to evaluate the closure.
      The returned runtime half is a reference to the instantiated function. *)
  val instantiate :
    t ->
    eval_apply:(Types.closure -> Types.value Or_missing.t list -> Types.halves) ->
    template ->
    Types.value Or_missing.t list ->
    Types.halves

  (** All of the template instantiations cached by [instantiate]. These are in
      dependency order; entries earlier in the list may depend on later ones. *)
  val instantiations : t -> (Ident.t * lambda) list

  (** Makes the given string unique in the context of this [Ctx.t] by adding a
      stamp to the end. It should already be unique across [Ctx.t]s, which is
      usually achievable by including the [Compilation_unit.t]. *)
  val uniqueify : t -> string -> string
end = struct
  type t =
    { cu_static_data : Compilation_unit.t -> CU_data.t option;
      store : Template_store.t;
      instantiated_templates : Types.value Or_missing.t option Ident.Tbl.t;
      mutable instantiations : (Ident.t * lambda) list;
      uniqueify : int Misc.Stdlib.String.Tbl.t
    }

  let create ~cu_static_data =
    let cu_data_cache = Compilation_unit.Tbl.create 0 in
    { cu_static_data =
        (fun cu -> Compilation_unit.Tbl.memoize cu_data_cache cu_static_data cu);
      store = Template_store.empty ();
      instantiated_templates = Ident.Tbl.create 10;
      instantiations = [];
      uniqueify = Misc.Stdlib.String.Tbl.create 10
    }

  let get_cu_data t ~loc cu =
    match t.cu_static_data cu with
    | Some data -> data
    | None -> raise_error ~loc (No_static_data cu)

  let cu_static_data t ~loc cu = (get_cu_data t ~loc cu).cu

  let store t = t.store

  type template = Types.closure

  let find_template t ~loc (id : Template_id.t) =
    match Template_store.find_template t.store id with
    | Some closure -> closure
    | None -> (
      let cu_data = Option.map (get_cu_data t ~loc) id.owner in
      let closure =
        Option.bind cu_data (fun { CU_data.templates; _ } ->
            Template_store.find_template templates id)
      in
      match closure with
      | Some closure -> closure
      | None ->
        Misc.fatal_errorf_doc "Template not found: %a" Template_id.print id)

  let value_template ({ clo_id; clo_template; _ } : template) =
    match clo_template with
    | Value func -> func
    | Kind _ ->
      Misc.fatal_errorf_doc "Slambda: kind template %a applied to values"
        Template_id.print clo_id

  let param_layouts template =
    List.map
      (fun ({ layout; _ } : lparam) -> layout)
      (value_template template).params

  let function_kind template = (value_template template).kind

  let instantiate t ~eval_apply (closure : template) args =
    (* Freshen the closure so the idents don't overlap with existing ones, it
       evaluates a closed function so we don't need to worry about free
       variables.
       The arguments don't need freshening as they're evaluated static values
       which don't contain any idents *)
    let closure = freshen_closure closure in
    let arg_names = List.map Mangling.symbol_arg_of_value args in
    let name =
      Fmt.asprintf "%a_%a" Template_id.print closure.clo_id
        (Fmt.pp_print_list
           ~pp_sep:(fun ppf () -> Fmt.pp_print_string ppf "_")
           Fmt.pp_print_string)
        arg_names
      |> Ident.create_persistent
    in
    let slv_comptime =
      match Ident.Tbl.find_opt t.instantiated_templates name with
      | Some (Some value) -> value
      | Some None ->
        Misc.fatal_errorf "Recursive template instantiation of %a" Ident.print
          name
      | None -> begin
        (* eval_apply might recursively call this function so mark this name as
           visited before calling it. *)
        Ident.Tbl.replace t.instantiated_templates name None;
        let { Types.slv_comptime; slv_runtime } = eval_apply closure args in
        Ident.Tbl.replace t.instantiated_templates name (Some slv_comptime);
        t.instantiations <- (name, slv_runtime) :: t.instantiations;
        slv_comptime
        end
    in
    { Types.slv_comptime; slv_runtime = Lvar name }

  let instantiations t = t.instantiations

  let uniqueify t id =
    let counter = Misc.Stdlib.String.Tbl.find_opt t.uniqueify id in
    let counter = Option.value counter ~default:0 in
    Misc.Stdlib.String.Tbl.replace t.uniqueify id (counter + 1);
    Fmt.asprintf "%s/%i" id counter
end

include Types

type _ value_type =
  | Tlayout : layout value_type
  | Trecord : record value_type
  | Tclosure : Template_id.t value_type
  | Tpartial : partial value_type

let describe_value_type (type a) : a value_type -> string = function
  | Tlayout -> "layout value"
  | Trecord -> "record"
  | Tclosure -> "template"
  | Tpartial -> "partially applied template"

type value_type_packed = TP : _ value_type -> value_type_packed

let typeof = function
  | Vlayout _ -> TP Tlayout
  | Vrecord _ -> TP Trecord
  | Vclosure _ -> TP Tclosure
  | Vpartial _ -> TP Tpartial

let expect_err ~expected ~actual =
  errf "expected %s but found %s"
    (describe_value_type expected)
    (describe_value_type actual)

let expect (type a) (vty : a value_type) (v : value) : a =
  match vty, v with
  | Tlayout, Vlayout layout -> layout
  | Trecord, Vrecord record -> record
  | Tclosure, Vclosure closure -> closure
  | Tpartial, Vpartial partial -> partial
  | _, _ ->
    let (TP actual_vty) = typeof v in
    expect_err ~expected:vty ~actual:actual_vty

let expect_not_missing ~loc ~reason (a : 'a Or_missing.t) : 'a =
  let loc = Debuginfo.Scoped_location.to_location loc in
  match a with
  | Present a -> a
  | Missing ->
    errf "Expected value at %a@.to not be missing because %s"
      Location.print_loc_in_lowercase loc reason

let product_array_kind ~loc elt_layout layouts =
  let unexpected layout =
    Misc.fatal_errorf
      "Slambda.product_array_kind: unexpected layout %a in product"
      Printlambda.layout layout
  in
  (* Returns [None] if [layout] contains a non-ignorable value. *)
  let rec ignorable_kind (layout : layout) :
      ignorable_product_element_kind option =
    match layout with
    | Pvalue { raw_kind = Pintval; nullable = _ } -> Some Pint_ignorable
    | Pvalue
        { raw_kind =
            ( Pgenval | Pboxedfloatval _ | Pboxedintval _ | Pvariant _
            | Parrayval _ | Pboxedvectorval _ | Pboxedmaskval );
          nullable = _
        } ->
      None
    | Punboxed_float uf -> Some (Punboxedfloat_ignorable uf)
    | Punboxed_or_untagged_integer i -> Some (Punboxedoruntaggedint_ignorable i)
    | Punboxed_vector _ | Punboxed_mask ->
      raise_error ~loc Unsupported_vector_in_product_array
    | Pvoid -> raise_error ~loc Unsupported_void_in_array
    | Punboxed_product layouts ->
      Option.map
        (fun kinds -> Pproduct_ignorable kinds)
        (ignorable_kinds layouts)
    | Ptop | Pbottom | Psplicevar _ -> unexpected layout
  and ignorable_kinds layouts =
    let kinds = List.filter_map ignorable_kind layouts in
    if List.compare_lengths kinds layouts = 0 then Some kinds else None
  in
  let rec scannable_kind (layout : layout) : scannable_product_element_kind =
    match layout with
    | Pvalue { raw_kind = Pintval; nullable = _ } -> Pint_scannable
    | Pvalue _ -> Paddr_scannable
    | Punboxed_product layouts ->
      Pproduct_scannable (List.map scannable_kind layouts)
    | Punboxed_float _ | Punboxed_or_untagged_integer _ | Punboxed_vector _
    | Punboxed_mask ->
      (* CR layout poly: this error is duplicated; [Translprim] tries to reject
         this case, but it can't make a decision when unboxed products contain
         layout variables. We should remove the earlier check in favor of this
         one. *)
      raise_error ~loc
        (Mixed_product_array { elt_layout; non_scannable = layout })
    | Pvoid -> raise_error ~loc Unsupported_void_in_array
    | Ptop | Pbottom | Psplicevar _ -> unexpected layout
  in
  match ignorable_kinds layouts with
  | Some kinds -> Pgcignorableproductarray kinds
  | None -> Pgcscannableproductarray (List.map scannable_kind layouts)

let array_kind_of_element_layout ~loc elt_layout =
  match elt_layout with
  | Ptop -> Misc.fatal_error "Slambda.array_kind_of_element_layout: Ptop"
  | Pbottom -> Misc.fatal_error "Slambda.array_kind_of_element_layout: Pbottom"
  | Pvalue _ ->
    (* The layout arguments lambda uses to instantiate kind templates come from
       sorts, which don't carry precise value kinds. So we don't expect to see
       anything other than [Pgenval] here, and always pick the generic kind. *)
    if Config.flat_float_array then Pgenarray else Paddrarray
  | Punboxed_float bf -> Punboxedfloatarray bf
  | Punboxed_or_untagged_integer i -> Punboxedoruntaggedintarray i
  | Punboxed_vector bv -> Punboxedvectorarray bv
  | Punboxed_mask -> Punboxedmaskarray
  | Pvoid -> raise_error ~loc Unsupported_void_in_array
  | Punboxed_product layouts -> product_array_kind ~loc elt_layout layouts
  | Psplicevar _ ->
    (* The splice variable should have been evaluated away. *)
    Misc.fatal_error "Slambda.array_kind_of_element_layout: Psplicevar"

let rec eval_structured_const env old_const =
  match old_const with
  | Const_mixed_block (n, old_shape, old_consts) ->
    let new_shape =
      (* [Lconst] doesn't carry a source location, so we use [Loc_unknown].
         Plus the check here is only defensive: we don't currently support lpoly
         structured constants, and non-lpoly blocks that fail the block shape
         check are rejected earlier during typechecking. *)
      eval_mixed_block_shape env old_shape ~check_at:(Some Loc_unknown)
    in
    let new_consts =
      Misc.Stdlib.List.map_sharing (eval_structured_const env) old_consts
    in
    if new_shape == old_shape && new_consts == old_consts
    then old_const
    else Const_mixed_block (n, new_shape, new_consts)
  | Const_block (n, old_consts) ->
    let new_consts =
      Misc.Stdlib.List.map_sharing (eval_structured_const env) old_consts
    in
    if new_consts == old_consts then old_const else Const_block (n, new_consts)
  | Const_base _ | Const_float_array _ | Const_immstring _ | Const_float_block _
  | Const_null ->
    old_const

and eval_block_shape env loc old_block_shape =
  match old_block_shape with
  | All_value -> old_block_shape
  | Shape old_shape ->
    let new_shape = eval_mixed_block_shape env old_shape ~check_at:(Some loc) in
    if new_shape == old_shape then old_block_shape else Shape new_shape

and eval_record_representation env loc (old_repr : record_representation) =
  match old_repr with
  | Record_mixed old_shape ->
    let new_shape = eval_mixed_block_shape env old_shape ~check_at:(Some loc) in
    if new_shape == old_shape then old_repr else Record_mixed new_shape
  | Record_inlined (tag, Constructor_mixed old_shape, variant_repr) ->
    let new_shape = eval_mixed_block_shape env old_shape ~check_at:(Some loc) in
    if new_shape == old_shape
    then old_repr
    else Record_inlined (tag, Constructor_mixed new_shape, variant_repr)
  | Record_unboxed | Record_boxed | Record_float | Record_ufloat
  | Record_inlined
      (_, (Constructor_uniform_value | Constructor_immediate_all_void), _) ->
    old_repr

and eval_mixed_block_shape :
    'a.
    Env.t ->
    'a mixed_block_element array ->
    check_at:scoped_location option
      (* If [Some loc], perform block shape check, reporting errors at [loc].
      *) ->
    'a mixed_block_element array =
 fun env old_shape ~check_at ->
  let new_shape =
    Misc.Stdlib.Array.map_sharing (eval_mixed_block_element env) old_shape
  in
  (match check_at with
  (* Only check shapes if they changed during evaluation. Shapes that were
      already concrete were validated during typechecking. *)
  | Some loc when new_shape != old_shape ->
    Typeopt.assert_mixed_product_support_for_lambda_shape
      (Debuginfo.Scoped_location.to_location loc)
      Block new_shape
  | Some _ | None -> ());
  new_shape

and eval_mixed_block_element :
    'a. Env.t -> 'a mixed_block_element -> 'a mixed_block_element =
 fun env old_element ->
  match old_element with
  | Splice_variable var ->
    Env.find_layout env var |> mixed_block_element_of_layout
  | Product old_elements ->
    let new_elements =
      Misc.Stdlib.Array.map_sharing (eval_mixed_block_element env) old_elements
    in
    if new_elements == old_elements then old_element else Product new_elements
  | Value old_vk ->
    let new_vk = eval_value_kind env old_vk in
    if new_vk == old_vk then old_element else Value new_vk
  | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
  | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate | Void ->
    old_element

and eval_layout env old_layout =
  match old_layout with
  | Psplicevar var -> Env.find_layout env var
  | Punboxed_product old_layouts ->
    let new_layouts =
      Misc.Stdlib.List.map_sharing (eval_layout env) old_layouts
    in
    if new_layouts == old_layouts
    then old_layout
    else Punboxed_product new_layouts
  | Pvalue old_value_kind ->
    let new_value_kind = eval_value_kind env old_value_kind in
    if new_value_kind == old_value_kind
    then old_layout
    else Pvalue new_value_kind
  | Ptop | Punboxed_float _ | Punboxed_or_untagged_integer _ | Punboxed_vector _
  | Punboxed_mask | Pvoid | Pbottom ->
    old_layout

and eval_value_kind env
    ({ raw_kind = old_raw_kind; nullable } as old_value_kind) =
  let new_raw_kind = eval_raw_value_kind env old_raw_kind in
  if new_raw_kind == old_raw_kind
  then old_value_kind
  else { raw_kind = new_raw_kind; nullable }

and eval_raw_value_kind env old_value_kind =
  match old_value_kind with
  | Pvariant { consts; non_consts = old_non_consts } ->
    let new_non_consts =
      Misc.Stdlib.List.map_sharing
        (fun ((i, old_constructor_shape) as old_non_const) ->
          let new_constructor_shape =
            eval_constructor_shape env old_constructor_shape
          in
          if new_constructor_shape == old_constructor_shape
          then old_non_const
          else i, new_constructor_shape)
        old_non_consts
    in
    if new_non_consts == old_non_consts
    then old_value_kind
    else Pvariant { consts; non_consts = new_non_consts }
  | Parrayval old_kind -> (
    (* Value kinds are only hints and don't carry a source location, so we
       don't report element layouts that arrays don't support here. The array
       primitives that operate on this array report them instead. *)
    let loc = Debuginfo.Scoped_location.Loc_unknown in
    match eval_array_kind env ~loc old_kind with
    | new_kind ->
      if new_kind == old_kind then old_value_kind else Parrayval new_kind
    | exception
        Error
          ( _,
            ( Unsupported_vector_in_product_array | Unsupported_void_in_array
            | Mixed_product_array _ ) ) ->
      Pgenval)
  | Pgenval | Pintval | Pboxedfloatval _ | Pboxedintval _ | Pboxedvectorval _
  | Pboxedmaskval ->
    old_value_kind

(* Array kinds that mention layout variables are resolved to concrete array
   kinds, now that we know the element layout. *)
and eval_template_array_kind env ~loc old_layout =
  array_kind_of_element_layout ~loc (eval_layout env old_layout)

and eval_array_kind env ~loc (old_kind : array_kind) : array_kind =
  match old_kind with
  | Ptemplatearray old_layout -> eval_template_array_kind env ~loc old_layout
  | Pgenarray | Paddrarray | Pgcignorableaddrarray | Pintarray | Pfloatarray
  | Punboxedfloatarray _ | Punboxedoruntaggedintarray _ | Punboxedvectorarray _
  | Punboxedmaskarray | Pgcscannableproductarray _ | Pgcignorableproductarray _
  | Punspecializedarray ->
    old_kind

and eval_array_ref_kind env ~loc (old_kind : array_ref_kind) : array_ref_kind =
  match old_kind with
  | Ptemplatearray_ref (old_layout, mode) ->
    array_ref_kind mode (eval_template_array_kind env ~loc old_layout)
  | Pgenarray_ref _ | Paddrarray_ref | Pgcignorableaddrarray_ref | Pintarray_ref
  | Pfloatarray_ref _ | Punboxedfloatarray_ref _
  | Punboxedoruntaggedintarray_ref _ | Punboxedvectorarray_ref _
  | Punboxedmaskarray_ref | Pgcscannableproductarray_ref _
  | Pgcignorableproductarray_ref _ | Punspecializedarray_ref _ ->
    old_kind

and eval_array_set_kind env ~loc (old_kind : array_set_kind) : array_set_kind =
  match old_kind with
  | Ptemplatearray_set (old_layout, mode) ->
    array_set_kind mode (eval_template_array_kind env ~loc old_layout)
  | Pgenarray_set _ | Paddrarray_set _ | Pgcignorableaddrarray_set
  | Pintarray_set | Pfloatarray_set | Punboxedfloatarray_set _
  | Punboxedoruntaggedintarray_set _ | Punboxedvectorarray_set _
  | Punboxedmaskarray_set | Pgcscannableproductarray_set _
  | Pgcignorableproductarray_set _ | Punspecializedarray_set _ ->
    old_kind

and eval_constructor_shape env old_constructor_shape =
  match old_constructor_shape with
  | Constructor_shape_undetermined -> old_constructor_shape
  | Constructor_shape_uniform old_value_kinds ->
    let new_value_kinds =
      Misc.Stdlib.List.map_sharing (eval_value_kind env) old_value_kinds
    in
    if new_value_kinds == old_value_kinds
    then old_constructor_shape
    else Constructor_shape_uniform new_value_kinds
  | Constructor_shape_mixed old_mixed_block_shape ->
    let new_mixed_block_shape =
      eval_mixed_block_shape env old_mixed_block_shape ~check_at:None
    in
    if new_mixed_block_shape == old_mixed_block_shape
    then old_constructor_shape
    else Constructor_shape_mixed new_mixed_block_shape

let dynamic slv_runtime = { slv_comptime = Missing; slv_runtime }

(* A record with all-Missing fields carries no static information. Use [Missing]
   instead of a fresh identity so any record with this shape looks identical to
   this evaluator and therefore don't cause needless template specializations.

   We could extend this idea further and represent all records with their
   contents, this has the potential to reduce the number of instantiations,
   however we need to mangle these and the mangled names would get arbitrarily
   large, so for now this is the only optimisation we do. *)
let make_record ?name ctx fields : value Or_missing.t =
  if
    List.for_all
      (fun (field : value Or_missing.t) ->
        match field with Missing -> true | Present _ -> false)
      fields
  then Missing
  else
    let id =
      Fmt.asprintf "%a/%a"
        (Fmt.pp_print_option Compilation_unit.print)
        (Current_unit.get_cu ())
        (Fmt.pp_print_option Fmt.pp_print_string)
        name
      |> Ctx.uniqueify ctx
    in
    Present (Vrecord { id; values = Array.of_list fields })

let project_field (value : value Or_missing.t) pos : value Or_missing.t =
  match value with
  | Missing -> Missing
  | Present value -> (expect Trecord value).values.(pos)

let eval_lparam env
    ({ name; debug_uid; layout = old_layout; attributes; mode } as old_param) =
  let new_layout = eval_layout env old_layout in
  if new_layout == old_layout
  then old_param
  else { name; debug_uid; layout = new_layout; attributes; mode }

(* Evaluate static half and expand tlambda into lambda. Preserve physical
   equality of unchanged lambda: [eval] relies on this to check that evaluation
   is trivial when layout polymorphism is disabled. *)
let rec eval_lam ?name ctx env old_lambda : halves =
  match old_lambda with
  | Lvar id ->
    { slv_comptime = Env.find_value env id; slv_runtime = old_lambda }
  | Lmutvar _ -> dynamic old_lambda
  | Lconst old_const ->
    let new_const = eval_structured_const env old_const in
    dynamic (if new_const == old_const then old_lambda else Lconst new_const)
  | Lapply
      ({ ap_func = Lkindinstantiate kinst;
         ap_args = old_args;
         ap_result_layout = old_layout;
         _
       } as old_apply) ->
    (* (kindinstantiate func [k1; ...; kn]) arg1 ... argm ~>
         let { c = func_c; r = func_r } = eval_lam env func in
         let { c = inst_c; r = inst_r } = func_c [k1; ...; kn] in
         { c = Missing; r = << inst_r func_r arg1_r ... argm_r >> }

       Applying the instantiation to the environment and the arguments at once
       avoids allocating a partial application of it, which would also hide the
       instantiation from inlining in classic mode. *)
    let new_args = eval_dynamic_list_reverse ctx env old_args in
    let instantiated, runtime_env, _result_layout, _result_mode =
      eval_kindinstantiate ctx env kinst
    in
    let new_layout = eval_layout env old_layout in
    dynamic
      (Lapply
         { old_apply with
           ap_func = instantiated.slv_runtime;
           ap_args = runtime_env :: new_args;
           ap_result_layout = new_layout
         })
  | Lapply
      ({ ap_func = old_func;
         ap_args = old_args;
         ap_result_layout = old_layout;
         _
       } as old_apply) ->
    let new_args = eval_dynamic_list_reverse ctx env old_args in
    let new_func = eval_dynamic ctx env old_func in
    let new_layout = eval_layout env old_layout in
    dynamic
      (if
         new_func == old_func && new_args == old_args
         && new_layout == old_layout
       then old_lambda
       else
         Lapply
           { old_apply with
             ap_func = new_func;
             ap_args = new_args;
             ap_result_layout = new_layout
           })
  | Lfunction old_func ->
    let new_func = eval_lfunction ctx env old_func in
    dynamic (if new_func == old_func then old_lambda else Lfunction new_func)
  | Llet (kind, old_layout, id, uid, old_def, old_body) ->
    (* let id = def in body ~>
         let { c = def_c; r = def_r } = eval_lam env def in
         let { c = body_c; r = body_r } = eval_lam {env with id=def_c} body in
         { c = body_c; r = << let id = def_r in body_r >> } *)
    let new_def = eval_lam ~name:(Ident.name id) ctx env old_def in
    let new_layout = eval_layout env old_layout in
    let body_env = Env.bind_value env id new_layout new_def.slv_comptime in
    let new_body = eval_lam ?name ctx body_env old_body in
    { slv_comptime = new_body.slv_comptime;
      slv_runtime =
        (if
           new_def.slv_runtime == old_def
           && new_body.slv_runtime == old_body
           && new_layout == old_layout
         then old_lambda
         else
           Llet
             ( kind,
               new_layout,
               id,
               uid,
               new_def.slv_runtime,
               new_body.slv_runtime ))
    }
  | Lmutlet (old_layout, id, uid, old_def, old_body) ->
    (* Mutable variables have no static part. *)
    let new_layout = eval_layout env old_layout in
    let new_def = eval_dynamic ctx env old_def in
    (* Don't bind [id] in the environment as slambda should never capture a
       mutable variable and a fatal error is better than a miscompilation. *)
    let new_body = eval_lam ?name ctx env old_body in
    { slv_comptime = new_body.slv_comptime;
      slv_runtime =
        (if
           new_def == old_def
           && new_body.slv_runtime == old_body
           && new_layout == old_layout
         then old_lambda
         else Lmutlet (new_layout, id, uid, new_def, new_body.slv_runtime))
    }
  | Lletrec (old_bindings, old_body) ->
    (* Functions have no static part, so their identifiers are bound with no
       static value. *)
    let body_env =
      List.fold_left
        (fun env ({ id; _ } : rec_binding) ->
          Env.bind_value env id layout_function Missing)
        env old_bindings
    in
    let new_bindings =
      Misc.Stdlib.List.map_sharing
        (fun ({ def = old_def; _ } as old_binding) ->
          let new_def = eval_lfunction ctx body_env old_def in
          if old_def == new_def
          then old_binding
          else { old_binding with def = new_def })
        old_bindings
    in
    let new_body = eval_lam ?name ctx body_env old_body in
    { slv_comptime = new_body.slv_comptime;
      slv_runtime =
        (if new_bindings == old_bindings && new_body.slv_runtime == old_body
         then old_lambda
         else Lletrec (new_bindings, new_body.slv_runtime))
    }
  | Lprim (old_prim, old_args, loc) ->
    eval_prim ?name ctx env old_lambda old_prim old_args loc
  | Lswitch (old_arg, old_switch, loc, old_layout) ->
    (* switch is a runtime operation. *)
    let new_arg = eval_dynamic ctx env old_arg in
    let new_consts = eval_alist ctx env old_switch.sw_consts in
    let new_blocks = eval_alist ctx env old_switch.sw_blocks in
    let new_failaction =
      Misc.Stdlib.Option.map_sharing (eval_dynamic ctx env)
        old_switch.sw_failaction
    in
    let new_switch =
      if
        new_consts == old_switch.sw_consts
        && new_blocks == old_switch.sw_blocks
        && new_failaction == old_switch.sw_failaction
      then old_switch
      else
        { old_switch with
          sw_consts = new_consts;
          sw_blocks = new_blocks;
          sw_failaction = new_failaction
        }
    in
    let new_layout = eval_layout env old_layout in
    dynamic
      (if
         new_arg == old_arg && new_switch == old_switch
         && new_layout == old_layout
       then old_lambda
       else Lswitch (new_arg, new_switch, loc, new_layout))
  | Lstringswitch (old_arg, old_cases, old_default, loc, old_layout) ->
    let new_arg = eval_dynamic ctx env old_arg in
    let new_cases = eval_alist ctx env old_cases in
    let new_default =
      Misc.Stdlib.Option.map_sharing (eval_dynamic ctx env) old_default
    in
    let new_layout = eval_layout env old_layout in
    dynamic
      (if
         new_arg == old_arg && new_cases == old_cases
         && new_default == old_default && new_layout == old_layout
       then old_lambda
       else Lstringswitch (new_arg, new_cases, new_default, loc, new_layout))
  | Lstaticraise (label, old_args) ->
    let new_args = eval_dynamic_list_reverse ctx env old_args in
    dynamic
      (if new_args == old_args
       then old_lambda
       else Lstaticraise (label, new_args))
  | Lstaticcatch
      (old_body, (label, old_params), old_handler, pop_region, old_layout) ->
    let new_body = eval_dynamic ctx env old_body in
    let new_params =
      Misc.Stdlib.List.map_sharing
        (fun ((id, uid, old_layout) as old_param) ->
          let new_layout = eval_layout env old_layout in
          if new_layout == old_layout then old_param else id, uid, new_layout)
        old_params
    in
    let handler_env =
      List.fold_left
        (fun env (id, _, layout) -> Env.bind_value env id layout Missing)
        env new_params
    in
    let new_handler = eval_dynamic ctx handler_env old_handler in
    let new_layout = eval_layout env old_layout in
    dynamic
      (if
         new_body == old_body && new_handler == old_handler
         && new_params == old_params && new_layout == old_layout
       then old_lambda
       else
         Lstaticcatch
           (new_body, (label, new_params), new_handler, pop_region, new_layout))
  | Ltrywith (old_body, id, uid, old_handler, old_layout) ->
    (* Exceptions are runtime-only. *)
    let new_body = eval_dynamic ctx env old_body in
    let handler_env = Env.bind_value env id layout_exception Missing in
    let new_handler = eval_dynamic ctx handler_env old_handler in
    let new_layout = eval_layout env old_layout in
    dynamic
      (if
         new_body == old_body && new_handler == old_handler
         && new_layout == old_layout
       then old_lambda
       else Ltrywith (new_body, id, uid, new_handler, new_layout))
  | Lifthenelse (old_cond, old_ifso, old_ifnot, old_layout) ->
    let new_cond = eval_dynamic ctx env old_cond in
    let new_ifso = eval_dynamic ctx env old_ifso in
    let new_ifnot = eval_dynamic ctx env old_ifnot in
    let new_layout = eval_layout env old_layout in
    dynamic
      (if
         new_cond == old_cond && new_ifso == old_ifso && new_ifnot == old_ifnot
         && new_layout == old_layout
       then old_lambda
       else Lifthenelse (new_cond, new_ifso, new_ifnot, new_layout))
  | Lsequence (old_left, old_right) ->
    (* left; right ~>
         let { c = _; r = left_r } = eval_lam env left in
         let { c = right_c; r = right_r } = eval_lam env right in
         { c = right_c; r = << left_r; right_r >> } *)
    let new_left = eval_dynamic ctx env old_left in
    let new_right = eval_lam ?name ctx env old_right in
    { slv_comptime = new_right.slv_comptime;
      slv_runtime =
        (if new_left == old_left && new_right.slv_runtime == old_right
         then old_lambda
         else Lsequence (new_left, new_right.slv_runtime))
    }
  | Lwhile { wh_cond = old_cond; wh_body = old_body } ->
    (* This is a run-time while loop so we don't loop here, however we do still
       need to expand the body. *)
    let new_cond = eval_dynamic ctx env old_cond in
    let new_body = eval_dynamic ctx env old_body in
    dynamic
      (if new_cond == old_cond && new_body == old_body
       then old_lambda
       else Lwhile { wh_cond = new_cond; wh_body = new_body })
  | Lfor
      ({ for_id; for_from = old_from; for_to = old_to; for_body = old_body; _ }
       as old_loop) ->
    (* This is a run-time for loop so we don't loop here, however we do still
       need to expand the body. *)
    let new_from = eval_dynamic ctx env old_from in
    let new_to = eval_dynamic ctx env old_to in
    let body_env = Env.bind_value env for_id layout_int Missing in
    let new_body = eval_dynamic ctx body_env old_body in
    dynamic
      (if new_from == old_from && new_to == old_to && new_body == old_body
       then old_lambda
       else
         Lfor
           { old_loop with
             for_from = new_from;
             for_to = new_to;
             for_body = new_body
           })
  | Lassign (id, old_value) ->
    let new_value = eval_dynamic ctx env old_value in
    dynamic
      (if new_value == old_value then old_lambda else Lassign (id, new_value))
  | Lsend
      ( kind,
        old_met,
        old_obj,
        old_args,
        region_close,
        mode,
        loc,
        old_layout,
        yielding ) ->
    let new_obj = eval_dynamic ctx env old_obj in
    let new_met = eval_dynamic ctx env old_met in
    let new_args = eval_dynamic_list_reverse ctx env old_args in
    let new_layout = eval_layout env old_layout in
    dynamic
      (if
         new_met == old_met && new_obj == old_obj && new_args == old_args
         && new_layout == old_layout
       then old_lambda
       else
         Lsend
           ( kind,
             new_met,
             new_obj,
             new_args,
             region_close,
             mode,
             loc,
             new_layout,
             yielding ))
  | Levent (old_body, event) ->
    let { slv_comptime = body_comptime; slv_runtime = new_body } =
      eval_lam ?name ctx env old_body
    in
    { slv_comptime = body_comptime;
      slv_runtime =
        (if new_body == old_body then old_lambda else Levent (new_body, event))
    }
  | Lifused (id, old_body) ->
    let { slv_comptime = body_comptime; slv_runtime = new_body } =
      eval_lam ?name ctx env old_body
    in
    { slv_comptime = body_comptime;
      slv_runtime =
        (if new_body == old_body then old_lambda else Lifused (id, new_body))
    }
  | Lregion (old_body, old_layout) ->
    let { slv_comptime = body_comptime; slv_runtime = new_body } =
      eval_lam ?name ctx env old_body
    in
    let new_layout = eval_layout env old_layout in
    { slv_comptime = body_comptime;
      slv_runtime =
        (if new_body == old_body && new_layout == old_layout
         then old_lambda
         else Lregion (new_body, new_layout))
    }
  | Lexclave old_body ->
    let { slv_comptime = body_comptime; slv_runtime = new_body } =
      eval_lam ?name ctx env old_body
    in
    { slv_comptime = body_comptime;
      slv_runtime =
        (if new_body == old_body then old_lambda else Lexclave new_body)
    }
  | Lkindtemplate template -> eval_template ?name ctx env (Kind template)
  | Ltemplate template -> eval_template ?name ctx env (Value template)
  | Lkindinstantiate kinst ->
    (* kindinstantiate func [k1; ...; kn] ~>
         let { c = func_c; r = func_r } = eval_lam env func in
         let { c = inst_c; r = inst_r } = func_c [k1; ...; kn] in
         { c = inst_c; r = << inst_r func_r >> } *)
    let instantiated, runtime_env, result_layout, result_mode =
      eval_kindinstantiate ctx env kinst
    in
    { slv_comptime = instantiated.slv_comptime;
      slv_runtime =
        Lapply
          { ap_func = instantiated.slv_runtime;
            ap_args = [runtime_env];
            ap_result_layout = result_layout;
            ap_region_close = Rc_normal;
            ap_mode = result_mode;
            ap_yielding = Unyielding;
            ap_loc = kinst.kinst_loc;
            ap_tailcall = Default_tailcall;
            ap_inlined = Default_inlined;
            ap_specialised = Default_specialise;
            ap_probe = None
          }
    }
  | Linstantiate old_apply -> eval_instantiate ctx env old_apply

and eval_lfunction ctx env
    ({ kind;
       params = old_params;
       return = old_return;
       body = old_body;
       attr;
       loc;
       mode;
       ret_mode;
       yielding
     } as old_func) =
  let new_params = Misc.Stdlib.List.map_sharing (eval_lparam env) old_params in
  let body_env =
    List.fold_left
      (fun env { name; layout; _ } -> Env.bind_value env name layout Missing)
      env new_params
  in
  let new_body = eval_dynamic ctx body_env old_body in
  let new_return = eval_layout env old_return in
  if
    new_body == old_body && new_params == old_params && new_return == old_return
  then old_func
  else
    lfunction' ~kind ~params:new_params ~return:new_return ~body:new_body ~attr
      ~loc ~mode ~ret_mode
    |> lfunction_with_yielding yielding

(** The instantiation, and the evaluated function. *)
and eval_kindinstantiate ctx env
    { kinst_func = old_func;
      kinst_args = old_args;
      kinst_result_layout;
      kinst_mode;
      kinst_loc
    } =
  let new_args =
    List.map
      (fun old_layout_arg ->
        Or_missing.Present (Vlayout (eval_layout env old_layout_arg)))
      old_args
  in
  let { slv_comptime = func_c; slv_runtime = new_func } =
    eval_lam ctx env old_func
  in
  let id =
    func_c
    |> expect_not_missing ~loc:kinst_loc
         ~reason:"it's a kind template being instantiated"
    |> expect Tclosure
  in
  let template = Ctx.find_template ctx ~loc:kinst_loc id in
  let instantiated = instantiate ctx template new_args in
  let new_result_layout = eval_layout env kinst_result_layout in
  instantiated, new_func, new_result_layout, kinst_mode

(* Still evaluates static content and records template instantiations; only the
   returned static value is discarded. *)
and eval_dynamic ctx env old_lambda = (eval_lam ctx env old_lambda).slv_runtime

(* Primitive fields and static arguments are expanded right-to-left, while
   preserving their original order in the residual code. *)
and eval_list_reverse ctx env old_args =
  match old_args with
  | [] -> [], []
  | old_arg :: old_rest ->
    let rest_c, new_rest = eval_list_reverse ctx env old_rest in
    let { slv_comptime = arg_c; slv_runtime = new_arg } =
      eval_lam ctx env old_arg
    in
    let args_c = arg_c :: rest_c in
    if new_arg == old_arg && new_rest == old_rest
    then args_c, old_args
    else args_c, new_arg :: new_rest

and eval_dynamic_list_reverse ctx env old_args =
  match old_args with
  | [] -> []
  | old_arg :: old_rest ->
    let new_rest = eval_dynamic_list_reverse ctx env old_rest in
    let new_arg = eval_dynamic ctx env old_arg in
    if new_arg == old_arg && new_rest == old_rest
    then old_args
    else new_arg :: new_rest

and eval_alist : 'a. Ctx.t -> Env.t -> ('a * lambda) list -> ('a * lambda) list
    =
 fun ctx env old_entries ->
  Misc.Stdlib.List.map_sharing
    (fun ((tag, old_body) as old_entry) ->
      let new_body = eval_dynamic ctx env old_body in
      if new_body == old_body then old_entry else tag, new_body)
    old_entries

and eval_prim ?name ctx env old_lambda old_prim old_args loc =
  let wrong_arity expected =
    Misc.fatal_errorf "Slambda: %a takes exactly %d arguments, got %d"
      Printlambda.primitive old_prim expected (List.length old_args)
  in
  let args_c, new_args =
    match old_prim, old_args with
    | (Psequand | Psequor), [old_a; old_b] ->
      (* (&&) and (||) evaluate left-to-right unlike everything else because
         they're short-circuiting at runtime. *)
      let { slv_comptime = a_c; slv_runtime = new_a } =
        eval_lam ctx env old_a
      in
      let { slv_comptime = b_c; slv_runtime = new_b } =
        eval_lam ctx env old_b
      in
      let args_c = [a_c; b_c] in
      if new_a == old_a && new_b == old_b
      then args_c, old_args
      else args_c, [new_a; new_b]
    | _ -> eval_list_reverse ctx env old_args
  in
  let one_arg () = match args_c with [arg_c] -> arg_c | _ -> wrong_arity 1 in
  let result new_prim slv_comptime =
    { slv_comptime;
      slv_runtime =
        (if new_prim == old_prim && new_args == old_args
         then old_lambda
         else Lprim (new_prim, new_args, loc))
    }
  in
  let dyn new_prim = result new_prim Missing in
  match old_prim with
  | Pgetglobal (cu, Static) ->
    (* (Pgetglobal c) [] ~>
       { c = cu_static_data ctx cu; r = << (Pgetglobal c) [] >>} *)
    (match old_args with [] -> () | _ -> wrong_arity 0);
    result old_prim (Ctx.cu_static_data ctx ~loc cu)
  | Pmakeblock (n, mut, old_shape, mode) ->
    (* (Pmakeblock) [arg1, .., argn] ~>
       let { c = argn_c; r = argn_r } = eval_lam env argn in
       ...
       let { c = arg1_c; r = arg1_r } = eval_lam env arg1 in
       { c = [arg1_c; ...; argn_c]; r = [(Pmakeblock) [arg1_r, .., argn_r]] }
       Mutable blocks get a missing compile-time part so we don't read the wrong
       value out after they've been mutated. *)
    let new_shape = eval_block_shape env loc old_shape in
    let new_prim =
      if new_shape == old_shape
      then old_prim
      else Pmakeblock (n, mut, new_shape, mode)
    in
    begin match mut with
    | Immutable | Immutable_unique ->
      result new_prim (make_record ?name ctx args_c)
    | Mutable -> dyn new_prim
    end
  | Pfield (pos, _, Reads_agree) ->
    (* e.(pos) ~>
       let { c = e_c; r = e_r } = eval_lam env e in
       { c = e_c.(pos); r = << e_r.(pos) >> } *)
    let arg_c = one_arg () in
    result old_prim (project_field arg_c pos)
  | Pduprecord (old_repr, size) ->
    let new_repr = eval_record_representation env loc old_repr in
    dyn (if new_repr == old_repr then old_prim else Pduprecord (new_repr, size))
  | Pmixedfield (path, old_shape, sem) ->
    (* e.(pos1).(pos2) ~>
       let { c = e_c; r = e_r } = eval_lam env e in
       { c = e_c.(pos1).(pos2); r = << e_r.(pos1).(pos2) >> }
       If it's a read of a mutable field the compile-time part gets set to
       missing so we don't accidentally read the wrong value. *)
    let new_shape = eval_mixed_block_shape env old_shape ~check_at:(Some loc) in
    let new_prim =
      if new_shape == old_shape
      then old_prim
      else Pmixedfield (path, new_shape, sem)
    in
    begin match sem with
    | Reads_agree ->
      let arg_c = one_arg () in
      result new_prim (List.fold_left project_field arg_c path)
    | Reads_vary -> dyn new_prim
    end
  | Psetmixedfield (is, old_shape, init_or_assign) ->
    let new_shape = eval_mixed_block_shape env old_shape ~check_at:(Some loc) in
    dyn
      (if new_shape == old_shape
       then old_prim
       else Psetmixedfield (is, new_shape, init_or_assign))
  | Patomic_load_mixed_field { index; shape = old_shape } ->
    let new_shape = eval_mixed_block_shape env old_shape ~check_at:(Some loc) in
    dyn
      (if new_shape == old_shape
       then old_prim
       else Patomic_load_mixed_field { index; shape = new_shape })
  | Patomic_set_mixed_field { index; shape = old_shape; mode } ->
    let new_shape = eval_mixed_block_shape env old_shape ~check_at:(Some loc) in
    dyn
      (if new_shape == old_shape
       then old_prim
       else Patomic_set_mixed_field { index; shape = new_shape; mode })
  | Pmake_unboxed_product old_layouts ->
    let new_layouts =
      Misc.Stdlib.List.map_sharing (eval_layout env) old_layouts
    in
    dyn
      (if new_layouts == old_layouts
       then old_prim
       else Pmake_unboxed_product new_layouts)
  | Punboxed_product_field (i, old_layouts) ->
    let new_layouts =
      Misc.Stdlib.List.map_sharing (eval_layout env) old_layouts
    in
    dyn
      (if new_layouts == old_layouts
       then old_prim
       else Punboxed_product_field (i, new_layouts))
  | Pmake_idx_mixed_field (old_shape, i, path) ->
    let new_shape = eval_mixed_block_shape env old_shape ~check_at:(Some loc) in
    (* We check for gap overflow after static evaluation to account for layout-
       polymorphic blocks, but this check covers non-lpoly blocks, too. *)
    let counts = Mixed_product_bytes.Wrt_path.count_shape new_shape i path in
    if Option.is_none (Mixed_product_bytes.Wrt_path.offset_and_gap counts)
    then raise_error ~loc Block_index_gap_overflow_possible;
    dyn
      (if new_shape == old_shape
       then old_prim
       else Pmake_idx_mixed_field (new_shape, i, path))
  | Pmake_idx_array (old_kind, index_kind, old_element, path) ->
    let new_kind = eval_array_kind env ~loc old_kind in
    let new_element = eval_mixed_block_element env old_element in
    dyn
      (if new_kind == old_kind && new_element == old_element
       then old_prim
       else Pmake_idx_array (new_kind, index_kind, new_element, path))
  | Pidx_deepen (old_element, path) ->
    let new_element = eval_mixed_block_element env old_element in
    dyn
      (if new_element == old_element
       then old_prim
       else Pidx_deepen (new_element, path))
  | Popaque old_layout ->
    let new_layout = eval_layout env old_layout in
    dyn (if new_layout == old_layout then old_prim else Popaque new_layout)
  | Pobj_magic old_layout ->
    let new_layout = eval_layout env old_layout in
    dyn (if new_layout == old_layout then old_prim else Pobj_magic new_layout)
  | Pget_idx (old_layout, mut) ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout then old_prim else Pget_idx (new_layout, mut))
  | Pset_idx (old_layout, mode) ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout then old_prim else Pset_idx (new_layout, mode))
  | Pget_ptr (old_layout, mut) ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout then old_prim else Pget_ptr (new_layout, mut))
  | Pset_ptr (old_layout, mode) ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout then old_prim else Pset_ptr (new_layout, mode))
  | Pget_ext_ptr (old_layout, mut) ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout
       then old_prim
       else Pget_ext_ptr (new_layout, mut))
  | Pset_ext_ptr (old_layout, mode) ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout
       then old_prim
       else Pset_ext_ptr (new_layout, mode))
  | Patomic_load_idx { layout = old_layout } ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout
       then old_prim
       else Patomic_load_idx { layout = new_layout })
  | Patomic_set_idx { layout = old_layout; mode } ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout
       then old_prim
       else Patomic_set_idx { layout = new_layout; mode })
  | Patomic_exchange_idx { layout = old_layout; mode } ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout
       then old_prim
       else Patomic_exchange_idx { layout = new_layout; mode })
  | Patomic_compare_exchange_idx { layout = old_layout; mode } ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout
       then old_prim
       else Patomic_compare_exchange_idx { layout = new_layout; mode })
  | Patomic_compare_set_idx { layout = old_layout; mode } ->
    let new_layout = eval_layout env old_layout in
    dyn
      (if new_layout == old_layout
       then old_prim
       else Patomic_compare_set_idx { layout = new_layout; mode })
  | Pbox (old_layout, mode) ->
    let new_layout = eval_layout env old_layout in
    dyn (if new_layout == old_layout then old_prim else Pbox (new_layout, mode))
  | Punbox old_layout ->
    let new_layout = eval_layout env old_layout in
    dyn (if new_layout == old_layout then old_prim else Punbox new_layout)
  | Parray_element_size_in_bytes old_kind ->
    let new_kind = eval_array_kind env ~loc old_kind in
    dyn
      (if new_kind == old_kind
       then old_prim
       else Parray_element_size_in_bytes new_kind)
  | Pmakearray (old_kind, mut, mode) ->
    let new_kind = eval_array_kind env ~loc old_kind in
    dyn
      (if new_kind == old_kind
       then old_prim
       else Pmakearray (new_kind, mut, mode))
  | Pmakearray_dynamic (old_kind, mode, has_init) ->
    let new_kind = eval_array_kind env ~loc old_kind in
    dyn
      (if new_kind == old_kind
       then old_prim
       else Pmakearray_dynamic (new_kind, mode, has_init))
  | Pduparray (old_kind, mut) ->
    let new_kind = eval_array_kind env ~loc old_kind in
    dyn (if new_kind == old_kind then old_prim else Pduparray (new_kind, mut))
  | Parraylength old_kind ->
    let new_kind = eval_array_kind env ~loc old_kind in
    dyn (if new_kind == old_kind then old_prim else Parraylength new_kind)
  | Parrayblit { src_mutability; dst_array_set_kind = old_kind } ->
    let new_kind = eval_array_set_kind env ~loc old_kind in
    dyn
      (if new_kind == old_kind
       then old_prim
       else Parrayblit { src_mutability; dst_array_set_kind = new_kind })
  | Parrayrefu (old_kind, idx_kind, mut) ->
    let new_kind = eval_array_ref_kind env ~loc old_kind in
    dyn
      (if new_kind == old_kind
       then old_prim
       else Parrayrefu (new_kind, idx_kind, mut))
  | Parrayrefs (old_kind, idx_kind, mut) ->
    let new_kind = eval_array_ref_kind env ~loc old_kind in
    dyn
      (if new_kind == old_kind
       then old_prim
       else Parrayrefs (new_kind, idx_kind, mut))
  | Parraysetu (old_kind, idx_kind) ->
    let new_kind = eval_array_set_kind env ~loc old_kind in
    dyn
      (if new_kind == old_kind then old_prim else Parraysetu (new_kind, idx_kind))
  | Parraysets (old_kind, idx_kind) ->
    let new_kind = eval_array_set_kind env ~loc old_kind in
    dyn
      (if new_kind == old_kind then old_prim else Parraysets (new_kind, idx_kind))
  | Pbytes_to_string | Pbytes_of_string | Pignore
  | Pgetglobal (_, Dynamic)
  | Pgetpredef _ | Pmakefloatblock _ | Pmakeufloatblock _ | Pmakelazyblock _
  | Pfield (_, _, Reads_vary)
  | Pfield_computed _ | Psetfield _ | Psetfield_computed _ | Pfloatfield _
  | Psetfloatfield _ | Psetufloatfield _ | Pufloatfield _ | Pmake_idx_field _
  | Pwith_stack | Pwith_stack_preemptible | Pperform | Pcontinue | Pdiscontinue
  | Pdiscontinue_with_backtrace | Preperform | Pccall _ | Praise _ | Psequand
  | Psequor | Pnot | Pphys_equal _ | Pscalar _ | Poffsetref _ | Pstringlength
  | Pstringrefu | Pstringrefs | Pbyteslength | Pbytesrefu | Pbytessetu
  | Pbytesrefs | Pbytessets | Pisint _ | Pisnull | Pisout | Pbigarrayref _
  | Pbigarrayset _ | Pbigarraydim _ | Pstring_load_i8 _ | Pstring_load_i16 _
  | Pstring_load_16 _ | Pstring_load_32 _ | Pstring_load_f32 _
  | Pstring_load_64 _ | Pstring_load_vec _ | Pbytes_load_i8 _
  | Pbytes_load_i16 _ | Pbytes_load_16 _ | Pstring_load_mask _
  | Pbytes_load_32 _ | Pbytes_load_f32 _ | Pbytes_load_64 _ | Pbytes_load_vec _
  | Pbytes_load_mask _ | Pbytes_set_8 _ | Pbytes_set_16 _ | Pbytes_set_32 _
  | Pbytes_set_f32 _ | Pbytes_set_64 _ | Pbytes_set_vec _ | Pbigstring_load_i8 _
  | Pbytes_set_mask _ | Pbigstring_load_i16 _ | Pbigstring_load_16 _
  | Pbigstring_load_32 _ | Pbigstring_load_f32 _ | Pbigstring_load_64 _
  | Pbigstring_load_vec _ | Pbigstring_load_mask _ | Pbigstring_set_8 _
  | Pbigstring_set_16 _ | Pbigstring_set_32 _ | Pbigstring_set_f32 _
  | Pbigstring_set_64 _ | Pbigstring_set_vec _ | Pbigstring_set_mask _
  | Pfloatarray_load_vec _ | Pint_array_load_vec _
  | Punboxed_float_array_load_vec _ | Punboxed_float32_array_load_vec _
  | Puntagged_int8_array_load_vec _ | Puntagged_int16_array_load_vec _
  | Punboxed_int32_array_load_vec _ | Punboxed_int64_array_load_vec _
  | Punboxed_nativeint_array_load_vec _ | Pfloatarray_set_vec _
  | Pint_array_set_vec _ | Punboxed_float_array_set_vec _
  | Punboxed_float32_array_set_vec _ | Puntagged_int8_array_set_vec _
  | Puntagged_int16_array_set_vec _ | Punboxed_int32_array_set_vec _
  | Punboxed_int64_array_set_vec _ | Punboxed_nativeint_array_set_vec _
  | Pctconst _ | Pint_as_pointer _ | Patomic_load_field _ | Patomic_set_field _
  | Patomic_exchange_field _ | Patomic_compare_exchange_field _
  | Patomic_compare_set_field _ | Patomic_fetch_add_field | Patomic_add_field
  | Patomic_sub_field | Patomic_land_field | Patomic_lor_field
  | Patomic_lxor_field | Patomic_fetch_add_idx | Patomic_add_idx
  | Patomic_sub_idx | Patomic_land_idx | Patomic_lor_idx | Patomic_lxor_idx
  | Pprobe_is_enabled _ | Pobj_dup | Punbox_unit | Punbox_vector _
  | Pbox_vector _ | Punbox_mask | Pbox_mask _ | Pjoin_vec256 | Psplit_vec256
  | Preinterpret_boxed_vector_as_tuple _ | Preinterpret_tuple_as_boxed_vector _
  | Preinterpret_boxed_mask_as_tuple | Preinterpret_tuple_as_boxed_mask
  | Preinterpret_unboxed_int64_as_tagged_int63
  | Preinterpret_tagged_int63_as_unboxed_int64 | Parray_to_iarray
  | Parray_of_iarray | Pget_header _ | Ppeek _ | Ppoke _ | Pdls_get | Ptls_get
  | Pdomain_index | Pthread_self_id | Ppoll | Pcpu_relax ->
    dyn old_prim

(** {[
    template p1 ... pn -> body ~>
        let fv1, ..., fvk = free variables of the template in
        { c = closure (template, env restricted to fv1 ... fvk and the
                       template's free sort variables);
          r = << makeblock fv1 ... fvk >> }
    ]} *)
and eval_template ?name ctx env template =
  let func =
    match template with
    | Kind { ktmpl_body; _ } -> ktmpl_body
    | Value tmpl_func -> tmpl_func
  in
  (match func.kind, template with
  | Curried _, _ -> ()
  | Tupled, Kind _ ->
    (* We check for [all_components_are_values] in [transl_tupled_function],
       but can still hit this case with other polymorphism (e.g. in the return
       only). *)
    (* CR layouts-mixed-tuplify: once we have mixed tupled functions, we will
       hit this more. Regardless, it should be supported! *)
    Misc.fatal_error "Slambda does not currently support poly tupled functions"
  | Tupled, Value _ ->
    Misc.fatal_error "Tupled static functions are not currently supported");
  if List.length func.params > Lambda.max_arity () - 1
  then
    Misc.fatal_errorf
      "Slambda does not currently support functions with over %i arguments"
      (Lambda.max_arity () - 1);
  let template_lam =
    match template with
    | Kind template -> Lkindtemplate template
    | Value template -> Ltemplate template
  in
  let clo_env =
    Env.restrict env
      ~idents:(Lambda.free_variables template_lam)
      ~sort_vars:(Lambda.free_sort_vars template_lam)
  in
  let clo_runtime_env = Env.idents_and_layouts clo_env in
  let new_shape =
    Misc.Stdlib.Array.of_list_map
      (fun (_, new_layout) -> mixed_block_element_of_layout new_layout)
      clo_runtime_env
  in
  Typeopt.assert_mixed_product_support_for_lambda_shape
    (Debuginfo.Scoped_location.to_location func.loc)
    Block new_shape;
  let template : template =
    match template with
    | Kind _ -> template
    | Value { kind; params; return; body; attr; loc; mode; ret_mode; yielding }
      ->
      let new_params =
        Misc.Stdlib.List.map_sharing (eval_lparam clo_env) params
      in
      let new_return = eval_layout clo_env return in
      if new_params == params && new_return == return
      then template
      else
        Value
          (lfunction' ~kind ~params:new_params ~return:new_return ~body ~attr
             ~loc ~mode ~ret_mode
          |> lfunction_with_yielding yielding)
  in
  let clo_id = Template_id.create ~owner:(Current_unit.get_cu ()) ~name in
  Template_store.add (Ctx.store ctx)
    { clo_id; clo_template = template; clo_runtime_env; clo_env };
  { slv_comptime = Present (Vclosure clo_id);
    slv_runtime =
      Lprim
        ( Pmakeblock (0, Immutable, Shape new_shape, func.mode),
          List.map (fun (id, _) -> Lvar id) clo_runtime_env,
          func.loc )
  }

and instantiate ctx template args =
  Ctx.instantiate ctx template args ~eval_apply:(eval_apply ctx)

(** Evaluate a template application, which may be a partial or over-application.
    Applying a partial application extends its arguments rather than nesting it.

    {[
    instantiate func arg1 ... argk ~>
      let { c = argk_c; r = argk_r } = eval_lam env argk in
      ...
      let { c = arg1_c; r = arg1_r } = eval_lam env arg1 in
      let { c = func_c; r = func_r } = eval_lam env func in
      (* where func_c = template p1 ... pn -> body *)
      (* k < n *)
      { c = partial func_c [arg1_c; ...; argk_c];
        r = << makeblock func_r arg1_r ... argk_r >> }
      (* k >= n *)
      let { c = inst_c; r = inst_r } = func_c [arg1_c; ...; argn_c] in
      (* k = n *)
      { c = inst_c; r = << inst_r func_r arg1_r ... argn_r >> }
      (* k > n *)
      instantiate inst_c << inst_r func_r arg1_r ... argn_r >> argn+1 ... argk
    ]}

    If [func_c] is a partial application then its arguments come first, and the
    fields of [func_r] are used for [func_r; arg1_r; arg2_r; ...].

    All non-trivial runtime halves are let-bound up front, the arguments
    right-to-left and then [func_r], to preserve evaluation order: [func_r] may
    be projected more than once, and over-application calls [inst_r] before the
    remaining arguments are used. *)
and eval_instantiate ctx env
    ({ ap_func = old_func;
       ap_args = old_args;
       ap_result_layout = old_layout;
       ap_loc = loc;
       _
     } as old_apply) =
  (* The runtime half of a partial application is a flat block of the
     template's runtime half followed by the arguments' runtime halves. *)
  let partial_shape applied_layouts =
    Misc.Stdlib.Array.of_list_map mixed_block_element_of_layout
      (layout_template_env :: applied_layouts)
  in
  (* Returns the static and runtime halves of the result, and the layouts of
     the arguments. *)
  let rec apply_template func_c func_r args_c args_r =
    let id, applied_c =
      match
        expect_not_missing ~loc ~reason:"it's a template being instantiated"
          func_c
      with
      | Vclosure id -> id, []
      | Vpartial { papp_template; papp_args } -> papp_template, papp_args
      | (Vlayout _ | Vrecord _) as value ->
        let (TP actual) = typeof value in
        expect_err ~expected:Tclosure ~actual
    in
    let template = Ctx.find_template ctx ~loc id in
    let param_layouts = Ctx.param_layouts template in
    let n_applied = List.length applied_c in
    let applied_layouts, missing_layouts =
      Misc.Stdlib.List.split_at n_applied param_layouts
    in
    (* The template's runtime half followed by the applied arguments'. *)
    let applied_r =
      match applied_c with
      | [] -> [func_r]
      | _ :: _ ->
        let shape = partial_shape applied_layouts in
        List.init (Array.length shape) (fun i ->
            Lprim (Pmixedfield ([i], shape, Reads_agree), [func_r], loc))
    in
    let n_args = List.length args_c in
    let n_missing = List.length missing_layouts in
    if n_args < n_missing
    then (
      let arg_layouts = List.take n_args missing_layouts in
      let shape = partial_shape (applied_layouts @ arg_layouts) in
      Typeopt.assert_mixed_product_support_for_lambda_shape
        (Debuginfo.Scoped_location.to_location loc)
        Block shape;
      let mode =
        match Ctx.function_kind template with
        | Curried { nlocal = 0 } -> alloc_heap
        | Curried { nlocal = _ } ->
          (* Nothing generates locally allocated templates yet because functors
             are always global. See [curried_function_kind] and [lfunction'] for
             how this should work, it's not yet implemented because we have no
             way to test it. *)
          Misc.fatal_error "Slambda: local template functors are not supported"
        | Tupled ->
          Misc.fatal_error "Tupled static functions are not currently supported"
      in
      ( { slv_comptime =
            Present
              (Vpartial { papp_template = id; papp_args = applied_c @ args_c });
          slv_runtime =
            Lprim
              ( Pmakeblock (0, Immutable, Shape shape, mode),
                applied_r @ args_r,
                loc )
        },
        arg_layouts ))
    else
      let args_c, later_args_c = Misc.Stdlib.List.split_at n_missing args_c in
      let args_r, later_args_r = Misc.Stdlib.List.split_at n_missing args_r in
      let instantiated = instantiate ctx template (applied_c @ args_c) in
      let ap_args = applied_r @ args_r in
      match later_args_c with
      | [] ->
        ( { slv_comptime = instantiated.slv_comptime;
            slv_runtime =
              Lapply
                { old_apply with
                  ap_func = instantiated.slv_runtime;
                  ap_args;
                  ap_result_layout = eval_layout env old_layout
                }
          },
          missing_layouts )
      | _ :: _ ->
        let result = Ident.create_local "result" in
        let { slv_comptime; slv_runtime }, later_layouts =
          apply_template instantiated.slv_comptime (Lvar result) later_args_c
            later_args_r
        in
        ( { slv_comptime;
            slv_runtime =
              Llet
                ( Strict,
                  layout_template_env,
                  result,
                  debug_uid_none,
                  Lapply
                    { old_apply with
                      ap_func = instantiated.slv_runtime;
                      ap_args;
                      ap_result_layout = layout_template_env;
                      ap_region_close = Rc_normal;
                      ap_tailcall = Default_tailcall;
                      ap_probe = None
                    },
                  slv_runtime )
          },
          missing_layouts @ later_layouts )
  in
  let args_c, new_args = eval_list_reverse ctx env old_args in
  let { slv_comptime = func_c; slv_runtime = new_func } =
    eval_lam ctx env old_func
  in
  (* Name the non-trivial runtime halves now so they can be used freely below.
     They're bound at the end, once the arguments' layouts are known. *)
  let name name lam =
    match lam with
    | Lvar _ | Lconst _ -> lam, None
    | _ ->
      let id = Ident.create_local name in
      Lvar id, Some (id, lam)
  in
  let func_r, func_binding = name "func" new_func in
  let args_r, arg_bindings = List.split (List.map (name "arg") new_args) in
  let { slv_comptime; slv_runtime }, arg_layouts =
    apply_template func_c func_r args_c args_r
  in
  let bind binding layout body =
    match binding with
    | None -> body
    | Some (id, def) -> Llet (Strict, layout, id, debug_uid_none, def, body)
  in
  (* The last argument's binding is outermost, so it's evaluated first. *)
  let slv_runtime =
    List.fold_left2
      (fun body binding layout -> bind binding layout body)
      (bind func_binding layout_template_env slv_runtime)
      arg_bindings arg_layouts
  in
  { slv_comptime; slv_runtime }

(** Evaluate the compile-time application of a closure to its arguments.

    Note that the arguments must have already been evaluated, and that there
    must be exactly one per parameter: partial and over-application are handled
    by [eval_instantiate].

    {[
    (kindtemplate k1 ... kn -> fun p1 ... pm -> body) arg1 ... argn ~>
      let { c = _; r = body_r } =
        eval_lam { clo_env with k1=arg1; ...; kn=argn } body
      in
      { c = Missing
        r = << fun closure p1 ... pm ->
                 let fv1 = closure.(0) in
                 ...
                 let fvk = closure.(k-1) in
                 body_r >> }

    (template p1 ... pn -> body) arg1 ... argn ~>
      let { c = body_c; r = body_r } =
        eval_lam { clo_env with p1=arg1; ...; pn=argn } body
      in
      { c = body_c;
        r = << fun closure p1 ... pn ->
                 let fv1 = closure.(0) in
                 ...
                 let fvk = closure.(k-1) in
                 body_r >> }
    ]}

    where [fv1 ... fvk] are the variables captured by the closure, in the order
    of [clo_runtime_env]. *)
and eval_apply ctx { clo_id = _; clo_template; clo_runtime_env; clo_env } args =
  let shape =
    Misc.Stdlib.Array.of_list_map
      (fun (_, layout) -> mixed_block_element_of_layout layout)
      clo_runtime_env
  in
  let build_function
      { kind; params; return; body; attr; loc; mode; ret_mode; yielding } =
    let closure_id = Ident.create_local "closure" in
    let closure_param =
      { name = closure_id;
        debug_uid = debug_uid_none;
        layout = layout_template_env;
        attributes = default_param_attribute;
        mode
      }
    in
    let _, closed_body =
      List.fold_left
        (fun (i, body) (id, layout) ->
          ( i + 1,
            Llet
              ( Alias,
                layout,
                id,
                debug_uid_none,
                Lprim
                  (Pmixedfield ([i], shape, Reads_agree), [Lvar closure_id], loc),
                body ) ))
        (0, body) clo_runtime_env
    in
    let new_kind =
      match kind, closure_param.mode with
      | Curried _, Alloc_local -> Curried { nlocal = List.length params + 1 }
      | Curried _, Alloc_heap -> kind
      | Tupled, _ ->
        Misc.fatal_error "Tupled static functions are not currently supported"
    in
    (* All instances are closed functions and can therefore be heap-allocated *)
    lfunction' ~kind:new_kind ~params:(closure_param :: params) ~return
      ~body:closed_body ~attr ~loc ~mode:alloc_heap ~ret_mode
    |> lfunction_with_yielding yielding
    |> fun new_func -> Lfunction new_func
  in
  match clo_template with
  | Kind { ktmpl_params; ktmpl_body = old_func } ->
    let env =
      try
        List.fold_left2
          (fun env var arg ->
            let layout =
              arg
              |> expect_not_missing ~loc:old_func.loc
                   ~reason:"it's the layout argument to a kind template"
              |> expect Tlayout
            in
            (try assert_layout_contains_no_splices layout
             with Found_a_splice ->
               Misc.fatal_errorf
                 "Slambda: kind argument %a contains sort variables"
                 Printlambda.layout layout);
            Env.bind_layout env var layout)
          clo_env ktmpl_params args
      with Invalid_argument _ ->
        Misc.fatal_error "Layout poly kind function should be fully applied."
    in
    let new_func = eval_lfunction ctx env old_func in
    dynamic (build_function new_func)
  | Value
      { kind;
        params;
        return;
        body = old_body;
        attr;
        loc;
        mode;
        ret_mode;
        yielding
      } ->
    let body_env =
      try
        List.fold_left2
          (fun env { name; layout; _ } arg ->
            Env.bind_value env name layout arg)
          clo_env params args
      with Invalid_argument _ ->
        Misc.fatal_error
          "Slambda: template applied to the wrong number of arguments"
    in
    let { slv_comptime = body_c; slv_runtime = new_body } =
      eval_lam ctx body_env old_body
    in
    let new_func =
      lfunction' ~kind ~params ~return ~body:new_body ~attr ~loc ~mode ~ret_mode
      |> lfunction_with_yielding yielding
    in
    { slv_comptime = body_c; slv_runtime = build_function new_func }

let eval ~cu_static_data template_lam =
  Profile.record_call "static_eval" (fun () ->
      let ctx = Ctx.create ~cu_static_data in
      let { slv_comptime; slv_runtime } =
        eval_lam ~name:"main_module_block" ctx Env.empty template_lam
      in
      let lambda =
        (* All instantiations are closed functions (they were closure converted)
           so they can be pulled to the top. *)
        List.fold_left
          (fun lam (id, def) ->
            Llet (Strict, layout_function, id, debug_uid_none, def, lam))
          slv_runtime (Ctx.instantiations ctx)
      in
      (try assert_no_splices lambda
       with Found_a_splice ->
         Misc.fatal_error "Encountered an unresolved layout after static eval");
      (* CR layout poly: We can keep this check in the future if
         [is_enabled Layout_poly] is replaced with "does template_lam contain
         any templates" (which is cheap to check if it's combined with
         evaluation). *)
      if
        (not Language_extension.(is_at_least Layout_poly Alpha))
        && not (template_lam == lambda)
      then
        Misc.fatal_error
          "Static eval did something non-trivial but layout poly is disabled.";
      { CU_data.templates = Ctx.store ctx; cu = slv_comptime }, lambda)

let report_error_doc ppf = function
  | No_static_data cu ->
    Fmt.fprintf ppf
      "No compilation unit found in path for %a,@ but it is required for \
       static evaluation."
      Compilation_unit.print_as_inline_code cu
  | Block_index_gap_overflow_possible ->
    (* This message describes a more conservative rule than we enforce; see
       [Mixed_product_bytes.Wrt_path.offset_and_gap]. *)
    Fmt.fprintf ppf
      "This block index cannot be created because it refers to values@ and \
       non-values that are separated by 2^%d or more bytes in their@ block, or \
       could be deepened to such an index."
      (64 - Mixed_product_bytes.block_index_offset_bits)
  | Unsupported_vector_in_product_array ->
    Fmt.fprintf ppf
      "Unboxed vector types are not yet supported in arrays of unboxed@ \
       products."
  | Unsupported_void_in_array ->
    Fmt.fprintf ppf
      "Types whose layout contains [void] are not yet supported in arrays."
  | Mixed_product_array { elt_layout; non_scannable } ->
    let layout l =
      Fmt.deprecated_printer (fun ppf -> Printlambda.layout ppf l)
    in
    Fmt.fprintf ppf
      "An unboxed product array element must be formed from all@ external \
       types (which are ignored by the gc) or all gc-scannable types.@ But \
       this array operation is instantiated at element layout %t,@ which \
       contains the non-scannable layout %t."
      (layout elt_layout) (layout non_scannable)

let () =
  Location.register_error_of_exn (function
    | Error (loc, err) ->
      Some (Location.error_of_printer ~loc report_error_doc err)
    | _ -> None)

let report_error = Fmt.compat report_error_doc
