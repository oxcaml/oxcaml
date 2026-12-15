(******************************************************************************
 *                                  OxCaml                                    *
 *                       Basile Clément, OCamlPro                             *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 OCamlPro                                                *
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

module ET = Expand_head.Expanded_type
module TE = Typing_env
module TG = Type_grammar
module MTC = More_type_creators
module TI = Target_ocaml_int
module ME = Meet_env
module K = Flambda_kind

module Friendly_name : sig
  val print : Format.formatter -> int -> unit
end = struct
  (* This is used to generate unique names , it just needs to be somewhat
     random, not necessarily secure in any way*)
  let fasthash h =
    let h = h lxor (h lsr 23) in
    let h = h * 2388976653695081527 in
    let h = h lxor (h lsr 47) in
    h

  let print ppf n =
    let h = ref (fasthash n) in
    for _ = 0 to 13 do
      let c = (26 + (!h mod 26)) mod 26 in
      let c = char_of_int (int_of_char 'a' + c) in
      Format.pp_print_char ppf c;
      h := !h / 26
    done;
    assert (!h = 0)
end

type discriminant =
  | Tagged_immediate
  | Block of Tag.t option
  | Array
  | Closure
  | Boxed_number of K.Boxable_number.t

module Discriminant = struct
  module T0 = struct
    type t = discriminant

    let print ppf (t : t) =
      let open! Misc.Sexp in
      match t with
      | Tagged_immediate -> print ppf [fmt "Tagged_immediate"]
      | Block tag -> print ppf [fmt "Block"; o "tag" tag Tag.print]
      | Array -> print ppf [fmt "Array"]
      | Closure -> print ppf [fmt "Closure"]
      | Boxed_number kind ->
        print ppf [fmt "Boxed_number"; a "kind" kind K.Boxable_number.print]

    let equal (t1 : t) (t2 : t) =
      match t1, t2 with
      | Tagged_immediate, Tagged_immediate -> true
      | Block t1, Block t2 -> Option.equal Tag.equal t1 t2
      | Array, Array -> true
      | Closure, Closure -> true
      | Boxed_number k1, Boxed_number k2 -> K.Boxable_number.equal k1 k2
      | (Tagged_immediate | Block _ | Array | Closure | Boxed_number _), _ ->
        false

    let compare (t1 : t) (t2 : t) =
      match t1, t2 with
      | Tagged_immediate, Tagged_immediate -> 0
      | Block t1, Block t2 -> Option.compare Tag.compare t1 t2
      | Array, Array -> 0
      | Closure, Closure -> 0
      | Boxed_number k1, Boxed_number k2 -> K.Boxable_number.compare k1 k2
      | Tagged_immediate, (Block _ | Array | Closure | Boxed_number _) -> -1
      | (Block _ | Array | Closure | Boxed_number _), Tagged_immediate -> 1
      | Block _, (Array | Closure | Boxed_number _) -> -1
      | (Array | Closure | Boxed_number _), Block _ -> 1
      | Array, (Closure | Boxed_number _) -> -1
      | (Closure | Boxed_number _), Array -> 1
      | Closure, Boxed_number _ -> -1
      | Boxed_number _, Closure -> 1

    let hash (t : t) =
      match t with
      | Tagged_immediate -> Hashtbl.hash 0
      | Block tag -> Hashtbl.hash (0, Option.map Tag.hash tag)
      | Array -> Hashtbl.hash 1
      | Closure -> Hashtbl.hash 2
      | Boxed_number kind -> Hashtbl.hash (1, K.Boxable_number.hash kind)
  end

  include T0
  include Container_types.Make (T0)
end

type accessor =
  | Untag_imm
  | Is_int
  | Get_tag
  | Block_field of TI.t * K.t
  | Array_field of TI.t * K.t
  | Value_slot of Value_slot.t
  | Function_slot of Function_slot.t
  | Rec_info of Function_slot.t
  | Unbox_number of K.Boxable_number.t

module Accessor = struct
  module T0 = struct
    type t = accessor

    let print ppf accessor =
      let print_kind ppf kind =
        Format.fprintf ppf "@[<hov 1>(kind@ %a)@]" K.print kind
      in
      match accessor with
      | Untag_imm -> Format.fprintf ppf "untag_imm"
      | Is_int -> Format.fprintf ppf "is_int"
      | Get_tag -> Format.fprintf ppf "get_tag"
      | Block_field (index, kind) ->
        Format.fprintf ppf "@[<hov 1>(field@ %a@ %a)@]" TI.print index
          print_kind kind
      | Array_field (index, kind) ->
        Format.fprintf ppf "@[<hov 1>(array_get@ %a@ %a)@]" TI.print index
          print_kind kind
      | Value_slot value_slot ->
        Format.fprintf ppf "@[<hov 1>(value_slot@ %a)@]" Value_slot.print
          value_slot
      | Function_slot function_slot ->
        Format.fprintf ppf "@[<hov 1>(function_slot@ %a)@]" Function_slot.print
          function_slot
      | Rec_info function_slot ->
        Format.fprintf ppf "@[<hov 1>(rec_info@ %a)@]" Function_slot.print
          function_slot
      | Unbox_number boxable_number ->
        Format.fprintf ppf "@[<hov 1>(unbox_number@ %a)@]"
          K.Boxable_number.print boxable_number

    let equal accessor1 accessor2 =
      match accessor1, accessor2 with
      | Untag_imm, Untag_imm | Is_int, Is_int | Get_tag, Get_tag -> true
      | Block_field (index1, kind1), Block_field (index2, kind2) ->
        TI.equal index1 index2 && K.equal kind1 kind2
      | Array_field (index1, kind1), Array_field (index2, kind2) ->
        TI.equal index1 index2 && K.equal kind1 kind2
      | Value_slot slot1, Value_slot slot2 -> Value_slot.equal slot1 slot2
      | Function_slot slot1, Function_slot slot2 ->
        Function_slot.equal slot1 slot2
      | Rec_info slot1, Rec_info slot2 -> Function_slot.equal slot1 slot2
      | Unbox_number bn1, Unbox_number bn2 -> K.Boxable_number.equal bn1 bn2
      | ( ( Untag_imm | Is_int | Get_tag | Block_field _ | Array_field _
          | Value_slot _ | Function_slot _ | Rec_info _ | Unbox_number _ ),
          _ ) ->
        false

    let compare accessor1 accessor2 =
      match accessor1, accessor2 with
      | Untag_imm, Untag_imm | Is_int, Is_int | Get_tag, Get_tag -> 0
      | Block_field (index1, kind1), Block_field (index2, kind2) ->
        let c = TI.compare index1 index2 in
        if c <> 0 then c else K.compare kind1 kind2
      | Array_field (index1, kind1), Array_field (index2, kind2) ->
        let c = TI.compare index1 index2 in
        if c <> 0 then c else K.compare kind1 kind2
      | Value_slot slot1, Value_slot slot2 -> Value_slot.compare slot1 slot2
      | Function_slot slot1, Function_slot slot2 ->
        Function_slot.compare slot1 slot2
      | Rec_info slot1, Rec_info slot2 -> Function_slot.compare slot1 slot2
      | Unbox_number bn1, Unbox_number bn2 -> K.Boxable_number.compare bn1 bn2
      | ( Untag_imm,
          ( Is_int | Get_tag | Block_field _ | Array_field _ | Value_slot _
          | Function_slot _ | Rec_info _ | Unbox_number _ ) )
      | ( Is_int,
          ( Get_tag | Block_field _ | Array_field _ | Value_slot _
          | Function_slot _ | Rec_info _ | Unbox_number _ ) )
      | ( Get_tag,
          ( Block_field _ | Array_field _ | Value_slot _ | Function_slot _
          | Rec_info _ | Unbox_number _ ) )
      | ( Block_field _,
          ( Array_field _ | Value_slot _ | Function_slot _ | Rec_info _
          | Unbox_number _ ) )
      | ( Array_field _,
          (Value_slot _ | Function_slot _ | Rec_info _ | Unbox_number _) )
      | Value_slot _, (Function_slot _ | Rec_info _ | Unbox_number _)
      | Function_slot _, (Rec_info _ | Unbox_number _)
      | Rec_info _, Unbox_number _ ->
        -1
      | ( ( Is_int | Get_tag | Block_field _ | Array_field _ | Value_slot _
          | Function_slot _ | Rec_info _ | Unbox_number _ ),
          _ ) ->
        1

    let hash accessor =
      match accessor with
      | Untag_imm -> Hashtbl.hash 0
      | Is_int -> Hashtbl.hash 1
      | Get_tag -> Hashtbl.hash 2
      | Block_field (index, kind) -> Hashtbl.hash (0, TI.hash index, K.hash kind)
      | Array_field (index, kind) -> Hashtbl.hash (1, TI.hash index, K.hash kind)
      | Value_slot slot -> Hashtbl.hash (2, Value_slot.hash slot)
      | Function_slot slot -> Hashtbl.hash (3, Function_slot.hash slot)
      | Rec_info slot -> Hashtbl.hash (4, Function_slot.hash slot)
      | Unbox_number boxable_number ->
        Hashtbl.hash (5, K.Boxable_number.hash boxable_number)
  end

  include T0
  include Container_types.Make (T0)
end

let unknown_accessor ~machine_width = function
  | Untag_imm | Get_tag -> TG.any_naked_immediate
  | Is_int -> MTC.any_naked_bool ~machine_width
  | Block_field (_, kind) | Array_field (_, kind) -> MTC.unknown kind
  | Value_slot value_slot -> MTC.unknown (Value_slot.kind value_slot)
  | Function_slot _ -> MTC.unknown Flambda_kind.value
  | Rec_info _ -> MTC.unknown K.rec_info
  | Unbox_number boxable_number ->
    MTC.unknown (K.Boxable_number.unboxed_kind boxable_number)

let bottom_accessor ~machine_width accessor =
  MTC.bottom_like (unknown_accessor ~machine_width accessor)

let rec destructure_expanded_head ~machine_width discriminant accessor expanded
    =
  match ET.descr expanded with
  | Unknown -> unknown_accessor ~machine_width accessor
  | Bottom -> bottom_accessor ~machine_width accessor
  | Ok (Value head) ->
    destructure_head_of_kind_value ~machine_width discriminant accessor head
  | Ok
      ( Naked_immediate _ | Naked_float32 _ | Naked_float _ | Naked_int8 _
      | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_nativeint _
      | Naked_vec128 _ | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _
      | Rec_info _ | Region _ ) ->
    Misc.fatal_error "Cannot destructure non-value kinds"

and destructure_head_of_kind_value ~machine_width discriminant accessor head =
  let ({ non_null; is_null = _ } : TG.head_of_kind_value) = head in
  match non_null with
  | Unknown -> unknown_accessor ~machine_width accessor
  | Bottom -> bottom_accessor ~machine_width accessor
  | Ok head ->
    destructure_head_of_kind_value_non_null ~machine_width discriminant accessor
      head

and destructure_head_of_kind_value_non_null ~machine_width discriminant accessor
    head =
  match discriminant, accessor, (head : TG.head_of_kind_value_non_null) with
  | ( Tagged_immediate,
      Untag_imm,
      Variant
        { immediates;
          blocks = _;
          extensions = _;
          is_unique = _;
          is_int = _;
          get_tag = _
        } ) -> (
    match immediates with
    | Unknown -> unknown_accessor ~machine_width accessor
    | Known ty -> ty)
  | Tagged_immediate, Is_int, Variant _ ->
    TG.this_naked_immediate (TI.bool_true machine_width)
  | Block _, Block_field (_, _), Mutable_block _ ->
    unknown_accessor ~machine_width accessor
  | ( Block tag,
      Block_field (index, kind),
      Variant
        { blocks;
          immediates = _;
          extensions = _;
          is_unique = _;
          is_int = _;
          get_tag = _
        } ) -> (
    match blocks with
    | Unknown -> unknown_accessor ~machine_width accessor
    | Known row_like ->
      destructure_block_field_row_like_for_blocks ~machine_width tag index kind
        row_like)
  | Block _, Is_int, (Mutable_block _ | Variant _) ->
    TG.this_naked_immediate (TI.bool_false machine_width)
  | Block (Some tag), Get_tag, (Mutable_block _ | Variant _) ->
    TG.this_naked_immediate (Tag.to_targetint_31_63 machine_width tag)
  | Block None, Get_tag, (Mutable_block _ | Variant { get_tag = None; _ }) ->
    unknown_accessor ~machine_width accessor
  | Block None, Get_tag, Variant { get_tag = Some tag_var; _ } ->
    TG.alias_type_of K.naked_immediate (Simple.var tag_var)
  | Array, Array_field (index, kind), Array { contents; element_kind; _ } -> (
    match element_kind with
    | Bottom -> bottom_accessor ~machine_width accessor
    | Ok element_kind when not (K.equal kind (K.With_subkind.kind element_kind))
      ->
      bottom_accessor ~machine_width accessor
    | Unknown | Ok _ -> (
      match contents with
      | Unknown | Known Mutable -> unknown_accessor ~machine_width accessor
      | Known (Immutable { fields }) ->
        let index = TI.to_int index in
        if 0 <= index && index < Iarray.length fields
        then Iarray.get fields index
        else bottom_accessor ~machine_width accessor))
  | ( Closure,
      Value_slot value_slot,
      Closures { by_function_slot; alloc_mode = _ } ) -> (
    match TG.Row_like_for_closures.get_env_var by_function_slot value_slot with
    | Unknown -> unknown_accessor ~machine_width accessor
    | Known ty -> ty)
  | ( Closure,
      Function_slot function_slot,
      Closures { by_function_slot; alloc_mode = _ } ) -> (
    match
      TG.Row_like_for_closures.get_closure by_function_slot function_slot
    with
    | Unknown -> unknown_accessor ~machine_width accessor
    | Known ty -> ty)
  | ( Closure,
      Rec_info function_slot,
      Closures { by_function_slot; alloc_mode = _ } ) -> (
    match TG.Row_like_for_closures.get_single_tag by_function_slot with
    | No_singleton -> unknown_accessor ~machine_width accessor
    | Exact_closure (_tag, maps_to) | Incomplete_closure (_tag, maps_to) -> (
      match
        TG.Closures_entry.find_function_type maps_to ~exact:false function_slot
      with
      | Bottom -> bottom_accessor ~machine_width accessor
      | Unknown -> unknown_accessor ~machine_width accessor
      | Ok function_type -> TG.Function_type.rec_info function_type))
  (* The type returned here must have the kind stored in the accessor (the
     [Boxed_number] discriminant and [Unbox_number] accessor kinds always match
     when built via [Pattern.boxed_number], but the accessor's kind is the
     authoritative one). *)
  | Boxed_number _, Unbox_number boxable_number, head -> (
    match boxable_number, head with
    | Naked_float32, Boxed_float32 (ty, _alloc_mode)
    | Naked_float, Boxed_float (ty, _alloc_mode)
    | Naked_int32, Boxed_int32 (ty, _alloc_mode)
    | Naked_int64, Boxed_int64 (ty, _alloc_mode)
    | Naked_nativeint, Boxed_nativeint (ty, _alloc_mode)
    | Naked_vec128, Boxed_vec128 (ty, _alloc_mode)
    | Naked_vec256, Boxed_vec256 (ty, _alloc_mode)
    | Naked_vec512, Boxed_vec512 (ty, _alloc_mode)
    | Naked_mask, Boxed_mask (ty, _alloc_mode) ->
      ty
    | ( ( Naked_float32 | Naked_float | Naked_int32 | Naked_int64
        | Naked_nativeint | Naked_vec128 | Naked_vec256 | Naked_vec512
        | Naked_mask ),
        ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_float _
        | Boxed_int32 _ | Boxed_int64 _ | Boxed_nativeint _ | Boxed_vec128 _
        | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _ | Closures _ | String _
        | Array _ ) ) ->
      bottom_accessor ~machine_width accessor)
  | ( (Tagged_immediate | Block _ | Array | Closure | Boxed_number _),
      ( Untag_imm | Is_int | Get_tag | Block_field _ | Array_field _
      | Value_slot _ | Function_slot _ | Rec_info _ | Unbox_number _ ),
      ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_float _
      | Boxed_int32 _ | Boxed_int64 _ | Boxed_nativeint _ | Boxed_vec128 _
      | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _ | Closures _ | String _
      | Array _ ) ) ->
    bottom_accessor ~machine_width accessor

and destructure_block_field_row_like_for_blocks ~machine_width tag index kind
    row_like =
  let ({ known_tags; other_tags; alloc_mode = _ } : TG.row_like_for_blocks) =
    row_like
  in
  match tag with
  | Some tag -> (
    match Tag.Map.find_opt tag known_tags with
    | None -> (
      match other_tags with
      | Bottom -> MTC.bottom kind
      | Ok row_like_case ->
        destructure_block_field_row_like_block_case ~machine_width index kind
          row_like_case)
    | Some Unknown -> MTC.unknown kind
    | Some (Known row_like_case) ->
      destructure_block_field_row_like_block_case ~machine_width index kind
        row_like_case)
  | None -> (
    (* CR bclement: We could create a variable to represent the union of
       multiple fields, but it is not clear it would be that useful. *)
    match other_tags with
    | Ok row_like_case ->
      if Tag.Map.is_empty known_tags
      then
        destructure_block_field_row_like_block_case ~machine_width index kind
          row_like_case
      else MTC.unknown kind
    | Bottom -> (
      match Tag.Map.get_singleton known_tags with
      | Some (_, Unknown) | None -> MTC.unknown kind
      | Some (_, Known row_like_case) ->
        destructure_block_field_row_like_block_case ~machine_width index kind
          row_like_case))

and destructure_block_field_row_like_block_case ~machine_width:_ index kind
    ({ maps_to; _ } : TG.row_like_block_case) =
  let index = TI.to_int index in
  if 0 <= index && index < Iarray.length maps_to
  then Iarray.get maps_to index
  else MTC.unknown kind

module Var : sig
  type t

  val print : Format.formatter -> t -> unit

  module Map : Container_types.Map with type key = t

  val create : unit -> t
end = struct
  type t = int

  let print = Friendly_name.print

  module Tree = Patricia_tree.Make (struct
    let print = print
  end)

  module Map = Tree.Map

  let create =
    let cnt = ref 0 in
    fun () ->
      incr cnt;
      !cnt
end

type 'a pattern =
  { keep : 'a Var.Map.t;
    unbox : 'a pattern Accessor.Map.t Discriminant.Map.t
  }

let rec print_pattern ppf pattern =
  match
    Var.Map.bindings pattern.keep, Discriminant.Map.bindings pattern.unbox
  with
  | [], [] -> Format.fprintf ppf "_"
  | [(var, _)], [] -> Var.print ppf var
  | [], [(_discriminant, accessors)] ->
    Accessor.Map.print print_pattern ppf accessors
  | keep, unbox ->
    let map ppf unbox =
      Format.pp_print_list ~pp_sep:Format.pp_print_space
        (fun ppf (_discriminant, accessors) ->
          Accessor.Map.print print_pattern ppf accessors)
        ppf unbox
    in
    let vars ppf vars =
      Format.pp_print_list ~pp_sep:Format.pp_print_space
        (fun ppf (var, _) -> Var.print ppf var)
        ppf vars
    in
    Misc.Sexp.(print ppf [a "keep" keep vars; a "unbox" unbox map])

module Pattern : sig
  type 'a t = 'a pattern

  val any : 'a t

  val var : Var.t -> 'a -> 'a t

  val union : f:(Var.t -> 'a -> 'a -> 'a option) -> 'a t -> 'a t -> 'a t

  val print :
    (Format.formatter -> 'a -> unit) -> Format.formatter -> 'a t -> unit

  val untag : 'a t -> 'a t

  type 'a block_field

  val block_field : TI.t -> K.t -> 'a t -> 'a block_field

  val is_int : 'a t -> 'a block_field

  val get_tag : 'a t -> 'a block_field

  val block : ?tag:Tag.t -> 'a block_field list -> 'a t

  type 'a array_field

  val array_field : TI.t -> K.t -> 'a t -> 'a array_field

  val array : 'a array_field list -> 'a t

  type 'a closure_field

  val rec_info : Function_slot.t -> 'a t -> 'a closure_field

  val value_slot : Value_slot.t -> 'a t -> 'a closure_field

  val function_slot : Function_slot.t -> 'a t -> 'a closure_field

  val closure : 'a closure_field list -> 'a t

  val boxed_number : K.Boxable_number.t -> 'a t -> 'a t
end = struct
  type 'a t = 'a pattern

  let rec print print_keep ppf { keep; unbox } =
    Misc.Sexp.print ppf
      [ Misc.Sexp.a "keep" keep (Var.Map.print print_keep);
        Misc.Sexp.a "unbox" unbox
          (Discriminant.Map.print (Accessor.Map.print (print print_keep))) ]

  let any = { keep = Var.Map.empty; unbox = Discriminant.Map.empty }

  let var var value =
    { keep = Var.Map.singleton var value; unbox = Discriminant.Map.empty }

  let unbox discriminant fields =
    { keep = Var.Map.empty;
      unbox =
        Discriminant.Map.singleton discriminant
          (List.fold_left
             (Accessor.Map.disjoint_union ?eq:None ?print:None)
             Accessor.Map.empty fields)
    }

  type 'a block_field = 'a pattern Accessor.Map.t

  type 'a array_field = 'a pattern Accessor.Map.t

  type 'a closure_field = 'a pattern Accessor.Map.t

  let accessor accessor t = Accessor.Map.singleton accessor t

  let untag var = unbox Tagged_immediate [accessor Untag_imm var]

  let is_int t = accessor Is_int t

  let get_tag t = accessor Get_tag t

  let block_field index kind t = accessor (Block_field (index, kind)) t

  let array_field index kind t = accessor (Array_field (index, kind)) t

  let rec_info function_slot t = accessor (Rec_info function_slot) t

  let value_slot value_slot t = accessor (Value_slot value_slot) t

  let function_slot function_slot t = accessor (Function_slot function_slot) t

  let block ?tag fields = unbox (Block tag) fields

  let array fields = unbox Array fields

  let closure fields = unbox Closure fields

  let boxed_number boxable_number t =
    unbox (Boxed_number boxable_number)
      [accessor (Unbox_number boxable_number) t]

  let rec union ~f t1 t2 =
    let keep = Var.Map.union f t1.keep t2.keep in
    let unbox =
      Discriminant.Map.union
        (fun _ a1 a2 ->
          Some (Accessor.Map.union (fun _ t1 t2 -> Some (union ~f t1 t2)) a1 a2))
        t1.unbox t2.unbox
    in
    { keep; unbox }
end

let rec fold_destructuring ~f destructuring env ty acc =
  let machine_width = TE.machine_width env in
  let acc =
    Var.Map.fold (fun id data acc -> f (id, data) ty acc) destructuring.keep acc
  in
  Discriminant.Map.fold
    (fun discriminant accessors acc ->
      let expanded = Expand_head.expand_head env ty in
      Accessor.Map.fold
        (fun accessor accessor_destructuring acc ->
          let accessor_ty =
            destructure_expanded_head ~machine_width discriminant accessor
              expanded
          in
          fold_destructuring ~f accessor_destructuring env accessor_ty acc)
        accessors acc)
    destructuring.unbox acc

type 'a function_type =
  { code_id : Code_id.t;
    rec_info : 'a
  }

let print_field ?prefix:(print_prefix = Format.pp_print_space)
    ?(is_default = fun _ -> false) ?label:(print_label = Format.pp_print_string)
    ?sep:(print_sep = Format.pp_print_space) label prj print ppf r =
  let f = prj r in
  if not (is_default f)
  then
    Format.fprintf ppf "%a@[<hov 1>(%a%a%a)@]" print_prefix () print_label label
      print_sep () print f

let print_fields fields ppf r =
  (Format.pp_print_list ~pp_sep:(fun _ppf () -> ()) (fun ppf fmt -> fmt ppf r))
    ppf fields

let print_record ?label:(print_label = Format.pp_print_string) label fields ppf
    r =
  Format.fprintf ppf "@[<hv 1>(%a%a)@]" print_label label (print_fields fields)
    r

module Function_type = struct
  type 'a t = 'a function_type

  let print pp ppf { code_id; rec_info } =
    print_record "function_type"
      [ print_field "code_id" (fun () -> code_id) Code_id.print;
        print_field "rec_info" (fun () -> rec_info) pp ]
      ppf ()

  let create code_id ~rec_info = { code_id; rec_info }
end

type 'a expr =
  | Identity of 'a
  | Unknown of K.With_subkind.t
  | Tag_imm of 'a expr
  | Nullable of 'a expr
  | Block of
      { is_unique : bool;
        tag : Tag.t;
        shape : K.Block_shape.t;
        alloc_mode : Alloc_mode.For_types.t;
        fields : 'a expr list
      }
  | Closure of
      { exact : bool;
        function_slot : Function_slot.t;
        function_slots_in_set :
          'a expr function_type Or_unknown.t Function_slot.Map.t;
        closure_types_in_set : 'a expr Function_slot.Map.t;
        value_slots_in_set : 'a expr Value_slot.Map.t;
        alloc_mode : Alloc_mode.For_types.t
      }

module Expr = struct
  type 'a t = 'a expr

  let rec print pp ppf = function
    | Identity x -> pp ppf x
    | Unknown kind ->
      Format.fprintf ppf "@[<hv 1>(unknown@ %a)@]" K.With_subkind.print kind
    | Tag_imm expr ->
      Format.fprintf ppf "@[<hv 1>(tag_imm@ %a)@]" (print pp) expr
    | Nullable expr ->
      Format.fprintf ppf "@[<hv 1>(nullable@ %a)@]" (print pp) expr
    | Block _ -> Format.fprintf ppf "@[<hv 1>(block)@]"
    | Closure
        { exact = true;
          function_slot;
          function_slots_in_set;
          closure_types_in_set;
          value_slots_in_set;
          alloc_mode
        } ->
      print_record "closure"
        [ print_field "function_slot"
            (fun () -> function_slot)
            Function_slot.print;
          print_field "all_function_slots_in_set"
            (fun () -> function_slots_in_set)
            (Function_slot.Map.print
               (Or_unknown.print (Function_type.print (print pp))));
          print_field "all_closure_types_in_set"
            (fun () -> closure_types_in_set)
            (Function_slot.Map.print (print pp));
          print_field "all_value_slots_in_set"
            (fun () -> value_slots_in_set)
            (Value_slot.Map.print (print pp));
          print_field "alloc_mode"
            (fun () -> alloc_mode)
            Alloc_mode.For_types.print ]
        ppf ()
    | Closure
        { exact = false;
          function_slot;
          function_slots_in_set;
          closure_types_in_set;
          value_slots_in_set;
          alloc_mode
        } ->
      print_record "closure"
        [ print_field "function_slot"
            (fun () -> function_slot)
            Function_slot.print;
          print_field "at_least_these_function_slots"
            (fun () -> function_slots_in_set)
            (Function_slot.Map.print
               (Or_unknown.print (Function_type.print (print pp))));
          print_field "at_least_these_closure_types"
            (fun () -> closure_types_in_set)
            (Function_slot.Map.print (print pp));
          print_field "at_least_these_value_slots"
            (fun () -> value_slots_in_set)
            (Value_slot.Map.print (print pp));
          print_field "alloc_mode"
            (fun () -> alloc_mode)
            Alloc_mode.For_types.print ]
        ppf ()

  module Function_type = Function_type

  let var var = Identity var

  let unknown kind = Unknown (K.With_subkind.anything kind)

  let unknown_with_subkind kind = Unknown kind

  let tag_immediate naked = Tag_imm naked

  let nullable value = Nullable value

  let immutable_block ~is_unique tag ~shape alloc_mode ~fields =
    Block { is_unique; tag; shape; alloc_mode; fields }

  let exactly_this_closure function_slot
      ~all_function_slots_in_set:function_slots_in_set
      ~all_closure_types_in_set:closure_types_in_set
      ~all_value_slots_in_set:value_slots_in_set alloc_mode =
    Closure
      { exact = true;
        function_slot;
        function_slots_in_set;
        closure_types_in_set;
        value_slots_in_set;
        alloc_mode
      }

  let at_least_this_closure function_slot
      ~at_least_these_function_slots:function_slots_in_set
      ~at_least_these_closure_types:closure_types_in_set
      ~at_least_these_value_slots:value_slots_in_set alloc_mode =
    Closure
      { exact = false;
        function_slot;
        function_slots_in_set;
        closure_types_in_set;
        value_slots_in_set;
        alloc_mode
      }
end

type 'a rewrite =
  | Identity
  | Rewrite of 'a pattern * Var.t expr

module Rule = struct
  type 'a t = 'a rewrite

  let identity = Identity

  let rewrite pattern expr = Rewrite (pattern, expr)
end

module Make (X : sig
  type t

  val print : Format.formatter -> t -> unit

  module Map : Container_types.Map with type key = t

  val in_coercion : t -> t

  val rewrite : t -> TE.t -> TG.t -> t rewrite

  (* CR vlaviron: Not all recursive calls to rewrite_arbitrary_type change the
     metadata. We should enhance the signature with metadata transformers for
     all types of accesses (i.e. array lenghts, ...) to better reflect the
     actual traversal. *)

  val block_slot : ?tag:Tag.t -> t -> TI.t -> TE.t -> TG.t -> t Or_unknown.t

  val array_slot : t -> TI.t -> TE.t -> TG.t -> t Or_unknown.t

  val boxed_number : t -> K.Boxable_number.t -> TE.t -> TG.t -> t Or_unknown.t

  type set_of_closures

  val set_of_closures :
    t -> Function_slot.t -> TE.t -> TG.closures_entry -> set_of_closures

  val rec_info :
    TE.t ->
    set_of_closures ->
    Function_slot.t ->
    Code_id.t ->
    TG.t ->
    t Or_unknown.t

  val value_slot :
    set_of_closures -> Value_slot.t -> TE.t -> TG.t -> t Or_unknown.t

  val function_slot :
    set_of_closures -> Function_slot.t -> TE.t -> TG.t -> t Or_unknown.t
end) =
struct
  open Or_unknown.Let_syntax

  type u =
    { aliases_of_names : (Name.t * K.t) X.Map.t Name.Map.t;
      names_to_process : (Name.t * X.t * K.t * Name.t) list
    }

  let empty = { aliases_of_names = Name.Map.empty; names_to_process = [] }

  let get_canonical_with ({ aliases_of_names; names_to_process } as u) canonical
      kind metadata =
    match Name.Map.find_opt canonical aliases_of_names with
    | None ->
      let aliases_of_names =
        Name.Map.add canonical
          (X.Map.singleton metadata (canonical, kind))
          aliases_of_names
      in
      let names_to_process =
        (canonical, metadata, kind, canonical) :: names_to_process
      in
      canonical, { aliases_of_names; names_to_process }
    | Some aliases_of_name -> (
      match X.Map.find_opt metadata aliases_of_name with
      | Some (name_with_metadata, _kind) -> name_with_metadata, u
      | None ->
        let name_as_string =
          Name.pattern_match canonical ~var:Variable.name
            ~symbol:Symbol.linkage_name_as_string
        in
        let var' = Variable.create name_as_string kind in
        let aliases_of_name =
          X.Map.add metadata (Name.var var', kind) aliases_of_name
        in
        let aliases_of_names =
          Name.Map.add canonical aliases_of_name aliases_of_names
        in
        let names_to_process =
          (canonical, metadata, kind, Name.var var') :: names_to_process
        in
        Name.var var', { aliases_of_names; names_to_process })

  let rec rewrite_expanded_head env acc metadata expanded =
    let acc_ref = ref acc in
    let expanded_or_unknown : _ Or_unknown.t =
      match ET.descr expanded with
      | Unknown -> Unknown
      | Bottom -> Known (ET.bottom_like expanded)
      | Ok (Value ty) ->
        let ty_result, new_acc =
          rewrite_head_of_kind_value env !acc_ref metadata ty
        in
        acc_ref := new_acc;
        let>+ ty = ty_result in
        ET.create_value ty
      | Ok (Naked_immediate head) ->
        let>+ head = rewrite_head_of_kind_naked_immediate head in
        ET.create_naked_immediate head
      | Ok (Naked_float32 head) ->
        let>+ head = rewrite_head_of_kind_naked_float32 head in
        ET.create_naked_float32 head
      | Ok (Naked_float head) ->
        let>+ head = rewrite_head_of_kind_naked_float head in
        ET.create_naked_float head
      | Ok (Naked_int8 head) ->
        let>+ head = rewrite_head_of_kind_naked_int8 head in
        ET.create_naked_int8 head
      | Ok (Naked_int16 head) ->
        let>+ head = rewrite_head_of_kind_naked_int16 head in
        ET.create_naked_int16 head
      | Ok (Naked_int32 head) ->
        let>+ head = rewrite_head_of_kind_naked_int32 head in
        ET.create_naked_int32 head
      | Ok (Naked_int64 head) ->
        let>+ head = rewrite_head_of_kind_naked_int64 head in
        ET.create_naked_int64 head
      | Ok (Naked_nativeint head) ->
        let>+ head = rewrite_head_of_kind_naked_nativeint head in
        ET.create_naked_nativeint head
      | Ok (Naked_vec128 head) ->
        let>+ head = rewrite_head_of_kind_naked_vec128 head in
        ET.create_naked_vec128 head
      | Ok (Naked_vec256 head) ->
        let>+ head = rewrite_head_of_kind_naked_vec256 head in
        ET.create_naked_vec256 head
      | Ok (Naked_vec512 head) ->
        let>+ head = rewrite_head_of_kind_naked_vec512 head in
        ET.create_naked_vec512 head
      | Ok (Naked_mask head) ->
        let>+ head = rewrite_head_of_kind_naked_mask head in
        ET.create_naked_mask head
      | Ok (Rec_info head) ->
        let>+ head = rewrite_head_of_kind_rec_info head in
        ET.create_rec_info head
      | Ok (Region head) ->
        let>+ head = rewrite_head_of_kind_region head in
        ET.create_region head
    in
    match expanded_or_unknown with
    | Known expanded -> expanded, !acc_ref
    | Unknown -> ET.unknown_like expanded, !acc_ref

  and match_pattern pattern env ty acc =
    fold_destructuring pattern env ty (Var.Map.empty, acc)
      ~f:(fun (var, field_metadata) field_ty (sigma, acc) ->
        let field_ty', acc =
          rewrite_arbitrary_type env acc field_metadata field_ty
        in
        Var.Map.add var field_ty' sigma, acc)

  and rewrite_concrete_type_of env acc name kind abs =
    let ty = TE.find env name (Some kind) in
    try rewrite env acc abs ty
    with Misc.Fatal_error as e ->
      let bt = Printexc.get_raw_backtrace () in
      Format.eprintf
        "@[<v 2>@[Context@ is@ rewriting@ concrete@ type@ of@ %a@ with@ \
         abstraction:@]@ @[%a@]@]@."
        Name.print name X.print abs;
      Printexc.raise_with_backtrace e bt

  and rewrite_expr ~machine_width sigma expr =
    match (expr : _ expr) with
    | Identity var -> (
      match Var.Map.find_opt var sigma with
      | Some ty -> ty
      | None -> Misc.fatal_errorf "Variable is not defined: %a" Var.print var)
    | Unknown kind -> MTC.unknown_with_subkind ~machine_width kind
    | Tag_imm field ->
      TG.tag_immediate (rewrite_expr ~machine_width sigma field)
    | Nullable field -> TG.nullable (rewrite_expr ~machine_width sigma field)
    | Block { is_unique; tag; shape; alloc_mode; fields } ->
      let fields = List.map (rewrite_expr ~machine_width sigma) fields in
      MTC.immutable_block ~machine_width ~is_unique tag ~shape alloc_mode
        ~fields
    | Closure
        { exact;
          function_slot;
          function_slots_in_set;
          closure_types_in_set;
          value_slots_in_set;
          alloc_mode
        } ->
      let function_slots_in_set =
        Function_slot.Map.map
          (Or_unknown.map ~f:(fun { code_id; rec_info } ->
               TG.Function_type.create code_id
                 ~rec_info:(rewrite_expr ~machine_width sigma rec_info)))
          function_slots_in_set
      in
      let closure_types_in_set =
        Function_slot.Map.map
          (rewrite_expr ~machine_width sigma)
          closure_types_in_set
      in
      let value_slots_in_set =
        Value_slot.Map.map
          (rewrite_expr ~machine_width sigma)
          value_slots_in_set
      in
      if exact
      then
        MTC.exactly_this_closure function_slot
          ~all_function_slots_in_set:function_slots_in_set
          ~all_closure_types_in_set:closure_types_in_set
          ~all_value_slots_in_set:value_slots_in_set alloc_mode
      else
        MTC.at_least_this_closure function_slot
          ~at_least_these_function_slots:function_slots_in_set
          ~at_least_these_closure_types:closure_types_in_set
          ~at_least_these_value_slots:value_slots_in_set alloc_mode

  and rewrite env acc abs ty =
    match X.rewrite abs env ty with
    | Identity ->
      let expanded = Expand_head.expand_head env ty in
      let expanded, acc = rewrite_expanded_head env acc abs expanded in
      (* Make sure to prefer alias type over singleton types, as this allows
         more reification in the downstream compilation units. *)
      let ty = ET.to_type expanded in
      let ty =
        match TG.must_be_singleton ty with
        | None -> ty
        | Some const -> TG.alias_type_of (TG.kind ty) (Simple.const const)
      in
      ty, acc
    | Rewrite (pattern, expr) -> (
      try
        let sigma, acc = match_pattern pattern env ty acc in
        rewrite_expr ~machine_width:(TE.machine_width env) sigma expr, acc
      with Misc.Fatal_error as e ->
        let bt = Printexc.get_raw_backtrace () in
        Format.eprintf
          "@[<v 2>Context is performing rewrite rule:@ @[%a ->@ %a@]@]@."
          print_pattern pattern (Expr.print Var.print) expr;
        Format.eprintf "@[<v>Context is rewriting type:@;<1 2>@[%a@]@]@."
          TG.print ty;
        Printexc.raise_with_backtrace e bt)

  and rewrite_arbitrary_type_or_unknown env acc (abs : _ Or_unknown.t) ty =
    match abs with
    | Or_unknown.Unknown -> More_type_creators.unknown_like ty, acc
    | Or_unknown.Known abs -> rewrite_arbitrary_type env acc abs ty

  and rewrite_arbitrary_type env acc abs ty =
    match TG.get_alias_opt ty with
    | Some alias ->
      let canonical =
        TE.get_canonical_simple_exn ~min_name_mode:Name_mode.in_types env alias
      in
      Simple.pattern_match canonical
        ~const:(fun const ->
          (* CR bclement: unlike for names, we don't have a cache for constants.
             This means that if we ever try to rewrite a constant to something
             that also contain the same constant with the same abstraction, we
             will loop.

             This is highly unlikely to occur, however -- constants are
             typically only going to be rewritten with either constants, or an
             unknown type. *)
          let ty = MTC.type_for_const const in
          rewrite env acc abs ty)
        ~name:(fun name ~coercion ->
          let coercion, acc =
            let acc_ref = ref acc in
            let coercion =
              Coercion.map_depth_variables coercion ~f:(fun variable ->
                  if
                    not
                      (Compilation_unit.equal
                         (Variable.compilation_unit variable)
                         (Current_unit.get_cu_exn ()))
                  then variable
                  else
                    let canonical_var, acc =
                      get_canonical_with !acc_ref (Name.var variable) K.rec_info
                        (X.in_coercion abs)
                    in
                    acc_ref := acc;
                    match Name.must_be_var_opt canonical_var with
                    | Some var -> var
                    | None ->
                      Misc.fatal_error
                        "Canonical name of depth variable is a symbol")
            in
            coercion, !acc_ref
          in
          let canonical_with_metadata, acc =
            (* Do not rewrite the types of names coming from other compilation
               units, since we can't re-define them and it's hard to think of a
               situation where it would be useful anyways.

               Note that simply skipping them here means that we lose any more
               precise type that we would have for these variables in the
               current compilation unit, but this should be rare at top level
               (which is where this API is intended to be used). *)
            if
              not
                (Compilation_unit.equal
                   (Name.compilation_unit name)
                   (Current_unit.get_cu_exn ()))
            then canonical, acc
            else
              let canonical_name, acc =
                get_canonical_with acc name (TG.kind ty) abs
              in
              let simple = Simple.name canonical_name in
              Simple.with_coercion simple coercion, acc
          in
          TG.alias_type_of (TG.kind ty) canonical_with_metadata, acc)
    | None -> (
      try rewrite env acc abs ty
      with Misc.Fatal_error as e ->
        let bt = Printexc.get_raw_backtrace () in
        Format.eprintf
          "@[<v 2>@[Context@ is@ rewriting@ anonymous@ nested@ type@ with@ \
           abstraction:@]@ @[%a@]@]@."
          X.print abs;
        Printexc.raise_with_backtrace e bt)

  and rewrite_head_of_kind_value env acc metadata head :
      TG.head_of_kind_value Or_unknown.t * _ =
    let ({ non_null; is_null } : TG.head_of_kind_value) = head in
    let is_null : TG.is_null =
      match is_null with
      | Not_null -> Not_null
      | Maybe_null { is_null = _ } -> Maybe_null { is_null = None }
    in
    match non_null with
    | Unknown | Bottom -> Known { non_null; is_null }, acc
    | Ok non_null ->
      let non_null, acc =
        rewrite_head_of_kind_value_non_null env acc metadata non_null
      in
      Known { non_null = Ok non_null; is_null }, acc

  and rewrite_head_of_kind_value_non_null env acc metadata
      (head : TG.head_of_kind_value_non_null) =
    match head with
    | Variant
        { blocks;
          immediates;
          extensions = _;
          is_unique;
          is_int = _;
          get_tag = _
        } ->
      let blocks, acc =
        match blocks with
        | Unknown -> blocks, acc
        | Known blocks ->
          let blocks, acc =
            rewrite_row_like_for_blocks env acc metadata blocks
          in
          Or_unknown.Known blocks, acc
      in
      let immediates, acc =
        match immediates with
        | Unknown -> immediates, acc
        | Known immediates ->
          let immediates, acc =
            rewrite_arbitrary_type env acc metadata immediates
          in
          Or_unknown.Known immediates, acc
      in
      (* Drop extensions because it's not clear what to do *)
      (* CR bclement: We should probably have fields for [is_int] and [get_tag]
         now. *)
      ( TG.Head_of_kind_value_non_null.create_variant ~is_unique ~blocks
          ~immediates ~extensions:No_extensions ~is_int:None ~get_tag:None,
        acc )
    | Mutable_block { alloc_mode = _ } -> head, acc
    | Boxed_float32 (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_float32 env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_float32 ty alloc_mode, acc
    | Boxed_float (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_float env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_float ty alloc_mode, acc
    | Boxed_int32 (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_int32 env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_int32 ty alloc_mode, acc
    | Boxed_int64 (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_int64 env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_int64 ty alloc_mode, acc
    | Boxed_nativeint (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_nativeint env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_nativeint ty alloc_mode, acc
    | Boxed_vec128 (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_vec128 env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_vec128 ty alloc_mode, acc
    | Boxed_vec256 (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_vec256 env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_vec256 ty alloc_mode, acc
    | Boxed_vec512 (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_vec512 env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_vec512 ty alloc_mode, acc
    | Boxed_mask (ty, alloc_mode) ->
      let field_metadata =
        X.boxed_number metadata K.Boxable_number.Naked_mask env ty
      in
      let ty, acc =
        rewrite_arbitrary_type_or_unknown env acc field_metadata ty
      in
      TG.Head_of_kind_value_non_null.create_boxed_mask ty alloc_mode, acc
    | Closures { by_function_slot; alloc_mode } ->
      let by_function_slot, acc =
        rewrite_row_like_for_closures env acc metadata by_function_slot
      in
      ( TG.Head_of_kind_value_non_null.create_closures by_function_slot
          alloc_mode,
        acc )
    | String _ -> head, acc
    | Array { element_kind; length; contents; alloc_mode } ->
      let length, acc = rewrite_arbitrary_type env acc metadata length in
      let contents, acc =
        match contents with
        | Known (Immutable { fields }) ->
          let fields, acc =
            rewrite_int_indexed_product ~slot:X.array_slot env acc metadata
              fields
          in
          Or_unknown.Known (TG.Immutable { fields }), acc
        | Unknown | Known Mutable -> contents, acc
      in
      ( TG.Head_of_kind_value_non_null.create_array_with_contents ~element_kind
          ~length contents alloc_mode,
        acc )

  and rewrite_head_of_kind_naked_immediate
      (head : TG.head_of_kind_naked_immediate) : _ Or_unknown.t =
    match TG.Head_of_kind_naked_immediate.descr head with
    | { naked_immediates; inverse_relations = _ } ->
      (* CR bclement: keep inverse_relations *)
      Or_unknown.Known
        (TG.Head_of_kind_naked_immediate.from_descr_non_empty
           { naked_immediates; inverse_relations = TG.Relation.Map.empty })

  and rewrite_head_of_kind_naked_float32 head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_float head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_int8 head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_int16 head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_int32 head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_int64 head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_nativeint head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_vec128 head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_vec256 head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_vec512 head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_naked_mask head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_rec_info head : _ Or_unknown.t =
    Or_unknown.Known head

  and rewrite_head_of_kind_region () : _ Or_unknown.t = Or_unknown.Known ()

  and rewrite_row_like_for_blocks env acc metadata
      ({ known_tags; other_tags; alloc_mode } : TG.row_like_for_blocks) =
    let known_tags, acc =
      Tag.Map.fold
        (fun tag case (known_tags, acc) ->
          let case, acc =
            match (case : _ TG.row_like_case Or_unknown.t) with
            | Unknown -> case, acc
            | Known { maps_to; env_extension = _; index } ->
              let maps_to, acc =
                rewrite_int_indexed_product
                  ~slot:(fun t index env ty -> X.block_slot ~tag t index env ty)
                  env acc metadata maps_to
              in
              (* Drop env extension because it is not clear what to do. *)
              ( Or_unknown.Known
                  (TG.Row_like_case.create ~maps_to
                     ~env_extension:TG.Env_extension.empty ~index),
                acc )
          in
          Tag.Map.add tag case known_tags, acc)
        known_tags (Tag.Map.empty, acc)
    in
    let other_tags, acc =
      match (other_tags : _ TG.row_like_case Or_bottom.t) with
      | Bottom -> Or_bottom.Bottom, acc
      | Ok { maps_to; env_extension = _; index } ->
        let maps_to, acc =
          rewrite_int_indexed_product
            ~slot:(fun t index env ty -> X.block_slot t index env ty)
            env acc metadata maps_to
        in
        ( Or_bottom.Ok
            (TG.Row_like_case.create ~maps_to
               ~env_extension:TG.Env_extension.empty ~index),
          acc )
    in
    TG.Row_like_for_blocks.create_raw ~known_tags ~other_tags ~alloc_mode, acc

  and rewrite_row_like_for_closures env acc metadata
      ({ known_closures } : TG.row_like_for_closures) =
    let known_closures, acc =
      Function_slot.Map.fold
        (fun function_slot
             ({ maps_to; env_extension = _; index } : _ TG.row_like_case)
             (known_closures, acc) ->
          let set_of_closures_metadata =
            X.set_of_closures metadata function_slot env maps_to
          in
          let maps_to, acc =
            rewrite_closures_entry env acc set_of_closures_metadata maps_to
          in
          let row_like_case =
            TG.Row_like_case.create ~maps_to
              ~env_extension:TG.Env_extension.empty ~index
          in
          Function_slot.Map.add function_slot row_like_case known_closures, acc)
        known_closures
        (Function_slot.Map.empty, acc)
    in
    TG.Row_like_for_closures.create_raw ~known_closures, acc

  and rewrite_closures_entry env acc metadata
      ({ function_types; closure_types; value_slot_types } : TG.closures_entry)
      =
    let function_types, acc =
      Function_slot.Map.fold
        (fun function_slot function_type (function_types, acc) ->
          let function_type, acc =
            match (function_type : _ Or_unknown.t) with
            | Unknown -> function_type, acc
            | Known function_type ->
              (* XXX: Code_of_closure field *)
              (* Path does not change for function types within the entry *)
              let function_type, acc =
                rewrite_function_type env acc metadata function_slot
                  function_type
              in
              Or_unknown.Known function_type, acc
          in
          Function_slot.Map.add function_slot function_type function_types, acc)
        function_types
        (Function_slot.Map.empty, acc)
    in
    let closure_types, acc =
      rewrite_function_slot_indexed_product env acc metadata closure_types
    in
    let value_slot_types, acc =
      rewrite_value_slot_indexed_product env acc metadata value_slot_types
    in
    ( TG.Closures_entry.create ~function_types ~closure_types ~value_slot_types,
      acc )

  and rewrite_function_slot_indexed_product env acc metadata
      ({ function_slot_components_by_index } : TG.function_slot_indexed_product)
      =
    let function_slot_components_by_index, acc =
      Function_slot.Map.fold
        (fun function_slot function_slot_ty
             (function_slot_components_by_index, acc) ->
          let function_slot_metadata =
            X.function_slot metadata function_slot env function_slot_ty
          in
          let function_slot_ty', acc =
            rewrite_arbitrary_type_or_unknown env acc function_slot_metadata
              function_slot_ty
          in
          ( Function_slot.Map.add function_slot function_slot_ty'
              function_slot_components_by_index,
            acc ))
        function_slot_components_by_index
        (Function_slot.Map.empty, acc)
    in
    ( TG.Product.Function_slot_indexed.create function_slot_components_by_index,
      acc )

  and rewrite_value_slot_indexed_product env acc metadata
      ({ value_slot_components_by_index } : TG.value_slot_indexed_product) =
    let value_slot_components_by_index, acc =
      Value_slot.Map.fold
        (fun value_slot value_slot_ty (value_slot_components_by_index, acc) ->
          let value_slot_metadata =
            X.value_slot metadata value_slot env value_slot_ty
          in
          let value_slot_ty', acc =
            rewrite_arbitrary_type_or_unknown env acc value_slot_metadata
              value_slot_ty
          in
          ( Value_slot.Map.add value_slot value_slot_ty'
              value_slot_components_by_index,
            acc ))
        value_slot_components_by_index
        (Value_slot.Map.empty, acc)
    in
    TG.Product.Value_slot_indexed.create value_slot_components_by_index, acc

  and rewrite_int_indexed_product ~slot env acc metadata fields =
    let (acc, _), fields =
      Iarray.fold_left_map
        (fun (acc, index) field_ty ->
          let field_metadata = slot metadata index env field_ty in
          let field_ty', acc =
            rewrite_arbitrary_type_or_unknown env acc field_metadata field_ty
          in
          (acc, TI.(add index (one (TE.machine_width env)))), field_ty')
        (acc, TI.of_int (TE.machine_width env) 0)
        fields
    in
    fields, acc

  and rewrite_function_type env acc metadata function_slot
      ({ code_id; rec_info } : TG.function_type) =
    let rec_info_metadata =
      X.rec_info env metadata function_slot code_id rec_info
    in
    let rec_info, acc =
      rewrite_arbitrary_type_or_unknown env acc rec_info_metadata rec_info
    in
    TG.Function_type.create code_id ~rec_info, acc

  let rewrite_in_depth env acc new_types =
    let rec loop { aliases_of_names; names_to_process } new_types =
      match names_to_process with
      | [] -> new_types, aliases_of_names
      | _ :: _ ->
        let new_types, acc =
          List.fold_left
            (fun (new_types, acc)
                 (name_before_rewrite, abs, kind, name_after_rewrite) ->
              let ty, acc =
                rewrite_concrete_type_of env acc name_before_rewrite kind abs
              in
              let new_types = Name.Map.add name_after_rewrite ty new_types in
              new_types, acc)
            (new_types, { aliases_of_names; names_to_process = [] })
            names_to_process
        in
        loop acc new_types
    in
    loop acc new_types

  let rewrite_env_extension_with_extra_variables env live_vars extension bind_to
      =
    let base_env =
      TE.create ~resolver:(TE.resolver env)
        ~machine_width:(TE.machine_width env)
    in
    let base_env =
      TE.with_code_age_relation base_env (TE.code_age_relation env)
    in
    let base_env =
      Symbol.Set.fold
        (fun symbol base_env ->
          let bound_name = Bound_name.create_symbol symbol in
          let base_env = TE.add_definition base_env bound_name K.value in
          base_env)
        (TE.defined_symbols env) base_env
    in
    let env =
      Variable.Map.fold
        (fun var (_, kind) env ->
          let bound_name =
            Bound_name.create_var
              (Bound_var.create var Flambda_debug_uid.none Name_mode.normal)
          in
          TE.add_definition env bound_name kind)
        live_vars env
    in
    let env =
      ME.use_meet_env ~meet_expanded_head:(Meet.meet_expanded_head ()) env
        ~f:(fun env ->
          ME.add_env_extension_with_extra_variables
            ~meet_expanded_head:(Meet.meet_expanded_head ())
            env extension)
    in
    let sbs, base_env, new_types, acc =
      Variable.Map.fold
        (fun var (thing, kind) (sbs, base_env, new_types, acc) ->
          let name = Name.var var in
          let ty = TG.alias_type_of kind (Simple.name name) in
          fold_destructuring thing env ty (sbs, base_env, new_types, acc)
            ~f:(fun (var, (name, abs)) ty (sbs, base_env, new_types, acc) ->
              (* CR bclement: use existing name if [ty] is an alias *)
              let var' = Variable.create name (TG.kind ty) in
              let ty', acc = rewrite_arbitrary_type_or_unknown env acc abs ty in
              let bound_name =
                Bound_name.create_var
                  (Bound_var.create var' Flambda_debug_uid.none Name_mode.normal)
              in
              let base_env =
                TE.add_definition base_env bound_name (TG.kind ty')
              in
              let new_types = Name.Map.add (Name.var var') ty' new_types in
              Var.Map.add var var' sbs, base_env, new_types, acc))
        live_vars
        (Var.Map.empty, base_env, Name.Map.empty, empty)
    in
    let new_types, aliases_of_names = rewrite_in_depth env acc new_types in
    let base_env =
      Name.Map.fold
        (fun _name aliases_of_name base_env ->
          X.Map.fold
            (fun _metadata (name_after_rewrite, kind) base_env ->
              Name.pattern_match name_after_rewrite
                ~symbol:(fun _ -> base_env)
                ~var:(fun var_after_rewrite ->
                  if
                    TE.mem ~min_name_mode:Name_mode.in_types base_env
                      (Name.var var_after_rewrite)
                  then base_env
                  else
                    let bound_name =
                      Bound_name.create_var
                        (Bound_var.create var_after_rewrite
                           Flambda_debug_uid.none Name_mode.in_types)
                    in
                    TE.add_definition base_env bound_name kind))
            aliases_of_name base_env)
        aliases_of_names base_env
    in
    let final_env =
      ME.use_meet_env ~meet_expanded_head:(Meet.meet_expanded_head ()) base_env
        ~f:(fun env ->
          Name.Map.fold
            (fun name ty env ->
              ME.add_equation env name ty
                ~meet_expanded_head:(Meet.meet_expanded_head ()))
            new_types env)
    in
    let subst var =
      match Var.Map.find_opt var sbs with
      | Some v ->
        Name.var v, TE.find final_env (Name.var v) (Some (Variable.kind v))
      | None -> Misc.fatal_error "Not defined [subst]"
    in
    let to_keep =
      Var.Map.fold
        (fun _ var acc -> Variable.Set.add var acc)
        sbs Variable.Set.empty
    in
    let teev =
      Expand_head.make_suitable_for_environment final_env
        (All_variables_except to_keep) (List.map subst bind_to)
    in
    sbs, teev

  let rewrite env symbol_abstraction =
    (* CR vlaviron for bclement: This should share more code with
       [rewrite_env_extension_with_extra_variables] above. *)
    let base_env =
      TE.create ~resolver:(TE.resolver env)
        ~machine_width:(TE.machine_width env)
    in
    let base_env =
      TE.with_code_age_relation base_env (TE.code_age_relation env)
    in
    let base_env, acc =
      Symbol.Set.fold
        (fun symbol (base_env, acc) ->
          let abs = symbol_abstraction symbol in
          let aliases_of_names =
            Name.Map.add (Name.symbol symbol)
              (X.Map.singleton abs (Name.symbol symbol, K.value))
              acc.aliases_of_names
          in
          let names_to_process =
            (Name.symbol symbol, abs, K.value, Name.symbol symbol)
            :: acc.names_to_process
          in
          let bound_name = Bound_name.create_symbol symbol in
          let base_env = TE.add_definition base_env bound_name K.value in
          base_env, { aliases_of_names; names_to_process })
        (TE.defined_symbols env) (base_env, empty)
    in
    let new_types, aliases_of_names = rewrite_in_depth env acc Name.Map.empty in
    let base_env =
      Name.Map.fold
        (fun _name aliases_of_name base_env ->
          X.Map.fold
            (fun _metadata (name_after_rewrite, kind) base_env ->
              Name.pattern_match name_after_rewrite
                ~symbol:(fun _ -> base_env)
                ~var:(fun var_after_rewrite ->
                  let bound_name =
                    Bound_name.create_var
                      (Bound_var.create var_after_rewrite Flambda_debug_uid.none
                         Name_mode.in_types)
                  in
                  TE.add_definition base_env bound_name kind))
            aliases_of_name base_env)
        aliases_of_names base_env
    in
    ME.use_meet_env ~meet_expanded_head:(Meet.meet_expanded_head ()) base_env
      ~f:(fun env ->
        Name.Map.fold
          (fun name ty env ->
            ME.add_equation env name ty
              ~meet_expanded_head:(Meet.meet_expanded_head ()))
          new_types env)
end
