(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2023 OCamlPro SAS                                    *)
(*   Copyright 2014--2023 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

module K = Flambda_kind
module KS = Flambda_kind.With_subkind

module Component = struct
  type _ t =
    | Singleton : KS.t -> [> ] t
    | Unboxed_product : [`Complex] t list -> [> `Complex] t
    | Unknown : [> `Unknown] t

  let rec equal_ignoring_subkinds : type uc1 uc2. uc1 t -> uc2 t -> bool =
   fun t1 t2 ->
    match t1, t2 with
    | Singleton kind1, Singleton kind2 ->
      KS.equal (KS.erase_subkind kind1) (KS.erase_subkind kind2)
    | Unboxed_product ts1, Unboxed_product ts2 ->
      Misc.Stdlib.List.equal equal_ignoring_subkinds ts1 ts2
    | Unknown, Unknown -> true
    | (Singleton _ | Unboxed_product _ | Unknown), _ -> false

  let rec equal_exact : type uc1 uc2. uc1 t -> uc2 t -> bool =
   fun t1 t2 ->
    match t1, t2 with
    | Singleton kind1, Singleton kind2 -> KS.equal kind1 kind2
    | Unboxed_product ts1, Unboxed_product ts2 ->
      Misc.Stdlib.List.equal equal_exact ts1 ts2
    | Unknown, Unknown -> true
    | (Singleton _ | Unboxed_product _ | Unknown), _ -> false

  let rec print : type uc. Format.formatter -> uc t -> unit =
   fun ppf t ->
    match t with
    | Singleton kind -> KS.print ppf kind
    | Unboxed_product [] -> Format.pp_print_string ppf "void"
    | Unknown -> Format.pp_print_string ppf "unknown"
    | Unboxed_product ts ->
      Format.fprintf ppf "@[<hov 1>%t#%t(%a)@]" Flambda_colours.unboxed_product
        Flambda_colours.pop
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.fprintf ppf " @<1>\u{2a2f} ")
           print)
        ts

  let rec unarize : type uc. uc t -> KS.t list =
   fun t ->
    match t with
    | Singleton kind -> [kind]
    | Unboxed_product [] -> []
    | Unboxed_product ts -> List.concat_map unarize ts
    | Unknown -> Misc.fatal_error "Cannot unarize an unknown arity component"

  let component : [`Unarized] t -> KS.t =
   fun t -> match t with Singleton kind -> kind

  let component_if_singleton : type uc. uc t -> KS.t option =
   fun t ->
    match t with
    | Singleton kind -> Some kind
    | Unboxed_product _ -> None
    | Unknown -> Misc.fatal_error "Cannot inspect an unknown arity component"

  (* Returns [None] if there are too few kinds. Any kinds left over are
     returned. *)
  let rec with_unarized_kinds : type uc.
      uc t -> KS.t list -> (uc t * KS.t list) option =
   fun t kinds ->
    match t with
    | Singleton _ -> (
      match kinds with
      | kind :: kinds -> Some (Singleton kind, kinds)
      | [] -> None)
    | Unboxed_product ts -> (
      match with_unarized_kinds_list ts kinds with
      | None -> None
      | Some (ts, kinds) -> Some (Unboxed_product ts, kinds))
    | Unknown ->
      Misc.fatal_error "Cannot replace the kinds of an unknown arity component"

  and with_unarized_kinds_list : type uc.
      uc t list -> KS.t list -> (uc t list * KS.t list) option =
   fun ts kinds ->
    match ts with
    | [] -> Some ([], kinds)
    | t :: ts -> (
      match with_unarized_kinds t kinds with
      | None -> None
      | Some (t, kinds) -> (
        match with_unarized_kinds_list ts kinds with
        | None -> None
        | Some (ts, kinds) -> Some (t :: ts, kinds)))

  let rec fold : type uc.
      init:'acc ->
      singleton:('acc -> KS.t -> 'acc) ->
      unboxed_product:(outer:'acc -> inner:'acc -> 'acc) ->
      uc t ->
      'acc =
   fun ~init ~singleton ~unboxed_product t ->
    match t with
    | Singleton kind -> singleton init kind
    | Unboxed_product ts ->
      List.fold_left
        (fun outer t ->
          let inner = fold ~init ~singleton ~unboxed_product t in
          unboxed_product ~outer ~inner)
        init ts
    | Unknown -> Misc.fatal_error "Cannot fold over an unknown arity component"
end

type 'uc t = 'uc Component.t list

module Component_for_creation = struct
  type 'uc t = 'uc Component.t =
    | Singleton : KS.t -> [> ] t
    | Unboxed_product : [`Complex] t list -> [> `Complex] t
    | Unknown : [> `Unknown] t

  let rec from_lambda (layout : Lambda.layout) ~machine_width =
    match layout with
    | Pvalue vk -> Singleton (KS.from_lambda_value_kind vk ~machine_width)
    | Punboxed_float Unboxed_float64 -> Singleton KS.naked_float
    | Punboxed_float Unboxed_float32 -> Singleton KS.naked_float32
    | Punboxed_or_untagged_integer Untagged_int8 -> Singleton KS.naked_int8
    | Punboxed_or_untagged_integer Untagged_int16 -> Singleton KS.naked_int16
    | Punboxed_or_untagged_integer Unboxed_int32 -> Singleton KS.naked_int32
    | Punboxed_or_untagged_integer Unboxed_int64 -> Singleton KS.naked_int64
    | Punboxed_or_untagged_integer Untagged_int -> Singleton KS.naked_immediate
    | Punboxed_or_untagged_integer Unboxed_nativeint ->
      Singleton KS.naked_nativeint
    | Punboxed_vector Unboxed_vec128 -> Singleton KS.naked_vec128
    | Punboxed_vector Unboxed_vec256 -> Singleton KS.naked_vec256
    | Punboxed_vector Unboxed_vec512 -> Singleton KS.naked_vec512
    | Punboxed_mask -> Singleton KS.naked_mask
    | Pvoid -> Unboxed_product []
    | Punboxed_product layouts ->
      Unboxed_product (List.map (from_lambda ~machine_width) layouts)
    | Pbottom -> Unboxed_product []
    | Ptop ->
      Misc.fatal_errorf
        "Cannot convert %a to Flambda_arity.Component_for_creation"
        Printlambda.layout layout
    | Psplicevar ident -> Lambda.fatal_error_unevaluated_splice_var ident
end

let nullary = []

let create t = t

let create_singletons t = List.map (fun kind -> Component.Singleton kind) t

let print ppf t =
  Format.fprintf ppf "@[%a@]"
    (Format.pp_print_list Component.print ~pp_sep:(fun ppf () ->
         Format.fprintf ppf " @<1>\u{2a2f} "))
    t

let fold ~init ~component ~singleton ~unboxed_product t =
  List.fold_left
    (fun outer c ->
      let inner = Component.fold ~init ~singleton ~unboxed_product c in
      component ~outer ~inner)
    init t

let fold_per_parameter ~init ~singleton ~unboxed_product t =
  List.map (Component.fold ~init ~singleton ~unboxed_product) t

let singleton_component_per_parameter t =
  List.map Component.component_if_singleton t

let equal_ignoring_subkinds : type uc1 uc2. uc1 t -> uc2 t -> bool =
 fun t1 t2 -> Misc.Stdlib.List.equal Component.equal_ignoring_subkinds t1 t2

let equal_exact : type uc1 uc2. uc1 t -> uc2 t -> bool =
 fun t1 t2 -> Misc.Stdlib.List.equal Component.equal_exact t1 t2

let is_one_param_of_kind_value : type uc. uc t -> bool =
 fun t ->
  match t with
  | [Component.Singleton kind] when K.equal (KS.kind kind) K.value -> true
  | [] | (Singleton _ | Unboxed_product _ | Unknown) :: _ -> false

let unknown = [Component.Unknown]

let known (t : [`Complex | `Unknown] t) : [`Complex] t option =
  List.fold_right
    (fun (component : [`Complex | `Unknown] Component.t) known ->
      match component, known with
      | Singleton kind, Some known -> Some (Component.Singleton kind :: known)
      | Unboxed_product ts, Some known ->
        Some (Component.Unboxed_product ts :: known)
      | Unknown, _ | _, None -> None)
    t (Some [])

let with_unknown (t : [`Complex] t) : [`Complex | `Unknown] t =
  List.map
    (fun (component : [`Complex] Component.t) :
         [`Complex | `Unknown] Component.t ->
      match component with
      | Singleton kind -> Singleton kind
      | Unboxed_product ts -> Unboxed_product ts)
    t

let receiving_arity t = match known t with Some t -> t | None -> []

let is_instance_ignoring_subkinds t ~of_ =
  match known of_ with
  | None -> true
  | Some of_ -> equal_ignoring_subkinds t of_

let unarize t = t |> List.map Component.unarize |> List.concat

let unarized_components (t : [`Unarized] t) = List.map Component.component t

let unarize_per_parameter t = t |> List.map Component.unarize

let unarize_t t = t |> unarize |> create_singletons

let with_unarized_kinds t kinds =
  let print_kinds ppf kinds =
    Format.pp_print_list ~pp_sep:Format.pp_print_space KS.print ppf kinds
  in
  match Component.with_unarized_kinds_list t kinds with
  | Some (t, []) -> t
  | None ->
    Misc.fatal_errorf
      "with_unarized_kinds: too few kinds (%d, but %d expected)@ for arity \
       %a:@ %a"
      (List.length kinds)
      (List.length (unarize t))
      print t print_kinds kinds
  | Some (_, _ :: _) ->
    Misc.fatal_errorf
      "with_unarized_kinds: too many kinds (%d, but %d expected)@ for arity \
       %a:@ %a"
      (List.length kinds)
      (List.length (unarize t))
      print t print_kinds kinds

let fresh_idents_unarized t ~id =
  List.mapi
    (fun n kind ->
      let ident =
        Ident.create_local
          (Printf.sprintf "%s_unboxed%d" (Ident.canonical_name id) n)
      in
      ident, kind)
    (unarize t)

let cardinal_unarized t = List.length (unarize t)

let num_params t = List.length t

let group_by_parameter t l =
  let shape = unarize_per_parameter t in
  let rec unflatten shape l =
    match shape, l with
    | [], [] -> []
    | [], _ :: _ -> Misc.fatal_error "group_by_parameter: too many arguments"
    | [] :: shape, _ -> [] :: unflatten shape l
    | (_ :: _) :: _, [] ->
      Misc.fatal_error "group_by_parameter: too few arguments"
    | (_ :: rest) :: shape, arg :: args -> (
      match unflatten (rest :: shape) args with
      | [] -> assert false
      | h :: q -> (arg :: h) :: q)
  in
  unflatten shape l

let from_lambda_list layouts ~machine_width =
  layouts
  |> List.map (Component_for_creation.from_lambda ~machine_width)
  |> create

let partially_apply t ~num_non_unarized_params_provided =
  if
    num_non_unarized_params_provided < 0
    (* We allow the case where all of the parameters are applied, to make this
       function more general. *)
    || num_non_unarized_params_provided > List.length t
  then
    Misc.fatal_errorf "Bad num_non_unarized_params_provided (%d): %a"
      num_non_unarized_params_provided print t
  else snd (Misc.Stdlib.List.split_at num_non_unarized_params_provided t)

let concat t1 t2 = t1 @ t2
