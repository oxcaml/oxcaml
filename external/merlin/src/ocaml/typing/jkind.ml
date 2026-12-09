(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                Chris Casinghino, Jane Street, New York                 *)
(*                                                                        *)
(*   Copyright 2021 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Mode
open Jkind_types
open Types
open Jkind_axis
module Jkind0 = Btype.Jkind0
module Fmt = Format_doc

[@@@warning "+9"]

let print_type_expr : type_expr Fmt.printer ref = ref (fun _ _ -> assert false)

let set_print_type_expr p = print_type_expr := p

let format_type_expr ppf ty = !print_type_expr ppf ty

let raw_type_expr : (Format.formatter -> type_expr -> unit) ref =
  ref (fun _ _ -> assert false)

let set_raw_type_expr p = raw_type_expr := p

module Nonempty_list = Misc.Nonempty_list

module Bounds_mask = struct
  type t = Axis_lattice.t

  let bot = Axis_lattice.bot

  let join = Axis_lattice.join

  let meet = Axis_lattice.meet

  let residual = Axis_lattice.co_sub

  let meet_externality = Axis_lattice.meet_externality

  let imply = Axis_lattice.imply

  let le = Axis_lattice.leq

  let of_axis_set = Axis_lattice.of_axis_set

  let equal = Axis_lattice.equal

  let is_empty t = Axis_lattice.equal t Axis_lattice.bot

  let print ppf t = Format.pp_print_string ppf (Axis_lattice.to_string t)
end

(* A *sort* is the information the middle/back ends need to be able to
   compile a manipulation (storing, passing, etc) of a runtime value. *)
module Sort = struct
  include Jkind_types.Sort

  let new_var = Btype.new_sort_var

  let instance_with ~level = instance_with ~new_var:(fun () -> new_var ~level)
end

type sort = Sort.t

module Sub_failure_reason = Jkind0.Violation.Sub_failure_reason

module Sub_result = struct
  type t =
    | Equal
    | Less
    | Not_le of Sub_failure_reason.t Nonempty_list.t

  let[@inline] of_le_result ~failure_reason (le_result : Misc.Le_result.t) =
    match le_result with
    | Less -> Less
    | Equal -> Equal
    | Not_le -> Not_le (failure_reason ())

  let[@inline] combine sr1 sr2 =
    match sr1, sr2 with
    | Equal, Equal -> Equal
    | Equal, Less | Less, Equal | Less, Less -> Less
    | Not_le reasons1, Not_le reasons2 ->
      Not_le Nonempty_list.(reasons1 @ reasons2)
    | Not_le reasons, _ | _, Not_le reasons -> Not_le reasons

  let require_le = function
    | Less | Equal -> Ok ()
    | Not_le reason -> Error reason

  let is_le t = require_le t |> Result.is_ok
end

module Scannable_axes = struct
  include Jkind_types.Scannable_axes

  let le sa1 sa2 = Misc.Le_result.is_le (less_or_equal sa1 sa2)

  (* A scannable axis annotation can only lower, so [base] is only a valid
     prefix when [actual <= base] on every axis. If it's not, return [None]. *)
  let to_string_list_diff
      ~base:{ nullability = n_against; separability = s_against }
      { nullability; separability } =
    let nullability_diff =
      match Nullability.less_or_equal nullability n_against with
      | Equal -> Some []
      | Less -> Some [Nullability.to_string nullability]
      | Not_le -> None
    in
    let separability_diff =
      match Separability.less_or_equal separability s_against with
      | Equal -> Some []
      | Less -> Some [Separability.to_string separability]
      | Not_le -> None
    in
    Misc.Stdlib.List.some_if_all_elements_are_some
      [separability_diff; nullability_diff]
    |> Option.map List.concat

  let to_string_list sa =
    Option.value (to_string_list_diff ~base:max sa) ~default:[]

  let debug_print ppf { nullability; separability } =
    Fmt.fprintf ppf "@[{ nullability = %a;@ separability = %a }@]"
      Nullability.print nullability Separability.print separability
end

(* A *layout* of a type describes the way values of that type are stored at
   runtime, including details like width, register convention, calling
   convention, etc. A layout may be *representable* or *unrepresentable*.  The
   middle/back ends are unable to cope with values of types with an
   unrepresentable layout. The only unrepresentable layout is `any`, which is
   the top of the layout lattice. *)
module Layout = struct
  include Jkind_types.Layout

  type nonrec 'sort t = 'sort t =
    | Sort of 'sort * Scannable_axes.t
    | Product of 'sort t list
    | Any of Scannable_axes.t
    | Addressable of 'sort t
    | Box of 'sort t * Scannable_axes.t

  type level_error = Sort.level_error =
    | Rigid
    | Escape of Path.t

  type error = Sort.error =
    | Incompatible
    | Level of level_error

  module Const = struct
    include Jkind_types.Layout.Const

    let rec of_sort_const (s : Sort.Const.t) sa =
      match s with
      | Base b -> Static.of_base b sa
      | Product consts ->
        product (List.map (fun s -> of_sort_const s sa) consts)
      | Univar uv -> univar uv sa
      | Genvar v -> genvar v sa
      | Addressable s -> addressable (of_sort_const s sa)

    let rec equal_up_to_root_scannable_axes c1 c2 =
      match c1, c2 with
      | Base (b1, _), Base (b2, _) -> Sort.equal_base b1 b2
      | Any _, Any _ -> true
      | Product cs1, Product cs2 -> List.equal equal cs1 cs2
      | Univar (uv1, _), Univar (uv2, _) ->
        (* [equal_up_to_root_scannable_axes] is only used to choose which
           abbreviation to use for printing, so physical equality suffices here.
           [Sort.equal_univar_univar] is not available from this module. *)
        uv1 == uv2
      | Genvar (v1, _), Genvar (v2, _) -> v1 == v2
      | Addressable c1, Addressable c2 -> equal_up_to_root_scannable_axes c1 c2
      | Box (l1, _), Box (l2, _) -> equal l1 l2
      | ( ( Base _ | Any _ | Product _ | Univar _ | Genvar _ | Addressable _
          | Box _ ),
          _ ) ->
        false

    (* Compute how to print the layout [scannable sa] *)
    let format_scannable_layout ~include_redundant_scannable_axes
        (sa : Scannable_axes.t) =
      let scannable_layout_abbrevs : (string * Scannable_axes.t) list =
        (* CR-someday rtjoa: This somewhat-duplicative list exists because we
           don't have a notion of layout abbreviations (and in general, conflate
           layouts and kinds-with-max-crossing). *)
        (* We pick the abbreviation requiring the fewest annotations, with ties
           broken by order in this list. So when annotating separability anyway
           we get [value_or_null non_float] rather than [value_maybe_null
           non_float]. *)
        [ "value", Scannable_axes.value_axes;
          ( "value_or_null",
            { nullability = Maybe_null; separability = Maybe_separable } );
          ( "value_maybe_separable",
            { nullability = Non_null; separability = Maybe_separable } );
          ( "value_maybe_null",
            { nullability = Maybe_null; separability = Separable } ) ]
      in
      let diff_against (_, base) =
        Scannable_axes.to_string_list_diff ~base sa
      in
      let shorter_diff (_, d1) (_, d2) =
        Int.compare (List.length d1) (List.length d2)
      in
      let sorted =
        List.filter_map
          (fun abbrev -> Option.map (fun d -> abbrev, d) (diff_against abbrev))
          scannable_layout_abbrevs
        |> List.stable_sort shorter_diff
      in
      match sorted with
      | ((name, _), diff) :: _ ->
        let axes =
          if include_redundant_scannable_axes
          then Scannable_axes.to_string_list sa
          else diff
        in
        name :: axes
      | [] ->
        (* [value_or_null] is max on every axis, so at least it should work *)
        Misc.fatal_error "Jkind.Layout.Const.format_scannable_layout"

    let to_string t ~include_redundant_scannable_axes =
      let rec to_string nested (t : t) =
        match t with
        | Any sa -> String.concat " " ("any" :: Scannable_axes.to_string_list sa)
        | Base (Scannable, sa) ->
          String.concat " "
            (format_scannable_layout ~include_redundant_scannable_axes sa)
        | Base (b, _) -> Sort.to_string_base b
        | Product ts ->
          String.concat ""
            [ (if nested then "(" else "");
              String.concat " & " (List.map component_to_string ts);
              (if nested then ")" else "") ]
        | Univar ({ name = n }, sa) ->
          let name = match n with Some n -> n | None -> "_" in
          String.concat " " (name :: Scannable_axes.to_string_list sa)
        | Genvar (v, sa) ->
          String.concat " "
            (Sort.to_string_genvar v :: Scannable_axes.to_string_list sa)
        | Addressable t -> to_string true t ^ " addressable"
        | Box (t, sa) ->
          let axes =
            if include_redundant_scannable_axes
            then Scannable_axes.to_string_list sa
            else
              Scannable_axes.to_string_list
                (Scannable_axes.residual (implied_box_axes t) sa)
          in
          String.concat " " ((to_string true t ^ " box") :: axes)
      and component_to_string t =
        if is_surely_addressable t
        then to_string true (strip_head_addressable t)
        else to_string true t ^ " inherit"
      in
      to_string false t

    let to_string_verbose = to_string ~include_redundant_scannable_axes:true

    let to_string = to_string ~include_redundant_scannable_axes:false

    let rec has_component ~component t =
      equal component t
      ||
      match t with
      | Base _ | Any _ | Univar _ | Genvar _ -> false
      | Product ts -> List.exists (has_component ~component) ts
      | Addressable t -> has_component ~component t
      | Box (t, _) -> has_component ~component t

    let rec has_genvar = function
      | Genvar _ -> true
      | Product ts -> List.exists has_genvar ts
      | Base _ | Any _ | Univar _ -> false
      | Addressable t -> has_genvar t
      | Box (t, _) -> has_genvar t

    module Debug_printers = struct
      open Format

      let t ppf t = fprintf ppf "%s" (to_string t)
    end
  end

  module Debug_printers = struct
    open Format

    let rec t format_sort ppf = function
      | Any sa ->
        fprintf ppf "Any %a" (Fmt.compat Scannable_axes.debug_print) sa
      | Sort (s, sa) ->
        fprintf ppf "Sort (%a, %a)" format_sort s
          (Fmt.compat Scannable_axes.debug_print)
          sa
      | Product ts ->
        fprintf ppf "Product [ %a ]"
          (pp_print_list
             ~pp_sep:(fun ppf () -> Format.fprintf ppf ";@ ")
             (t format_sort))
          ts
      | Addressable t' -> fprintf ppf "Addressable (%a)" (t format_sort) t'
      | Box (t', sa) ->
        fprintf ppf "Box (%a, %a)" (t format_sort) t'
          (Fmt.compat Scannable_axes.debug_print)
          sa
  end

  let rec get : Sort.t t -> Sort.Flat.t t =
    let rec flatten_sort (s : Sort.t) sa : Sort.Flat.t t =
      match Sort.get_desc s with
      | Var v ->
        if Sort.is_genvar v
        then Sort (Genvar v, sa)
        else Sort (Var (Sort.Var.get_id v), sa)
      | Base b -> Sort (Base b, sa)
      | Product sorts ->
        Product (List.map (fun s -> flatten_sort s Scannable_axes.max) sorts)
      | Univar x -> Sort (Univar x, sa)
      | Addressable s -> Addressable (flatten_sort s sa)
    in
    function
    | Any sa -> Any sa
    | Sort (s, sa) -> flatten_sort s sa
    | Product ts -> Product (List.map get ts)
    | Addressable t -> Addressable (get t)
    | Box (t, sa) -> Box (get t, sa)

  let rec strip_head_addressable : Sort.t t -> Sort.t t = function
    | Addressable t -> strip_head_addressable t
    | Sort (s, sa) as t ->
      let s' = Sort.strip_head_addressable s in
      if s' == s then t else Sort (s', sa)
    | (Any _ | Product _ | Box _) as t -> t

  let rec is_surely_addressable_flat : Sort.Flat.t t -> bool = function
    | Addressable _ -> true
    | Box _ -> true
    | Any _ -> false
    | Sort (Sort.Flat.Base b, _) -> Sort.base_is_addressable b
    | Sort ((Sort.Flat.Var _ | Sort.Flat.Genvar _ | Sort.Flat.Univar _), _) ->
      false
    | Product ts -> List.for_all is_surely_addressable_flat ts

  let rec strip_head_addressable_flat : Sort.Flat.t t -> Sort.Flat.t t =
    function
    | Addressable t -> strip_head_addressable_flat t
    | (Sort _ | Product _ | Any _ | Box _) as t -> t

  (* Filling sort variables in [t] can only lower [implied_box_axes t].

     Using this function in kind checking is a source of incompleteness, as we
     might treat a variable as failing a scannable axes constraint, even though
     it could have been filled in later. To make this complete, we need to be
     able to record [< scannable SA unbox] constraints.
  *)
  let implied_box_axes t =
    match get_const t with
    | Some t -> Const.implied_box_axes t
    | None ->
      (* Treating non-concrete layouts as implying no axes here is conservative.

         E.g., all boxed addressable products are [non_float], but we don't
         reflect this if they contain a non-concrete layout, as that would
         commit to the scannable axes of future boxed layouts, and complicate
         the implementation. We can always strengthen this if it's too
         restrictive. *)
      Scannable_axes.max

  (* The scannable axes of [Box (t, sa)] *)
  let box_scannable_axes t sa = Scannable_axes.meet (implied_box_axes t) sa

  let rec implied_externality : Sort.t t -> Externality.t = function
    | Any _ -> Internal
    | Sort (s, { separability; nullability = _ }) ->
      Sort.implied_externality ~separability s
    | Product ts ->
      List.fold_left
        (fun acc t -> Externality.join acc (implied_externality t))
        Externality.min ts
    | Addressable t -> implied_externality t
    | Box (t, sa) ->
      Sort.implied_externality
        ~separability:(box_scannable_axes t sa).separability Sort.scannable

  let rec equate_or_equal ~allow_mutation t1 t2 =
    let ( let* ) = Result.bind in
    match t1, t2 with
    | Sort (s1, sa1), Sort (s2, sa2) ->
      let* () = Sort.equate ~allow_mutation s1 s2 in
      if
        Sort.is_scannable_or_var s1
        (* CR layouts-scannable: if [s1] and [s2] are both unfilled sort
            variables, and [sa1 <> sa2], then they should _not_ be equal,
            even though they would be in the case that the sort variables
            aren't filled with [value].
            It is possible the unifying that (now shared) sort variable with
            [value] would lead to better error reporting. For now, it just
            (conservatively) concludes that they are not equal. *)
      then if Scannable_axes.equal sa1 sa2 then Ok () else Error Incompatible
      else Ok ()
    | Product ts, Sort (sort, _) | Sort (sort, _), Product ts ->
      (* CR-someday jbachurski: This might mutate [sort] even if
         [allow_mutation] is [false]. *)
      let* sorts = Sort.decompose_into_product sort (List.length ts) in
      let sorts = List.map (fun x -> Sort (x, Scannable_axes.max)) sorts in
      Misc.Stdlib.List.fold_left2_result ~unequal_lengths:Incompatible
        (fun () -> equate_or_equal ~allow_mutation)
        () ts sorts
    | Product ts1, Product ts2 ->
      Misc.Stdlib.List.fold_left2_result ~unequal_lengths:Incompatible
        (fun () -> equate_or_equal ~allow_mutation)
        () ts1 ts2
    | Any sa1, Any sa2 ->
      if Scannable_axes.equal sa1 sa2 then Ok () else Error Incompatible
    | Addressable l1, Addressable l2 ->
      (* Incomplete; see the [Addressable] cases in [Sort.equate]. *)
      equate_or_equal ~allow_mutation
        (strip_head_addressable l1)
        (strip_head_addressable l2)
    | Box (l1, sa1), Box (l2, sa2) ->
      (* This is incomplete: see [implied_box_axes]. To do our best, we first
         equate [l1 = l2], because that could result in better implied scannable
         axes for the boxes. *)
      let* () = equate_or_equal ~allow_mutation l1 l2 in
      if
        Scannable_axes.equal
          (box_scannable_axes l1 sa1)
          (box_scannable_axes l2 sa2)
      then Ok ()
      else Error Incompatible
    | Addressable l1, ((Any _ | Sort _ | Product _ | Box _) as t2)
    | ((Any _ | Sort _ | Product _ | Box _) as t2), Addressable l1 ->
      let* () = constrain_below_addressable ~allow_mutation t2 in
      equate_or_equal ~allow_mutation (Addressable l1) (Addressable t2)
    | (Any _ | Sort _ | Product _ | Box _), _ -> Error Incompatible

  let rec get_root_scannable_axes : _ t -> Scannable_axes.t option = function
    | Any sa -> Some sa
    | Sort (b, sa) -> if Sort.is_scannable_or_var b then Some sa else None
    | Product _ -> None
    | Addressable t -> get_root_scannable_axes t
    | Box (t, sa) -> Some (box_scannable_axes t sa)

  let rec is_scannable_or_var : _ t -> bool = function
    | Any _ -> false
    | Sort (b, _) -> Sort.is_scannable_or_var b
    | Product _ -> false
    | Addressable t -> is_scannable_or_var t
    | Box _ -> true

  (* only meets at the root, meaning products are left unchanged. *)
  let rec meet_root_scannable_axes t sa =
    match t with
    | Any sa' -> Any (Scannable_axes.meet sa sa')
    | Sort (s, sa') -> Sort (s, Scannable_axes.meet sa sa')
    | Product _ -> t
    | Addressable t' -> Addressable (meet_root_scannable_axes t' sa)
    | Box (t', sa') -> Box (t', Scannable_axes.meet sa sa')

  module Less_or_equal = struct
    type t =
      | Less
      | Equal

    let combine t1 t2 =
      match t1, t2 with Less, _ | _, Less -> Less | Equal, Equal -> Equal

    let of_le_result : Misc.Le_result.t -> (t, error) result = function
      | Less -> Ok Less
      | Equal -> Ok Equal
      | Not_le -> Error Incompatible
  end

  let rec sub t1 t2 : (Less_or_equal.t, error) result =
    let open Misc.Stdlib.Monad.Result.Syntax in
    match t1, t2 with
    | Addressable l1, Addressable l2 ->
      (* Incomplete; see the [Addressable] cases in [Sort.equate]. *)
      sub (strip_head_addressable l1) (strip_head_addressable l2)
    | Addressable l1, Any _ ->
      (* Instead of [l1 addressable < any], we solve [l1 < any]
         except return [Less] when the latter would return [Equal],
         as [any] is strictly above every addressable layout. *)
      let+ _ = sub (strip_head_addressable l1) t2 in
      Less_or_equal.Less
    | Addressable _, (Sort _ | Product _ | Box _) ->
      let* () = constrain_above_addressable ~allow_mutation:true t2 in
      sub t1 (Addressable t2)
    | (Any _ | Sort _ | Product _ | Box _), Addressable _ ->
      let* () = constrain_below_addressable ~allow_mutation:true t1 in
      sub (Addressable t1) t2
    | Box (l1, sa1), Box (l2, sa2) ->
      (* Constrain the payloads first, as in [equate_or_equal]. *)
      let+ contents = sub l1 l2
      and+ axes =
        Scannable_axes.less_or_equal
          (box_scannable_axes l1 sa1)
          (box_scannable_axes l2 sa2)
        |> Less_or_equal.of_le_result
      in
      Less_or_equal.combine contents axes
    | Box (l1, sa1), Sort (s2, sa2) ->
      (* A box kind lies strictly below a scannable kind with the same
           scannable axes, so cap the result at [Less] *)
      let+ () = Sort.equate ~allow_mutation:true s2 Sort.scannable
      and+ result =
        Scannable_axes.less_or_equal (box_scannable_axes l1 sa1) sa2
        |> Less_or_equal.of_le_result
      in
      Less_or_equal.combine result Less
    | Box (l1, sa1), Any sa2 ->
      let+ result =
        Scannable_axes.less_or_equal (box_scannable_axes l1 sa1) sa2
        |> Less_or_equal.of_le_result
      in
      Less_or_equal.combine result Less
    | Box _, Product _ -> Error Incompatible
    | (Any _ | Sort _ | Product _), Box _ -> Error Incompatible
    | Any sa1, Any sa2 ->
      Scannable_axes.less_or_equal sa1 sa2 |> Less_or_equal.of_le_result
    | Sort (sort, sa1), Any sa2 ->
      (* CR layouts-scannable: If [sort] has not been filled and
         [sa1] </= [sa2], we conservatively say that it is [Not_le].
         They can still become equal, though, in the case where [sort] is
         filled in with anything other than [value]. Unifying [sort] with
         [value] could potentially yield better error messages. Another
         option could be to add to the [Layout_disagreement] type. *)
      if Sort.is_scannable_or_var sort && not (Scannable_axes.le sa1 sa2)
      then Error Incompatible
      else Ok Less
    | Product _, Any _ -> Ok Less
    | Any _, _ -> Error Incompatible
    | Sort (s1, sa1), Sort (s2, sa2) ->
      let* () = Sort.equate ~allow_mutation:true s1 s2 in
      if Sort.is_scannable_or_var s1
      then Scannable_axes.less_or_equal sa1 sa2 |> Less_or_equal.of_le_result
      else Ok Less_or_equal.Equal
    | Product ts1, Product ts2 -> sub_product ts1 ts2
    | Product ts1, Sort (s2, _) ->
      let* ts2 = Sort.decompose_into_product s2 (List.length ts1) in
      sub_product ts1 (List.map (fun s2 -> Sort (s2, Scannable_axes.max)) ts2)
    | Sort (s1, _), Product ts2 ->
      let* ts1 = Sort.decompose_into_product s1 (List.length ts2) in
      sub_product (List.map (fun s1 -> Sort (s1, Scannable_axes.max)) ts1) ts2

  and sub_product ts1 ts2 =
    Misc.Stdlib.List.fold_left2_result ~unequal_lengths:Incompatible
      (fun acc t1 t2 -> sub t1 t2 |> Result.map (Less_or_equal.combine acc))
      Less_or_equal.Equal ts1 ts2

  let sub t1 t2 : Sub_result.t =
    match sub t1 t2 with
    | Ok Less -> Less
    | Ok Equal -> Equal
    | Error reason -> Not_le [Layout_disagreement reason]

  let rec intersection t1 t2 : (sort t, error) result =
    let open Misc.Stdlib.Monad.Result.Syntax in
    let products ts1 ts2 =
      let+ ts =
        Misc.Stdlib.List.fold_left2_result ~unequal_lengths:Incompatible
          (fun ts t1 t2 ->
            let+ t = intersection t1 t2 in
            t :: ts)
          [] ts1 ts2
      in
      Product (List.rev ts)
    in
    match t1, t2 with
    | _, Any sa2 -> Ok (meet_root_scannable_axes t1 sa2)
    | Any sa1, _ -> Ok (meet_root_scannable_axes t2 sa1)
    | Addressable l1, Addressable l2 ->
      (* The meet of two addressable layouts is addressable. Incomplete; see
         the [Addressable] cases in [Sort.equate]. *)
      Result.map
        (fun l -> Addressable l)
        (intersection (strip_head_addressable l1) (strip_head_addressable l2))
    | Addressable l1, ((Sort _ | Product _ | Box _) as t2)
    | ((Sort _ | Product _ | Box _) as t2), Addressable l1 ->
      let* () = constrain_above_addressable ~allow_mutation:true t2 in
      intersection (Addressable l1) (Addressable t2)
    | Box (l1, sa1), Box (l2, sa2) ->
      Result.map
        (fun l -> Box (l, Scannable_axes.meet sa1 sa2))
        (intersection l1 l2)
    | Box (l, sa), Sort (s, sa') | Sort (s, sa'), Box (l, sa) ->
      let+ () = Sort.equate ~allow_mutation:true s Sort.scannable in
      Box (l, Scannable_axes.meet sa sa')
    | Box _, Product _ | Product _, Box _ -> Error Incompatible
    | Sort (s1, sa1), Sort (s2, sa2) ->
      let* () = Sort.equate ~allow_mutation:true s1 s2 in
      Ok (Sort (s1, Scannable_axes.meet sa1 sa2))
    | Product ts1, Product ts2 -> products ts1 ts2
    | Product ts, Sort (sort, _) | Sort (sort, _), Product ts ->
      let* sorts = Sort.decompose_into_product sort (List.length ts) in
      products ts (List.map (fun x -> Sort (x, Scannable_axes.max)) sorts)

  let rec default_to_scannable_and_get : _ Layout.t -> Const.t = function
    | Any sa -> Const.any sa
    | Sort (s, sa) ->
      Const.of_sort_const (Sort.default_to_scannable_and_get s) sa
    | Product p -> Const.product (List.map default_to_scannable_and_get p)
    | Addressable t -> Const.addressable (default_to_scannable_and_get t)
    | Box (t, sa) -> Const.box (default_to_scannable_and_get t) sa

  let format ppf layout =
    let pp_string_list ppf lst =
      Fmt.pp_print_list
        ~pp_sep:(fun f () -> Fmt.fprintf f " ")
        Fmt.pp_print_string ppf lst
    in
    let rec pp_element ~nested ppf : _ Layout.t -> unit = function
      | Any sa -> pp_string_list ppf ("any" :: Scannable_axes.to_string_list sa)
      | Sort (s, sa) -> (
        match Sort.get_desc s with
        | Base Scannable ->
          pp_string_list ppf
            (Const.format_scannable_layout
               ~include_redundant_scannable_axes:false sa)
        | Var _ ->
          let sort_var_str = Fmt.asprintf "%a" Sort.format s in
          pp_string_list ppf (sort_var_str :: Scannable_axes.to_string_list sa)
        | Addressable s -> pp_element ~nested ppf (Addressable (Sort (s, sa)))
        | Product _ when nested -> Fmt.fprintf ppf "(%a)" Sort.format s
        | Base _ | Product _ | Univar _ ->
          (* Scannable axes aren't relevant in these cases *)
          Fmt.fprintf ppf "%a" Sort.format s)
      | Product ts ->
        let pp_sep ppf () = Fmt.fprintf ppf "@ & " in
        Fmt.pp_nested_list ~nested ~pp_element:pp_component ~pp_sep ppf ts
      | Addressable t ->
        if is_surely_addressable t
        then pp_element ~nested ppf t
        else Fmt.fprintf ppf "%a addressable" (pp_element ~nested:true) t
      | Box (t, sa) ->
        let axes =
          Scannable_axes.to_string_list
            (Scannable_axes.residual (implied_box_axes t) sa)
        in
        Fmt.fprintf ppf "%a %a" (pp_element ~nested:true) t pp_string_list
          ("box" :: axes)
    and pp_component ~nested ppf t =
      if is_surely_addressable t
      then pp_element ~nested ppf (strip_head_addressable t)
      else Fmt.fprintf ppf "%a inherit" (pp_element ~nested:true) t
    in
    pp_element ~nested:false ppf layout

  let rec generalize ~current_level : _ Layout.t -> unit = function
    | Sort (sort, _) -> Sort.generalize ~current_level sort
    | Product layouts -> List.iter (generalize ~current_level) layouts
    | Any _ -> ()
    | Addressable t -> generalize ~current_level t
    | Box (t, _) -> generalize ~current_level t

  let rec update_level level : _ Layout.t -> (unit, level_error) result =
    function
    | Any _ -> Ok ()
    | Sort (s, _) -> Sort.update_level level s
    | Product ts -> Misc.Stdlib.List.iter_until_error ~f:(update_level level) ts
    | Addressable t -> update_level level t
    | Box (t, _) -> update_level level t

  let of_new_sort_var ~level sa =
    let sort = Sort.(of_var (new_var ~level)) in
    Sort (sort, sa), sort
end

module Externality = Externality
module Nullability = Nullability

module History = struct
  include Jkind_intf.History

  let is_imported t =
    match t.history with Creation Imported -> true | _ -> false

  (* CR layouts: Anything that returns false here could probably just be removed,
     but let's keep the info around at least during development. *)
  let is_informative t =
    match t.history with Creation Imported -> false | _ -> true

  let update_reason t reason = { t with history = Creation reason }

  let with_warning t = { t with has_warned = true }

  let has_warned t = t.has_warned
end

(******************************)
(*** user errors ***)

type error =
  | Insufficient_level :
      { jkind : Parsetree.jkind_annotation;
        required_layouts_level : Language_extension.maturity
      }
      -> error
  | Multiple_jkinds of
      { from_annotation : Parsetree.jkind_annotation;
        from_attribute : Builtin_attributes.jkind_attribute Location.loc
      }
  | Unknown_kind_modifier of string
  | Unimplemented_syntax
  | With_on_right : (_ * allowed) History.annotation_context -> error
  | Abstract_kind_in_product
  | Inherit_outside_product
  | Box_on_abstract_kind of Path.t

module Error : sig
  type exn += private In_context of Location.t * error

  module Result : sig
    type e

    type 'a t = ('a, e) result

    val error : loc:Location.t -> error -> _ t

    (** Convert the result to an option. In the error case, always record an
        exception. If type recovery is off, the error is raised. If on, it is
        logged, and [None] is returned. *)
    val to_opt_exn : 'a t -> 'a option
  end

  val log_or_raise : loc:Location.t -> error -> unit

  val log_and_raise : loc:Location.t -> error -> 'a
end = struct
  type exn += In_context of Location.t * error

  let log_and_raise ~loc err =
    Typing_recovery.log_and_raise (In_context (loc, err))

  let log_or_raise ~loc err =
    Typing_recovery.log_or_raise (In_context (loc, err))

  module Result = struct
    type e = Location.t * error

    type 'a t = ('a, e) result

    let to_opt_exn (t : _ t) =
      match t with
      | Ok x -> Some x
      | Error (loc, err) ->
        log_or_raise ~loc err;
        None

    let error ~loc err : _ t = Error (loc, err)
  end

  let () =
    Typing_recovery.register_recoverable (function
      | In_context _ -> true
      | _ -> false)
end

(******************************)
module Mod_bounds = struct
  include Jkind0.Mod_bounds

  let less_or_equal t1 t2 =
    let[@inline] modal_less_or_equal ax : Sub_result.t =
      let a = t1 |> crossing |> (Crossing.proj [@inlined hint]) ax in
      let b = t2 |> crossing |> (Crossing.proj [@inlined hint]) ax in
      match
        ( (Crossing.Per_axis.le [@inlined hint]) ax a b,
          (Crossing.Per_axis.le [@inlined hint]) ax b a )
      with
      | true, true -> Equal
      | true, false -> Less
      | false, _ -> Not_le [Axis_disagreement (Pack (Modal ax))]
    in
    let[@inline] axis_less_or_equal ~le ~axis a b : Sub_result.t =
      match le a b, le b a with
      | true, true -> Equal
      | true, false -> Less
      | false, _ -> Not_le [Axis_disagreement axis]
    in
    Sub_result.combine (modal_less_or_equal (Comonadic Areality))
    @@ Sub_result.combine (modal_less_or_equal (Monadic Uniqueness))
    @@ Sub_result.combine (modal_less_or_equal (Comonadic Linearity))
    @@ Sub_result.combine (modal_less_or_equal (Monadic Contention))
    @@ Sub_result.combine (modal_less_or_equal (Comonadic Portability))
    @@ Sub_result.combine (modal_less_or_equal (Comonadic Forkable))
    @@ Sub_result.combine (modal_less_or_equal (Comonadic Yielding))
    @@ Sub_result.combine (modal_less_or_equal (Comonadic Statefulness))
    @@ Sub_result.combine (modal_less_or_equal (Monadic Visibility))
    @@ Sub_result.combine (modal_less_or_equal (Monadic Staticity))
    @@ axis_less_or_equal ~le:Externality.le ~axis:(Pack (Nonmodal Externality))
         (externality t1) (externality t2)

  let[@inline] get (type a) ~(axis : a Axis.t) t : a =
    match axis with
    | Modal ax -> t |> crossing |> (Crossing.proj [@inlined hint]) ax
    | Nonmodal Externality -> externality t

  (** Get all axes that are set to max *)
  let get_max_axes t =
    let[@inline] add_if b ax axis_set =
      if b then Axis_set.add axis_set ax else axis_set
    in
    let[@inline] add_crossing_if ax axis_set =
      if
        Crossing.Per_axis.(
          (le [@inlined hint]) ax ((max [@inlined hint]) ax)
            ((Crossing.proj [@inlined hint]) ax (crossing t)))
      then Axis_set.add axis_set (Modal ax)
      else axis_set
    in
    Axis_set.empty
    |> add_crossing_if (Comonadic Areality)
    |> add_crossing_if (Comonadic Linearity)
    |> add_crossing_if (Monadic Uniqueness)
    |> add_crossing_if (Comonadic Portability)
    |> add_crossing_if (Monadic Contention)
    |> add_crossing_if (Comonadic Forkable)
    |> add_crossing_if (Comonadic Yielding)
    |> add_crossing_if (Comonadic Statefulness)
    |> add_crossing_if (Monadic Visibility)
    |> add_crossing_if (Monadic Staticity)
    |> add_if
         (Externality.le Externality.max (externality t))
         (Nonmodal Externality)

  let saturated_mask t mask =
    if Bounds_mask.equal mask Axis_lattice.bot
    then Bounds_mask.bot
    else Bounds_mask.meet (to_axis_lattice t) mask

  let meet_externality e t =
    let capped = Externality.meet (externality t) e in
    if Externality.equal capped (externality t)
    then t
    else set_externality capped t

  let join_axis_lattice t bounds =
    Bounds_mask.join (to_axis_lattice t) bounds |> of_axis_lattice

  let relax_by_mask_r t mask =
    if Bounds_mask.equal mask Axis_lattice.top
    then t
    else if Bounds_mask.equal mask Axis_lattice.bot
    then max
    else Axis_lattice.imply mask (to_axis_lattice t) |> of_axis_lattice

  let is_max_within_mask t mask =
    if Bounds_mask.equal mask Axis_lattice.bot
    then true
    else if Bounds_mask.equal mask Axis_lattice.top
    then is_max t
    else Bounds_mask.le mask (saturated_mask t mask)

  let to_mode_crossing t = crossing t
end

module With_bounds = struct
  include Jkind0.With_bounds

  module Type_info = struct
    include With_bounds_type_info

    let print ppf { bounds_mask } =
      let open Format in
      fprintf ppf "@[{ bounds_mask = %a }@]" Bounds_mask.print bounds_mask

    let printable_bounds_mask ~mod_bounds ~implied_externality
        ~type_info:{ bounds_mask = explicit_bounds_mask } =
      (* Contributions covered by direct bounds can be restored for printing. *)
      Mod_bounds.to_axis_lattice mod_bounds
      |> Bounds_mask.join explicit_bounds_mask
      |> Bounds_mask.imply
           (Bounds_mask.meet_externality implied_externality Axis_lattice.top)

    let has_non_id_modalities ~mod_bounds ~implied_externality ~type_info =
      let bounds_mask =
        printable_bounds_mask ~mod_bounds ~implied_externality ~type_info
      in
      not (Bounds_mask.equal bounds_mask Axis_lattice.top)
  end

  let to_best_eff_map = function
    | No_with_bounds -> With_bounds_types.empty
    | With_bounds bounds -> bounds

  let to_list : type d. d with_bounds -> _ = function
    | No_with_bounds -> []
    | With_bounds tys -> tys |> With_bounds_types.to_seq |> List.of_seq

  open Allowance

  let map (type l r) f : (l * r) t -> (l * r) t = function
    | No_with_bounds -> No_with_bounds
    | With_bounds tys -> With_bounds (With_bounds_types.map f tys)

  let debug_print_types ppf tys =
    let open Format in
    pp_print_seq
      ~pp_sep:(fun ppf () -> fprintf ppf ";@ ")
      (fun ppf (ty, ti) ->
        fprintf ppf "@[(%a, %a)@]" !raw_type_expr ty Type_info.print ti)
      ppf
      (With_bounds_types.to_seq tys)

  let debug_print (type l r) ppf : (l * r) t -> _ =
    let open Format in
    function
    | No_with_bounds -> fprintf ppf "No_with_bounds"
    | With_bounds tys ->
      fprintf ppf "With_bounds @[[%a]@]" debug_print_types tys

  let join_bounds =
    With_bounds_types.merge (fun _ ti1 ti2 ->
        match ti1, ti2 with
        | None, None -> None
        | Some ti, None -> Some ti
        | None, Some ti -> Some ti
        | Some ti1, Some ti2 -> Some (Type_info.join ti1 ti2))

  (* You might think that we can only do joins on the left. But that's not true!
     We can join constants. The important thing is that the allowances of both
     arguments are the same and that they match the result: this will mean that
     if we have any with_bounds in either argument, the result is an l-With_bounds, as
     required. This might change once we have arrow kinds, but we'll deal with
     that when we get there. *)
  let join (type l r) (bag1 : (l * r) t) (bag2 : (l * r) t) : (l * r) t =
    match bag1, bag2 with
    | No_with_bounds, No_with_bounds -> No_with_bounds
    | No_with_bounds, b -> b
    | b, No_with_bounds -> b
    | With_bounds tys1, With_bounds tys2 -> With_bounds (join_bounds tys1 tys2)

  let meet (type l1 l2) (bag1 : (l1 * allowed) t) (bag2 : (l2 * allowed) t) :
      (l1 * allowed) t =
    match bag1, bag2 with No_with_bounds, No_with_bounds -> No_with_bounds

  let add type_expr type_info bounds =
    match bounds with
    | No_with_bounds ->
      With_bounds (With_bounds_types.singleton type_expr type_info)
    | With_bounds bounds -> With_bounds (add_bound type_expr type_info bounds)

  let modalities_of_bounds_mask bounds_mask =
    let modal_modality =
      bounds_mask |> Axis_lattice.to_mode_crossing |> Crossing.to_modality
    in
    let externality = Axis_lattice.externality bounds_mask in
    let nonmodal_axes =
      if Externality.equal externality Externality.max
      then []
      else [Fmt.asprintf "%a" Externality.print externality]
    in
    modal_modality, nonmodal_axes

  let format_bounds_mask ppf bounds_mask =
    let modal_modality, nonmodal_axes = modalities_of_bounds_mask bounds_mask in
    let modal_axes =
      Modality.Const.diff Modality.Const.id modal_modality
      |> List.map (fun (Modality.Atom (axis, modality)) ->
          Fmt.asprintf "%a" (Modality.Per_axis.print axis) modality)
    in
    match modal_axes @ nonmodal_axes with
    | [] -> ()
    | axes ->
      Fmt.fprintf ppf " @@@@ %a"
        Fmt.(pp_print_list ~pp_sep:pp_print_space pp_print_string)
        axes

  let format (type l r) ppf (t : (l * r) t) =
    match t with
    | No_with_bounds -> ()
    | With_bounds wbs ->
      let bounds =
        wbs |> With_bounds_types.to_seq
        |> Seq.map (fun (ty, ({ bounds_mask } : With_bounds_type_info.t)) ->
            Fmt.asprintf "with %a%a" !print_type_expr ty format_bounds_mask
              bounds_mask)
        |> List.of_seq
        (* HACK: we pre-format the types as strings so we so we can sort them
           lexicographically, because otherwise the order of printed [with]s is
           nondeterministic. This is sad, but we'd need deterministic sorting of types to
           work around it.

           CR aspsmith: remove this (and the same HACK in Oprint) if we ever add
           deterministic, semantic type comparison *)
        |> List.sort String.compare
      in
      Fmt.(
        fprintf ppf "%a"
          (pp_print_list ~pp_sep:pp_print_space pp_print_string)
          bounds)

  let to_seq (type l r) (t : (l * r) t) =
    match t with
    | No_with_bounds -> Seq.empty
    | With_bounds tys -> With_bounds_types.to_seq tys
end

(******************************)
(* context *)

type jkind_context =
  { jkind_of_type : Types.type_expr -> Types.jkind_l option;
    is_abstract : Path.t -> bool;
    lookup_type : Path.t -> Types.type_declaration option
  }

module Base = struct
  let kconstr_strings p sa (op : Jkind_types.Kind_operator.t) =
    let op_strs = match op with Id -> [] | Addressable -> ["addressable"] in
    Path.name p :: (Scannable_axes.to_string_list sa @ op_strs)

  let to_string layout_to_string = function
    | Layout l -> layout_to_string l
    | Kconstr (p, sa, op) -> String.concat " " (kconstr_strings p sa op)

  (* This is only correct on bases that have been fully expanded or that come
     from the output of [Base.expand_until_comparable]. See comment on
     that function. *)
  let sub_expanded base1 base2 =
    match base1, base2 with
    | Layout l1, Layout l2 -> Layout.sub l1 l2
    | Kconstr (k1, sa1, op1), Kconstr (k2, sa2, op2)
      when Path.same k1 k2 && Jkind_types.Kind_operator.equal op1 op2 -> (
      match Scannable_axes.less_or_equal sa1 sa2 with
      | Equal -> Sub_result.Equal
      | Less -> Sub_result.Less
      | Not_le -> Sub_result.Not_le [Layout_disagreement Incompatible])
    | Kconstr (_, sa_k, _), Layout (Layout.Any sa_any)
    | ( Kconstr (_, sa_k, Addressable),
        Layout (Layout.Addressable (Layout.Any sa_any)) ) -> (
      match Scannable_axes.less_or_equal sa_k sa_any with
      | Equal | Less -> Sub_result.Less
      | Not_le -> Sub_result.Not_le [Layout_disagreement Incompatible])
    | Kconstr _, Layout _ | Layout _, Kconstr _ | Kconstr _, Kconstr _ ->
      Sub_result.Not_le [Layout_disagreement Incompatible]

  (* This is only correct on bases that come from the output of
     [Base.expand_until_comparable]. See comment on that function. *)
  let has_intersection_expanded base1 base2 =
    match base1, base2 with
    | Layout l1, Layout l2 -> Result.is_ok (Layout.intersection l1 l2)
    | Kconstr _, Kconstr _ -> true
    | Kconstr _, Layout (Layout.Any _) -> true
    | Layout (Layout.Any _), Kconstr _ -> true
    | Kconstr (_, _, Addressable), Layout (Layout.Addressable (Layout.Any _))
    | Layout (Layout.Addressable (Layout.Any _)), Kconstr (_, _, Addressable) ->
      true
    | Kconstr _, Layout _ | Layout _, Kconstr _ -> false

  let map_layout ~f b =
    match b with
    | Layout l -> Layout (f l)
    | Kconstr (p, sa, op) -> Kconstr (p, sa, op)

  let of_const = map_layout ~f:Layout.of_const

  let format format_layout ppf base =
    match base with
    | Layout l -> format_layout ppf l
    | Kconstr (p, sa, op) ->
      Format.fprintf ppf "%s" (String.concat " " (kconstr_strings p sa op))

  let expand_once (type a) env (t : a jkind_base) :
      Layout.Const.t jkind_base option =
    match t with
    | Layout _ -> None
    | Kconstr (p, sa, op) -> (
      match Env.find_jkind p env with
      | (exception Not_found) | { jkind_manifest = None; _ } -> None
      | { jkind_manifest = Some { base; _ }; _ } ->
        let base = Jkind0.Base_and_axes.apply_operator base op in
        Some (Jkind0.Base_and_axes.meet_scannable_axes base sa))

  let expand_pair env t1 t2 =
    match expand_once env t1, expand_once env t2 with
    | None, None -> None
    | Some t1, None -> Some (of_const t1, t2)
    | None, Some t2 -> Some (t1, of_const t2)
    | Some t1, Some t2 -> Some (of_const t1, of_const t2)

  (* [expand_until_comparable] expands the provided bases until they could be
     compared for [sub].  So, for example, it will stop when the two bases are
     equal (even if they are [Kconstr]s that may have further expansions), and
     when the right kind is [Layout Any].

     It is not generally possible to actually implement [sub] for kinds, or
     other algorithms, by first calling this function and then comparing the
     rest of the kind. This is because even if the bases are comparable we may
     learn additional relavant information by continuing to expand
     them. Consider, for example, checking [immediate <= immediate mod global].
     If we just expanded until the bases were comparable and then compared the
     mod bounds, we'd claim this is false, but it is true. So too for equality
     on these two kinds.

     So the implementation of those algorithms generally needs an amount of
     expansion that varies based on the algorithm, and that is done by the
     relevant functions in [Base_and_axes]. The function here has a few limited
     uses: it's used in error printing heuristics, and when we actually just
     want to compare the layouts (not the kinds). *)
  let rec expand_until_comparable env t1 t2 =
    match t1, t2 with
    | Layout _, Layout _ -> Some (t1, t2)
    | Kconstr (p1, _, _), Kconstr (p2, _, _) when Path.same p1 p2 ->
      Some (t1, t2)
    | Kconstr _, Layout _ | Layout _, Kconstr _ | Kconstr _, Kconstr _ -> (
      match expand_pair env t1 t2 with
      | Some (t1, t2) -> expand_until_comparable env t1 t2
      | None -> (
        (* Stuck on an abstract [Kconstr] with no manifest. [sub_expanded] can
           still decide [Kconstr _, Layout (Any _)] via the stored [sa] upper
           bound and addressability operator; other stuck cases fail. *)
        match t1, t2 with
        | Kconstr _, Layout (Layout.Any _)
        | ( Kconstr (_, _, Addressable),
            Layout (Layout.Addressable (Layout.Any _)) ) ->
          Some (t1, t2)
        | _ -> None))
end

module Base_and_axes = struct
  include Jkind0.Base_and_axes

  let jkind_desc_of_const const = { const with base = Base.of_const const.base }

  let debug_print format_layout ppf { base; mod_bounds; with_bounds } =
    Format.fprintf ppf "{ base = %a;@ mod_bounds = %a;@ with_bounds = %a }"
      (Base.format format_layout)
      base Mod_bounds.debug_print mod_bounds With_bounds.debug_print with_bounds

  type 'a expand_result =
    | Expanded of 'a
    | Missing_cmi of Path.t
    | Not_expanded

  (* This function does one step of expansion on the jkind base. Returns an
     [expand_result] indicating whether we did an expansion, no expansion was
     possible, or we encountered a missing cmi. The missing cmi case is usually
     just treated as the end of expansion, but is useful to distinguish for
     errors. *)
  let expand_base_once_const (type a l r) env (t : (a, l * r) base_and_axes) :
      (l * r) jkind_const_desc expand_result =
    match t.base with
    | Layout _ -> Not_expanded
    | Kconstr (p, sa, op) -> (
      match Env.find_jkind p env with
      | exception Not_found -> Missing_cmi p
      | { jkind_manifest = None; _ } -> Not_expanded
      | { jkind_manifest = Some ({ with_bounds = No_with_bounds; _ } as jkind);
          _
        } ->
        let base = apply_operator jkind.base op in
        let mod_bounds = Mod_bounds.meet t.mod_bounds jkind.mod_bounds in
        if
          base == jkind.base
          && With_bounds.is_empty t.with_bounds
          && Mod_bounds.equal mod_bounds jkind.mod_bounds
          &&
          let sa_won't_strengthen_jkind =
            match jkind.base with
            | Kconstr (_, sa', _) -> Scannable_axes.le sa' sa
            | Layout l -> (
              match Layout.Const.get_root_scannable_axes l with
              | None -> true
              | Some sa' -> Scannable_axes.le sa' sa)
          in
          sa_won't_strengthen_jkind
        then
          (* If the expanded base is equal to the original jkind, don't allocate
             a new one. *)
          Expanded jkind
        else
          Expanded
            { base = meet_scannable_axes base sa;
              mod_bounds;
              with_bounds = t.with_bounds
            })

  let refresh_layout_implied_crossing ~implied_externality
      ({ base; mod_bounds; _ } as t) =
    match base with
    | Kconstr _ -> t
    | Layout l ->
      let mod_bounds' =
        Mod_bounds.meet_externality (implied_externality l) mod_bounds
      in
      if mod_bounds' == mod_bounds
      then t
      else { t with mod_bounds = mod_bounds' }

  let refresh_layout_implied_crossing_const t =
    refresh_layout_implied_crossing
      ~implied_externality:Layout.Const.implied_externality t

  let refresh_layout_implied_crossing_desc t =
    refresh_layout_implied_crossing
      ~implied_externality:Layout.implied_externality t

  let rec fully_expand_aliases_const env t : _ jkind_const_desc =
    match expand_base_once_const env t with
    | Not_expanded -> refresh_layout_implied_crossing_const t
    | Missing_cmi _ -> refresh_layout_implied_crossing_const t
    | Expanded t -> fully_expand_aliases_const env t

  let fully_expand_aliases env t : _ jkind_desc =
    match expand_base_once_const env t with
    | Not_expanded -> refresh_layout_implied_crossing_desc t
    | Missing_cmi _ -> refresh_layout_implied_crossing_desc t
    | Expanded t ->
      let const = fully_expand_aliases_const env t in
      jkind_desc_of_const const

  let rec fully_expand_aliases_const_report_missing_cmi env t =
    match expand_base_once_const env t with
    | Not_expanded -> t, None
    | Missing_cmi p -> t, Some p
    | Expanded t -> fully_expand_aliases_const_report_missing_cmi env t

  let fully_expand_aliases_report_missing_cmi env t =
    match expand_base_once_const env t with
    | Not_expanded -> t, None
    | Missing_cmi p -> t, Some p
    | Expanded t ->
      let const, missing_cmi =
        fully_expand_aliases_const_report_missing_cmi env t
      in
      jkind_desc_of_const const, missing_cmi

  (* Precondition: [jk] is fully expanded (e.g. via [fully_expand_aliases]);
     an unexpanded [Kconstr] may have a manifest whose layout implies a lower
     bound. *)
  let implied_externality_of_fully_expanded jk =
    match jk.base with
    | Layout l -> Layout.implied_externality l
    | Kconstr _ -> Externality.Internal

  type normalize_mode =
    | Require_best
    | Ignore_best

  module Fuel_status = struct
    type t =
      | Ran_out_of_fuel
      | Sufficient_fuel
  end

  (* Normalize the jkind. If mode is [Require_best], only jkinds that have
     quality [Best] will be used. If mode is [Ignore_best], then jkinds that
     have quality [Not_best] will also be used. However, even in [Ignore_best]
     mode it may not be possible to eliminate all with-bounds: when the base is
     abstract, we may need to keep them in case the base is later filled in with
     a kind that crosses.

     Mapping a type's relevant bounds to [bot] prevents its expansion.
     [sub_jkind_l] uses [map_type_info] to remove irrelevant bounds.

     The [ambient_bounds] argument is a lattice value that normalization joins
     into the result. It may avoid expanding with-bounds that can contribute
     only below [ambient_bounds]. Passing [Axis_lattice.bot] gives exact
     normalization. *)
  let normalize : type l r.
      context:_ ->
      mode:normalize_mode ->
      ambient_bounds:Axis_lattice.t ->
      previously_ran_out_of_fuel:bool ->
      ?map_type_info:
        (type_expr -> With_bounds_type_info.t -> With_bounds_type_info.t) ->
      Env.t ->
      (_, l * r) base_and_axes ->
      (_, l * r) base_and_axes * Fuel_status.t =
   fun ~context ~mode ~ambient_bounds ~previously_ran_out_of_fuel ?map_type_info
       env t ->
    let t = fully_expand_aliases env t in
    let t_has_abstract_base =
      (* If the kind's base is abstract, optimization that skip axes where the
         mod_bounds are already max don't apply, because the base may later be
         filled in with something that does cross some axes. *)
      match t.base with
      | Layout _ -> false
      | Kconstr _ -> true
    in
    let ambient_bounds_is_bot =
      Axis_lattice.equal ambient_bounds Axis_lattice.bot
    in
    let mod_bounds_with_ambient =
      (* The short-circuit keeps the common exact-normalization case
         allocation-free: normalization is on a very hot path. *)
      if ambient_bounds_is_bot
      then t.mod_bounds
      else Mod_bounds.join_axis_lattice t.mod_bounds ambient_bounds
    in
    (* handle a few common cases first, before doing anything else *)
    match t with
    | { with_bounds = No_with_bounds; _ } as t ->
      ( (if ambient_bounds_is_bot
         then t
         else { t with mod_bounds = mod_bounds_with_ambient }),
        Sufficient_fuel )
    | { with_bounds = With_bounds tys; _ } as t
      when Axis_lattice.equal ambient_bounds Axis_lattice.top
           || With_bounds_types.is_empty tys ->
      ( { t with
          mod_bounds = mod_bounds_with_ambient;
          with_bounds = No_with_bounds
        },
        Sufficient_fuel )
    | _
      when (not t_has_abstract_base)
           && Mod_bounds.is_max mod_bounds_with_ambient ->
      ( { t with
          mod_bounds = mod_bounds_with_ambient;
          with_bounds = No_with_bounds
        },
        Sufficient_fuel )
    | _ ->
      (* Sadly, it seems hard (impossible?) to be sure to expand all types
         here without using a fuel parameter to stop infinite regress. Here
         is a nasty case:

         {[
           type zero
           type 'n succ

           type 'n loopy = Mk of 'n succ loopy list [@@unboxed]
         ]}

         First off: this type *is* inhabited, because of the [list] intervening
         type (which can be empty). It's also inhabited by various circular
         structures.

         But what's the jkind of ['n loopy]? It must be the jkind of
         ['n succ loopy list], which is [immutable_data with 'n succ loopy].
         In order to see if we shouldn't mode-cross, we have to expand the
         ['n succ loopy] in the jkind, but expanding that just yields the need
         to expand ['n succ succ loopy], and around we go.

         It seems hard to avoid this problem. And so we use fuel. Yet we want
         both a small amount of fuel (a type like [type t = K of (t * t) list]
         gets big very quickly) and a lot of fuel (we can imagine using a unit
         of fuel for each level of a deeply nested record structure). The
         compromise is to track fuel per type head, where a type head is either
         the path to a type constructor (like [t] or [loopy]) or a tuple.
         (We need to include tuples because of the possibility of recursive
         types and the fact that tuples track their element types in their
         jkind's with_bounds.)

         The initial fuel per type head is 10, as it seems hard to imagine that
         we're going to make meaningful progress if we've seen the same type
         head 10 times in one line of recursive descent. (This "one line of
         recursive descent" bit is why we recur separately down one type before
         iterating down the list.)
      *)
      let module Loop_control = struct
        (** Represents the cache for a specific type constructor *)
        type seen_constr =
          { fuel : int;
            seen_args : type_expr list;
                (** The arguments the type constructor was most recently seen
                    with. *)
            bounds_mask_when_seen : Bounds_mask.t
          }

        type seen_row_var = { bounds_mask_when_seen : Bounds_mask.t }
        [@@unboxed]

        type t =
          { tuple_fuel : int;
            seen_constrs : seen_constr Path.Map.t;
            seen_row_vars : seen_row_var Numbers.Int.Map.t;
            fuel_status : Fuel_status.t
          }

        type result =
          | Stop of t  (** give up, returning [max] *)
          | Skip  (** skip reducing this type, but otherwise continue *)
          | Continue of
              { ctl : t;
                skippable_bounds : Bounds_mask.t
              }  (** continue, with a new [t] *)

        let initial_fuel_per_ty =
          (* Optimization: If we ran out of fuel while normalizing this jkind
             before, chances are we will again. So we reduce fuel to reduce work
             in this case. (We still use a little bit of fuel because a
             substitution may have enabled us to now terminate significantly
             faster.) In practice, this doesn't seem to make us reject any
             programs we care about. *)
          match previously_ran_out_of_fuel with
          | false -> 10
          | true -> 1

        let starting =
          { tuple_fuel = initial_fuel_per_ty;
            seen_constrs = Path.Map.empty;
            seen_row_vars = Numbers.Int.Map.empty;
            fuel_status = Sufficient_fuel
          }

        (* Note [Abstract types in normalization]
            ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
            Abstract types need to be handled differently from concrete types in jkind
            normalization. In particular, abstract types with recursion through with-
            bounds are problematic, as the following example found by Benjamin Peters
            shows:

             module type X = sig
               type t : value mod contended with t
             end
             module Xm : X = struct
               type t = int ref
             end
             type q : value mod contended = Xm.t  (* should be rejected *)

           If with-bounds in abstract types were treated the same as with-bounds in
           concrete recursive types, then `q : value mod contended` would be accepted,
           because the compiler reasons as follows:

             We want to normalize the jkind `value mod contended with t`.
             We compute the jkind of t, which is again `value mod contended with t`.
             The jkind normalization algorithm detects the infinite recursion, and cuts
             it off the second time, because we've already visited `t`.

           Cutting off the recursion makes the jkind normalization return the
           kind `value mod contended` for this abstract type. This is incorrect.

           Note that this cutoff mechanism *is* sound for concrete type definitions!
           Why is it sound for concrete but not abstract types?
           - For concrete types, we want to compute the *best* jkind that satisfies its
             recursion equation.
           - For abstract types, we must compute the *worst* jkind that satisfies its
             recursion equation, because an implementer of the signature is allowed to
             choose *any* type that satisfies the recursion equation.

           We accomplish this in the algorithm below by disabling the recursion cut-off
           for abstract types. This causes the algorithm to recurse until fuel runs out
           and then return the worst jkind conservatively.

           Another option would have been to change what happens when we detect infinite
           recursion: for concrete types, return best jkind, for abstract, return worst.
           However, because we think that users should not and will not typically write
           recursive kinds for abstract types, we choose to simply not detect infinite
           recursion for abstract types by not marking them as visited at all.
           This should be more efficient in the common case, because we avoid storing
           anything in the cache for abstract types.
           It should be slightly slower in the uncommon case when a user wrote a recursive
           jkind for an abstract type, because now instead of immediately detecting and
           cutting off the recursion, it continues until it runs out of fuel.
        *)

        let rec check ~bounds_mask
            ({ tuple_fuel; seen_constrs; seen_row_vars; fuel_status = _ } as t)
            ty =
          match Types.get_desc ty with
          | Tmod (ty, _) -> check ~bounds_mask t ty
          | Tpoly (ty, _) | Trepr (ty, _) -> check ~bounds_mask t ty
          | Ttuple _ ->
            if tuple_fuel > 0
            then
              Continue
                { ctl = { t with tuple_fuel = tuple_fuel - 1 };
                  skippable_bounds = Bounds_mask.bot
                }
            else Stop { t with fuel_status = Ran_out_of_fuel }
          | Tconstr (p, args, _) -> (
            match Path.Map.find_opt p seen_constrs with
            | None ->
              Continue
                { ctl =
                    { t with
                      seen_constrs =
                        Path.Map.add p
                          { fuel = initial_fuel_per_ty;
                            seen_args = args;
                            bounds_mask_when_seen = bounds_mask
                          }
                          seen_constrs
                    };
                  skippable_bounds = Bounds_mask.bot
                }
            | Some { fuel; seen_args; bounds_mask_when_seen } ->
              let args_equal =
                List.for_all2
                  (fun ty1 ty2 ->
                    TransientTypeOps.equal (Transient_expr.repr ty1)
                      (Transient_expr.repr ty2))
                  seen_args args
              in
              let skippable_bounds =
                if args_equal && not (context.is_abstract p)
                then bounds_mask_when_seen
                else Bounds_mask.bot
              in
              if Bounds_mask.le bounds_mask skippable_bounds
              then Skip
              else if fuel > 0
              then
                Continue
                  { ctl =
                      { t with
                        seen_constrs =
                          Path.Map.add p
                            { fuel = fuel - 1;
                              seen_args = args;
                              bounds_mask_when_seen =
                                (* Matching arguments let us join relevance:
                                   their subtrees have been visited under both
                                   masks. *)
                                (if args_equal
                                 then
                                   Bounds_mask.join bounds_mask
                                     bounds_mask_when_seen
                                 else bounds_mask)
                            }
                            seen_constrs
                      };
                    skippable_bounds
                  }
              else Stop { t with fuel_status = Ran_out_of_fuel })
          | Tvariant _ ->
            let row_var_id = get_id (Btype.proxy ty) in
            let { bounds_mask_when_seen } =
              Numbers.Int.Map.find_opt row_var_id seen_row_vars
              |> Option.value
                   ~default:{ bounds_mask_when_seen = Bounds_mask.bot }
            in
            (* For our purposes, row variables are like constructors with no arguments,
               so if we saw one already, we don't need to expand it again. *)
            if Bounds_mask.le bounds_mask bounds_mask_when_seen
            then Skip
            else
              Continue
                { ctl =
                    { t with
                      seen_row_vars =
                        Numbers.Int.Map.add row_var_id
                          { bounds_mask_when_seen =
                              Bounds_mask.join bounds_mask_when_seen bounds_mask
                          }
                          seen_row_vars
                    };
                  skippable_bounds = bounds_mask_when_seen
                }
          (* CR metaprogramming jbachurski: Since quotes/splices inherit
             (quoted/spliced) with-bounds from their operand, they do not
             belong in the next case. What is the right behaviour here? *)
          | Tquote _ | Tsplice _ | Tquote_eval _ -> Skip
          | Tvar _ | Tarrow _ | Tunboxed_tuple _ | Tobject _ | Tfield _ | Tnil
          | Tunivar _ | Tpackage _ | Tof_kind _ | Tbox _ ->
            (* these cases either cannot be infinitely recursive or their jkinds
               do not have with_bounds *)
            (* CR layouts v2.8: Some of these might get with-bounds someday. We
               should double-check before we're done that they haven't. *)
            Continue { ctl = t; skippable_bounds = Bounds_mask.bot }
          | Tlink _ | Tsubst _ ->
            Misc.fatal_error "Tlink or Tsubst in normalize"
      end in
      let rec loop (ctl : Loop_control.t) bounds_so_far bounds_mask :
          (type_expr * With_bounds_type_info.t) list ->
          Mod_bounds.t * (l * disallowed) with_bounds * Loop_control.t =
        function
        (* early cutoff *)
        | [] -> bounds_so_far, No_with_bounds, ctl
        | _
          when (not t_has_abstract_base)
               && Mod_bounds.is_max_within_mask bounds_so_far bounds_mask ->
          (* CR layouts v2.8: we can do better by early-terminating on a per-axis
             basis *)
          ( bounds_so_far,
            No_with_bounds,
            { ctl with fuel_status = Sufficient_fuel } )
        | (ty, ti) :: bs -> (
          (* Map the type's info before expanding the type *)
          let ti =
            match map_type_info with
            | None -> ti
            | Some map_type_info -> map_type_info ty ti
          in
          let bounds_mask_for_ty =
            let from_ti =
              if t_has_abstract_base
              then Bounds_mask.residual ti.bounds_mask ambient_bounds
              else
                Bounds_mask.residual ti.bounds_mask
                  (Mod_bounds.saturated_mask bounds_so_far ti.bounds_mask)
            in
            Bounds_mask.meet from_ti bounds_mask
          in
          match Bounds_mask.is_empty bounds_mask_for_ty with
          | true -> loop ctl bounds_so_far bounds_mask bs
          | false -> (
            match get_desc ty with
            | Tmod (ty, mod_bounds) ->
              let bounds_mask_for_inner =
                Bounds_mask.meet bounds_mask_for_ty
                  (Mod_bounds.to_axis_lattice mod_bounds)
              in
              if Bounds_mask.is_empty bounds_mask_for_inner
              then loop ctl bounds_so_far bounds_mask bs
              else
                let ti : With_bounds_type_info.t =
                  { bounds_mask = bounds_mask_for_inner }
                in
                loop ctl bounds_so_far bounds_mask ((ty, ti) :: bs)
            | _ -> (
              let found_jkind_for_ty ctl b_upper_bounds b_with_bounds quality
                  skippable_bounds ~externality_cap :
                  Mod_bounds.t * (l * disallowed) with_bounds * Loop_control.t =
                let bounds_mask_for_ty =
                  Bounds_mask.meet_externality externality_cap
                    (Bounds_mask.residual bounds_mask_for_ty skippable_bounds)
                in
                match quality, mode, t_has_abstract_base with
                | Best, _, _ | Not_best, Ignore_best, false -> (
                  let bounds_so_far =
                    Mod_bounds.join bounds_so_far
                      (Mod_bounds.apply_mask b_upper_bounds bounds_mask_for_ty)
                  in
                  (* Descend into the with-bounds of each of our with-bounds types'
                    with-bounds *)
                  let bounds_so_far, nested_with_bounds, ctl =
                    loop ctl bounds_so_far bounds_mask_for_ty
                      (With_bounds.to_list b_with_bounds)
                  in
                  match ctl.fuel_status, mode with
                  | Ran_out_of_fuel, Ignore_best | Sufficient_fuel, _ ->
                    (* CR layouts v2.8: we use the same [ctl] here, to avoid big
                     quadratic stack growth for very widely recursive types. This is
                     sad, since it prevents us from mode crossing a record with 20
                     lists with different payloads, but less sad than a stack
                     overflow of the compiler during type declaration checking.

                     Ideally, this whole problem goes away once we rethink fuel.
                  *)
                    let bounds, bs', ctl =
                      loop ctl bounds_so_far bounds_mask bs
                    in
                    bounds, With_bounds.join nested_with_bounds bs', ctl
                  | Ran_out_of_fuel, Require_best ->
                    (* See Note [Ran out of fuel when requiring best]. *)
                    Mod_bounds.max, No_with_bounds, ctl)
                | Not_best, Require_best, _ | Not_best, Ignore_best, true ->
                  (* CR layouts v2.8: The type annotation on the next line is
                   necessary only because [loop] is
                   local. Bizarre. Investigate. *)
                  let bounds_so_far, (bs' : (l * disallowed) With_bounds.t), ctl
                      =
                    loop ctl bounds_so_far bounds_mask bs
                  in
                  ( bounds_so_far,
                    With_bounds.add ty { bounds_mask = bounds_mask_for_ty } bs',
                    ctl )
              in
              match
                Loop_control.check ~bounds_mask:bounds_mask_for_ty ctl ty
              with
              | Stop ctl -> (
                match mode with
                | Ignore_best ->
                  (* out of fuel, so assume [ty] has the worst possible bounds. *)
                  found_jkind_for_ty ctl Mod_bounds.max No_with_bounds Not_best
                    Bounds_mask.bot ~externality_cap:Externality.Internal
                  [@nontail]
                | Require_best ->
                  (* See Note [Ran out of fuel when requiring best]. *)
                  Mod_bounds.max, No_with_bounds, ctl)
              | Skip -> loop ctl bounds_so_far bounds_mask bs
              | Continue { ctl; skippable_bounds } -> (
                match context.jkind_of_type ty with
                | Some b_jkind ->
                  let b_jkind_jkind =
                    (* must expand aliases before trusting b_jkind's mod_bounds *)
                    fully_expand_aliases env b_jkind.jkind
                  in
                  let externality_cap =
                    (* Prevent [b]'s with-bounds from raising its layout-implied
                       externality. *)
                    implied_externality_of_fully_expanded b_jkind_jkind
                  in
                  (found_jkind_for_ty ctl b_jkind_jkind.mod_bounds
                     b_jkind_jkind.with_bounds b_jkind.quality skippable_bounds
                     ~externality_cap [@nontail])
                | None ->
                  (* kind of b is not principally known, so we treat it as having
                   the max bound (only along the axes we care about for this
                   type!) *)
                  found_jkind_for_ty ctl Mod_bounds.max No_with_bounds Not_best
                    skippable_bounds ~externality_cap:Externality.Internal
                  [@nontail]))))
      in
      let mod_bounds, with_bounds, ctl =
        match t.with_bounds with
        | No_with_bounds ->
          mod_bounds_with_ambient, No_with_bounds, Loop_control.starting
        | With_bounds _ ->
          (loop Loop_control.starting mod_bounds_with_ambient Axis_lattice.top
             (With_bounds.to_list t.with_bounds)
            : _ * (_ * r) with_bounds * _)
      in
      let normalized_t : (_, l * r) base_and_axes =
        match mode, ctl.fuel_status with
        | Require_best, Sufficient_fuel | Ignore_best, _ ->
          refresh_layout_implied_crossing_desc
            { t with mod_bounds; with_bounds }
        | Require_best, Ran_out_of_fuel ->
          (* Note [Ran out of fuel when requiring best]
             ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
             If we run out of fuel when in Require_best mode, and thus are
             unable to expand some type ['a u] ('a here is standing in for an
             arbitrary set of arguments), here's some reasonable strategies to
             handle this:

             1. Continue expanding remaining with-bounds and then add
                ['a u] to the with-bounds when done.
             2. Restart normalization from the beginning (or at least go back to
                the first occurrence of [u]) and blacklist [u]. That is, we
                never try to expand [u] - every time we see it, we simply add it
                to the output jkind's with-bounds.
             3. Just return the original jkind that we were given.

             Option 1 can result in a very large number of with-bounds in the
             output jkind because we may try to expand [u] a number of times
             that is exponential on the amount of fuel. As a result,
             normalization using this strategy can result in more complex
             jkinds, which can hurt performace. Thus, option 1 is undesirable.

             Option 2 seems to be a good solution to the problem with option 1,
             but it seems inefficient. But it seems possible that in practice
             this backtracking wouldn't be expensive because maybe it's rare to
             need to backtrack more than once.

             Option 3 is easy to implement and avoids the issue with option 1,
             so we choose this.

             Implementation note: Inside [loop], whenever we detect that we ran
             out of fuel (when in require-best mode), we bail out of the loop
             since there's no point in continuing. Instead, we return arbitrary
             mod- and with-bounds, because down here we detect the case and
             simply return [t] with the ambient bounds joined in.
          *)
          { t with mod_bounds = mod_bounds_with_ambient }
      in
      normalized_t, ctl.fuel_status
end

(*********************************)

include Jkind0.Jkind

module Jkind_desc = struct
  type 'a intersection_result =
    | Intersection of 'a
    | No_intersection
    | Unknown

  (* Precondition: [jk] is fully expanded, if we are to take the stored [sa]
     from a [Kconstr] . *)
  let get_scannable_axes_of_fully_expanded jk =
    match jk.base with
    | Layout l -> Layout.get_root_scannable_axes l
    | Kconstr (_, sa, _) -> Some sa

  let unsafely_set_bounds env t ~from =
    let from = Base_and_axes.fully_expand_aliases env from in
    { t with mod_bounds = from.mod_bounds; with_bounds = from.with_bounds }

  let expand_pair env t1 t2 =
    match
      ( Base_and_axes.expand_base_once_const env t1,
        Base_and_axes.expand_base_once_const env t2 )
    with
    | (Not_expanded | Missing_cmi _), (Not_expanded | Missing_cmi _) -> None
    | (Not_expanded | Missing_cmi _), Expanded t2 ->
      let t2 = Base_and_axes.jkind_desc_of_const t2 in
      Some (t1, t2)
    | Expanded t1, (Not_expanded | Missing_cmi _) ->
      let t1 = Base_and_axes.jkind_desc_of_const t1 in
      Some (t1, t2)
    | Expanded t1, Expanded t2 ->
      let t1 = Base_and_axes.jkind_desc_of_const t1 in
      let t2 = Base_and_axes.jkind_desc_of_const t2 in
      Some (t1, t2)

  let rec equate_or_equal ~allow_mutation env t1 t2 : (unit, Sort.error) result
      =
    let open Misc.Stdlib.Monad.Result.Syntax in
    let { base = base1;
          mod_bounds = mod_bounds1;
          with_bounds = (No_with_bounds : (allowed * allowed) with_bounds)
        } =
      t1
    in
    let { base = base2;
          mod_bounds = mod_bounds2;
          with_bounds = (No_with_bounds : (allowed * allowed) with_bounds)
        } =
      t2
    in
    match base1, base2 with
    | Layout l1, Layout l2 ->
      let refresh l mod_bounds =
        Mod_bounds.meet_externality (Layout.implied_externality l) mod_bounds
      in
      let* () = Layout.equate_or_equal ~allow_mutation l1 l2 in
      if Mod_bounds.equal (refresh l1 mod_bounds1) (refresh l2 mod_bounds2)
      then Ok ()
      else Error Layout.Incompatible
    | Kconstr (p1, sa1, op1), Kconstr (p2, sa2, op2)
      when Path.same p1 p2
           && Scannable_axes.equal sa1 sa2
           && Jkind_types.Kind_operator.equal op1 op2
           && Mod_bounds.equal mod_bounds1 mod_bounds2 ->
      Ok ()
    | Layout _, Kconstr _ | Kconstr _, Layout _ | Kconstr _, Kconstr _ -> (
      match expand_pair env t1 t2 with
      | None -> Error Layout.Incompatible
      | Some (t1, t2) -> equate_or_equal ~allow_mutation env t1 t2)

  let sub_expanded (type l r)
      ({ base = base1; mod_bounds = bounds1; with_bounds = with_bounds1 } :
        (allowed * r) jkind_desc)
      ({ base = base2; mod_bounds = bounds2; with_bounds = No_with_bounds } :
        (l * allowed) jkind_desc) =
    (* Rather than carefully expanding only as much as needed, this assumes both
       kinds are fully expanded, and that [sub] is Ignore_best normalized. See
       comment about [ambient_bounds_on_right] in [sub] just below for why we
       do it this way. *)
    let bases = Base.sub_expanded base1 base2 in
    match with_bounds1 with
    | No_with_bounds ->
      let bounds1 =
        (* [Base.sub_expanded] may have just filled sort variables on the left,
           revealing a layout with a lower implied externality bound. *)
        match base1 with
        | Layout l ->
          Mod_bounds.meet_externality (Layout.implied_externality l) bounds1
        | Kconstr _ -> bounds1
      in
      let bounds = Mod_bounds.less_or_equal bounds1 bounds2 in
      Sub_result.combine bases bounds
    | With_bounds _ -> (
      (* Ignore_best normalization guarantees this only happens when the sub's
         base is abstract after expansion. We punt: only succeeding if the rhs
         is fully max. It's not sufficient to check that the bases are
         comparable, because if the rhs has an abstract base its with bounds may
         have been normalized away.

         It's possible to do a bit better in he future, with help from
         normalize. For example, we could allow [k mod contended with int < any
         mod contended]. *)
      match base2 with
      | Layout (Any sa)
        when Mod_bounds.is_max bounds2
             && Scannable_axes.equal sa Scannable_axes.max ->
        Sub_result.Less
      | _ -> Sub_result.combine bases (Sub_result.Not_le [With_bounds_on_left]))

  (* When [exact], the ambient-bounds optimization is skipped so that the
     result reliably distinguishes [Less] from [Equal]; otherwise a result of
     [Equal] may really be [Less]. *)
  let sub (type l r) ~type_equal:_ ~context ?(exact = false) env
      ~sub_previously_ran_out_of_fuel (sub : (allowed * r) jkind_desc)
      (super : (l * allowed) jkind_desc) =
    let super =
      (* The [ambient_bounds_on_right] optimization just below generalizes the
         old [axes_max_on_right] optimization, which was massively important for
         the speed of the compiler. In a quick test in Nov 2025, it brought the
         time to compile the compiler itself from 2:06 to 1:21. However, we
         can't use right-hand direct bounds without fully expanding [super],
         because a kind alias may be hiding a mod bound. So, we eagerly fully
         expand [super].

         Possibly the normalization of [sub] should somehow be interleaved with
         the expansion of [super] to avoid needing this, but we leave that
         question for the in-progress rework of normalization. *)
      Base_and_axes.fully_expand_aliases env super
    in
    let ambient_bounds_on_right =
      (* Optimization: direct bounds on the right are already part of the
         final comparison ([join l s <= s] iff [l <= s]), so normalization of
         the left can avoid computing contributions below those bounds. We
         can't do this for an abstract base: there, even a max direct bound
         doesn't make an axis trivially satisfied, since the abstract base
         may later be filled in with lower bounds (and a bare kind
         constructor has max direct bounds). Compare with the abstract-base
         case in [sub_jkind_l]. *)
      match super.base with
      | Layout _ when not exact -> Mod_bounds.to_axis_lattice super.mod_bounds
      | Layout _ | Kconstr _ -> Axis_lattice.bot
    in
    let sub, _ =
      Base_and_axes.normalize ~ambient_bounds:ambient_bounds_on_right
        ~previously_ran_out_of_fuel:sub_previously_ran_out_of_fuel
        ~mode:Ignore_best ~context env sub
    in
    sub_expanded sub super

  let rec intersection env
      ({ base = base1; mod_bounds = mod_bounds1; with_bounds = with_bounds1 } as
       t1)
      ({ base = base2; mod_bounds = mod_bounds2; with_bounds = with_bounds2 } as
       t2) =
    let make_intersection base =
      Intersection
        { base;
          mod_bounds = Mod_bounds.meet mod_bounds1 mod_bounds2;
          with_bounds = With_bounds.meet with_bounds1 with_bounds2
        }
    in
    match base1, base2 with
    | Layout l1, Layout l2 -> (
      match Layout.intersection l1 l2 with
      | Error _ -> No_intersection
      | Ok l -> make_intersection (Layout l))
    | Kconstr (p1, sa1, op1), Kconstr (p2, sa2, op2)
      when Path.same p1 p2 && Jkind_types.Kind_operator.equal op1 op2 ->
      make_intersection (Kconstr (p1, Scannable_axes.meet sa1 sa2, op1))
    | Kconstr (p, sa_k, op), Layout (Layout.Any sa_any)
    | Layout (Layout.Any sa_any), Kconstr (p, sa_k, op) ->
      make_intersection (Kconstr (p, Scannable_axes.meet sa_k sa_any, op))
    | ( Kconstr (p, sa_k, Addressable),
        Layout (Layout.Addressable (Layout.Any sa_any)) )
    | ( Layout (Layout.Addressable (Layout.Any sa_any)),
        Kconstr (p, sa_k, Addressable) ) ->
      make_intersection
        (Kconstr
           ( p,
             Scannable_axes.meet sa_k sa_any,
             Jkind_types.Kind_operator.Addressable ))
    | Layout _, Kconstr _ | Kconstr _, Layout _ | Kconstr _, Kconstr _ -> (
      match expand_pair env t1 t2 with
      | None -> Unknown
      | Some (t1, t2) -> intersection env t1 t2)

  let sub_layout env t1 t2 =
    match Base.expand_until_comparable env t1.base t2.base with
    | None -> Sub_result.Not_le [Layout_disagreement Incompatible]
    | Some (t1, t2) -> (
      match t1, t2 with
      | Layout l1, Layout l2 -> Layout.sub l1 l2
      | Kconstr (_, sa1, op1), Kconstr (_, sa2, op2)
        when Jkind_types.Kind_operator.equal op1 op2 -> (
        match Scannable_axes.less_or_equal sa1 sa2 with
        | Equal -> Sub_result.Equal
        | Less -> Sub_result.Less
        | Not_le -> Sub_result.Not_le [Layout_disagreement Incompatible])
      | Kconstr _, Kconstr _ ->
        Sub_result.Not_le [Layout_disagreement Incompatible]
      | Kconstr (_, sa_k, _), Layout (Layout.Any sa_any)
      | ( Kconstr (_, sa_k, Addressable),
          Layout (Layout.Addressable (Layout.Any sa_any)) ) -> (
        match Scannable_axes.less_or_equal sa_k sa_any with
        | Equal | Less -> Sub_result.Less
        | Not_le -> Sub_result.Not_le [Layout_disagreement Incompatible])
      | Kconstr _, Layout _ | Layout _, Kconstr _ ->
        Misc.fatal_error
          "Jkind.sub_layout: [expand_until_comparable] spec wrong")

  let of_new_sort_var ~level sa =
    let layout, sort = Layout.of_new_sort_var ~level sa in
    ( { base = Layout layout;
        mod_bounds = Mod_bounds.max;
        with_bounds = No_with_bounds
      },
      sort )

  let of_sort_univar univar =
    let layout =
      Layout.Sort (Sort.of_desc (Univar univar), Scannable_axes.max)
    in
    { base = Layout layout;
      mod_bounds = Mod_bounds.max;
      with_bounds = No_with_bounds
    }

  let get t = Base_and_axes.map_layout Layout.get t

  module Debug_printers = struct
    let t ppf t =
      Base_and_axes.debug_print
        (Layout.Debug_printers.t Sort.Debug_printers.t)
        ppf t
  end
end

(***********************)
(*** constant jkinds ***)

module Context_with_transl = struct
  type transl_with_bound_types =
    | Transl_type of (Parsetree.core_type -> Types.type_expr)
    | Overapproximate_to_top
        (** Instead of translating each [with]-bound's type, over-approximate it
            by raising the bounds of its base to top. Used during the
            recursive-module approximation pass. *)

  type 'd t =
    | Right_jkind :
        ('l * allowed) History.annotation_context
        -> ('l * allowed) t
    | Left_jkind :
        transl_with_bound_types
        * (allowed * disallowed) History.annotation_context
        -> (allowed * disallowed) t

  let get_context : type l r. (l * r) t -> (l * r) History.annotation_context =
    function
    | Right_jkind ctx -> ctx
    | Left_jkind (_, ctx) -> ctx
end

let estimate_type_jkind : (Env.t -> type_expr -> jkind_l) ref =
  ref (fun _ _ -> assert false)

let set_estimate_type_jkind f = estimate_type_jkind := f

let layout_implied_externality env ty =
  let jkind = !estimate_type_jkind env ty in
  Base_and_axes.implied_externality_of_fully_expanded
    (Base_and_axes.fully_expand_aliases env jkind.jkind)

(* CR layouts v2.8: This should sometimes be for type schemes, not types
   (which print weak variables like ['_a] correctly), but this works better
   for the common case. When we re-do printing, fix. Internal ticket 4435. *)
let outcometrees_of_types = ref (fun _ -> assert false)

let set_outcometrees_of_types p = outcometrees_of_types := p

let outcometree_of_modalities = ref (fun _ _ -> assert false)

let set_outcometree_of_modalities p = outcometree_of_modalities := p

module Format_verbosity = struct
  type t =
    | Not_verbose
    | Expanded
    | Expanded_with_all_mod_bounds

  let default () =
    match !Clflags.kind_verbosity with
    | 0 -> Not_verbose
    | 1 -> Expanded
    | n ->
      if n < 0 then failwith "Expected non-negative kind verbosity level";
      Expanded_with_all_mod_bounds
end

module Const = struct
  include Jkind0.Const

  (* Precondition: [jk] is fully expanded (e.g. via
     [Base_and_axes.fully_expand_aliases_const]), otherwise the stored [sa] on
     a [Kconstr] is just the user-written upper bound and may not reflect a
     tighter manifest. *)
  let get_scannable_axes_of_fully_expanded jk =
    match jk.base with
    | Layout l -> Layout.Const.get_root_scannable_axes l
    | Kconstr (_, sa, _) -> Some sa

  (* Precondition: [jk] is fully expanded (e.g. via
     [Base_and_axes.fully_expand_aliases_const]); an unexpanded [Kconstr] may
     have a manifest whose layout implies a lower bound. *)
  let implied_externality_of_fully_expanded jk =
    match jk.base with
    | Layout l -> Layout.Const.implied_externality l
    | Kconstr _ -> Externality.Internal

  let expand_once env t =
    match Base_and_axes.expand_base_once_const env t with
    | Expanded t -> Some t
    | Missing_cmi _ | Not_expanded -> None

  let rec get_layout_result : 'l 'r. _ -> ('l * 'r) jkind_const_desc -> _ =
   fun env t ->
    match t.base with
    | Layout l -> Ok l
    | Kconstr (p, sa, op) -> (
      match Env.find_jkind_expansion p env with
      | exception Not_found -> Error p
      | jkind ->
        (* Apply the pending addressability operator and propagate the scannable
           axes upper bound. *)
        let base = Base_and_axes.apply_operator jkind.base op in
        let jkind =
          { jkind with base = Base_and_axes.meet_scannable_axes base sa }
        in
        get_layout_result env jkind)

  let equal env t1 t2 =
    Jkind_desc.equate_or_equal ~allow_mutation:false env
      (Base_and_axes.jkind_desc_of_const t1)
      (Base_and_axes.jkind_desc_of_const t2)

  (******************)
  (* kind operators *)
  (******************)

  module Scannable_axis = struct
    type t =
      | Nullability of Nullability.t
      | Separability of Separability.t

    let lower_axes (sa : Scannable_axes.t) (axis : t) =
      match axis with
      | Nullability axis ->
        { sa with nullability = Nullability.meet sa.nullability axis }
      | Separability axis ->
        { sa with separability = Separability.meet sa.separability axis }
  end

  module Kind_operator = struct
    type t =
      | Scannable_axis of Scannable_axis.t
      | Addressable
      | Box
  end

  (* The [apply_*] functions expect [t] to be fully expanded. *)
  let apply_scannable_axis axis (t : _ jkind_const_desc) =
    match t.base with
    | Kconstr (p, sa, op) ->
      { t with base = Kconstr (p, Scannable_axis.lower_axes sa axis, op) }
    | Layout layout -> (
      match Layout.Const.get_root_scannable_axes layout with
      | None -> t
      | Some sa ->
        { t with
          base =
            Layout
              (Layout.Const.set_root_scannable_axes layout
                 (Scannable_axis.lower_axes sa axis))
        })

  (* The mod bounds of [k box], given [k]'s mod bounds. *)
  let box_mod_bounds mod_bounds =
    (* [k box] crosses like [mutable_data with (type : k)].

       This is necessary for soundness. If [k box] crossed like
       [immutable_data with (type : k)], then the record [{ mutable i : int }],
       which will have kind [immediate box], would incorrectly be
       [immutable_data]. *)
    Mod_bounds.join Builtin.mutable_data.jkind.mod_bounds mod_bounds

  let apply_box ~loc (t : _ jkind_const_desc) =
    match t.base with
    | Layout layout ->
      Ok
        { base = Layout (Layout.Const.box layout Scannable_axes.max);
          mod_bounds = box_mod_bounds t.mod_bounds;
          with_bounds = t.with_bounds
        }
    | Kconstr (p, _, _) -> Error.Result.error ~loc (Box_on_abstract_kind p)

  let apply_addressable (t : _ jkind_const_desc) =
    match t.base with
    | Layout layout ->
      { t with base = Layout (Layout.Const.addressable layout) }
    | Kconstr (p, sa, _) ->
      { t with base = Kconstr (p, sa, Jkind_types.Kind_operator.Addressable) }

  module To_out_jkind_const : sig
    (** Convert a [t] into a [Outcometree.out_jkind_const]. If [verbosity] is
        [Not_verbose], the jkind is written in terms of the built-in jkind that
        requires the least amount of modes after the mod. For example,
        [value mod global many unique portable uncontended external_ non_null]
        could be written in terms of [value] (as it appears above), or in terms
        of [immediate] (which would just be [immediate]). Since the latter
        requires less modes to be printed, it is chosen. *)
    val convert :
      verbosity:Format_verbosity.t ->
      Env.t ->
      'd t ->
      Outcometree.out_jkind_const
  end = struct
    (** [diff base actual] returns the axes on which [actual] is strictly
        stronger than [base], represented as a mod-bounds where unchanged axes
        are set to [max]. Returns [None] if [actual] isn't stronger than [base].
    *)
    let diff base actual =
      match Mod_bounds.less_or_equal actual base with
      | Not_le _ -> None
      | Equal -> Some Mod_bounds.max
      | Less ->
        let crossing_base = Mod_bounds.crossing base in
        let crossing_actual = Mod_bounds.crossing actual in
        let crossing_diff =
          List.fold_left
            (fun acc value_ax ->
              let (Crossing.Axis.P ax) =
                value_ax |> Modality.Axis.of_value |> Crossing.Axis.of_modality
              in
              let base_value = Crossing.proj ax crossing_base in
              let actual_value = Crossing.proj ax crossing_actual in
              (* [le] here implies equality. *)
              if Crossing.Per_axis.le ax base_value actual_value
              then acc
              else Crossing.set ax actual_value acc)
            Crossing.max With_regionality.Axis.all
        in
        let externality =
          if
            Externality.equal
              (Mod_bounds.externality base)
              (Mod_bounds.externality actual)
          then Externality.max
          else Mod_bounds.externality actual
        in
        Some (Mod_bounds.create crossing_diff ~externality)

    let get_modal_bounds ~verbosity ~(base : Mod_bounds.t)
        (actual : Mod_bounds.t) =
      let show_all_bounds =
        match (verbosity : Format_verbosity.t) with
        | Not_verbose | Expanded -> false
        | Expanded_with_all_mod_bounds -> true
      in
      let bounds_to_print =
        match show_all_bounds with
        | false -> diff base actual
        | true -> Some actual
      in
      Option.map
        (fun bounds_to_print ->
          Typemode.untransl_mod_bounds ~verbose:show_all_bounds bounds_to_print)
        bounds_to_print

    (* Returns [None] if [actual] has any scannable axis strictly greater
       than [base], and thus can't be printed in terms of [base] *)
    let get_scannable_axes_diff ~base actual =
      match base, actual with
      | None, _ | _, None -> Some []
      | Some base, Some actual ->
        Scannable_axes.to_string_list_diff ~base actual

    module Kind_abbrev_and_ops = struct
      type 'a kind = 'a t

      (* A kind abbreviation with kind operators applied, plus decisions about
         how to print it *)
      type t =
        | Abbreviation of
            { k : jkind_const_desc_lr;
              print_as : string
            }
        | Box of t
        | Addressable of t
        | Scannable_axes of
            { t : t;
              axes : Scannable_axes.t;
              print_axes_as : string list
            }

      let scannable_axes t ~base_axes ~target_axes =
        match target_axes with
        | None -> Some t
        | Some sa ->
          get_scannable_axes_diff ~base:base_axes target_axes
          |> Option.map (fun print_axes_as ->
              Scannable_axes { t; axes = sa; print_axes_as })

      let synthesize_layout ~base ~base_layout ~(target_layout : Layout.Const.t)
          =
        let rec go (l : Layout.Const.t) =
          if Layout.Const.equal_up_to_root_scannable_axes base_layout l
          then
            scannable_axes base
              ~base_axes:(Layout.Const.get_root_scannable_axes base_layout)
              ~target_axes:(Layout.Const.get_root_scannable_axes l)
          else
            match l with
            | Addressable inner ->
              go inner |> Option.map (fun t -> Addressable t)
            | Box (contents, sa) ->
              let box_axes =
                Scannable_axes.to_string_list
                  (Scannable_axes.residual
                     (Layout.Const.implied_box_axes contents)
                     sa)
              in
              go contents
              |> Option.map (fun t ->
                  Scannable_axes
                    { t = Box t; axes = sa; print_axes_as = box_axes })
            | Any _ | Base _ | Product _ | Univar _ | Genvar _ -> None
        in
        go target_layout

      (* Synthesize a kind-abbreviation-and-ops with some [target_layout], by
         applying operators to [base]. E.g.:
         - base [value], target [immediate]: [value non_pointer]
         - base [immediate], target [(value non_pointer) box]: [immediate box]
         - base [k], target [k non_null]: [k non_null]

         Note that the target layout is a kind so that we can support abstract
         kinds (there's no way to write [layout_of k] in [Layout.t]).
      *)
      let synthesize (type l r) ~env ~(base : Builtin.t)
          ~(target_layout : (l * r) kind) =
        let base_jkind =
          Base_and_axes.fully_expand_aliases_const env base.jkind
        in
        let base = Abbreviation { k = base_jkind; print_as = base.name } in
        match base_jkind.base, target_layout.base with
        | Kconstr (p1, _, op1), Kconstr (p2, _, op2) ->
          if Path.same p1 p2 && Jkind_types.Kind_operator.equal op1 op2
          then
            scannable_axes base
              ~base_axes:(get_scannable_axes_of_fully_expanded base_jkind)
              ~target_axes:(get_scannable_axes_of_fully_expanded target_layout)
          else None
        | Layout base_layout, Layout target_layout ->
          synthesize_layout ~base ~base_layout ~target_layout
        | (Kconstr _ | Layout _), _ -> None

      (* Printing [base] with [scannable_axes] can denote stronger mod bounds
         than [base], so we compute the denoted bounds in order to determine
         what mod bounds to print. *)
      let rec denoted = function
        | Abbreviation { k; print_as = _ } -> k
        | Box t ->
          let kind = denoted t in
          let base =
            match kind.base with
            | Layout l -> Layout (Layout.Const.box l Scannable_axes.max)
            | Kconstr _ ->
              Misc.fatal_error "Kind_abbrev_and_ops.denoted: box of a Kconstr"
          in
          { kind with base; mod_bounds = box_mod_bounds kind.mod_bounds }
        | Addressable t -> denoted t
        | Scannable_axes { t; axes; print_axes_as = _ } ->
          let kind = denoted t in
          Base_and_axes.refresh_layout_implied_crossing_const
            { kind with
              base = Base_and_axes.meet_scannable_axes kind.base axes
            }

      let mod_bounds t = (denoted t).mod_bounds

      let rec print = function
        | Abbreviation { k = _; print_as } -> ~base:print_as, ~operators:[]
        | Box t ->
          let ~base, ~operators = print t in
          let operators = operators @ ["box"] in
          ~base, ~operators
        | Addressable t ->
          let ~base, ~operators = print t in
          let operators = operators @ ["addressable"] in
          ~base, ~operators
        | Scannable_axes { t; axes = _; print_axes_as } ->
          let ~base, ~operators = print t in
          let operators = operators @ print_axes_as in
          ~base, ~operators
    end

    type printable_jkind =
      { kind_abbrev_and_ops : Kind_abbrev_and_ops.t;
        modal_bounds : string list;
        printable_with_bounds :
          (Outcometree.out_type * Outcometree.out_modality list) list
      }

    (** Write [actual] in terms of [base] *)
    let convert_with_base (type l r) env ~verbosity ~(base : Builtin.t)
        (actual : (l * r) t) =
      (* To print minimal mod bounds, we must expand. Consider [k mod
         portable] - we need to print [portable] if [k] does not cross
         portability, which means we have to look inside [k]. We could sometimes
         get away with not expanding [k] all the way - we only need to expand
         until we can tell all the mod bounds are redundant - but we expect
         redundant mod bounds to be uncommon, and maximizing efficiency in
         printing code isn't essential. *)
      let actual = Base_and_axes.fully_expand_aliases_const env actual in
      let actual_implied_externality =
        implied_externality_of_fully_expanded actual
      in
      let open Misc.Stdlib.Monad.Option.Syntax in
      let* kind_abbrev_and_ops =
        Kind_abbrev_and_ops.synthesize ~env ~base ~target_layout:actual
      in
      let* modal_bounds =
        get_modal_bounds ~verbosity
          ~base:(Kind_abbrev_and_ops.mod_bounds kind_abbrev_and_ops)
          actual.mod_bounds
      in
      let printable_with_bounds =
        (* This match statement is a bit of a hack. One usage of this function
           is to print jkind annotations on type variables while printing a
           type/signature. But outcometrees_of_types resets the printing
           environment, which shouldn't be done mid-printing. Fortunately, only
           r-kinds appear in a jkind annotation on a variable, meaning the list
           is always empty in this problematic case. Thus, if we don't call
           outcometrees_of_types when the list is empty, we'll be okay. We
           should fix this by being more deliberate about reseting the printing
           environment and preparing types for printing.
           Internal ticket 6133. *)
        match With_bounds.to_list actual.with_bounds with
        | [] -> []
        | with_bounds ->
          let otys = !outcometrees_of_types (List.map fst with_bounds) in
          List.map2
            (fun (ty, type_info) out_type ->
              let bounds_mask =
                With_bounds.Type_info.printable_bounds_mask
                  ~mod_bounds:actual.mod_bounds
                  ~implied_externality:
                    (Externality.meet actual_implied_externality
                       (layout_implied_externality env ty))
                  ~type_info
              in
              let modal_modality, nonmodal_axes =
                With_bounds.modalities_of_bounds_mask bounds_mask
              in
              let modal =
                !outcometree_of_modalities Types.Immutable modal_modality
              in
              out_type, modal @ nonmodal_axes)
            with_bounds otys
      in
      Some { kind_abbrev_and_ops; modal_bounds; printable_with_bounds }

    (** Select the out_jkind_const with the least number of modal bounds and
        operators to print *)
    let select_simplest ks =
      let cost { kind_abbrev_and_ops; modal_bounds; _ } =
        let ~base:_, ~operators =
          Kind_abbrev_and_ops.print kind_abbrev_and_ops
        in
        List.length modal_bounds + List.length operators
      in
      match ks with
      | [] -> None
      | k :: ks ->
        Some
          (List.fold_left
             (fun acc k -> if cost acc < cost k then acc else k)
             k ks)

    let convert ~(verbosity : Format_verbosity.t) env (jkind : _ t) =
      let jkind =
        match verbosity with
        | Not_verbose -> jkind
        | Expanded | Expanded_with_all_mod_bounds ->
          Base_and_axes.fully_expand_aliases_const env jkind
      in
      (* For each primitive jkind, we try to print the jkind in terms of it
         (this is possible if the primitive is a subjkind of it). We then choose
         the "simplest". The "simplest" is taken to mean the one with the least
         number of modes that need to follow the [mod]. *)
      let simplest =
        match verbosity with
        | Not_verbose ->
          Builtin.common_jkinds
          |> List.filter_map (fun base ->
              convert_with_base env ~verbosity ~base jkind)
          |> select_simplest
        | Expanded | Expanded_with_all_mod_bounds -> None
      in
      let { kind_abbrev_and_ops; modal_bounds; printable_with_bounds } =
        match simplest with
        | Some simplest -> simplest
        | None -> (
          (* CR layouts v2.8: sometimes there is no valid way to build a jkind
             from a built-in abbreviation. For now, we just pretend that the
             layout name is a valid jkind abbreviation whose modal bounds are
             all max, even though this is a lie. Internal ticket 3284. *)
          let layout_to_string =
            match (verbosity : Format_verbosity.t) with
            | Expanded_with_all_mod_bounds -> Layout.Const.to_string_verbose
            | Not_verbose | Expanded -> Layout.Const.to_string
          in
          let out_jkind_verbose =
            convert_with_base ~verbosity env
              ~base:
                { jkind =
                    { base = jkind.base;
                      mod_bounds = Mod_bounds.max;
                      with_bounds = No_with_bounds
                    };
                  name = Base.to_string layout_to_string jkind.base
                }
              jkind
          in
          match out_jkind_verbose with
          | Some out_jkind -> out_jkind
          | None ->
            (* If we fail, try again with nullable/maybe-separable
               jkinds. *)
            let expanded = Base_and_axes.fully_expand_aliases_const env jkind in
            let layout_str =
              match (expanded.base : Layout.Const.t jkind_base) with
              | Layout (Base (Scannable, _)) ->
                (* As a special case, we'd still like to print in terms
                   of the value_or_null alias, even if we're printing an
                   expanded jkind. *)
                "value_or_null"
              | _ -> Base.to_string layout_to_string expanded.base
            in
            let out_jkind_verbose =
              convert_with_base ~verbosity env
                ~base:
                  { jkind =
                      { base = jkind.base;
                        mod_bounds = Mod_bounds.max;
                        with_bounds = No_with_bounds
                      };
                    name = layout_str
                  }
                jkind
            in
            (* convert_with_base is guaranteed to succeed since the
               layout matches and the modal bounds are all max *)
            Option.get out_jkind_verbose)
      in
      let ~base, ~operators = Kind_abbrev_and_ops.print kind_abbrev_and_ops in
      let base = Outcometree.Ojkind_const_abbreviation (base, operators) in
      (* Add on [mod] bounds, if there are any *)
      let base =
        if modal_bounds = []
        then base
        else Outcometree.Ojkind_const_mod (Some base, modal_bounds)
      in
      (* Finally, add on the [with]-types and their modalities *)
      List.fold_left
        (fun jkind (ty, modalities) ->
          Outcometree.Ojkind_const_with (jkind, ty, modalities))
        base printable_with_bounds
  end

  let to_out_jkind_const jkind =
    To_out_jkind_const.convert ~verbosity:(Format_verbosity.default ()) jkind

  let format ~verbosity env ppf jkind =
    To_out_jkind_const.convert ~verbosity env jkind
    |> !Oprint.out_jkind_const ppf

  (*******************************)
  (* converting user annotations *)

  let warn_redundant_kind_modifier ~loc
      ((base : Parsetree.jkind_annotation), (rev_ops : string Location.loc list))
      =
    let annotation : Parsetree.jkind_annotation =
      match rev_ops with
      | [] -> base
      | _ :: _ ->
        { pjka_desc = Pjk_operator (base, List.rev rev_ops);
          pjka_loc = base.pjka_loc
        }
    in
    Location.prerr_warning loc
      (Warnings.Redundant_kind_modifier
         (Format.asprintf "%a" Pprintast.jkind_annotation annotation))

  let warn_ignored_kind_modifier ~loc modifier base =
    Location.prerr_warning loc
      (Warnings.Ignored_kind_modifier
         { modifier;
           abbrev = Format.asprintf "%a" Pprintast.jkind_annotation base
         })

  (* Both arguments must be fully expanded. *)
  let equal_ignoring_with_bounds { base; mod_bounds; with_bounds = _ }
      { base = base'; mod_bounds = mod_bounds'; with_bounds = _ } =
    (match base, base' with
      | Layout l, Layout l' -> Layout.Const.equal l l'
      | Kconstr (p, sa, op), Kconstr (p', sa', op') ->
        Path.same p p'
        && Scannable_axes.equal sa sa'
        && Jkind_types.Kind_operator.equal op op'
      | (Layout _ | Kconstr _), _ -> false)
    && Mod_bounds.equal mod_bounds mod_bounds'

  let transl_kind_operator ({ txt; loc } : string Location.loc) :
      (Kind_operator.t Location.loc, _) result =
    let scannable_axis axis = Kind_operator.Scannable_axis axis in
    match txt with
    | "non_pointer" ->
      Ok (Location.mkloc (scannable_axis (Separability Non_pointer)) loc)
    | "non_pointer64" ->
      Ok (Location.mkloc (scannable_axis (Separability Non_pointer64)) loc)
    | "non_float" ->
      Ok (Location.mkloc (scannable_axis (Separability Non_float)) loc)
    | "separable" ->
      Ok (Location.mkloc (scannable_axis (Separability Separable)) loc)
    | "maybe_separable" ->
      Ok (Location.mkloc (scannable_axis (Separability Maybe_separable)) loc)
    | "non_null" ->
      Ok (Location.mkloc (scannable_axis (Nullability Non_null)) loc)
    | "maybe_null" ->
      Ok (Location.mkloc (scannable_axis (Nullability Maybe_null)) loc)
    | "addressable" -> Ok (Location.mkloc Kind_operator.Addressable loc)
    | "box" -> Ok (Location.mkloc Kind_operator.Box loc)
    | _ -> Error.Result.error ~loc (Unknown_kind_modifier txt)

  let rec of_user_written_annotation_unchecked_level : type l r.
      use_abstract_jkinds:bool ->
      warn:bool ->
      _ ->
      (l * r) Context_with_transl.t ->
      Parsetree.jkind_annotation ->
      (l * r) t =
   fun ~use_abstract_jkinds ~warn env context jkind ->
    let loc = jkind.pjka_loc in
    match jkind.pjka_desc with
    | Pjk_abbreviation name ->
      let p, _ = Env.lookup_jkind ~use:use_abstract_jkinds ~loc name.txt env in
      allow_left (of_path p) |> allow_right
    | Pjk_mod (base, modifiers) ->
      let base =
        of_user_written_annotation_unchecked_level ~use_abstract_jkinds ~warn
          env context base
      in
      (* for each mode, lower the corresponding modal bound to be that
         mode *)
      let mod_bounds, (nullability, separability) =
        Typemode.transl_mod_bounds ~warn modifiers
      in
      let mod_bounds = Mod_bounds.meet base.mod_bounds mod_bounds in
      let apply_axis_annot to_axis annot jkind =
        match annot with
        | None -> jkind
        | Some ({ txt; _ } : _ Location.loc) ->
          apply_scannable_axis (to_axis txt)
            (Base_and_axes.fully_expand_aliases_const env jkind)
      in
      { base = base.base; mod_bounds; with_bounds = No_with_bounds }
      (* For scannable axes in mod bounds, we do not print redundancy warnings,
         as scannable axes in mod bounds will be deprecated anyway *)
      |> apply_axis_annot (fun n -> Scannable_axis.Nullability n) nullability
      |> apply_axis_annot (fun s -> Scannable_axis.Separability s) separability
    | Pjk_operator (base, op_annot) ->
      let base_jkind =
        of_user_written_annotation_unchecked_level ~use_abstract_jkinds ~warn
          env context base
      in
      let ops =
        List.filter_map
          (fun name ->
            transl_kind_operator name |> Error.Result.to_opt_exn
            |> Option.map (fun operator -> name, operator))
          op_annot
      in
      let jkind, _ =
        List.fold_left
          (fun (jkind, rev_ops)
               ( (name : string Location.loc),
                 (op : Kind_operator.t Location.loc) ) ->
            let jkind = Base_and_axes.fully_expand_aliases_const env jkind in
            let jkind' =
              match op.txt with
              | Scannable_axis axis -> Ok (apply_scannable_axis axis jkind)
              | Addressable -> Ok (apply_addressable jkind)
              | Box -> apply_box ~loc:op.loc jkind
            in
            match Error.Result.to_opt_exn jkind' with
            | None -> jkind, name :: rev_ops
            | Some jkind' ->
              (* Operators never change the with-bounds *)
              (if warn && equal_ignoring_with_bounds jkind jkind'
               then
                 match op.txt, jkind.base with
                 | Scannable_axis _, Layout l
                   when Option.is_none (Layout.Const.get_root_scannable_axes l)
                   ->
                   warn_ignored_kind_modifier ~loc:op.loc name.txt base
                 | (Scannable_axis _ | Addressable | Box), _ ->
                   warn_redundant_kind_modifier ~loc:op.loc (base, rev_ops));
              jkind', name :: rev_ops)
          (base_jkind, []) ops
      in
      jkind
    | Pjk_product ts ->
      let folder (layouts, mod_bounds_acc, with_bounds_acc)
          (annot : Parsetree.jkind_annotation) =
        (* [&] makes the components that are not [inherit] addressable *)
        let annot, (operator : Jkind_types.Kind_operator.t) =
          match annot.pjka_desc with
          | Pjk_inherit inner -> inner, Id
          | _ -> annot, Addressable
        in
        (* If this component isn't under an [inherit], it may have a
           technically-redundant [addressable], like in
           [bits8 addressable & bits8].

           However, we choose not to warn in this case, as it is less
           "obviously wrong" than writing e.g. [bits8 addressable
           addressable] or (more contentiously) [value addressable].

           The broader principle is that users should be able to write kind
           annotations that follow the structure of their types without too
           much extra thought. For example, for some kind [k], it would be
           nice if the following never warns:
           {[
             type ('a : k) t : k & k = #{ x : 'a; y : 'a }
           ]}

           Yet if we warned for redundant [addressable]s under a product,
           this would warn for e.g. [k := bits8 addressable].
        *)
        let { base; mod_bounds; with_bounds } =
          of_user_written_annotation_unchecked_level ~use_abstract_jkinds ~warn
            env context annot
          |> Base_and_axes.fully_expand_aliases_const env
        in
        let layout =
          (* CR layouts: The [Kconstr] case here is pretty sad - see
             internal ticket 5769 *)
          match base with
          | Kconstr (_, sa, _) ->
            Error.log_or_raise ~loc Abstract_kind_in_product;
            Layout.Const.any sa
          | Layout l -> Layout.Const.apply_operator l operator
        in
        ( layout :: layouts,
          Mod_bounds.join mod_bounds mod_bounds_acc,
          With_bounds.join with_bounds with_bounds_acc )
      in
      let layouts, mod_bounds, with_bounds =
        List.fold_left folder ([], Mod_bounds.min, No_with_bounds) ts
      in
      { base = Layout (Layout.Const.product (List.rev layouts));
        mod_bounds;
        with_bounds
      }
    | Pjk_with (base, type_, modalities) -> (
      let base =
        of_user_written_annotation_unchecked_level ~use_abstract_jkinds ~warn
          env context base
      in
      let overapproximate_to_top () =
        (* A with-bound weakens the mod-bounds, so a safe approximation is to
           drop the with-bounds and raise the mod-bounds to [max]. *)
        let expanded = Base_and_axes.fully_expand_aliases_const env base in
        let base =
          match expanded.base with
          | Layout _ as b -> b
          | Kconstr (_, sa, op) ->
            (* However, we can't raise the mod-bounds of a truly-abstract
               [Kconstr] because its mod-bounds can be further narrowed by
               substitution. Instead, we approximate the layout as [any] (with
               the same scannable axes/addressability). *)
            Base_and_axes.apply_operator (Layout (Layout.Const.any sa)) op
        in
        { base;
          mod_bounds = Mod_bounds.max;
          with_bounds = expanded.with_bounds
        }
      in
      match context with
      | Right_jkind c ->
        Error.log_or_raise ~loc:type_.ptyp_loc (With_on_right c);
        overapproximate_to_top ()
      | Left_jkind (Overapproximate_to_top, _) -> overapproximate_to_top ()
      | Left_jkind (Transl_type transl_type, _) ->
        let type_ = transl_type type_ in
        let modality, externality =
          Typemode.transl_with_bound_modifiers modalities
        in
        let bounds_mask =
          let bounds = Mod_bounds.mask_of_modality ~modality in
          match externality with
          | None -> bounds
          | Some ext -> Bounds_mask.meet_externality ext bounds
        in
        { base = base.base;
          mod_bounds = base.mod_bounds;
          with_bounds = With_bounds.add type_ { bounds_mask } base.with_bounds
        })
    | Pjk_inherit _ -> Error.log_and_raise ~loc Inherit_outside_product
    | Pjk_default | Pjk_kind_of _ ->
      Error.log_and_raise ~loc:jkind.pjka_loc Unimplemented_syntax

  (* The [annotation_context] parameter can be used to allow annotations / kinds
     in different contexts to be enabled with different extension settings.
     At some points in time, we will not care about the context, and so this
     parameter might effectively be unused.
  *)
  (* CR layouts: When everything is stable, remove this function. *)
  let get_required_layouts_level (_context : 'd Context_with_transl.t)
      (jkind : 'd t) =
    let rec scan_layout (l : Layout.Const.t) : Language_extension.maturity =
      match l with
      | Base
          ( ( Scannable | Float64 | Float32 | Word | Bits8 | Bits16 | Bits32
            | Bits64 | Vec128 | Vec256 | Vec512 | Mask | Untagged_immediate ),
            _ )
      | Any _ ->
        Stable
      | Univar _ -> Alpha
      | Genvar _ -> Alpha
      | Product layouts ->
        List.fold_left
          (fun m l -> Language_extension.Maturity.max m (scan_layout l))
          Language_extension.Stable layouts
      | Base (Void, _) -> Stable
      | Addressable l -> scan_layout l
      | Box (l, _) -> scan_layout l
    in
    match jkind.base with
    | Kconstr _ -> Language_extension.Stable
    (* No check needed here - we do not guard against depending on something
       that needs a different extension level. *)
    | Layout l -> scan_layout l

  let of_user_written_annotation ~use_abstract_jkinds ~warn env ~context
      (annot : Parsetree.jkind_annotation) =
    Env.check_no_open_quotations annot.pjka_loc env Jkind_annotation_qt;
    let const =
      of_user_written_annotation_unchecked_level ~use_abstract_jkinds ~warn env
        context annot
    in
    let required_layouts_level = get_required_layouts_level context const in
    if not (Language_extension.is_at_least Layouts required_layouts_level)
    then
      Error.log_or_raise ~loc:annot.pjka_loc
        (Insufficient_level { jkind = annot; required_layouts_level });
    const

  let of_annotation ?(use_abstract_jkinds = true) ?(warn = true) ~context env
      annot =
    of_user_written_annotation env ~use_abstract_jkinds ~warn
      ~context:(Right_jkind context) annot
end

module Desc = struct
  type 'd t = (Sort.Flat.t Layout.t, 'd) base_and_axes

  let of_const t =
    Base_and_axes.map_layout (fun l -> l |> Layout.of_const |> Layout.get) t

  let get_const t = Base_and_axes.map_layout_option Layout.get_flat_const t

  (* CR layouts v2.8: This will probably need to be overhauled with
     [with]-types. See also [Printtyp.out_jkind_of_desc], which uses the same
     algorithm. Internal ticket 5096. *)
  let format_verbose ~verbosity env ppf t =
    let pp_string_list ppf lst =
      Fmt.pp_print_list
        ~pp_sep:(fun f () -> Fmt.fprintf f " ")
        Fmt.pp_print_string ppf lst
    in
    let rec format_desc ~nested ppf (desc : _ t) =
      match desc.base with
      | Layout (Sort (Var n, sa)) ->
        let sort_var_str = Fmt.asprintf "'s%d" (Sort.Var.get_print_number n) in
        pp_string_list ppf (sort_var_str :: Scannable_axes.to_string_list sa)
      (* Analyze structure (products, addressability, and box) before calling
         [get_const]: the machinery in [Const.format] works better for atomic
         layouts. *)
      | Layout (Product lays) ->
        let pp_sep ppf () = Fmt.fprintf ppf "@ & " in
        Fmt.pp_nested_list ~nested
          ~pp_element:(fun ~nested ppf layout ->
            format_ampersand_component ~nested ppf desc layout)
          ~pp_sep ppf lays
      | Layout (Addressable lay) when Option.is_none (get_const desc) ->
        if Layout.is_surely_addressable_flat lay
        then format_desc ~nested ppf { desc with base = Layout lay }
        else
          Fmt.fprintf ppf "%a addressable"
            (fun ppf -> format_desc ~nested:true ppf)
            { desc with base = Layout lay }
      | Layout (Box (lay, sa)) when Option.is_none (get_const desc) ->
        Fmt.fprintf ppf "%a %a"
          (fun ppf -> format_desc ~nested:true ppf)
          { desc with base = Layout lay }
          pp_string_list
          ("box" :: Scannable_axes.to_string_list sa)
      | Layout _ | Kconstr _ -> (
        match get_const desc with
        | Some c -> Const.format ~verbosity env ppf c
        | None -> assert false (* handled above *))
    and format_ampersand_component ~nested ppf (desc : _ t)
        (layout : Sort.Flat.t Layout.t) =
      let format_desc ~nested ppf layout =
        format_desc ~nested ppf { desc with base = Layout layout }
      in
      if Layout.is_surely_addressable_flat layout
      then format_desc ~nested ppf (Layout.strip_head_addressable_flat layout)
      else
        Fmt.fprintf ppf "%a inherit"
          (fun ppf -> format_desc ~nested:true ppf)
          layout
    in
    format_desc ppf ~nested:false t

  let format ppf t = format_verbose ~verbosity:Not_verbose ppf t
end

(******************************)
(* constants *)

let is_best t = match t.quality with Best -> true | Not_best -> false

let unsafely_set_bounds (type l r) env ~(from : (l * r) jkind) t =
  { t with jkind = Jkind_desc.unsafely_set_bounds env t.jkind ~from:from.jkind }

(******************************)
(* construction *)

let of_new_sort_var ~why ~level =
  let jkind, sort = Jkind_desc.of_new_sort_var ~level Scannable_axes.max in
  fresh_jkind jkind ~annotation:None ~why:(Concrete_creation why), sort

let of_new_sort ~why ~level = fst (of_new_sort_var ~why ~level)

let rec instance_layout : Sort.t Layout.t -> Sort.t Layout.t = function
  | Sort (s, sa) -> Sort (Sort.instance s, sa)
  | Product ls -> Product (List.map instance_layout ls)
  | Any _ as l -> l
  | Addressable l -> Addressable (instance_layout l)
  | Box (l, sa) -> Box (instance_layout l, sa)

let instance jkind =
  match jkind.jkind.base with
  | Kconstr _ -> jkind
  | Layout l ->
    let jkind_desc = { jkind.jkind with base = Layout (instance_layout l) } in
    { jkind with jkind = jkind_desc }

let of_new_legacy_sort_var ~why ~level =
  let jkind, sort =
    Jkind_desc.of_new_sort_var ~level Scannable_axes.value_axes
  in
  fresh_jkind jkind ~annotation:None ~why:(Concrete_legacy_creation why), sort

let of_new_non_float_sort_var ~why ~level =
  let jkind, sort =
    Jkind_desc.of_new_sort_var ~level
      { nullability = Maybe_null; separability = Non_float }
  in
  fresh_jkind jkind ~annotation:None ~why:(Concrete_creation why), sort

let of_new_legacy_sort ~why ~level = fst (of_new_legacy_sort_var ~why ~level)

let of_sort_univar ~why univar =
  let jkind = Jkind_desc.of_sort_univar univar in
  fresh_jkind jkind ~annotation:None ~why:(Concrete_creation why)

let of_annotated_const ~context ~annotation ~const ~const_loc =
  let context = Context_with_transl.get_context context in
  of_const ~annotation
    ~why:(Annotated (context, const_loc))
    const ~quality:Not_best ~ran_out_of_fuel_during_normalize:false

let of_annotation_lr ~use_abstract_jkinds ~warn ~context env
    (annot : Parsetree.jkind_annotation) =
  let const =
    Const.of_user_written_annotation ~use_abstract_jkinds ~warn ~context env
      annot
  in
  of_annotated_const ~annotation:(Some annot) ~const ~const_loc:annot.pjka_loc
    ~context

let of_annotation ?(use_abstract_jkinds = true) ?(warn = true) ~context env
    annot =
  of_annotation_lr ~use_abstract_jkinds ~warn ~context:(Right_jkind context) env
    annot

let of_annotation_option_default ?use_abstract_jkinds ~default ~context env =
  function
  | None -> default
  | Some annot -> of_annotation ?use_abstract_jkinds ~context env annot

let of_attribute ~context
    (attribute : Builtin_attributes.jkind_attribute Location.loc) =
  let ({ jkind = const; name } : Const.Builtin.t) =
    Const.Builtin.of_attribute attribute.txt
  in
  of_annotated_const ~context ~annotation:(mk_annot name) ~const
    ~const_loc:attribute.loc

let of_type_decl_gen ?(use_abstract_jkinds = true) ?(warn = true) ~context
    ~transl env (decl : Parsetree.type_declaration) =
  let context = Context_with_transl.Left_jkind (transl, context) in
  let jkind_of_annotation =
    decl.ptype_jkind_annotation
    |> Option.map (fun annot ->
        of_annotation_lr ~use_abstract_jkinds ~warn ~context env annot, annot)
  in
  let jkind_of_attribute =
    Builtin_attributes.jkind decl.ptype_attributes
    |> Option.map (fun attr ->
        (of_attribute ~context attr |> disallow_right, None), attr)
  in
  match jkind_of_annotation, jkind_of_attribute with
  | None, None -> None
  | Some (jkind, annot), None -> Some (jkind, Some annot)
  | None, Some (jkind_with_annot, _) -> Some jkind_with_annot
  | Some (jkind_from_annot, from_annotation), Some (_, from_attribute) ->
    Error.log_or_raise ~loc:decl.ptype_loc
      (Multiple_jkinds { from_annotation; from_attribute });
    Some (jkind_from_annot, Some from_annotation)

let of_type_decl ?use_abstract_jkinds ?warn ~context ~transl_type env decl =
  of_type_decl_gen ?use_abstract_jkinds ?warn ~context
    ~transl:(Context_with_transl.Transl_type transl_type) env decl

let of_type_decl_overapproximate_unknown ~context env
    (decl : Parsetree.type_declaration) =
  (* Suppress redundant-modifier/-kind-modifier warnings here: this is an
     approximation pass, and the same annotation is parsed again (with
     [~warn:true]) during the non-approximated jkind computation. *)
  of_type_decl_gen ~use_abstract_jkinds:false ~warn:false ~context
    ~transl:Context_with_transl.Overapproximate_to_top env decl
  |> Option.map fst

let for_at_at_unboxed_record ~get_ty_base ~lbl ~ld_type =
  let inner_jkind_base = get_ty_base ld_type in
  let jkind_of_base =
    fresh_jkind
      { base = inner_jkind_base;
        mod_bounds = Mod_bounds.min;
        with_bounds = No_with_bounds
      }
      ~annotation:None ~why:(Value_creation At_at_unboxed_record)
  in
  jkind_of_base
  |> add_with_bounds ~modality:lbl.Types.ld_modalities ~type_expr:ld_type

let apply_modality_l modality jk =
  let bounds_mask = Mod_bounds.mask_of_modality ~modality in
  let mod_bounds = Mod_bounds.apply_mask jk.jkind.mod_bounds bounds_mask in
  let with_bounds =
    With_bounds.map
      (fun ti -> { bounds_mask = Bounds_mask.meet ti.bounds_mask bounds_mask })
      jk.jkind.with_bounds
  in
  { jk with jkind = { jk.jkind with mod_bounds; with_bounds } }
  |> disallow_right

let apply_modality_r modality jk =
  let bounds_mask = Mod_bounds.mask_of_modality ~modality in
  let mod_bounds = Mod_bounds.relax_by_mask_r jk.jkind.mod_bounds bounds_mask in
  { jk with jkind = { jk.jkind with mod_bounds } } |> disallow_left

let for_boxed_tuple elts =
  List.fold_right
    (fun (_, type_expr) ->
      add_with_bounds ~modality:Mode.Modality.Const.id ~type_expr)
    elts
    (Builtin.immutable_data ~why:Tuple |> mark_best)

let for_open_boxed_row =
  let mod_bounds =
    Mod_bounds.create Crossing.max ~externality:Externality.max
  in
  fresh_jkind
    { base =
        Layout
          (Sort
             ( Sort.scannable,
               { nullability = Non_null; separability = Non_float } ));
      mod_bounds;
      with_bounds = No_with_bounds
    }
    ~annotation:None ~why:(Value_creation Polymorphic_variant)

let limit_for_mode_crossing_rows = 100

let for_boxed_row row =
  if Btype.tvariant_not_immediate row
  then
    if not (Btype.static_row row)
    then
      (* CR layouts v2.8: We can probably do a fair bit better here in most
         cases. But if we ever allow open types to mode-cross, we have to get
         rid of the 100-row limit below. Internal ticket 5097 and 5098. *)
      for_open_boxed_row
    else
      (* Here we count how many rows are in the polymorphic variant and default
         to value if there are more than 100. This is to avoid regressions in
         compilation time, which was observed in some files with large
         polymorphic variants.

         We choose to make two different calls to [Btype.fold_row] to avoid
         doing allocations in the case where there's a large number of variants,
         as those allocations were enough to slow down the problematic files
         with large polymorphic variants. Presumably the second loop is fast
         anyways due to caching. *)
      (* CR layouts v2.8: Remove this [limit_for_mode_crossing_rows]
         restriction. See internal ticket 5435. *)
      let bounds_count = Btype.fold_row (fun acc _ -> acc + 1) 0 row in
      if bounds_count <= limit_for_mode_crossing_rows
      then
        let base = Builtin.immutable_data ~why:Polymorphic_variant in
        Btype.fold_row
          (fun jkind type_expr ->
            add_with_bounds ~modality:Mode.Modality.Const.id ~type_expr jkind)
          base row
        |> mark_best
      else Builtin.value ~why:Polymorphic_variant_too_big
  else Builtin.immediate ~why:Immediate_polymorphic_variant

let for_arrow =
  fresh_jkind
    { base =
        Layout
          (Sort
             ( Sort.scannable,
               { nullability = Non_null; separability = Non_float } ));
      mod_bounds = Mod_bounds.for_arrow;
      with_bounds = No_with_bounds
    }
    ~annotation:None ~why:(Value_creation Arrow)
  |> mark_best

let for_object =
  (* The crossing of objects are based on the fact that they are
     produced/defined/allocated at legacy, which applies to only the
     comonadic axes. *)
  let comonadic =
    Crossing.Comonadic.always_constructed_at
      With_regionality.Comonadic.Const.legacy
  in
  let monadic =
    Crossing.Monadic.create
      ~uniqueness:(Crossing.Per_axis.min (Crossing.Axis.Monadic Uniqueness))
        (* Since [global] implies [aliased] in presence of borrowing,
           objects also cross uniqueness. *)
      ~contention:(Crossing.Per_axis.max (Crossing.Axis.Monadic Contention))
      ~visibility:(Crossing.Per_axis.max (Crossing.Axis.Monadic Visibility))
      ~staticity:(Crossing.Per_axis.max (Crossing.Axis.Monadic Staticity))
  in
  fresh_jkind
    { base =
        Layout
          (Sort
             ( Sort.scannable,
               { nullability = Non_null; separability = Non_float } ));
      mod_bounds =
        Mod_bounds.create { comonadic; monadic } ~externality:Externality.max;
      with_bounds = No_with_bounds
    }
    ~annotation:None ~why:(Value_creation Object)

let for_array_element_sort ~level =
  let jkind_desc, sort =
    Jkind_desc.of_new_sort_var ~level
      { nullability = Maybe_null; separability = Separable }
  in
  let jkind = { for_array_argument.jkind with base = jkind_desc.base } in
  ( fresh_jkind jkind ~annotation:None ~why:(Concrete_creation Array_element),
    sort )

let for_effect_arg ident =
  let why : History.value_creation_reason =
    Type_argument { parent_path = Path.Pident ident; position = 1; arity = 1 }
  in
  Builtin.value ~why

(******************************)
(* elimination and defaulting *)

type normalize_mode = Base_and_axes.normalize_mode =
  | Require_best
  | Ignore_best

type kind_rounding_mode =
  | Round_up
  | Round_down

type crossing_approximation_mode =
  | At_least_crosses
  | At_most_crosses

(* Mode crossing is order-reversing in the kind: a superkind crosses at most
   what the kind crosses. So rounding the kind up gives a lower bound on what
   the type crosses (it crosses at least that), and rounding it down gives an
   upper bound (it crosses at most that). *)
let kind_rounding_of_crossing_approximation_mode :
    crossing_approximation_mode -> kind_rounding_mode = function
  | At_least_crosses -> Round_up
  | At_most_crosses -> Round_down

let[@inline] normalize ~mode ~context env t =
  let mode : Base_and_axes.normalize_mode =
    match mode with Require_best -> Require_best | Ignore_best -> Ignore_best
  in
  let jkind, fuel_result =
    Base_and_axes.normalize ~context ~ambient_bounds:Axis_lattice.bot
      ~previously_ran_out_of_fuel:t.ran_out_of_fuel_during_normalize ~mode env
      t.jkind
  in
  { t with
    jkind;
    quality =
      (match t.quality, fuel_result with
      | Not_best, _ | _, Ran_out_of_fuel -> Not_best
      | Best, Sufficient_fuel -> Best);
    ran_out_of_fuel_during_normalize =
      (match fuel_result with
      | Ran_out_of_fuel -> true
      | _ -> t.ran_out_of_fuel_during_normalize)
  }

let extract_layout : 'l 'r. _ -> ('l * 'r) jkind -> _ =
 fun env t ->
  (* Don't use [fully_expand_aliases] to avoid computing anything on bounds *)
  match t.jkind.base with
  | Layout l -> Ok l
  | Kconstr (p, sa, op) -> (
    match Env.find_jkind_expansion p env with
    | exception Not_found -> Error p
    | jkind ->
      Const.get_layout_result env jkind
      |> Result.map (fun l -> Layout.Const.apply_operator l op)
      |> Result.map Layout.of_const
      |> Result.map (fun l -> Layout.meet_root_scannable_axes l sa))

let extract_layout_opt env t = extract_layout env t |> Result.to_option

let get_layout_defaulting_to_scannable env jkind =
  extract_layout_opt env jkind |> Option.map Layout.default_to_scannable_and_get

let get_layout env jk : Layout.Const.t option =
  Option.bind (extract_layout_opt env jk) Layout.get_const

let default_to_scannable t =
  (* [Kconstr] cannot contain non-generic variables which could be defaulted. *)
  match t.jkind.base with
  | Kconstr _ -> ()
  | Layout l -> ignore (Layout.default_to_scannable_and_get l)

let generalize ~current_level t =
  match t.jkind.base with
  (* [Kconstr] cannot contain non-generic variables to generalize. *)
  | Kconstr _ -> ()
  | Layout l -> Layout.generalize ~current_level l

let rec update_level_base_and_axes env level jkind =
  match jkind.base with
  | Kconstr (path, _, _) when level < Path.scope path -> (
    match Base_and_axes.expand_base_once_const env jkind with
    | Expanded jkind' ->
      Base_and_axes.jkind_desc_of_const jkind'
      |> update_level_base_and_axes env level
    | Not_expanded | Missing_cmi _ -> Error (Layout.Escape path))
  | Kconstr _ -> Ok jkind
  | Layout l -> Layout.update_level level l |> Result.map (fun () -> jkind)

let update_level env level t =
  update_level_base_and_axes env level t.jkind
  |> Result.map (fun jkind ->
      if jkind != t.jkind then Some { t with jkind } else None)

let get t = Jkind_desc.get t.jkind

(* CR layouts: this function is suspect; it seems likely to reisenberg
   that refactoring could get rid of it *)
let sort_option_of_jkind env (t : jkind_l) : sort option =
  let rec sort_of_layout (t : _ Layout.t) =
    match t with
    | Any _ -> None
    | Sort (s, _) -> Some s
    | Product ls -> (
      match Misc.Stdlib.List.map_option sort_of_layout ls with
      | None -> None
      | Some sorts -> Some (Sort.of_desc (Product sorts)))
    | Addressable l ->
      Option.map (fun s -> Sort.of_desc (Addressable s)) (sort_of_layout l)
    | Box _ -> Some Sort.scannable
  in
  match extract_layout env t with
  | Ok layout -> sort_of_layout layout
  | Error _ ->
    (* CR-someday lmaurer: This assumes that the only reason [extract_layout]
       would return an [Error] is because of an abstract kind, which is not
       true: there could be worse problems like a path missing from the
       environment. Unfortunately, being more careful would require changing
       [Env.find_jkind_expansion] (see comment there). *)
    None

let sort_of_jkind env (t : jkind_l) : sort =
  match sort_option_of_jkind env t with
  | Some sort -> sort
  | None -> Misc.fatal_error "Jkind.sort_of_jkind: layout is any"

let get_mod_bounds (type l r) ~rounding ~context ~ambient_bounds env
    (jk : (l * r) jkind) =
  let normalized, fuel_status =
    let mode =
      (* [Round_up] wants an upper bound on the kind. A kind that is not best is
         an upper bound on the real kind, so we may expand with-bound types
         using such kinds. [Round_down] wants a lower bound, and a kind that is
         not best gives none. So it normalizes with [Require_best], which
         expands only kinds that are exactly known. *)
      match rounding with
      | Round_up -> Ignore_best
      | Round_down -> Require_best
    in
    Base_and_axes.normalize ~mode ~ambient_bounds
      ~previously_ran_out_of_fuel:jk.ran_out_of_fuel_during_normalize ~context
      env jk.jkind
  in
  match rounding with
  | Round_up -> (
    match normalized with
    | { base = Kconstr _; with_bounds = With_bounds _; _ } ->
      (* We could do something more precise here, only setting axes that have
         with_bounds to max. But as such kinds already aren't representable, and
         this function is mainly used for mode crossing or optimizations, we
         don't expect this to come up much. *)
      Mod_bounds.max
    | { base = Kconstr _ | Layout _; with_bounds = No_with_bounds; mod_bounds }
      ->
      mod_bounds
    | { base = Layout _; with_bounds = With_bounds _; _ } ->
      Misc.fatal_error
        "Jkind.get_mod_bounds: violated Ignore_best normalize invariant.")
  | Round_down -> (
    match jk.quality, fuel_status, normalized.base with
    | Best, Base_and_axes.Fuel_status.Sufficient_fuel, Layout _ ->
      (* The kind is exactly known, fully normalized and has a concrete layout,
         so its mod-bounds hold for the type. We return only the mod-bounds and
         drop the with-bounds that normalization could not expand. With-bounds
         can only raise the kind, so this is a lower bound. *)
      normalized.mod_bounds
    | _, _, _ -> Mod_bounds.min)

let all_nonmodal_axes = Axis_lattice.of_axis_set Axis_set.all_nonmodal_axes

let get_mode_crossing (type l r) ~approximation_mode ~context env
    (jk : (l * r) jkind) =
  let rounding =
    kind_rounding_of_crossing_approximation_mode approximation_mode
  in
  let mod_bounds =
    get_mod_bounds ~rounding ~context ~ambient_bounds:all_nonmodal_axes env jk
  in
  Mod_bounds.crossing mod_bounds

let to_unsafe_mode_crossing jkind =
  { unsafe_mod_bounds = jkind.jkind.mod_bounds;
    unsafe_with_bounds = jkind.jkind.with_bounds
  }

let all_except_externality = Axis_lattice.of_axis_set Axis_set.all_modal_axes

let get_externality_upper_bound ~context env jk =
  let mod_bounds =
    get_mod_bounds ~rounding:Round_up ~context
      ~ambient_bounds:all_except_externality env jk
  in
  Mod_bounds.get mod_bounds ~axis:(Nonmodal Externality)

let set_externality_upper_bound jk externality_upper_bound =
  { jk with
    jkind =
      { jk.jkind with
        mod_bounds =
          Mod_bounds.set_externality externality_upper_bound jk.jkind.mod_bounds
      }
  }

let get_nullability env jk =
  let expanded = Base_and_axes.fully_expand_aliases env jk.jkind in
  let sa = Jkind_desc.get_scannable_axes_of_fully_expanded expanded in
  Option.map (fun ({ nullability; _ } : Scannable_axes.t) -> nullability) sa

let set_layout jk layout =
  { jk with jkind = { jk.jkind with base = Layout layout } }

let of_mod_bounds ~history mod_bounds =
  { jkind =
      { base = Layout (Any Scannable_axes.max);
        mod_bounds;
        with_bounds = No_with_bounds
      };
    annotation = None;
    history;
    has_warned = false;
    ran_out_of_fuel_during_normalize = false;
    quality = Not_best
  }

let apply_or_null_l env jkind =
  let or_null_axes ({ nullability; separability } : Scannable_axes.t) :
      Scannable_axes.t option =
    match nullability with
    | Maybe_null -> None
    | Non_null ->
      let separability : Separability.t =
        match separability with
        | Separable -> Maybe_separable
        | (Maybe_separable | Non_float | Non_pointer64 | Non_pointer) as s -> s
      in
      Some { nullability = Maybe_null; separability }
  in
  let rec or_null_layout : Sort.t Layout.t -> Sort.t Layout.t option = function
    (* CR-someday layouts: Currently, this function succeeds for [any] and sort
       variables, but as [or_null] can only take scannable arguments, it also
       seems reasonable to fail for [any] and unify a sort variable with
       [scannable]. We should investigate. *)
    | Any sa -> or_null_axes sa |> Option.map (fun sa -> Layout.Any sa)
    | Sort (s, sa) ->
      if Sort.is_scannable_or_var s
      then or_null_axes sa |> Option.map (fun sa -> Layout.Sort (s, sa))
      else None
    | Addressable l ->
      or_null_layout l |> Option.map (fun l -> Layout.Addressable l)
    | Box (l, sa) ->
      (* [_ box or_null] is not a box but merely a scannable layout *)
      or_null_axes (Layout.box_scannable_axes l sa)
      |> Option.map (fun sa -> Layout.Sort (Sort.scannable, sa))
    | Product _ -> None
  in
  let jkind =
    { jkind with jkind = Base_and_axes.fully_expand_aliases env jkind.jkind }
  in
  match jkind.jkind.base with
  | Kconstr _ -> Error ()
  | Layout l -> (
    match or_null_layout l with
    | Some l -> Ok (set_layout jkind l)
    | None -> Error ())

let apply_operator_l (operator : Jkind_types.Kind_operator.t) jkind =
  (match operator with
    | Id -> jkind
    | Addressable ->
      let base =
        match jkind.jkind.base with
        | Layout l -> Layout (Layout.addressable l)
        | Kconstr (p, sa, op) ->
          Kconstr (p, sa, Jkind_types.Kind_operator.compose op Addressable)
      in
      { jkind with jkind = { jkind.jkind with base } })
  |> disallow_right

let constrain_addressable_with ~constrain env jkind =
  match (Base_and_axes.fully_expand_aliases env jkind.jkind).base with
  | Layout l -> constrain ~allow_mutation:true l |> Result.map_error ignore
  | Kconstr (_, _, Addressable) -> Ok ()
  | Kconstr (_, _, Id) -> Error ()

(* Constrain a kind to be addressable, filling sort variables as needed:
   [k < k addressable]. Fails when it is not. *)
let constrain_below_addressable env jkind =
  constrain_addressable_with ~constrain:Layout.constrain_below_addressable env
    jkind

(* Constrain a kind to have an addressable kind below it, filling sort
   variables as needed: [k addressable < k]. Fails when it has none. *)
let constrain_above_addressable env jkind =
  constrain_addressable_with ~constrain:Layout.constrain_above_addressable env
    jkind

let apply_operator_r env (operator : Jkind_types.Kind_operator.t) jkind =
  (match operator with
    | Id -> Ok jkind
    | Addressable -> (
      let jkind =
        { jkind with
          jkind = Base_and_axes.fully_expand_aliases env jkind.jkind
        }
      in
      match jkind.jkind.base with
      | Layout l -> (
        (* In this case, we want to return a [jkind'] such that for any [k],
           [k addressable < jkind] can be reduced to [k < jkind'].

           Our strategy is to first constrain [jkind] "above addressable", which
           can be thought of as asserting ['fresh addressable < jkind]. Then, we
           return [jkind] stripping addressability, which can be thought of as
           returning ['fresh].

           This meets our original requirement, as [k < 'fresh] implies
           [k addressable < 'fresh addressable < jkind].

           However, stripping addressability is incomplete, in the same way that
           [Sort.Const.equate] is for addressability. This should be fixed when
           variables can carry proper addressability constraints. *)
        match Layout.constrain_above_addressable ~allow_mutation:true l with
        | Ok () -> Ok (set_layout jkind (Layout.strip_head_addressable l))
        | Error _ -> Error ())
      | Kconstr (p, sa, Addressable) ->
        Ok
          { jkind with jkind = { jkind.jkind with base = Kconstr (p, sa, Id) } }
      | Kconstr (_, _, Id) -> Error ()))
  |> Result.map disallow_left

let is_surely_addressable env jkind =
  match (Base_and_axes.fully_expand_aliases env jkind.jkind).base with
  | Layout l -> Layout.is_surely_addressable l
  | Kconstr (_, _, Addressable) -> true
  | Kconstr (_, _, Id) -> false

let apply_or_null_r env jkind =
  let payload_axes ({ nullability; separability } : Scannable_axes.t) :
      Scannable_axes.t option =
    match nullability with
    | Non_null -> None
    | Maybe_null ->
      let separability : Separability.t =
        match separability with
        | Separable -> Non_float
        | (Maybe_separable | Non_float | Non_pointer64 | Non_pointer) as s -> s
      in
      Some { nullability = Non_null; separability }
  in
  let rec payload_layout : Sort.t Layout.t -> Sort.t Layout.t option = function
    | Any sa -> payload_axes sa |> Option.map (fun sa -> Layout.Any sa)
    | Sort (s, sa) ->
      if Sort.is_scannable_or_var s
      then payload_axes sa |> Option.map (fun sa -> Layout.Sort (s, sa))
      else None
    | Addressable l ->
      payload_layout l |> Option.map (fun l -> Layout.Addressable l)
    | Box _ | Product _ ->
      (* No or_null type has this layout *)
      None
  in
  let jkind =
    { jkind with jkind = Base_and_axes.fully_expand_aliases env jkind.jkind }
  in
  match jkind.jkind.base with
  | Kconstr _ -> Error ()
  | Layout l -> (
    match payload_layout l with
    | Some l -> Ok (set_layout jkind l)
    | None -> Error ())

let for_or_null_variant env ~payload_type ~modality ~payload_jkind =
  match apply_or_null_l env payload_jkind with
  | Error () -> Error ()
  | Ok jkind ->
    (* A value of the type is either null, which mode-crosses everything the
       builtin ['a or_null]'s null does, or the payload under its modality.
       So the type gets the builtin's mod-bounds together with a with-bound
       on the payload, like [or_null_jkind] in [Predef]; only the layout
       (computed by [apply_or_null_l] above) comes from the payload's kind.

       We drop the payload kind's own mod- and with-bounds rather than keep
       them: they describe the payload's mode-crossing, and the with-bound on
       [payload_type] added below already accounts for that, at least as
       precisely (the payload kind may be a conservative bound, e.g. [value]
       for a type parameter, while normalizing the with-bound sees the
       instantiated payload type). *)
    let mod_bounds =
      Const.Builtin.value_or_null_mod_everything.jkind.mod_bounds
    in
    Ok
      ({ jkind with
         jkind = { jkind.jkind with mod_bounds; with_bounds = No_with_bounds }
       }
      |> add_with_bounds ~modality ~type_expr:payload_type
      |> mark_best)

let get_annotation jk = jk.annotation

(* [Some (op, sa)] if the jkind's layout is [any sa op]. *)
let any_layout env jkind =
  let rec go :
      _ Layout.t -> (Jkind_types.Kind_operator.t * Scannable_axes.t) option =
    function
    | Any sa -> Some (Id, sa)
    | Addressable l ->
      Option.map
        (fun (op, sa) -> Jkind_types.Kind_operator.compose op Addressable, sa)
        (go l)
    | Sort _ | Product _ | Box _ -> None
  in
  match extract_layout env jkind with Ok l -> go l | Error _ -> None

let any_layout_operator env jkind = Option.map fst (any_layout env jkind)

let instantiate_any_layout env jkind ~sort =
  Option.map
    (fun (op, sa) ->
      set_layout jkind (Layout.apply_operator (Sort (sort (), sa)) op))
    (any_layout env jkind)

let has_layout_any env jkind = Option.is_some (any_layout_operator env jkind)

type 'd decomposed_product =
  { components : 'd jkind list;
    outer_addressable : bool
  }

(* Given a jkind [k], produce its components [ks] and [outer_addressable] such
   that [k] is equivalent to [Product ks], or to [Addressable (Product ks)]
   when [outer_addressable] is set. Never does any mutation. *)
let decompose_product env jk =
  let mk_jkind layout = set_layout jk layout in
  let rec deal_with_sort ~addressable (s : Sort.t) =
    match Sort.get_desc s with
    | Var _ -> None
    | Base _ -> None
    | Product sorts ->
      Some
        ( List.map (fun sort -> Layout.Sort (sort, Scannable_axes.max)) sorts,
          addressable )
    | Addressable s -> deal_with_sort ~addressable:true s
    | Univar _ -> Misc.fatal_error "Jkind.decompose_product: Univar in product"
  in
  match extract_layout env jk with
  | Error _ -> None
  | Ok layout ->
    let rec deal_with_layout ~addressable : _ Layout.t -> _ = function
      | Any _ -> None
      | Addressable l -> deal_with_layout ~addressable:true l
      | Product layouts -> Some (layouts, addressable)
      | Sort (s, _) -> deal_with_sort ~addressable s
      | Box _ -> None
    in
    (* CR layouts v7.1: The histories here are wrong (we are giving each
       component the history of the whole product).  They don't show up in
       errors, so it's fine for now, but we'll probably need to fix this as
       part of improving errors around products. A couple options: re-work
       the relevant bits of [Ctype.type_jkind_sub] to just work on layouts,
       or introduce product histories. *)
    Option.map
      (fun (layouts, addressable) ->
        { components = List.map mk_jkind layouts;
          outer_addressable = addressable
        })
      (deal_with_layout ~addressable:false layout)

let decompose_products_for_sub env ~num_components ty's_jkind jkind =
  match decompose_product env ty's_jkind, decompose_product env jkind with
  | ( Some
        { components = ty's_jkinds; outer_addressable = ty's_outer_addressable },
      Some { components = jkinds; outer_addressable } )
    when List.length ty's_jkinds = num_components
         && List.length jkinds = num_components ->
    (* As in [Layout.sub], to compare a product with [addressable] on the
       outside against one without, first constrain the latter's
       components... *)
    let open Misc.Stdlib.Monad.Result.Syntax in
    let+ () =
      match ty's_outer_addressable, outer_addressable with
      | true, false ->
        (* ...e.g., [Addressable (Product [k1; k2]) < Product [k3; k4]] can be
           reduced to the conjunction of:
           - [k3 addressable < k3]
           - [k4 addressable < k4]
           - [k1 < k3]
           - [k2 < k4]

           Here, we constrain the first two, and return [[k1; k2], [k3; k4]]. *)
        Misc.Stdlib.List.iter_until_error
          ~f:(constrain_above_addressable env)
          jkinds
      | false, true ->
        (* ...and [Product [k1; k2] < Addressable (Product [k3; k4])] can be
           reduced to the conjunction of:
           - [k1 < k1 addressable]
           - [k2 < k2 addressable]
           - [k1 < k3]
           - [k2 < k4]

           Here, we constrain the first two, and return [[k1; k2], [k3; k4]]. *)
        Misc.Stdlib.List.iter_until_error
          ~f:(constrain_below_addressable env)
          ty's_jkinds
      | true, true | false, false -> Ok ()
    in
    ty's_jkinds, jkinds
  | Some { components = ty's_jkinds; outer_addressable = _ }, None
    when has_layout_any env jkind && List.length ty's_jkinds = num_components ->
    (* Even though [jkind] has layout any, it still might have mode-crossing
       restrictions, so we duplicate the jkind for each component. *)
    Ok (ty's_jkinds, List.init num_components (fun _ -> jkind))
  | _ ->
    (* Products don't line up. This is only possible if the type was given a
       jkind annotation of the wrong product arity. *)
    Error ()

(*********************************)
(* pretty printing *)

(* CR layouts v2.8: This is the spot where we could print the annotation in
   the jkind, if there is one. But actually the output seems better without
   doing so, because it teaches the user that e.g. [value mod local] is better
   off spelled [value]. Possibly remove [jkind.annotation], but only after
   we have a proper printing story. Internal ticket 5096. *)
let format_verbose ~verbosity env ppf jkind =
  Desc.format_verbose ~verbosity env ppf (Jkind_desc.get jkind.jkind)

let format env ppf jkind =
  format_verbose ~verbosity:(Format_verbosity.default ()) env ppf jkind

let printtyp_path : (Fmt.formatter -> Path.t -> unit) ref =
  ref (fun _ _ -> assert false)

let set_printtyp_path f = printtyp_path := f

module Report_missing_cmi : sig
  (* used both in format_history and in Violation.report_general *)
  val report_missing_cmis : Fmt.formatter -> Path.Set.t -> unit
end = struct
  open Format_doc

  (* CR layouts: Remove this horrible (but useful) heuristic once we have
     transitive dependencies in jenga. *)
  let guess_library_name path =
    (* A heuristic for guessing at a plausible library name for an identifier
       with a missing .cmi file; definitely less likely to be right outside of
       Jane Street. *)
    let root_module_name p = p |> Path.head |> Ident.name in
    let delete_trailing_double_underscore s =
      if Misc.Stdlib.String.ends_with ~suffix:"__" s
      then String.sub s 0 (String.length s - 2)
      else s
    in
    match (path : Path.t) with
    | Pdot _ as p ->
      Some
        (match root_module_name p with
        | "Location" | "Longident" -> "ocamlcommon"
        | mn ->
          mn |> String.lowercase_ascii |> delete_trailing_double_underscore)
    | Pident _ | Papply _ | Pextra_ty _ -> None

  let missing_cmi_hint ppf library_name =
    fprintf ppf "@,Hint: Adding \"%s\" to your dependencies might help."
      library_name

  let report_missing_cmis ppf paths =
    let libraries_to_hint =
      Path.Set.fold
        (fun p acc ->
          match guess_library_name p with
          | None -> acc
          | Some s -> Misc.Stdlib.String.Set.add s acc)
        paths Misc.Stdlib.String.Set.empty
    in
    Path.Set.iter
      (fprintf ppf "@,@[No .cmi file found containing %a.@]" !printtyp_path)
      paths;
    Misc.Stdlib.String.Set.iter (missing_cmi_hint ppf) libraries_to_hint
end

include Report_missing_cmi

(* CR layouts: should this be configurable? In the meantime, you
   may want to change these to experiment / debug. *)

(* should we print histories at all? *)
let display_histories = true

(* should we print histories in a way users can understand?
   The alternative is to print out all the data, which may be useful
   during debugging. *)
let flattened_histories = true

(* This module is just to keep all the helper functions more locally
   scoped. *)
module Format_history = struct
  (* CR layouts: all the output in this section is subject to change;
     actually look closely at error messages once this is activated *)

  open Format_doc

  let format_with_notify_js ppf str =
    fprintf ppf
      "@[%s.@ Please notify the Jane Street compilers group if you see this \
       output@]"
      str

  let format_position ~arity position =
    let to_ordinal num = Int.to_string num ^ Misc.ordinal_suffix num in
    match arity with 1 -> "" | _ -> to_ordinal position ^ " "

  let format_concrete_creation_reason ppf :
      History.concrete_creation_reason -> unit = function
    | Match -> fprintf ppf "a value of this type is matched against a pattern"
    | Extension_constructor_declaration _ ->
      fprintf ppf "it's the type of an argument to an extension constructor"
    | Extension_label_declaration lbl ->
      fprintf ppf "it is the type of field %s of an extension constructor"
        (Ident.name lbl)
    | Record_projection ->
      fprintf ppf "it's the record type used in a projection"
    | Record_assignment ->
      fprintf ppf "it's the record type used in an assignment"
    | Record_functional_update ->
      fprintf ppf "it's the record type used in a functional update"
    | Field_projection ->
      fprintf ppf "it's the type of a field in a record being projected from"
    | Field_assignment ->
      fprintf ppf "it's the type of a field being assigned a value"
    | Field_functional_update ->
      fprintf ppf "it's the type of a field involved in a functional update"
    | Constructor_arg_projection ->
      fprintf ppf "it's the type of a constructor argument being projected"
    | Constructor_arg_assignment ->
      fprintf ppf
        "it's the type of a constructor argument being assigned a value"
    | Let_binding -> fprintf ppf "it's the type of a variable bound by a `let`"
    | Function_argument ->
      fprintf ppf "we must know concretely how to pass a function argument"
    | Function_result ->
      fprintf ppf "we must know concretely how to return a function result"
    | Structure_item_expression ->
      fprintf ppf "it's the type of an expression in a structure"
    | External_argument ->
      fprintf ppf "it's the type of an argument in an external declaration"
    | External_result ->
      fprintf ppf "it's the type of the result of an external declaration"
    | Statement -> fprintf ppf "it's the type of a statement"
    | Optional_arg_default ->
      fprintf ppf "it's the type of an optional argument default"
    | Tuple_element -> fprintf ppf "it's the type of a tuple element"
    | Layout_poly_in_external ->
      fprintf ppf
        "it's the layout polymorphic type in an external declaration@ \
         ([@@layout_poly] forces all variables of layout 'any' to be@ \
         representable at call sites)"
    | Array_element -> fprintf ppf "it's the type of an array element"
    | Idx_element ->
      fprintf ppf
        "it's the element type (the second type parameter) for a@ block index \
         (idx_imm or idx_mut)"
    | Address_contents ->
      fprintf ppf
        "it's the type of the value at an address@ in an address pattern"
    | Field_in_indexed_record ->
      fprintf ppf
        "it's the type of a field in a record type into which a@ block index \
         (idx_imm or idx_mut) is being created"
    | Structure_item ->
      fprintf ppf "it's the type of something stored in a module"
    | Signature_item -> fprintf ppf "it's the type of something in a signature"
    | Law_parameter -> fprintf ppf "it's the type of a law parameter"
    | Layout_poly -> fprintf ppf "it's the layout polymorphic type"
    | Typing_recovery ->
      fprintf ppf "it's a fake kind created during error recovery"
    | Module_projection ->
      fprintf ppf "it's the type of an item in a module being projected from"
    | Module_coercion ->
      fprintf ppf "it's the type of an item in a module being coerced"
    | Module_inclusion ->
      fprintf ppf "it's the type of an item in a module being included"
    | Module_open ->
      fprintf ppf "it's the type of an item in a module being opened"
    | Module_argument ->
      fprintf ppf
        "it's the type of an item in an argument for a parameterized library"
    | Unannotated_newtype name ->
      fprintf ppf "it's the unannotated locally abstract type %s" name

  let format_concrete_legacy_creation_reason ppf :
      History.concrete_legacy_creation_reason -> unit = function
    | Unannotated_type_parameter path ->
      fprintf ppf "it instantiates an unannotated type parameter of %a"
        !printtyp_path path
    | Wildcard -> fprintf ppf "it's a _ in the type"
    | Unification_var -> fprintf ppf "it's a fresh unification variable"

  let rec format_annotation_context : type l r.
      _ -> (l * r) History.annotation_context -> unit =
   fun ppf -> function
    | Type_declaration p ->
      fprintf ppf "the declaration of the type %a" !printtyp_path p
    | Type_parameter (path, var) ->
      let var_string = match var with None -> "_" | Some v -> "'" ^ v in
      fprintf ppf "@[%s@ in the declaration of the type@ %a@]" var_string
        !printtyp_path path
    | Newtype_declaration name ->
      fprintf ppf "the abstract type declaration for %s" name
    | Constructor_type_parameter (cstr, name) ->
      fprintf ppf "@[%s@ in the declaration of constructor@ %a@]" name
        !printtyp_path cstr
    | Existential_unpack name -> fprintf ppf "the existential variable %s" name
    | Univar name -> fprintf ppf "the universal variable %s" name
    | Type_variable name -> fprintf ppf "the type variable %s" name
    | Implicit_jkind name ->
      fprintf ppf "the implicit kind of type variables named %s" name
    | Type_wildcard loc ->
      fprintf ppf "the wildcard _ at %a"
        (Location.Doc.loc ~capitalize_first:false)
        loc
    | Type_of_kind loc ->
      fprintf ppf "the type at %a"
        (Location.Doc.loc ~capitalize_first:false)
        loc
    | Jkind_declaration p ->
      fprintf ppf "the declaration of the kind %a" !printtyp_path p
    | With_error_message (_message, context) ->
      (* message gets printed in [format_flattened_history] so we ignore it here *)
      format_annotation_context ppf context

  let format_any_creation_reason ppf ~layout_or_kind :
      History.any_creation_reason -> _ = function
    | Missing_cmi p ->
      fprintf ppf "the .cmi file for %a is missing" !printtyp_path p
    | Initial_typedecl_env ->
      format_with_notify_js ppf
        "a dummy kind of any is used to check mutually recursive datatypes"
    | Wildcard -> format_with_notify_js ppf "there's a _ in the type"
    | Unification_var ->
      format_with_notify_js ppf "it's a fresh unification variable"
    | Dummy_jkind ->
      format_with_notify_js ppf
        "it's assigned a dummy kind that should have been overwritten"
    (* CR layouts: Improve output or remove this constructor ^^ *)
    | Type_expression_call ->
      format_with_notify_js ppf
        "there's a call to [type_expression] via the ocaml API"
    | Inside_of_Tarrow -> fprintf ppf "argument or result of a function type"
    | Array_type_argument ->
      fprintf ppf "it's the type argument to the array type"
    | Type_argument { parent_path; position; arity } ->
      fprintf ppf "the %stype argument of %a has %s any"
        (format_position ~arity position)
        !printtyp_path parent_path layout_or_kind
    | Inside_quote ->
      fprintf ppf "it's the type of an expression inside of a quote"
    | Evaluated_quote -> fprintf ppf "it's the result of evaluating a quote"
    | Old_style_unboxed_type -> fprintf ppf "it's an [@@@@unboxed] type"

  let format_immediate_creation_reason ppf :
      History.immediate_creation_reason -> _ = function
    | Enumeration ->
      fprintf ppf
        "it's an enumeration variant type (all constructors are constant)"
    | Primitive id ->
      fprintf ppf "it is the primitive immediate type %s" (Ident.name id)
    | Immediate_polymorphic_variant ->
      fprintf ppf
        "it's an enumeration variant type (all constructors are constant)"

  let format_immediate_or_null_creation_reason ppf :
      History.immediate_or_null_creation_reason -> _ = function
    | Primitive id ->
      fprintf ppf "it is the primitive immediate_or_null type %s"
        (Ident.name id)

  let format_scannable_creation_reason ppf :
      History.scannable_creation_reason -> _ = function
    | Dummy_jkind ->
      format_with_notify_js ppf
        "it's assigned a dummy kind that should have been overwritten"

  let format_value_or_null_creation_reason ppf ~layout_or_kind :
      History.value_or_null_creation_reason -> _ = function
    | Primitive id ->
      fprintf ppf "it is the primitive value_or_null type %s" (Ident.name id)
    | Separability_check ->
      fprintf ppf "the check that a type is definitely not `float`"
    | Polymorphic_variant_field ->
      fprintf ppf "it's the type of the field of a polymorphic variant"
    | V1_safety_check ->
      fprintf ppf "it has to be value for the V1 safety check"
    | Probe -> format_with_notify_js ppf "it's a probe"
    | Captured_in_object ->
      fprintf ppf "it's the type of a variable captured in an object"
    | Let_rec_variable v ->
      fprintf ppf "it's the type of the recursive variable %s" (Ident.name v)
    | Type_argument { parent_path; position; arity } ->
      fprintf ppf "the %stype argument of %a has %s value_or_null"
        (format_position ~arity position)
        !printtyp_path parent_path layout_or_kind
    | Or_null_payload _parent_path ->
      fprintf ppf
        "an [@@@@or_null] type gets the %s of or_null@ applied to its payload \
         type"
        layout_or_kind
    | Recmod_fun_arg ->
      fprintf ppf
        "it's the type of the first argument to a function in a recursive \
         module"
    | Array_comprehension_element ->
      fprintf ppf "it's the element type of array comprehension"
    | Array_comprehension_iterator_element ->
      fprintf ppf
        "it's the element type of an array that is iterated over in a \
         comprehension"
    | List_comprehension_element ->
      fprintf ppf "it's the element type of a list comprehension"
    | Idx_base ->
      fprintf ppf
        "it's the base type (the first type parameter) for a@ block index (idx \
         or mut_idx)"

  let format_value_creation_reason ppf ~layout_or_kind :
      History.value_creation_reason -> _ = function
    | Class_let_binding ->
      fprintf ppf "it's the type of a let-bound variable in a class expression"
    | Object -> fprintf ppf "it's the type of an object"
    | Instance_variable -> fprintf ppf "it's the type of an instance variable"
    | Object_field -> fprintf ppf "it's the type of an object field"
    | Class_field -> fprintf ppf "it's the type of a class field"
    | Boxed_record -> fprintf ppf "it's a boxed record type"
    | Boxed_variant -> fprintf ppf "it's a boxed variant type"
    | Unboxed_variant -> fprintf ppf "it's an @@@@unboxed variant type"
    | At_at_unboxed_record -> fprintf ppf "it's an @@@@unboxed record type"
    | Boxed -> fprintf ppf "it's a boxed type"
    | Extensible_variant -> fprintf ppf "it's an extensible variant type"
    | Primitive id ->
      fprintf ppf "it is the primitive value type %s" (Ident.name id)
    | Type_argument { parent_path; position; arity } ->
      fprintf ppf "the %stype argument of %a has %s value"
        (format_position ~arity position)
        !printtyp_path parent_path layout_or_kind
    | Or_null_payload parent_path ->
      fprintf ppf "the payload of %a has %s value" !printtyp_path parent_path
        layout_or_kind
    | Tuple -> fprintf ppf "it's a tuple type"
    | Row_variable -> format_with_notify_js ppf "it's a row variable"
    | Polymorphic_variant -> fprintf ppf "it's a polymorphic variant type"
    | Polymorphic_variant_too_big ->
      fprintf ppf
        "it's a polymorphic variant type that has more than %d entries"
        limit_for_mode_crossing_rows
    | Arrow -> fprintf ppf "it's a function type"
    | Tfield ->
      format_with_notify_js ppf
        "it's an internal Tfield type (you shouldn't see this)"
    | Tnil ->
      format_with_notify_js ppf
        "it's an internal Tnil type (you shouldn't see this)"
    | First_class_module -> fprintf ppf "it's a first-class module type"
    | Univar ->
      fprintf ppf "it is or unifies with an unannotated universal variable"
    | Default_type_jkind ->
      fprintf ppf "an abstract type has the value %s by default" layout_or_kind
    | Existential_type_variable ->
      fprintf ppf "it's an unannotated existential type variable"
    | List_comprehension_iterator_element ->
      fprintf ppf
        "it's the element type of a list that is iterated over in a \
         comprehension"
    | Lazy_expression -> fprintf ppf "it's the type of a lazy expression"
    | Class_type_argument ->
      fprintf ppf "it's a type argument to a class constructor"
    | Class_term_argument ->
      fprintf ppf
        "it's the type of a term-level argument to a class constructor"
    | Debug_printer_argument ->
      format_with_notify_js ppf
        "it's the type of an argument to a debugger printer function"
    | Quoted_expression -> fprintf ppf "it's the type of a quoted expression"
    | Unknown s ->
      fprintf ppf
        "unknown @[(please alert the Jane Street@;\
         compilers team with this message: %s)@]"
        s
    | Array_type_kind ->
      fprintf ppf
        "it's the element type for an array operation with an opaque@ array \
         type"

  let format_product_creation_reason ppf : History.product_creation_reason -> _
      = function
    | Unboxed_tuple -> fprintf ppf "it is an unboxed tuple"
    | Unboxed_record -> fprintf ppf "it is an unboxed record"
    | Unboxed_record_making_field_addressable ->
      fprintf ppf "it is an unboxed record, which makes its fields addressable"

  let format_creation_reason ppf ~layout_or_kind :
      History.creation_reason -> unit = function
    | Annotated (ctx, _) ->
      fprintf ppf "of the annotation on %a" format_annotation_context ctx
    | Missing_cmi p ->
      fprintf ppf "the .cmi file for %a is missing" !printtyp_path p
    | Any_creation any -> format_any_creation_reason ppf any ~layout_or_kind
    | Immediate_creation immediate ->
      format_immediate_creation_reason ppf immediate
    | Immediate_or_null_creation immediate ->
      format_immediate_or_null_creation_reason ppf immediate
    | Scannable_creation scannable ->
      format_scannable_creation_reason ppf scannable
    | Void_creation _ -> .
    | Value_or_null_creation value ->
      format_value_or_null_creation_reason ppf value ~layout_or_kind
    | Value_creation value ->
      format_value_creation_reason ppf ~layout_or_kind value
    | Product_creation product -> format_product_creation_reason ppf product
    | Concrete_creation concrete -> format_concrete_creation_reason ppf concrete
    | Concrete_legacy_creation concrete ->
      format_concrete_legacy_creation_reason ppf concrete
    | Primitive id -> fprintf ppf "it is the primitive type %s" (Ident.name id)
    | Unboxed_primitive id ->
      fprintf ppf "it is the unboxed version of the primitive type %s"
        (Ident.name id)
    | Imported ->
      fprintf ppf "of %s requirements from an imported definition"
        layout_or_kind
    | Imported_type_argument { parent_path; position; arity } ->
      fprintf ppf "the %stype argument of %a has this %s"
        (format_position ~arity position)
        !printtyp_path parent_path layout_or_kind
    | Generalized (id, loc) ->
      let format_id ppf = function
        | Some id -> fprintf ppf " of %s" (Ident.name id)
        | None -> ()
      in
      fprintf ppf "of the definition%a at %a" format_id id
        (Location.Doc.loc ~capitalize_first:false)
        loc
    | Abbreviation -> fprintf ppf "it is the expansion of a type abbreviation"

  let format_interact_reason ppf : History.interact_reason -> _ = function
    | Gadt_equation name ->
      fprintf ppf "a GADT match refining the type %a" !printtyp_path name
    | Tyvar_refinement_intersection -> fprintf ppf "updating a type variable"
    | Subjkind -> fprintf ppf "subkind check"

  (* CR layouts: An older implementation of format_flattened_history existed
      which displays more information not limited to one layout and one creation_reason
      around commit 66a832d70bf61d9af3b0ec6f781dcf0a188b324d in main.

      Consider revisiting that if the current implementation becomes insufficient. *)

  let format_flattened_history ~intro ~layout_or_kind env ppf t =
    let jkind_desc = Jkind_desc.get t.jkind in
    fprintf ppf "@[<v 2>%t" intro;
    (match t.history with
    | Creation reason ->
      if History.is_informative t
      then (
        fprintf ppf "@ because %a"
          (format_creation_reason ~layout_or_kind)
          reason;
        match reason, Desc.get_const jkind_desc with
        | Concrete_legacy_creation _, Some _ ->
          fprintf ppf ",@ chosen to have %s %a" layout_or_kind (format env) t
        | _ -> ())
    | Interact _ ->
      Misc.fatal_error "Non-flat history in format_flattened_history");
    fprintf ppf ".";
    (match t.history with
    | Creation (Annotated (With_error_message (message, _), _)) ->
      fprintf ppf "@ @[%s@]" message
    | _ -> ());
    fprintf ppf "@]"

  (* this isn't really formatted for user consumption *)
  let format_history_tree ~intro ~layout_or_kind ppf t =
    let rec in_order ppf = function
      | Interact { reason; history1; history2; jkind1 = _; jkind2 = _ } ->
        fprintf ppf "@[<v 2>  %a@]@;%a@ @[<v 2>  %a@]" in_order history1
          format_interact_reason reason in_order history2
      | Creation c -> format_creation_reason ppf ~layout_or_kind c
    in
    fprintf ppf "@;%t has this %s history:@;@[<v 2>  %a@]" intro layout_or_kind
      in_order t.history

  let format_history ~intro ~layout_or_kind env ppf t =
    if display_histories
    then
      if flattened_histories
      then format_flattened_history ~intro ~layout_or_kind env ppf t
      else format_history_tree ~intro ~layout_or_kind ppf t
end

let format_history ~intro env ppf t =
  Format_history.format_history ~intro ~layout_or_kind:"kind" env ppf t

(******************************)
(* errors *)

module Violation = struct
  open Format_doc
  include Jkind0.Violation

  let of_ ~context ?missing_cmi env violation =
    (* Normalize for better printing *)
    let violation =
      match violation with
      | Not_a_subjkind (jkind1, jkind2, reasons) ->
        let jkind1 =
          normalize ~mode:Require_best ~context env (disallow_right jkind1)
        in
        let jkind2 =
          normalize ~mode:Require_best ~context env (disallow_right jkind2)
        in
        Not_a_subjkind (jkind1, jkind2, reasons)
      | No_intersection (jkind1, jkind2) ->
        let jkind1 =
          normalize ~mode:Require_best ~context env (disallow_right jkind1)
        in
        (* jkind2 can't have with-bounds, by its type *)
        No_intersection (jkind1, jkind2)
    in
    { violation; missing_cmi }

  let is_missing_cmi viol = Option.is_some viol.missing_cmi

  type locale =
    | Layout
    | Kind

  let report_reason env ppf violation =
    (* Print out per-axis information about why the error occurred. This only
       happens when modalities are printed because the errors are simple enough
       when there are no modalities that it makes the error unnecessarily noisy.
    *)
    match violation with
    | Not_a_subjkind (sub, super, reasons) -> (
      begin match
        List.find_map
          (function
            | Sub_failure_reason.Layout_disagreement (Level (Escape path)) ->
              Some path
            | _ -> None)
          reasons
      with
      | Some path ->
        fprintf ppf
          "@;@[The kind constructor@;<1 2>%a@ would escape its scope.@]"
          !printtyp_path path
      | None -> ()
      end;
      let disagreeing_axes =
        (* Collect all the axes that disagree into a set. If none disagree,
           then it is [None] *)
        List.fold_left
          (fun disagreeing_axes_so_far reason ->
            match (reason : Sub_failure_reason.t), disagreeing_axes_so_far with
            | Axis_disagreement (Pack axis), Some disagreeing_axes_so_far ->
              Some (Axis_set.add disagreeing_axes_so_far axis)
            | Axis_disagreement (Pack axis), None ->
              Some (Axis_set.singleton axis)
            | ( ( Layout_disagreement _ | Constrain_ran_out_of_fuel
                | With_bounds_on_left ),
                _ ) ->
              disagreeing_axes_so_far)
          None reasons
      in
      let has_modalities =
        let jkind_has_modalities jkind =
          let jkind_implied_externality =
            Base_and_axes.implied_externality_of_fully_expanded
              (Base_and_axes.fully_expand_aliases env jkind.jkind)
          in
          List.exists
            (fun (ty, type_info) ->
              With_bounds.Type_info.has_non_id_modalities
                ~mod_bounds:jkind.jkind.mod_bounds
                ~implied_externality:
                  (Externality.meet jkind_implied_externality
                     (layout_implied_externality env ty))
                ~type_info)
            (With_bounds.to_list jkind.jkind.with_bounds)
        in
        jkind_has_modalities sub || jkind_has_modalities super
      in
      match disagreeing_axes, has_modalities with
      | None, _ | _, false -> ()
      | Some disagreeing_axes, true ->
        (* CR: @\n is discouraged by the documentation, but @;@; seems to emit
           one newline and then one space rather than two newlines *)
        fprintf ppf "@\n@\nThe first mode-crosses less than the second along:";
        Axis_set.to_list disagreeing_axes
        |> List.iter (fun (Pack axis : Axis.packed) ->
            let pp_bound ppf jkind =
              let mod_bound = Mod_bounds.get ~axis jkind.mod_bounds in
              let with_bounds =
                match Per_axis.(le axis (max axis) mod_bound) with
                | true ->
                  (* If the mod_bound is max, then no with-bounds are
                        relevant *)
                  []
                | false ->
                  let axis_mask =
                    Bounds_mask.of_axis_set (Axis_set.singleton axis)
                  in
                  With_bounds.to_list jkind.with_bounds
                  |> List.filter_map
                       (fun (ty, ({ bounds_mask } : With_bounds_type_info.t)) ->
                         let axis_bounds =
                           Bounds_mask.meet bounds_mask axis_mask
                         in
                         if Bounds_mask.is_empty axis_bounds
                         then None
                         else
                           let other_axes =
                             Bounds_mask.residual Axis_lattice.top axis_mask
                           in
                           let modal_modality, nonmodal_axes =
                             Bounds_mask.join axis_bounds other_axes
                             |> With_bounds.modalities_of_bounds_mask
                           in
                           let modalities =
                             !outcometree_of_modalities Types.Immutable
                               modal_modality
                             @ nonmodal_axes
                           in
                           Some
                             (List.map
                                (fun ty -> ty, modalities)
                                (!outcometrees_of_types [ty])))
                  |> List.flatten
              in
              let ojkind =
                List.fold_left
                  (fun acc (with_bound, modalities) ->
                    Outcometree.Ojkind_const_with (acc, with_bound, modalities))
                  (Outcometree.Ojkind_const_mod
                     (None, [Fmt.asprintf "%a" (Per_axis.print axis) mod_bound]))
                  with_bounds
              in
              !Oprint.out_jkind_const ppf ojkind
            in
            fprintf ppf "@;  @[<hov 2>%s:@ %a ≰@ %a@]" (Axis.name axis) pp_bound
              sub.jkind pp_bound super.jkind))
    | No_intersection _ -> ()

  type offending_display =
    | Offending_exactly
    | Offending_box_as_scannable_bound

  type expected_display =
    | Expected_exactly
    | Expected_as_a_value_layout

  let offending_layout display (l : Sort.t Layout.t) =
    match display, l with
    | Offending_box_as_scannable_bound, Layout.Box (contents, sa) ->
      Layout.Sort (Sort.scannable, Layout.box_scannable_axes contents sa)
    | ( Offending_box_as_scannable_bound,
        (Any _ | Sort _ | Product _ | Addressable _) )
    | Offending_exactly, _ ->
      l

  let offending_const display (c : Layout.Const.t) =
    match display, c with
    | Offending_box_as_scannable_bound, Box (_, sa) ->
      Layout.Const.of_sort_const (Sort.Const.base Scannable) sa
    | ( Offending_box_as_scannable_bound,
        (Any _ | Base _ | Product _ | Univar _ | Genvar _ | Addressable _) )
    | Offending_exactly, _ ->
      c

  (* CR layouts-scannable: For now, this is special-cased to print out notes
     iff the layout error message prints containing
     [value non_pointer(64)] since [immediate(64)] is such a common jkind
     abbreviation. There is probably room to print out better notes (maybe
     by looking at the full jkinds?) *)
  let report_layout_notes env ppf violation mismatch_type ~display1 ~display2 =
    match mismatch_type with
    | Kind -> ()
    | Layout ->
      let immediate_layout =
        match Const.Builtin.immediate.jkind.base with
        | Layout l -> l
        | Kconstr _ -> assert false
      in
      let immediate64_layout =
        match Const.Builtin.immediate64.jkind.base with
        | Layout l -> l
        | Kconstr _ -> assert false
      in
      let non_float_abbrevs_layout =
        match Const.Builtin.mutable_data.jkind.base with
        | Layout l -> l
        | Kconstr _ -> assert false
      in
      let mentions ~as_printed jkind component =
        match get_layout env jkind with
        | None -> false
        | Some const -> Layout.Const.has_component ~component (as_printed const)
      in
      (* CR layouts-scannable: Whenever we print out "non_pointer",
         "non_pointer64", or "non_float" in an error message, we also include
         hints listing common kinds with that layout. We should revisit this and
         print a history/hints based on what the user actually wrote - see
         internal ticket 6933 *)
      let check_both_jkinds jk1 jk2 =
        let jk1_mentions =
          mentions ~as_printed:(offending_const display1) jk1
        in
        let jk2_mentions =
          match display2 with
          | Expected_as_a_value_layout -> fun _ -> false
          | Expected_exactly -> mentions ~as_printed:Fun.id jk2
        in
        let should_note_immediate =
          jk1_mentions immediate_layout || jk2_mentions immediate_layout
        in
        let should_note_immediate64 =
          jk1_mentions immediate64_layout || jk2_mentions immediate64_layout
        in
        let should_note_non_float_abbrevs =
          jk1_mentions non_float_abbrevs_layout
          || jk2_mentions non_float_abbrevs_layout
        in
        ( ~should_note_immediate,
          ~should_note_immediate64,
          ~should_note_non_float_abbrevs )
      in
      let ( ~should_note_immediate,
            ~should_note_immediate64,
            ~should_note_non_float_abbrevs ) =
        match violation with
        (* Can't use an or-pattern since the jkinds have different
           allowances *)
        | Not_a_subjkind (jkind1, jkind2, _) -> check_both_jkinds jkind1 jkind2
        | No_intersection (jkind1, jkind2) -> check_both_jkinds jkind1 jkind2
      in
      if should_note_immediate
      then
        fprintf ppf "@;@[Note: The layout of immediate is value non_pointer.@]";
      if should_note_immediate64
      then
        fprintf ppf
          "@;@[Note: The layout of immediate64 is value non_pointer64.@]";
      if should_note_non_float_abbrevs
      then
        fprintf ppf
          "@;\
           @[Note: The kinds mutable_data, immutable_data, and sync_data have@ \
           the layout value non_float.@]"

  let report_fuel ppf violation =
    let report_fuel_for_type which =
      fprintf ppf
        "@;\
         @[Note: I gave up trying to find the simplest kind for the %s,@,\
         as it is very large or deeply recursive.@]"
        which
    in
    let first_ran_out, second_ran_out =
      match violation with
      | Not_a_subjkind (k1, k2, _) ->
        k1.ran_out_of_fuel_during_normalize, k2.ran_out_of_fuel_during_normalize
      | No_intersection (k1, k2) ->
        k1.ran_out_of_fuel_during_normalize, k2.ran_out_of_fuel_during_normalize
    in
    if first_ran_out then report_fuel_for_type "first";
    if second_ran_out then report_fuel_for_type "second"

  let categorize_mismatch env t =
    let expand k1 k2 =
      (* We fully expand aliases here so that we can:
         - See if the bases are related, to decide whether to issue an error
           for kinds, layouts, or modal bounds
         - See if expansion hits any missing cmis, which we should give the
           user a hint about - they might be the reason for the failure.
      *)
      let k1, cmi1 =
        Base_and_axes.fully_expand_aliases_report_missing_cmi env k1.jkind
      in
      let k2, cmi2 =
        Base_and_axes.fully_expand_aliases_report_missing_cmi env k2.jkind
      in
      ( k1.base,
        k2.base,
        Path.Set.of_list (Option.to_list cmi1 @ Option.to_list cmi2) )
    in
    let base1, base2, missing_cmis =
      match t.violation with
      | Not_a_subjkind (k1, k2, _) ->
        let base1, base2, cmis = expand k1 k2 in
        base1, base2, cmis
      | No_intersection (k1, k2) ->
        let base1, base2, cmis = expand k1 k2 in
        base1, base2, cmis
    in
    (* We simplify error messages by eliding detail of value layouts in the
       following ways:

       1. When we have a non-value layout but expected a value layout, we elide
          the scannable axes of the expected layout and instead refer to it as
          "a value layout".

          E.g.,   [float64 </= value non_pointer]
          becomes [float64 </= a value layout].

       2. When we have a box layout but expected a non-box, we hide the box on
          the *left* (but still print its scannable axes).

          E.g.,   [bits8 box </= word]
          becomes [value non_pointer </= word]. *)
    let layout_mismatch l1 l2 =
      let display1 =
        match l1, l2 with
        | Layout.Box _, Layout.(Any _ | Sort _ | Product _ | Addressable _) ->
          Offending_box_as_scannable_bound
        | Layout.Box _, Layout.Box _
        | Layout.(Any _ | Sort _ | Product _ | Addressable _), _ ->
          Offending_exactly
      in
      let display2 =
        if
          (not (Layout.is_scannable_or_var l1)) && Layout.is_scannable_or_var l2
        then Expected_as_a_value_layout
        else Expected_exactly
      in
      Layout, display1, display2
    in
    let mismatch_type, display1, display2 =
      match base1, base2 with
      | Kconstr _, Kconstr _ -> Kind, Offending_exactly, Expected_exactly
      | Layout l1, Layout l2 -> (
        match t.violation with
        | Not_a_subjkind _ ->
          if Sub_result.is_le (Layout.sub l1 l2)
          then Kind, Offending_exactly, Expected_exactly
          else layout_mismatch l1 l2
        | No_intersection _ -> layout_mismatch l1 l2)
      | Kconstr _, Layout (Layout.Any _) ->
        Kind, Offending_exactly, Expected_exactly
      | Kconstr _, Layout _ | Layout _, Kconstr _ -> (
        match t.violation with
        | Not_a_subjkind _ -> Kind, Offending_exactly, Expected_exactly
        | No_intersection _ -> Layout, Offending_exactly, Expected_exactly)
    in
    mismatch_type, display1, display2, missing_cmis

  (* CR layouts-scannable: When there is a layout violation and both are
     value (scannable) layouts, a more useful error should be reported.
     Specifically, the first mismatched axis should be reported as a reason,
     like "because it is not non_pointer" for a value vs immediate error. *)
  (* CR layouts-scannable: Also, better error messages should be reported for
     products! For instance, an error message blaming an arity difference, or
     an error message that drills down into two products to find the first
     conflicing component. Note reporting should be adjusted
     appropriately. *)
  let report_general env preamble pp_former former ppf t =
    let mismatch_type, display1, display2, missing_cmis =
      categorize_mismatch env t
    in
    let second_prints_as_value_layout =
      match display2 with
      | Expected_as_a_value_layout -> true
      | Expected_exactly -> false
    in
    let layout_or_kind =
      match mismatch_type with Kind -> "kind" | Layout -> "layout"
    in
    let rec has_sort_var_layout : Sort.Flat.t Layout.t -> bool = function
      | Sort (Var _, _) -> true
      | Sort (Univar _, _) | Sort (Genvar _, _) -> false
      | Product layouts -> List.exists has_sort_var_layout layouts
      | Sort (Base _, _) | Any _ -> false
      | Addressable layout -> has_sort_var_layout layout
      | Box _ -> false
    in
    let has_sort_var : Sort.Flat.t Layout.t jkind_base -> bool = function
      | Kconstr _ -> false
      | Layout l -> has_sort_var_layout l
    in
    (* CR box: This, and other logic such as handling the message for
       [Expected_as_a_value_layout], could likely be folded into
       [categorize_mismatch] to reduce duplication. *)
    let layout_to_requirement (base : Sort.Flat.t Layout.t jkind_base) =
      if has_sort_var base
      then
        match base with
        | Layout (Layout.Addressable _) -> Some "addressable"
        | Kconstr _ | Layout _ -> Some "representable"
      else None
    in
    let indent = pp_print_custom_break ~fits:("", 0, "") ~breaks:("", 2, "") in
    let format_base_or_kind (type l r) ~as_printed ppf (jkind : (l * r) jkind) =
      match mismatch_type with
      | Kind -> fprintf ppf "%t%a" indent (format env) jkind
      | Layout -> (
        (* We're printing an error about layouts - try to expand. *)
        match extract_layout env jkind with
        | Ok l -> fprintf ppf "%t%a" indent Layout.format (as_printed l)
        | Error p -> fprintf ppf "the abstract kind %s" (Path.name p))
    in
    let format_first_base_or_kind ppf k1 =
      format_base_or_kind ~as_printed:(offending_layout display1) ppf k1
    in
    let format_base_or_kind ppf k2 =
      format_base_or_kind ~as_printed:Fun.id ppf k2
    in
    (* [first_layout_intro] follows "The layout of t is";
       [first_layout_format] follows "t has" *)
    let first_layout_intro (type l r) (k1 : (l * r) jkind) =
      dprintf "%a" format_first_base_or_kind k1
    in
    let first_layout_format (type l r) (k1 : (l * r) jkind) =
      dprintf "%s@ %a" layout_or_kind format_first_base_or_kind k1
    in
    let subjkind_format verb k2 =
      let base = (get k2).base in
      match layout_to_requirement base with
      | Some requirement -> dprintf "%s %s" verb requirement
      | None ->
        if second_prints_as_value_layout
        then
          (* avoid printing "a sublayout of a value layout" *)
          dprintf "%s@ a value layout" verb
        else
          dprintf "%s a sub%s of@ %a" verb layout_or_kind format_base_or_kind k2
    in
    let Pack_jkind k1, Pack_jkind k2, fmt_k1, fmt_k2, missing_cmis =
      match t with
      | { violation = Not_a_subjkind (k1, k2, _); missing_cmi } -> (
        let missing_cmi =
          match missing_cmi with
          | None -> (
            match k1.history with
            | Creation (Missing_cmi p) -> Some p
            | Creation (Any_creation (Missing_cmi p)) -> Some p
            | _ -> None)
          | Some _ -> missing_cmi
        in
        match missing_cmi with
        | None ->
          ( Pack_jkind k1,
            Pack_jkind k2,
            first_layout_format k1,
            subjkind_format "is not" k2,
            missing_cmis )
        | Some p ->
          ( Pack_jkind k1,
            Pack_jkind k2,
            dprintf "an unknown %s" layout_or_kind,
            subjkind_format "might not be" k2,
            Path.Set.add p missing_cmis ))
      | { violation = No_intersection (k1, k2); missing_cmi } ->
        assert (Option.is_none missing_cmi);
        let fmt_k2 =
          if second_prints_as_value_layout
          then dprintf "is not@ a value layout"
          else dprintf "does not overlap with@ %a" format_base_or_kind k2
        in
        ( Pack_jkind k1,
          Pack_jkind k2,
          first_layout_format k1,
          fmt_k2,
          missing_cmis )
    in
    if display_histories
    then
      let connective =
        let base = (get k2).base in
        match layout_to_requirement base with
        | Some requirement -> dprintf "be %s" requirement
        | None -> (
          if second_prints_as_value_layout
          then dprintf "be@ a value layout"
          else
            match t.violation with
            | Not_a_subjkind _ ->
              dprintf "be a sub%s of@ %a" layout_or_kind format_base_or_kind k2
            | No_intersection _ ->
              dprintf "overlap with@ %a" format_base_or_kind k2)
      in
      fprintf ppf "@[<v>%a@;%a@]"
        (Format_history.format_history
           ~intro:
             (dprintf "@[<hov 2>The %s of %a is@ %t@]" layout_or_kind pp_former
                former (first_layout_intro k1))
           ~layout_or_kind env)
        k1
        (Format_history.format_history
           ~intro:
             (dprintf "@[<hov 2>But the %s of %a must %t@]" layout_or_kind
                pp_former former connective)
           ~layout_or_kind env)
        k2
    else
      fprintf ppf "@[<hov 2>%s%a has %t,@ which %t.@]" preamble pp_former former
        fmt_k1 fmt_k2;
    report_missing_cmis ppf missing_cmis;
    report_reason env ppf t.violation;
    (* otherwise, we get notes for layout abbreviations that get omitted. *)
    report_layout_notes env ppf t.violation mismatch_type ~display1 ~display2;
    if not !Clflags.ikinds then report_fuel ppf t.violation

  let pp_t ppf x = fprintf ppf "%t" x

  let report_with_offender ~offender env = report_general env "" pp_t offender

  let () = Env.report_jkind_violation_with_offender := report_with_offender

  let report_with_offender_sort ~offender env =
    report_general env "A representable layout was expected, but " pp_t offender

  let report_with_name ~name env = report_general env "" pp_print_string name
end

(*********************************)
(* unboxed field transformations *)

module Unboxed_field_transformation = struct
  (* Transformations strengthen a [jkind_l]'s crossing based on the modality and
     then weaken it based on the presence of a [mutable] label.

     For [jkind_r]s, the bound restricted by the presence of a [mutable] label
     and loosened by the modality. *)
  type t =
    { modality : Mode.Modality.Const.t;
      mutability_transformation : Axis_lattice.t;
          (** Tracks how to weaken based on mutability, since outer modalities
              allow some mutability contributions to be ignored (see [nest]).
              Bottom on axes other than contention and visibility. *)
      operator : Jkind_types.Kind_operator.t
    }

  let id =
    { modality = Mode.Modality.Const.id;
      mutability_transformation = Axis_lattice.bot;
      operator = Id
    }

  (* A [mutable] label (without modalities) contributes only to the axes on
     which [mutable_data] and [immutable_data] differ, currently contention and
     visibility.

     This is the best crossing we can give to unboxed versions so that boxing
     them (joining with [immutable_data]) gives the boxed version's crossing. *)
  let mutable_label_axes =
    Axis_lattice.co_sub Axis_lattice.mutable_data Axis_lattice.immutable_data

  let of_field ~(mutability : Types.mutability) ~modality ~operator =
    let mutability_transformation =
      match mutability with
      | Immutable -> Axis_lattice.bot
      | Mutable { atomic = Nonatomic; _ } -> mutable_label_axes
      | Mutable { atomic = Atomic; _ } ->
        Misc.fatal_error
          "Jkind.Unboxed_field_transformation.of_field: atomic field"
    in
    { modality; mutability_transformation; operator }

  let of_modality modality =
    of_field ~mutability:Immutable ~modality ~operator:Id

  let of_label
      ({ ld_modalities; ld_mutable; _ } as ld : Types.label_declaration) =
    of_field ~mutability:ld_mutable ~modality:ld_modalities
      ~operator:(Types.field_kind_operator ld)

  let of_tuple_component = { id with operator = Addressable }

  (* The modality of [outer] masks the [mutability_transformation] of the
     [inner].

       type inner = #{ mutable y : int }
       type outer = #{ x : inner @@ contended }

     Here, the outer [@@contended] modality hides [inner]'s mutability
     contribution on the contention axis, but not for visibility. *)
  let nest ~outer ~inner =
    let masked_inner_weakening =
      Axis_lattice.meet
        (Axis_lattice.mask_of_modality outer.modality)
        inner.mutability_transformation
    in
    { modality = Mode.Modality.Const.concat outer.modality ~then_:inner.modality;
      mutability_transformation =
        Axis_lattice.join outer.mutability_transformation masked_inner_weakening;
      operator = Jkind_types.Kind_operator.compose outer.operator inner.operator
    }

  let weaken weakening (jk : _ jkind) =
    (* Avoid allocation if possible *)
    if Axis_lattice.equal weakening Axis_lattice.bot
    then jk
    else
      { jk with
        jkind =
          { jk.jkind with
            mod_bounds =
              Mod_bounds.join_axis_lattice jk.jkind.mod_bounds weakening
          }
      }

  (* We weaken by the mutability transformation after strengthening according to
     the modality, since the following unboxed record (like the boxed version)
     does not cross contention:

       type 'a t = #{ mutable a : 'a @@ contended }
   *)
  let apply_l t jk =
    apply_modality_l t.modality jk
    |> weaken t.mutability_transformation
    |> apply_operator_l t.operator

  (* The modality loosens the container's upper bound [jk], turning it into a
     (potentially weaker) requirement on the contents.

     The [mutability_transformation] restricts crossing regardless of the
     record's contents; we fail if the [jk] bound requires more crossing than
     the transformation allows. For instance, if [jk] requires crossing
     contention and the transformation says it doesn't, we fail. *)
  let apply_r_except_op t ~outer_operator jk =
    let satisfiable =
      Axis_lattice.leq t.mutability_transformation
        (Mod_bounds.to_axis_lattice jk.jkind.mod_bounds)
    in
    if satisfiable
    then
      Ok
        ( Jkind_types.Kind_operator.compose outer_operator t.operator,
          apply_modality_r t.modality jk )
    else Error ()

  (* The failure reasons carry over: [apply_r_except_op] only relaxes the
     requirement on axes that [apply_l] strengthens, and [apply_r_except_op]
     succeeding means that the
     weakening by [mutability_transformation] can't introduce new failures. *)
  let unapply_violation ~context env t ~history jk
      ({ violation; missing_cmi } : Violation.t) =
    match violation with
    | Not_a_subjkind (sub, _, reasons) ->
      let sub = { (apply_l t sub) with history } in
      Some
        (Violation.of_ ~context ?missing_cmi env
           (Not_a_subjkind (sub, jk, reasons)))
    | No_intersection _ -> None
end

let product_of_fields ~why fields layouts =
  let why : History.product_creation_reason =
    match (why : History.product_creation_reason), fields, layouts with
    | ( Unboxed_record,
        [(_, ({ operator = Addressable; _ } : Unboxed_field_transformation.t))],
        [layout] )
      when not (Layout.is_surely_addressable layout) ->
      Unboxed_record_making_field_addressable
    | ( ( Unboxed_tuple | Unboxed_record
        | Unboxed_record_making_field_addressable ),
        _,
        _ ) ->
      why
  in
  let layouts =
    List.map2
      (fun (_, (wrapping : Unboxed_field_transformation.t)) layout ->
        Layout.apply_operator layout wrapping.operator)
      fields layouts
  in
  let mod_bounds, with_bounds =
    List.fold_right
      (fun ( type_expr,
             ({ modality; mutability_transformation; operator = _ } :
               Unboxed_field_transformation.t) ) (mod_bounds, with_bounds) ->
        ( Mod_bounds.join_axis_lattice mod_bounds mutability_transformation,
          With_bounds.add_modality ~type_expr ~modality with_bounds ))
      fields
      (Mod_bounds.min, No_with_bounds)
  in
  fresh_jkind_poly
    { base = Layout (Layout.product layouts); mod_bounds; with_bounds }
    ~annotation:None ~why:(Product_creation why)
  (* [mark_best] is correct here because the with-bounds of a product jkind
     include all the components of the product. Accordingly, looking through
     the product, by one step, never loses any information. *)
  |> mark_best

let for_unboxed_record lbls =
  let fields =
    List.map
      (fun ((lbl : Types.label_declaration), _layout) ->
        lbl.ld_type, Unboxed_field_transformation.of_label lbl)
      lbls
  in
  let layouts = List.map (fun (_lbl, layout) -> layout) lbls in
  product_of_fields ~why:Unboxed_record fields layouts

let for_abbreviation ~type_jkind_purely wrapping ty =
  (* CR layouts v2.8: This should really use layout_of. Internal ticket 2912. *)
  let jkind = type_jkind_purely ty in
  let with_ty_bound =
    With_bounds_types.singleton ty { bounds_mask = Axis_lattice.top }
  in
  let jkind_before_wrapping =
    fresh_jkind_poly
      { base = jkind.jkind.base;
        mod_bounds = Mod_bounds.min;
        with_bounds = With_bounds with_ty_bound
      }
      ~annotation:None ~why:Abbreviation
  in
  Unboxed_field_transformation.apply_l wrapping jkind_before_wrapping

(******************************)
(* relations *)

let equate_or_equal ~allow_mutation env
    { jkind = jkind1;
      annotation = _;
      history = _;
      has_warned = _;
      ran_out_of_fuel_during_normalize = _;
      quality = _
    }
    { jkind = jkind2;
      annotation = _;
      history = _;
      has_warned = _;
      ran_out_of_fuel_during_normalize = _;
      quality = _
    } =
  Jkind_desc.equate_or_equal ~allow_mutation env jkind1 jkind2

(* CR layouts: Switch this back to ~allow_mutation:false. Internal ticket 5099. *)
let equal env t1 t2 = equate_or_equal ~allow_mutation:true env t1 t2

let equate env t1 t2 = equate_or_equal ~allow_mutation:true env t1 t2

(* Not all jkind history reasons are created equal. Some are more helpful than
   others.  This function encodes that information.

    The reason with higher score should get preserved when combined with one of
    lower score. *)
let score_reason = function
  (* error_message annotated by the user should always take priority *)
  | Creation (Annotated (With_error_message _, _)) -> 1
  (* Concrete creation is quite vague, prefer more specific reasons *)
  | Creation (Concrete_creation _ | Concrete_legacy_creation _) -> -1
  | _ -> 0

let combine_histories ~type_equal ~context env reason (Pack_jkind k1)
    (Pack_jkind k2) =
  if flattened_histories
  then
    let choose_higher_scored_history history_a history_b =
      if score_reason history_a >= score_reason history_b
      then history_a
      else history_b
    in
    let choose_subjkind_history k_a history_a roofdn_a k_b history_b =
      match
        Jkind_desc.sub ~type_equal ~exact:true
          ~sub_previously_ran_out_of_fuel:roofdn_a ~context env k_a k_b
      with
      | Less -> history_a
      | Not_le _ ->
        (* CR layouts: this will be wrong if we ever have a non-trivial meet in
           the kind lattice -- which is now! So this is actually wrong. *)
        history_b
      | Equal -> choose_higher_scored_history history_a history_b
    in
    match Base_and_axes.(try_allow_l k1.jkind, try_allow_r k2.jkind) with
    | Some k1_l, Some k2_r ->
      choose_subjkind_history k1_l k1.history
        k1.ran_out_of_fuel_during_normalize k2_r k2.history
    | _ -> (
      match Base_and_axes.(try_allow_r k1.jkind, try_allow_l k2.jkind) with
      | Some k1_r, Some k2_l ->
        choose_subjkind_history k2_l k2.history
          k2.ran_out_of_fuel_during_normalize k1_r k1.history
      | _ -> choose_higher_scored_history k1.history k2.history)
  else
    Interact
      { reason;
        jkind1 = Pack_jkind_desc k1.jkind;
        history1 = k1.history;
        jkind2 = Pack_jkind_desc k2.jkind;
        history2 = k2.history
      }

let may_have_intersection env t1 t2 =
  (* Need to check only the bases: all the axes have bottom elements.
     [expand_until_comparable] produces bases that are comparable for [sub], and
     in particular says [None] in the case of [Any, Kconstr _], but that's fine
     because this function wants to return [true] both for genuine intersections
     and incomparable bases. *)
  match Base.expand_until_comparable env t1.jkind.base t2.jkind.base with
  | None -> true
  | Some (base1, base2) -> Base.has_intersection_expanded base1 base2

type 'd intersection_result =
  | Intersection of 'd jkind
  | No_intersection of Violation.t
  | Unknown

let intersection ~type_equal ~context ~reason env t1 t2 =
  match Jkind_desc.intersection env t1.jkind t2.jkind with
  | Jkind_desc.No_intersection ->
    No_intersection
      (Violation.of_ ~context env (Violation.No_intersection (t1, t2)))
  | Jkind_desc.Unknown -> Unknown
  | Jkind_desc.Intersection jkind ->
    Intersection
      { jkind;
        annotation = None;
        history =
          combine_histories ~type_equal ~context env reason (Pack_jkind t1)
            (Pack_jkind t2);
        has_warned = t1.has_warned || t2.has_warned;
        ran_out_of_fuel_during_normalize =
          t1.ran_out_of_fuel_during_normalize
          || t2.ran_out_of_fuel_during_normalize;
        quality =
          Not_best (* As required by the fact that this is a [jkind_r] *)
      }

let intersection_or_error ~type_equal ~context ~reason env t1 t2 =
  match intersection ~type_equal ~context ~reason env t1 t2 with
  | No_intersection err -> Error err
  | Intersection jkind -> Ok jkind
  | Unknown ->
    (* Can't determine intersection due to abstract kinds. Return error because
       we can't prove the intersection exists. For code paths that want to be
       conservative (like GADT pattern matching), use [intersection] directly. *)
    Error (Violation.of_ ~context env (Violation.No_intersection (t1, t2)))

let round_up (type l r) ~context env (t : (allowed * r) jkind) :
    (l * allowed) jkind option =
  let normalized =
    normalize ~mode:Ignore_best ~context env (t |> disallow_right)
  in
  match normalized.jkind.with_bounds with
  | No_with_bounds ->
    Some
      { t with
        jkind = { normalized.jkind with with_bounds = No_with_bounds };
        quality =
          Not_best (* As required by the fact that this is a [jkind_r] *)
      }
  | With_bounds _ -> None

(* this is hammered on; it must be fast! *)
let check_sub ~context env sub super =
  Jkind_desc.sub ~context env sub.jkind super.jkind

let sub_with_reason ~type_equal ~context env sub super =
  Sub_result.require_le
    (check_sub ~type_equal
       ~sub_previously_ran_out_of_fuel:sub.ran_out_of_fuel_during_normalize
       ~context env sub super)

let sub ~type_equal ~context env sub super =
  Result.is_ok (sub_with_reason ~type_equal ~context env sub super)

type sub_or_intersect =
  | Sub
  | Disjoint of Violation.Sub_failure_reason.t Nonempty_list.t
  | May_have_intersection of Violation.Sub_failure_reason.t Nonempty_list.t

let sub_or_intersect ~type_equal ~context env t1 t2 =
  match sub_with_reason ~type_equal ~context env t1 t2 with
  | Ok () -> Sub
  | Error reason ->
    if may_have_intersection env t1 t2
    then May_have_intersection reason
    else Disjoint reason

let sub_or_error ~type_equal ~context env t1 t2 =
  match sub_or_intersect ~type_equal ~context env t1 t2 with
  | Sub -> Ok ()
  | Disjoint reason | May_have_intersection reason ->
    Error
      (Violation.of_ ~context env
         (Violation.Not_a_subjkind (t1, t2, Nonempty_list.to_list reason)))

let sub_layout_or_error ~context env t1 t2 =
  match Jkind_desc.sub_layout env t1.jkind t2.jkind with
  | Equal | Less -> Ok ()
  | Not_le reason ->
    Error
      (Violation.of_ ~context env
         (Violation.Not_a_subjkind (t1, t2, Nonempty_list.to_list reason)))

let direct_bounds_for_type ~context env ty =
  match context.jkind_of_type ty with
  | None -> Axis_lattice.top
  | Some ty_jkind -> (
    let ty_jkind = Base_and_axes.fully_expand_aliases env ty_jkind.jkind in
    match ty_jkind.base, ty_jkind.with_bounds with
    | Layout _, No_with_bounds -> Mod_bounds.to_axis_lattice ty_jkind.mod_bounds
    | (Layout _ | Kconstr _), With_bounds _ | Kconstr _, No_with_bounds ->
      (* Only a concrete kind without with-bounds has complete direct bounds. *)
      Axis_lattice.top)

let equal_unsafe_mode_crossing ~type_equal ~context env umc1 umc2 =
  Mod_bounds.equal umc1.unsafe_mod_bounds umc2.unsafe_mod_bounds
  &&
  let direct_bounds = Mod_bounds.to_axis_lattice umc1.unsafe_mod_bounds in
  let wb1 = With_bounds.to_best_eff_map umc1.unsafe_with_bounds in
  let wb2 = With_bounds.to_best_eff_map umc2.unsafe_with_bounds in
  (* Best-effort maps may contain equivalent keys. Aggregate them after capping
     each occurrence by the bound type's direct bounds. *)
  let bounds_mask_for_type ty bounds =
    With_bounds_types.to_seq bounds
    |> Seq.fold_left
         (fun bounds_mask (ty', (info : With_bounds_type_info.t)) ->
           if type_equal ty ty'
           then
             Bounds_mask.join bounds_mask
               (Bounds_mask.meet info.bounds_mask
                  (direct_bounds_for_type ~context env ty'))
           else bounds_mask)
         Bounds_mask.bot
    |> fun bounds_mask -> Bounds_mask.residual bounds_mask direct_bounds
  in
  let same_bounds_mask ty =
    Bounds_mask.equal
      (bounds_mask_for_type ty wb1)
      (bounds_mask_for_type ty wb2)
  in
  With_bounds_types.for_all (fun ty _info -> same_bounds_mask ty) wb1
  && With_bounds_types.for_all (fun ty _info -> same_bounds_mask ty) wb2

let sub_jkind_l ~type_equal ~context ?(allow_any_crossing = false) env sub super
    =
  (* This function implements the "SUB" judgement from kind-inference.md. *)
  let open Misc.Stdlib.Monad.Result.Syntax in
  let require_le sub_result =
    Sub_result.require_le sub_result
    |> Result.map_error (fun reasons ->
        (* When we report an error, we want to show the best-normalized
              version of sub, but the original super. When this check fails, it
              is usually the case that the super was written by the user and the
              sub was inferred. Thus, we should display the user-written jkind,
              but simplify the inferred one, since the inferred one is probably
              overly complex. *)
        (* CR layouts v2.8: It would be useful report to the user why this
              violation occurred, specifically which axes the violation is
              along. Internal ticket 5100. *)
        let best_sub = normalize ~mode:Require_best ~context env sub in
        Violation.of_ ~context env
          (Not_a_subjkind (best_sub, super, Nonempty_list.to_list reasons)))
  in
  let sub_jkind = Base_and_axes.fully_expand_aliases env sub.jkind in
  let super_jkind = Base_and_axes.fully_expand_aliases env super.jkind in
  let* () =
    (* Validate layouts *)
    require_le (Base.sub_expanded sub_jkind.base super_jkind.base)
  in
  match allow_any_crossing with
  | true -> Ok ()
  | false -> (
    let best_super, _ =
      (* MB_EXPAND_R *)
      Base_and_axes.normalize ~context ~ambient_bounds:Axis_lattice.bot
        ~mode:Require_best ~previously_ran_out_of_fuel:false env super_jkind
    in
    let right_bounds = With_bounds.to_best_eff_map best_super.with_bounds in
    let ambient_bounds_on_right =
      (* Direct bounds on the right are already part of the final comparison,
         so normalization of the left can avoid computing contributions below
         those bounds. Unlike in [Jkind_desc.sub], [best_super] here is
         [Require_best]-normalized, and we preserve the old optimization for
         an abstract base: skip axes whose bound is fully max on the right. *)
      match best_super.base with
      | Layout _ -> Mod_bounds.to_axis_lattice best_super.mod_bounds
      | Kconstr _ ->
        Mod_bounds.get_max_axes best_super.mod_bounds
        |> Axis_lattice.of_axis_set
    in
    let right_bounds_seq = right_bounds |> With_bounds_types.to_seq in
    let sub, _ =
      (* MB_EXPAND_L *)
      (* Expand left-side types only along bounds not covered by an equivalent
         right-side occurrence or saturated by the right direct bounds. *)
      Base_and_axes.normalize env sub_jkind
        ~ambient_bounds:ambient_bounds_on_right
        ~previously_ran_out_of_fuel:sub.ran_out_of_fuel_during_normalize
        ~context ~mode:Ignore_best
        ~map_type_info:(fun ty { bounds_mask = left_bounds_mask } ->
          let direct_bounds_for_type = direct_bounds_for_type ~context env ty in
          let left_bounds_mask =
            Bounds_mask.meet left_bounds_mask direct_bounds_for_type
          in
          let right_bounds_mask =
            right_bounds_seq
            (* CR layouts v2.8: maybe it's worth memoizing using a best-effort
               type map? Internal ticket 5086. *)
            |> Seq.fold_left
                 (fun acc (ty2, ti) ->
                   match type_equal ty ty2 with
                   | true ->
                     Bounds_mask.join acc ti.With_bounds_type_info.bounds_mask
                   | false -> acc)
                 Bounds_mask.bot
            |> Bounds_mask.meet direct_bounds_for_type
          in
          let saturated_by_right_direct_bounds =
            Mod_bounds.saturated_mask best_super.mod_bounds left_bounds_mask
          in
          let remaining_bounds_mask =
            Bounds_mask.residual left_bounds_mask
              (Bounds_mask.join right_bounds_mask
                 saturated_by_right_direct_bounds)
          in
          (* MB_WITH : drop types from the left that appear on the right *)
          { bounds_mask = remaining_bounds_mask })
    in
    match sub with
    | { base = _; mod_bounds = sub_upper_bounds; with_bounds = No_with_bounds }
      ->
      let* () =
        (* MB_MODE : verify that the remaining upper_bounds from sub are <=
           super's bounds *)
        let super_lower_bounds = best_super.mod_bounds in
        require_le
          (Mod_bounds.less_or_equal sub_upper_bounds super_lower_bounds)
      in
      Ok ()
    | { base = Kconstr _; with_bounds = With_bounds _; _ } ->
      require_le (Not_le [With_bounds_on_left])
    | { base = Layout _; with_bounds = With_bounds _; _ } ->
      Misc.fatal_error
        "Jkind.sub_jkind_l: Ignore_best normalize invariant violation.")

let is_obviously_max (t : (_ * allowed) jkind) =
  match t with
  (* This doesn't do any mutation because mutating a sort variable can't make it
     any, and modal upper bounds are constant. *)
  | { jkind =
        { base = Layout (Any sa); mod_bounds; with_bounds = No_with_bounds };
      _
    } ->
    Scannable_axes.(equal sa max) && Mod_bounds.is_max mod_bounds
  | { jkind = { base = Layout _ | Kconstr _; mod_bounds = _; with_bounds = _ };
      _
    } ->
    false

let mod_bounds_are_obviously_max (type l r) (t : (l * r) jkind) =
  match t with
  | { jkind = { base = _; mod_bounds; with_bounds = No_with_bounds }; _ } ->
    Mod_bounds.is_max mod_bounds
  | { jkind = { base = _; mod_bounds = _; with_bounds = With_bounds _ }; _ } ->
    false

let is_obviously_sub (type r l) (sub : (allowed * r) jkind)
    (super : (l * allowed) jkind) =
  let base_le =
    match sub.jkind.base, super.jkind.base with
    | Layout l1, Layout l2 -> (
      (* Only compare constant layouts, as [Layout.sub] may mutate *)
      match Layout.get_const l1, Layout.get_const l2 with
      | Some c1, Some c2 ->
        Misc.Le_result.is_le (Layout.Const.less_or_equal c1 c2)
      | (Some _ | None), _ -> false)
    | Kconstr (p1, sa1, op1), Kconstr (p2, sa2, op2) ->
      Path.same p1 p2
      && Kind_operator.equal op1 op2
      && Scannable_axes.le sa1 sa2
    | Kconstr (_, sa1, _), Layout (Any sa2) -> Scannable_axes.le sa1 sa2
    | Kconstr _, Layout _ | Layout _, Kconstr _ -> false
  in
  base_le
  &&
  let { base = _; mod_bounds = super_bounds; with_bounds = No_with_bounds } =
    super.jkind
  in
  match sub.jkind.with_bounds with
  | No_with_bounds ->
    Sub_result.is_le
      (Mod_bounds.less_or_equal sub.jkind.mod_bounds super_bounds)
  | With_bounds _ ->
    (* With-bounds can only matter if [super]'s mod bounds aren't max *)
    Mod_bounds.is_max super_bounds

let fully_expand_aliases env ({ jkind; _ } as jk) =
  { jk with jkind = Base_and_axes.fully_expand_aliases env jkind }

let is_value_for_printing ~ignore_null env { jkind; _ } =
  let env =
    (* Merlin-only: Merlin uses an empty env for printing when Clflags.real_paths is true.
       But for the below logic to work, value and value_or_null need to be in the env. *)
    match !Clflags.real_paths with
    | true ->
      List.fold_left
        (fun env ident ->
          let jkind = Env.find_jkind (Pident ident) (Lazy.force Env.initial) in
          Env.add_jkind ~check:false ident jkind env)
        env
        Predef.all_predef_jkinds
    | false -> env
  in
  let jkind = Base_and_axes.fully_expand_aliases env jkind in
  match Desc.get_const (Jkind_desc.get jkind) with
  | None -> false
  | Some const ->
    let value = Const.Builtin.value.jkind in
    let values = [value] in
    let values =
      if ignore_null
      then Const.Builtin.value_or_null.jkind :: values
      else values
    in
    List.exists (fun v -> Const.shallow_no_with_bounds_and_equal const v) values

(*********************************)
(* debugging *)

module Debug_printers = struct
  open Format

  let concrete_creation_reason ppf : History.concrete_creation_reason -> unit =
    function
    | Match -> fprintf ppf "Match"
    | Extension_constructor_declaration idx ->
      fprintf ppf "Extension_constructor_declaration %d" idx
    | Extension_label_declaration lbl ->
      fprintf ppf "Extension_label_declaration %a" Ident.print lbl
    | Record_projection -> fprintf ppf "Record_projection"
    | Record_assignment -> fprintf ppf "Record_assignment"
    | Record_functional_update -> fprintf ppf "Record_functional_update"
    | Field_projection -> fprintf ppf "Field_projection"
    | Field_assignment -> fprintf ppf "Field_assignment"
    | Field_functional_update -> fprintf ppf "Field_functional_update"
    | Constructor_arg_projection -> fprintf ppf "Constructor_arg_projection"
    | Constructor_arg_assignment -> fprintf ppf "Constructor_arg_assignment"
    | Let_binding -> fprintf ppf "Let_binding"
    | Function_argument -> fprintf ppf "Function_argument"
    | Function_result -> fprintf ppf "Function_result"
    | Structure_item_expression -> fprintf ppf "Structure_item_expression"
    | External_argument -> fprintf ppf "External_argument"
    | External_result -> fprintf ppf "External_result"
    | Statement -> fprintf ppf "Statement"
    | Optional_arg_default -> fprintf ppf "Optional_arg_default"
    | Layout_poly_in_external -> fprintf ppf "Layout_poly_in_external"
    | Tuple_element -> fprintf ppf "Tuple_element"
    | Array_element -> fprintf ppf "Array_element"
    | Idx_element -> fprintf ppf "Idx_element"
    | Address_contents -> fprintf ppf "Address_contents"
    | Field_in_indexed_record -> fprintf ppf "Field_in_indexed_record"
    | Structure_item -> fprintf ppf "Structure_item"
    | Signature_item -> fprintf ppf "Signature_item"
    | Law_parameter -> fprintf ppf "Law_parameter"
    | Layout_poly -> fprintf ppf "Layout_poly"
    | Typing_recovery -> fprintf ppf "Typing_recovery"
    | Module_projection -> fprintf ppf "Module_projection"
    | Module_coercion -> fprintf ppf "Module_coercion"
    | Module_inclusion -> fprintf ppf "Module_inclusion"
    | Module_open -> fprintf ppf "Module_open"
    | Module_argument -> fprintf ppf "Module_argument"
    | Unannotated_newtype name -> fprintf ppf "Unannotated_newtype %s" name

  let concrete_legacy_creation_reason ppf :
      History.concrete_legacy_creation_reason -> unit = function
    | Unannotated_type_parameter path ->
      fprintf ppf "Unannotated_type_parameter %a"
        (Fmt.compat !printtyp_path)
        path
    | Wildcard -> fprintf ppf "Wildcard"
    | Unification_var -> fprintf ppf "Unification_var"

  let rec annotation_context : type l r.
      _ -> (l * r) History.annotation_context -> unit =
   fun ppf -> function
    | Type_declaration p ->
      fprintf ppf "Type_declaration %a" (Fmt.compat Path.print) p
    | Type_parameter (p, var) ->
      fprintf ppf "Type_parameter (%a, %a)" (Fmt.compat Path.print) p
        (Misc.Stdlib.Option.print Misc.Stdlib.String.print)
        var
    | Newtype_declaration name -> fprintf ppf "Newtype_declaration %s" name
    | Constructor_type_parameter (cstr, name) ->
      fprintf ppf "Constructor_type_parameter (%a, %S)" (Fmt.compat Path.print)
        cstr name
    | Existential_unpack name -> fprintf ppf "Existential_unpack %s" name
    | Univar name -> fprintf ppf "Univar %S" name
    | Type_variable name -> fprintf ppf "Type_variable %S" name
    | Implicit_jkind name -> fprintf ppf "Implicit_jkind %S" name
    | Type_wildcard loc ->
      fprintf ppf "Type_wildcard (%a)" Location.print_loc loc
    | Type_of_kind loc -> fprintf ppf "Type_of_kind (%a)" Location.print_loc loc
    | Jkind_declaration p ->
      fprintf ppf "Jkind_declaration %a" (Fmt.compat Path.print) p
    | With_error_message (message, context) ->
      fprintf ppf "With_error_message (%s, %a)" message annotation_context
        context

  let any_creation_reason ppf : History.any_creation_reason -> unit = function
    | Missing_cmi p -> fprintf ppf "Missing_cmi %a" (Fmt.compat Path.print) p
    | Initial_typedecl_env -> fprintf ppf "Initial_typedecl_env"
    | Dummy_jkind -> fprintf ppf "Dummy_jkind"
    | Wildcard -> fprintf ppf "Wildcard"
    | Unification_var -> fprintf ppf "Unification_var"
    | Type_expression_call -> fprintf ppf "Type_expression_call"
    | Inside_of_Tarrow -> fprintf ppf "Inside_of_Tarrow"
    | Array_type_argument -> fprintf ppf "Array_type_argument"
    | Type_argument { parent_path; position; arity } ->
      fprintf ppf "Type_argument (pos %d, arity %d) of %a" position arity
        (Fmt.compat !printtyp_path)
        parent_path
    | Inside_quote -> fprintf ppf "Inside_quote"
    | Evaluated_quote -> fprintf ppf "Evaluated_quote"
    | Old_style_unboxed_type -> fprintf ppf "Old_style_unboxed_type"

  let immediate_creation_reason ppf : History.immediate_creation_reason -> _ =
    function
    | Enumeration -> fprintf ppf "Enumeration"
    | Primitive id -> fprintf ppf "Primitive %s" (Ident.unique_name id)
    | Immediate_polymorphic_variant ->
      fprintf ppf "Immediate_polymorphic_variant"

  let immediate_or_null_creation_reason ppf :
      History.immediate_or_null_creation_reason -> _ = function
    | Primitive id -> fprintf ppf "Primitive %s" (Ident.unique_name id)

  let scannable_creation_reason ppf : History.scannable_creation_reason -> _ =
    function
    | Dummy_jkind -> fprintf ppf "Dummy_jkind"

  let value_or_null_creation_reason ppf :
      History.value_or_null_creation_reason -> _ = function
    | Primitive id -> fprintf ppf "Primitive %s" (Ident.unique_name id)
    | Separability_check -> fprintf ppf "Separability_check"
    | Polymorphic_variant_field -> fprintf ppf "Polymorphic_variant_field"
    | V1_safety_check -> fprintf ppf "V1_safety_check"
    | Probe -> fprintf ppf "Probe"
    | Captured_in_object -> fprintf ppf "Captured_in_object"
    | Let_rec_variable v -> fprintf ppf "Let_rec_variable %a" Ident.print v
    | Type_argument { parent_path; position; arity } ->
      fprintf ppf "Type_argument (pos %d, arity %d) of %a" position arity
        (Fmt.compat !printtyp_path)
        parent_path
    | Or_null_payload parent_path ->
      fprintf ppf "Or_null_payload of %a"
        (Fmt.compat !printtyp_path)
        parent_path
    | Recmod_fun_arg -> fprintf ppf "Recmod_fun_arg"
    | Array_comprehension_element -> fprintf ppf "Array_comprehension_element"
    | Array_comprehension_iterator_element ->
      fprintf ppf "Array_comprehension_iterator_element"
    | List_comprehension_element -> fprintf ppf "List_comprehension_element"
    | Idx_base -> fprintf ppf "Idx_base"

  let value_creation_reason ppf : History.value_creation_reason -> _ = function
    | Class_let_binding -> fprintf ppf "Class_let_binding"
    | Object -> fprintf ppf "Object"
    | Instance_variable -> fprintf ppf "Instance_variable"
    | Object_field -> fprintf ppf "Object_field"
    | Class_field -> fprintf ppf "Class_field"
    | Boxed_record -> fprintf ppf "Boxed_record"
    | Boxed_variant -> fprintf ppf "Boxed_variant"
    | Unboxed_variant -> fprintf ppf "Unboxed_variant"
    | At_at_unboxed_record -> fprintf ppf "At_at_unboxed_record"
    | Boxed -> fprintf ppf "Boxed"
    | Extensible_variant -> fprintf ppf "Extensible_variant"
    | Primitive id -> fprintf ppf "Primitive %s" (Ident.unique_name id)
    | Type_argument { parent_path; position; arity } ->
      fprintf ppf "Type_argument (pos %d, arity %d) of %a" position arity
        (Fmt.compat !printtyp_path)
        parent_path
    | Or_null_payload parent_path ->
      fprintf ppf "Or_null_payload of %a"
        (Fmt.compat !printtyp_path)
        parent_path
    | Tuple -> fprintf ppf "Tuple"
    | Row_variable -> fprintf ppf "Row_variable"
    | Polymorphic_variant -> fprintf ppf "Polymorphic_variant"
    | Polymorphic_variant_too_big -> fprintf ppf "Polymorphic_variant_too_big"
    | Arrow -> fprintf ppf "Arrow"
    | Tfield -> fprintf ppf "Tfield"
    | Tnil -> fprintf ppf "Tnil"
    | First_class_module -> fprintf ppf "First_class_module"
    | Univar -> fprintf ppf "Univar"
    | Default_type_jkind -> fprintf ppf "Default_type_jkind"
    | Existential_type_variable -> fprintf ppf "Existential_type_variable"
    | List_comprehension_iterator_element ->
      fprintf ppf "List_comprehension_iterator_element"
    | Lazy_expression -> fprintf ppf "Lazy_expression"
    | Class_type_argument -> fprintf ppf "Class_type_argument"
    | Class_term_argument -> fprintf ppf "Class_term_argument"
    | Debug_printer_argument -> fprintf ppf "Debug_printer_argument"
    | Quoted_expression -> fprintf ppf "Quoted_expression"
    | Unknown s -> fprintf ppf "Unknown %s" s
    | Array_type_kind -> fprintf ppf "Array_type_kind"

  let product_creation_reason ppf : History.product_creation_reason -> _ =
    function
    | Unboxed_tuple -> fprintf ppf "Unboxed_tuple"
    | Unboxed_record -> fprintf ppf "Unboxed_record"
    | Unboxed_record_making_field_addressable ->
      fprintf ppf "Unboxed_record_making_field_addressable"

  let creation_reason ppf : History.creation_reason -> unit = function
    | Annotated (ctx, loc) ->
      fprintf ppf "Annotated (%a,%a)" annotation_context ctx Location.print_loc
        loc
    | Missing_cmi p ->
      fprintf ppf "Missing_cmi %a" (Fmt.compat !printtyp_path) p
    | Any_creation any -> fprintf ppf "Any_creation %a" any_creation_reason any
    | Immediate_creation immediate ->
      fprintf ppf "Immediate_creation %a" immediate_creation_reason immediate
    | Immediate_or_null_creation immediate ->
      fprintf ppf "Immediate_or_null_creation %a"
        immediate_or_null_creation_reason immediate
    | Scannable_creation scannable ->
      fprintf ppf "Scannable_creation %a" scannable_creation_reason scannable
    | Value_or_null_creation value ->
      fprintf ppf "Value_or_null_creation %a" value_or_null_creation_reason
        value
    | Value_creation value ->
      fprintf ppf "Value_creation %a" value_creation_reason value
    | Void_creation _ -> .
    | Product_creation product ->
      fprintf ppf "Product_creation %a" product_creation_reason product
    | Concrete_creation concrete ->
      fprintf ppf "Concrete_creation %a" concrete_creation_reason concrete
    | Concrete_legacy_creation concrete ->
      fprintf ppf "Concrete_legacy_creation %a" concrete_legacy_creation_reason
        concrete
    | Primitive id -> fprintf ppf "Primitive %s" (Ident.name id)
    | Unboxed_primitive id -> fprintf ppf "Unboxed_primitive %s" (Ident.name id)
    | Imported -> fprintf ppf "Imported"
    | Imported_type_argument { parent_path; position; arity } ->
      fprintf ppf "Imported_type_argument (pos %d, arity %d) of %a" position
        arity
        (Fmt.compat !printtyp_path)
        parent_path
    | Generalized (id, loc) ->
      fprintf ppf "Generalized (%s, %a)"
        (match id with Some id -> Ident.unique_name id | None -> "")
        Location.print_loc loc
    | Abbreviation -> fprintf ppf "Abbreviation"

  let interact_reason ppf : History.interact_reason -> _ = function
    | Gadt_equation p ->
      fprintf ppf "Gadt_equation %a" (Fmt.compat Path.print) p
    | Tyvar_refinement_intersection ->
      fprintf ppf "Tyvar_refinement_intersection"
    | Subjkind -> fprintf ppf "Subjkind"

  let rec history ppf =
    let jkind_desc = Jkind_desc.Debug_printers.t in
    function
    | Interact
        { reason;
          jkind1 = Pack_jkind_desc jkind1;
          history1;
          jkind2 = Pack_jkind_desc jkind2;
          history2
        } ->
      fprintf ppf
        "Interact {@[reason = %a;@ jkind1 = %a;@ history1 = %a;@ jkind2 = %a;@ \
         history2 = %a}@]"
        interact_reason reason jkind_desc jkind1 history history1 jkind_desc
        jkind2 history history2
    | Creation c -> fprintf ppf "Creation (%a)" creation_reason c

  let t (type l r) ppf
      ({ jkind;
         annotation = a;
         history = h;
         has_warned = _;
         ran_out_of_fuel_during_normalize = roofdn;
         quality = q
       } :
        (l * r) jkind) : unit =
    fprintf ppf
      "@[<v 2>{ jkind = %a@,\
       ; annotation = %a@,\
       ; history = %a@,\
       ; ran_out_of_fuel_during_normalize = %a@,\
       ; quality = %s@,\
      \ }@]"
      Jkind_desc.Debug_printers.t jkind
      (pp_print_option Pprintast.jkind_annotation)
      a history h pp_print_bool roofdn
      (match q with Best -> "Best" | Not_best -> "Not_best")

  module Const = struct
    let t ppf ({ base; mod_bounds; with_bounds } : _ Const.t) =
      fprintf ppf
        "@[<v 2>{ base = %a@,; mod_bounds = %a@,; with_bounds = %a@, }@]"
        (Base.format Layout.Const.Debug_printers.t)
        base Mod_bounds.debug_print mod_bounds With_bounds.debug_print
        with_bounds
  end
end

(*** formatting user errors ***)
let report_error ~loc : error -> _ = function
  | Multiple_jkinds { from_annotation; from_attribute } ->
    Location.errorf ~loc
      "@[<v>A type declaration's layout can be given at most once.@;\
       This declaration has an layout annotation (%a) and a layout attribute \
       ([@@@@%s]).@]"
      Pprintast.Doc.jkind_annotation from_annotation
      (Builtin_attributes.jkind_attribute_to_string from_attribute.txt)
  | Insufficient_level { jkind; required_layouts_level } -> (
    let hint ppf =
      Fmt.fprintf ppf "You must enable -extension %s to use this feature."
        (Language_extension.to_command_line_string Layouts
           required_layouts_level)
    in
    match Language_extension.is_enabled Layouts with
    | false ->
      Location.errorf ~loc
        "@[<v>The appropriate layouts extension is not enabled.@;%t@]" hint
    | true ->
      Location.errorf ~loc
        (* CR layouts errors: use the context to produce a better error message.
           When RAE tried this, some types got printed like [t/2], but the
           [/2] shouldn't be there. Investigate and fix. *)
        "@[<v>Layout %a is more experimental than allowed by the enabled \
         layouts extension.@;\
         %t@]"
        Pprintast.Doc.jkind_annotation jkind hint)
  | Unknown_kind_modifier saxis ->
    Location.errorf ~loc "@[<v>Unknown kind modifier %s@]" saxis
  | Unimplemented_syntax ->
    Location.errorf ~loc "@[<v>Unimplemented kind syntax@]"
  | With_on_right c -> (
    match c with
    | Jkind_declaration _ | Implicit_jkind _ ->
      Location.errorf ~loc "'with' syntax is not allowed in kind declarations."
    | Type_declaration _ | Type_parameter _ | Newtype_declaration _
    | Constructor_type_parameter _ | Existential_unpack _ | Univar _
    | Type_variable _ | Type_wildcard _ | Type_of_kind _ | With_error_message _
      ->
      Location.errorf ~loc "'with' syntax is not allowed on a right kind.")
  | Abstract_kind_in_product ->
    Location.errorf ~loc "Abstract kinds are not yet supported in products."
  | Inherit_outside_product ->
    Location.errorf ~loc
      "%a must be on the outside of a component of a product kind."
      Misc.Style.inline_code "inherit"
  | Box_on_abstract_kind p ->
    Location.errorf ~loc
      "The kind constructor box cannot yet be applied to the abstract kind %s."
      (Path.name p)

let () =
  Location.register_error_of_exn (function
    | Error.In_context (loc, err) -> Some (report_error ~loc err)
    | _ -> None)
