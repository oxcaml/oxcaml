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

module LC = Lifted_constant

type t =
  { constants : LC.t list;
    n : int
        (* [n] is used to optimize computing of the diff between two states.
           Consumers of the state should only see the first [n] elements of the
           [constants] list. *)
  }

let empty = { constants = []; n = 0 }

let is_empty t = t.n = 0

let of_list constants = { constants; n = List.length constants }

let add t const = { constants = const :: t.constants; n = t.n + 1 }

let add_list t l =
  { constants = List.rev_append l t.constants; n = t.n + List.length l }

let diff ~ancestor:t t' =
  if t.n > t'.n
  then
    Misc.fatal_errorf
      "[Lifted_constant_state]: The ancestor in a diff\n\
      \        should never be smaller than its descendant";
  (* Ensure that [t] is indeed an ancestor of [t'] *)
  if Flambda_features.check_invariants ()
  then begin
    let rec drop k = function
      | l when k <= 0 -> l
      | [] -> []
      | _ :: r -> drop (k - 1) r
    in
    if not (t.constants == drop (t'.n - t.n) t'.constants)
    then
      Misc.fatal_errorf
        "[Lifted_constant_state.diff]: expected one of the LCS.t to be an \
         ancestor of the other, but that is not the case !"
  end;
  (* Avoid re-allocating a whole list. In practice, the result of the diff is
     short-lived (and in particular is outlived by the arguments), so that's
     fine. *)
  { constants = t'.constants; n = t'.n - t.n }

let print ppf t =
  (* CR gbury: this might be more efficient by going through an array instead of
     a list built twice *)
  let rec take acc n = function
    | [] -> List.rev acc
    | x :: r -> if n <= 0 then List.rev acc else take (x :: acc) (n - 1) r
  in
  let open! Misc.Sexp in
  print ppf
    [ a "lifted_constants" (take [] t.n t.constants)
        (Format.pp_print_list ~pp_sep:Format.pp_print_space LC.print) ]

let fold t ~init ~f =
  let rec loop acc n = function
    | [] -> acc
    | const :: r -> if n <= 0 then acc else loop (f acc const) (n - 1) r
  in
  loop init t.n t.constants

let all_defined_symbols t =
  fold t ~init:Symbol.Set.empty ~f:(fun symbols const ->
      LC.all_defined_symbols const |> Symbol.Set.union symbols)

module SCC = struct
  module CIS = Code_id_or_symbol
  module SCCI = Strongly_connected_components.Make (Numbers.Int)

  let build_dep_graph ~prepare_definition t =
    (* Use definitions (identified by their position in the list) rather than
       [Code_id_or_symbol]s ensures that sets of closures can't be pulled
       apart. *)
    let module D = LC.Definition in
    let _, definitions, code_id_or_symbol_to_index =
      fold t ~init:(0, [], CIS.Map.empty)
        ~f:(fun
            (index, definitions, code_id_or_symbol_to_index) lifted_constant ->
          ListLabels.fold_left (LC.definitions lifted_constant)
            ~init:(index, definitions, code_id_or_symbol_to_index)
            ~f:(fun
                (index, definitions, code_id_or_symbol_to_index) definition ->
              let definition = prepare_definition definition in
              let being_defined =
                D.bound_static definition
                |> Bound_static.everything_being_defined_as_list
              in
              let code_id_or_symbol_to_index =
                ListLabels.fold_left being_defined
                  ~init:code_id_or_symbol_to_index
                  ~f:(fun code_id_or_symbol_to_index code_id_or_symbol ->
                    CIS.Map.add code_id_or_symbol index
                      code_id_or_symbol_to_index)
              in
              let definitions = definition :: definitions in
              index + 1, definitions, code_id_or_symbol_to_index))
    in
    let definitions = definitions |> List.rev |> Iarray.of_list in
    let dep_graph =
      let add_dep code_id_or_symbol deps =
        match
          CIS.Map.find_or_null code_id_or_symbol code_id_or_symbol_to_index
        with
        | Null -> deps
        | This dep -> Numbers.Int.Set.add dep deps
      in
      let dep_graph = ref [] in
      for i = 0 to Iarray.length definitions - 1 do
        let free_names = D.free_names (Iarray.get definitions i) in
        let deps =
          Numbers.Int.Set.empty
          |> Symbol.Set.fold
               (fun symbol deps -> add_dep (CIS.create_symbol symbol) deps)
               (Name_occurrences.symbols free_names)
          |> Code_id.Set.fold
               (fun code_id deps -> add_dep (CIS.create_code_id code_id) deps)
               (Name_occurrences.code_ids_and_newer_version_of_code_ids
                  free_names)
        in
        dep_graph := (i, deps) :: !dep_graph
      done;
      !dep_graph
    in
    dep_graph, definitions

  (* This function sorts the lifted constants by order of dependencies,
     returning a list with the innermost lifted constants to place first. *)
  let sort ~prepare_definition t =
    let dep_graph, definitions = build_dep_graph ~prepare_definition t in
    let innermost_first =
      dep_graph |> SCCI.stable_connected_components_sorted_from_roots_to_leaf
      |> ArrayLabels.map ~f:(fun (group : SCCI.component) ->
          let indices =
            match group with
            | No_loop index -> [index]
            | Has_loop indices -> indices
          in
          LC.create_from_definitions
            (List.rev_map (fun index -> Iarray.get definitions index) indices))
    in
    innermost_first
end

module Sorted = struct
  type t =
    { (* The `all` field includes both lifted constants from the `by_name` and
         `by_code` field, as well as lifted constants that are fully static and
         reference no variable, symbol or code_id. It's also used to keep track
         of which constants still need to be placed. *)
      all : LC.Set.t;
      by_name : LC.t list Name.Map.t;
      by_code : LC.t list Code_id.Map.t
    }

  let empty =
    { all = LC.Set.empty;
      by_name = Name.Map.empty;
      by_code = Code_id.Map.empty
    }

  let print_lc_bound ppf lc =
    let bound = LC.bound_static lc in
    Bound_static.print ppf bound

  let[@ocamlformat "disable"] print ppf { all; by_name; by_code; } =
    Format.fprintf ppf "@[<hov 1>(\
        @[<hov 1>(by_name@ %a)@]@ \
        @[<hov 1>(by_code_id@ %a)@]@ \
        @[<hov 1>(all@ %a)@]\
        )@]"
      (Name.Map.print (Format.pp_print_list ~pp_sep:Format.pp_print_space print_lc_bound)) by_name
      (Code_id.Map.print (Format.pp_print_list ~pp_sep:Format.pp_print_space print_lc_bound)) by_code
      LC.Set.print all

  let fold_in_any_order t ~init ~f =
    LC.Set.fold (fun lc acc -> f acc lc) t.all init

  let add ~find_code_metadata ~used_value_slots t lc =
    let lc =
      LC.remove_unused_value_slots ~find_code_metadata ~used_value_slots lc
    in
    let free_names = LC.free_names lc in
    let by_name =
      Name_occurrences.fold_names free_names ~init:t.by_name ~f:(fun acc name ->
          Name.Map.update name
            (function None -> Some [lc] | Some l -> Some (lc :: l))
            acc)
    in
    let by_code =
      Name_occurrences.fold_code_ids free_names ~init:t.by_code
        ~f:(fun acc name ->
          Code_id.Map.update name
            (function None -> Some [lc] | Some l -> Some (lc :: l))
            acc)
    in
    { by_name; by_code; all = LC.Set.add lc t.all }

  let pop t bound_names =
    let pop_into_queue queue = function
      | None -> None
      | Some l ->
        List.iter (fun lc -> Queue.add lc queue) l;
        None
    in
    let add_to_queue bound_names queue =
      let by_name =
        Name_occurrences.fold_names bound_names ~init:t.by_name
          ~f:(fun map name -> Name.Map.update name (pop_into_queue queue) map)
      in
      let by_code =
        Name_occurrences.fold_code_ids bound_names ~init:t.by_code
          ~f:(fun map code_id ->
            Code_id.Map.update code_id (pop_into_queue queue) map)
      in
      if t.by_name == by_name && t.by_code == by_code
      then t
      else { t with by_name; by_code }
    in
    let rec aux t seen queue =
      match Queue.take_opt queue with
      | None -> t, seen
      | Some lc ->
        if LC.Set.mem lc seen
        then aux t seen queue
        else begin
          let seen = LC.Set.add lc seen in
          let being_defined = LC.bound_static lc in
          let bound_occurrences = Bound_static.free_names being_defined in
          let t = add_to_queue bound_occurrences queue in
          aux t seen queue
        end
    in
    let queue = Queue.create () in
    let t = add_to_queue bound_names queue in
    aux t LC.Set.empty queue

  let return set =
    (* Constants in a set are ordered with the first one being the ones defined
       the earliest. The sorting will return the constant that need to be placed
       first (and we will later do fold_lefts on these). Since the sorting is
       stable, if we want to have in the output constants ordered in the same
       order they were created, we neeed to rev the list here. *)
    let st = of_list (List.rev (LC.Set.elements set)) in
    (* The definitions were already prepared when they were first sorted (see
       [sort] below), except for any constants passed directly to [add] since
       then. Those never bind code (see
       [Flow_analysis.add_required_lifted_constant]), so there is no dead code
       to delete in them. *)
    SCC.sort ~prepare_definition:Fun.id st |> Array.to_list

  let pop_lifted_constants_to_place t ~bound_names =
    Profile.record_call ~accumulate:true "lifted-constants-pop" (fun () ->
        let t', lc_set = pop t bound_names in
        let lc_to_place = LC.Set.inter lc_set t'.all in
        let remaining_lc_to_place = LC.Set.diff t'.all lc_to_place in
        let t'' = { t' with all = remaining_lc_to_place } in
        return lc_to_place, t'')

  let pop_all_remaining_lifted_constants t =
    Profile.record_call ~accumulate:true "lifted-constants-pop" (fun () ->
        return t.all)
end

let sort ~find_code_metadata ~used_value_slots ~prepare_definition t =
  Profile.record_call ~accumulate:true "lifted-constants-sort" (fun () ->
      let l = SCC.sort ~prepare_definition t in
      Array.fold_left
        (Sorted.add ~find_code_metadata ~used_value_slots)
        Sorted.empty l)
