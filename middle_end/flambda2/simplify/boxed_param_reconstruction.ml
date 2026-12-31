(******************************************************************************
 *                                  OxCaml                                    *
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
 * The above copyright notice and this permission notice shall be included in *
 * all copies or substantial portions of the Software.                        *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

open! Flambda.Import
open! Simplify_import
module P = Flambda_primitive
module K = Flambda_kind
module NO = Name_occurrences
module NS = Flambda_kind.With_subkind.Non_null_value_subkind

(* We convert the function body to our own tree first, opening every abstraction
   once, so that variable identities stay stable across the several passes
   (analysis iterations and the final rewrite). *)
type node =
  | Node_let of Bound_pattern.t * Named.t * node
      (** [Let]: pattern bound, defining expression, body. *)
  | Node_nonrec of Continuation.t * handler * node
      (** [Let_cont] non-recursive: continuation, handler, body. *)
  | Node_rec of Bound_parameters.t * (Continuation.t * handler) list * node
      (** [Let_cont] recursive: invariant params, handlers, body. *)
  | Node_apply of Apply.t  (** Function application. *)
  | Node_apply_cont of Apply_cont.t  (** Continuation application. *)
  | Node_switch of
      { condition_dbg : Debuginfo.t;  (** Debuginfo of the condition. *)
        scrutinee : Simple.t;  (** Value being switched on. *)
        arms : Switch_arm.t Target_ocaml_int.Map.t  (** Value -> arm. *)
      }

and handler =
  { params : Bound_parameters.t;  (** Parameters bound by the handler. *)
    body : node;  (** Handler body. *)
    is_exn : bool;  (** Whether this is an exception handler. *)
    is_cold : bool  (** Whether the handler is cold. *)
  }

let of_expr expr =
  let ( let* ) = Option.bind in
  let rec of_handler ch =
    let is_exn = Continuation_handler.is_exn_handler ch in
    let is_cold = Continuation_handler.is_cold ch in
    Continuation_handler.pattern_match ch ~f:(fun params ~handler ->
        let* body = of_node handler in
        Some { params; body; is_exn; is_cold })
  and of_node expr =
    match Expr.descr expr with
    | Let let_expr ->
      Let.pattern_match let_expr ~f:(fun bound_pattern ~body ->
          let* body = of_node body in
          Some (Node_let (bound_pattern, Let.defining_expr let_expr, body)))
    | Let_cont let_cont -> (
      match (let_cont : Flambda.let_cont_expr) with
      | Non_recursive { handler = nrh; _ } ->
        let ch = Non_recursive_let_cont_handler.handler nrh in
        Non_recursive_let_cont_handler.pattern_match nrh ~f:(fun cont ~body ->
            let* body = of_node body in
            let* h = of_handler ch in
            Some (Node_nonrec (cont, h, body)))
      | Recursive rlch ->
        Recursive_let_cont_handlers.pattern_match rlch
          ~f:(fun ~invariant_params ~body handlers ->
            let of_handlers =
              Continuation.Lmap.fold
                (fun cont ch acc ->
                  let* acc = acc in
                  let* h = of_handler ch in
                  Some ((cont, h) :: acc))
                (Continuation_handlers.to_map handlers)
                (Some [])
            in
            let* body = of_node body in
            let* handlers = of_handlers in
            Some (Node_rec (invariant_params, List.rev handlers, body))))
    | Apply apply -> Some (Node_apply apply)
    | Apply_cont apply_cont -> Some (Node_apply_cont apply_cont)
    | Switch switch ->
      Some
        (Node_switch
           { condition_dbg = Switch.condition_dbg switch;
             scrutinee = Switch.scrutinee switch;
             arms = Switch.arms switch
           })
    | Invalid _ -> None
  in
  of_node expr

let to_expr node =
  let rec to_handler h =
    let handler = to_expr h.body in
    Continuation_handler.create h.params ~handler ~free_names_of_handler:Unknown
      ~is_exn_handler:h.is_exn ~is_cold:h.is_cold
  and to_expr node =
    match node with
    | Node_let (bound_pattern, defining_expr, body) ->
      Expr.create_let
        (Let.create bound_pattern defining_expr ~body:(to_expr body)
           ~free_names_of_body:Unknown)
    | Node_nonrec (cont, h, body) ->
      Let_cont.create_non_recursive cont (to_handler h) ~body:(to_expr body)
        ~free_names_of_body:Unknown
    | Node_rec (invariant_params, handlers, body) ->
      let handlers =
        List.fold_left
          (fun acc (cont, h) -> Continuation.Lmap.add cont (to_handler h) acc)
          Continuation.Lmap.empty handlers
      in
      Let_cont.create_recursive ~invariant_params handlers ~body:(to_expr body)
        ~free_names_of_handlers:Unknown
    | Node_apply apply -> Expr.create_apply apply
    | Node_apply_cont apply_cont -> Expr.create_apply_cont apply_cont
    | Node_switch { condition_dbg; scrutinee; arms } ->
      Expr.create_switch (Switch.create ~condition_dbg ~scrutinee ~arms)
  in
  to_expr node

let boxable_of_param_kind (p : Bound_parameter.t) : K.Boxable_number.t option =
  let k = Bound_parameter.kind p in
  let is_non_nullable =
    match[@ocaml.warning "-fragile-match"] K.With_subkind.nullable k with
    | K.With_subkind.Nullable.Non_nullable -> true
    | Nullable -> false
  in
  if (not (K.equal (K.With_subkind.kind k) K.value)) || not is_non_nullable
  then None
  else
    match[@ocaml.warning "-fragile-match"]
      K.With_subkind.non_null_value_subkind k
    with
    | NS.Boxed_float32 -> Some K.Boxable_number.Naked_float32
    | NS.Boxed_float -> Some Naked_float
    | NS.Boxed_int32 -> Some Naked_int32
    | NS.Boxed_int64 -> Some Naked_int64
    | NS.Boxed_nativeint -> Some Naked_nativeint
    | NS.Boxed_vec128 -> Some Naked_vec128
    | NS.Boxed_vec256 -> Some Naked_vec256
    | NS.Boxed_vec512 -> Some Naked_vec512
    | NS.Boxed_mask -> Some Naked_mask
    | NS.Anything | NS.Tagged_immediate | NS.Variant _ | NS.Float_block _
    | NS.Float_array | NS.Immediate_array | NS.Value_array | NS.Generic_array
    | NS.Unboxed_float32_array | NS.Untagged_int_array | NS.Untagged_int8_array
    | NS.Untagged_int16_array | NS.Unboxed_int32_array | NS.Unboxed_int64_array
    | NS.Unboxed_nativeint_array | NS.Unboxed_vec128_array
    | NS.Unboxed_vec256_array | NS.Unboxed_vec512_array | NS.Unboxed_mask_array
    | NS.Unboxed_product_array ->
      None

let map_prim_simples (prim : P.t) ~(f : Simple.t -> Simple.t) : P.t =
  match[@ocaml.warning "-fragile-match"] prim with
  | P.Nullary _ -> prim
  | P.Unary (op, a) -> P.Unary (op, f a)
  | P.Binary (op, a, b) -> P.Binary (op, f a, f b)
  | P.Ternary (op, a, b, c) -> P.Ternary (op, f a, f b, f c)
  | P.Quaternary (op, a, b, c, d) -> P.Quaternary (op, f a, f b, f c, f d)
  | P.Variadic (op, args) -> P.Variadic (op, List.map f args)

let iter_prim_simples prim ~f =
  ignore
    (map_prim_simples prim ~f:(fun s ->
         f s;
         s))

let map_effect_simples (eff : Call_kind.Effect.t) ~f : Call_kind.Effect.t =
  match[@ocaml.warning "-fragile-match"] eff with
  | Call_kind.Effect.Perform { eff } -> Call_kind.Effect.perform ~eff:(f eff)
  | Reperform { eff; cont; last_fiber } ->
    Call_kind.Effect.reperform ~eff:(f eff) ~cont:(f cont)
      ~last_fiber:(f last_fiber)
  | With_stack { valuec; exnc; effc; f = fn; arg } ->
    Call_kind.Effect.with_stack ~valuec:(f valuec) ~exnc:(f exnc) ~effc:(f effc)
      ~f:(f fn) ~arg:(f arg)
  | With_stack_preemptible { valuec; exnc; effc; handle_tick; f = fn; arg } ->
    Call_kind.Effect.with_stack_preemptible ~valuec:(f valuec) ~exnc:(f exnc)
      ~effc:(f effc) ~handle_tick:(f handle_tick) ~f:(f fn) ~arg:(f arg)
  | Continue { cont; value } ->
    Call_kind.Effect.continue ~cont:(f cont) ~value:(f value)
  | Discontinue { cont; exn } ->
    Call_kind.Effect.discontinue ~cont:(f cont) ~exn:(f exn)
  | Discontinue_with_backtrace { cont; exn; bt } ->
    Call_kind.Effect.discontinue_with_backtrace ~cont:(f cont) ~exn:(f exn)
      ~bt:(f bt)

let map_call_kind_simples (ck : Call_kind.t) ~f : Call_kind.t =
  match[@ocaml.warning "-fragile-match"] ck with
  | Function _ -> ck
  | Method { kind; obj } -> Call_kind.method_call kind ~obj:(f obj)
  | C_call _ -> ck
  | Effect eff -> Call_kind.effect_ (map_effect_simples eff ~f)

let iter_call_kind_simples ck ~f =
  ignore
    (map_call_kind_simples ck ~f:(fun s ->
         f s;
         s))

type cont_info =
  { param_vars : Variable.t array;  (** Handler params, invariants first. *)
    num_invariant : int  (** Count of leading invariant params. *)
  }

type box_def =
  { box_kind : K.Boxable_number.t;  (** Boxed kind of the numeric value. *)
    box_arg : Simple.t  (** Naked value passed to [Box_number]. *)
  }

type collected =
  { cont_infos : cont_info Continuation.Map.t;
        (** Per-continuation parameter layout, by continuation. *)
    candidate_kinds : K.Boxable_number.t Variable.Map.t;
        (** Continuation params that may become naked, by variable. *)
    box_defs : box_def Variable.Map.t;
        (** Single-variable [Box_number] let bindings, by bound variable. *)
    has_local_box : bool
        (** Whether the function contains any local-mode box binding. *)
  }

let collect node =
  let cont_infos = ref Continuation.Map.empty in
  let candidate_kinds = ref Variable.Map.empty in
  let box_defs = ref Variable.Map.empty in
  let has_local_box = ref false in
  let record_handler cont ~num_invariant (h : handler) =
    let params = Bound_parameters.to_list h.params in
    let param_vars = Array.of_list (List.map Bound_parameter.var params) in
    cont_infos
      := Continuation.Map.add cont { param_vars; num_invariant } !cont_infos;
    if not h.is_exn
    then
      List.iter
        (fun param ->
          match boxable_of_param_kind param with
          | None -> ()
          | Some kind ->
            candidate_kinds
              := Variable.Map.add
                   (Bound_parameter.var param)
                   kind !candidate_kinds)
        params
  in
  let rec walk node =
    match node with
    | Node_let (bound_pattern, defining_expr, body) ->
      (match[@ocaml.warning "-fragile-match"] defining_expr with
      | Prim (P.Unary (P.Box_number (kind, mode), arg), _dbg) -> (
        match Bound_pattern.must_be_singleton_opt bound_pattern with
        | None -> ()
        | Some bound_var ->
          (match mode with
          | Alloc_mode.For_allocations.Heap _ -> ()
          | Local _ -> has_local_box := true);
          box_defs
            := Variable.Map.add (Bound_var.var bound_var)
                 { box_kind = kind; box_arg = arg }
                 !box_defs)
      | Simple _ | Prim _ | Set_of_closures _ | Static_consts _ | Rec_info _ ->
        ());
      walk body
    | Node_nonrec (cont, h, body) ->
      record_handler cont ~num_invariant:0 h;
      walk h.body;
      walk body
    | Node_rec (invariant_params, handlers, body) ->
      let num_invariant = Bound_parameters.cardinal invariant_params in
      List.iter
        (fun (cont, h) ->
          record_handler cont ~num_invariant h;
          walk h.body)
        handlers;
      walk body
    | Node_apply _ | Node_apply_cont _ | Node_switch _ -> ()
  in
  walk node;
  { cont_infos = !cont_infos;
    candidate_kinds = !candidate_kinds;
    box_defs = !box_defs;
    has_local_box = !has_local_box
  }

let param_at_arg (collected : collected) ~naked cont arg_index :
    Variable.t option =
  match Continuation.Map.find_opt cont collected.cont_infos with
  | None -> None
  | Some { param_vars; num_invariant } ->
    let i = arg_index - num_invariant in
    if i < 0 || i >= Array.length param_vars
    then None
    else
      let v = param_vars.(i) in
      if Variable.Set.mem v naked then Some v else None

type analysis =
  { bad : Variable.Set.t;  (** Candidates that cannot be rewritten. *)
    boxed_sites : int Variable.Map.t;
        (** Number of boxed uses needing a fresh box, by candidate. *)
    dissolve : Simple.t Variable.Map.t;
        (** Box bindings whose every use is a naked arg, to their naked arg. *)
    unbox_naked : K.Boxable_number.t Variable.Map.t
        (** Candidates whose matching unbox uses alias the naked parameter. *)
  }

let add_count map v =
  let old = match Variable.Map.find_opt v map with None -> 0 | Some n -> n in
  Variable.Map.add v (old + 1) map

let analyze ~(collected : collected) ~(naked : Variable.Set.t) node =
  let bad = ref Variable.Set.empty in
  let boxed_sites = ref Variable.Map.empty in
  let box_ok = ref Variable.Map.empty in
  let trap_arm_args = ref [] in
  let naked_args = ref [] in
  let unbox_naked = ref Variable.Map.empty in
  let bad_candidate v = bad := Variable.Set.add v !bad in
  let is_candidate v = Variable.Set.mem v naked in
  let is_box_var v = Variable.Map.mem v collected.box_defs in
  let record_box_use v ~naked_ok =
    let old =
      match Variable.Map.find_opt v !box_ok with
      | None -> true
      | Some old -> old
    in
    box_ok := Variable.Map.add v (old && naked_ok) !box_ok
  in
  let visit_simple ~naked_pos ~(site : Variable.Set.t ref) s =
    match Simple.must_be_var s with
    | None -> ()
    | Some (v, coercion) ->
      let coercion_id = Coercion.is_id coercion in
      if is_box_var v
      then record_box_use v ~naked_ok:(naked_pos && coercion_id)
      else if is_candidate v
      then
        if naked_pos
        then (if not coercion_id then bad_candidate v)
        else if coercion_id
        then site := Variable.Set.add v !site
        else bad_candidate v
  in
  let process_site (site : Variable.Set.t ref) =
    Variable.Set.iter (fun v -> boxed_sites := add_count !boxed_sites v) !site
  in
  let process_apply_cont ?(trap_arm = false) action =
    let site = ref Variable.Set.empty in
    let cont = Apply_cont.continuation action in
    List.iteri
      (fun j arg ->
        match param_at_arg collected ~naked cont j with
        | Some owner ->
          let owner_kind = Variable.Map.find owner collected.candidate_kinds in
          naked_args := (owner, owner_kind, arg) :: !naked_args;
          if trap_arm
          then trap_arm_args := (owner, owner_kind, arg) :: !trap_arm_args;
          visit_simple ~naked_pos:true ~site arg
        | None -> visit_simple ~naked_pos:false ~site arg)
      (Apply_cont.args action);
    process_site site;
    !site
  in
  let classify_arg dissolve arg =
    match Simple.must_be_var arg with
    | Some (v, coercion) when Coercion.is_id coercion -> (
      if is_candidate v
      then `Candidate (Variable.Map.find v collected.candidate_kinds)
      else
        match Variable.Map.find_opt v collected.box_defs with
        | None -> `Other
        | Some def ->
          if Variable.Map.mem v dissolve
          then `Dissolved def.box_kind
          else `Box def.box_kind)
    | _ -> `Non_id
  in
  let process_unbox_arg site ~kind arg =
    match classify_arg Variable.Map.empty arg with
    | `Candidate kp when K.Boxable_number.equal kind kp -> (
      match Simple.must_be_var arg with
      | Some (v, _) -> unbox_naked := Variable.Map.add v kp !unbox_naked
      | None -> ())
    | _ -> visit_simple ~naked_pos:false ~site arg
  in
  let process_named (named : Named.t) site =
    match[@ocaml.warning "-fragile-match"] named with
    | Simple s -> visit_simple ~naked_pos:false ~site s
    | Prim (prim, _dbg) -> (
      match prim with
      | P.Unary (P.Unbox_number kind, arg) -> process_unbox_arg site ~kind arg
      | _ ->
        iter_prim_simples prim ~f:(fun s ->
            visit_simple ~naked_pos:false ~site s))
    | Set_of_closures _ | Static_consts _ | Rec_info _ ->
      let free = Named.free_names named in
      Variable.Set.iter
        (fun v -> if NO.mem_var free v then bad_candidate v)
        naked;
      Variable.Map.iter
        (fun v _ -> if NO.mem_var free v then record_box_use v ~naked_ok:false)
        collected.box_defs
  in
  let process_apply apply =
    let site = ref Variable.Set.empty in
    (match Apply.callee apply with
    | None -> ()
    | Some s -> (
      visit_simple ~naked_pos:false ~site s;
      match Simple.must_be_var s with
      | Some (v, _) when is_candidate v -> bad_candidate v
      | _ -> ()));
    List.iter
      (fun a -> visit_simple ~naked_pos:false ~site a)
      (Apply.args apply);
    iter_call_kind_simples (Apply.call_kind apply) ~f:(fun s ->
        visit_simple ~naked_pos:false ~site s);
    (match Apply.continuation apply with
    | Return cont -> (
      match Continuation.Map.find_opt cont collected.cont_infos with
      | None -> ()
      | Some { param_vars; _ } ->
        Array.iter (fun v -> if is_candidate v then bad_candidate v) param_vars)
    | Never_returns -> ());
    let exn = Apply.exn_continuation apply in
    List.iter
      (fun (s, _) -> visit_simple ~naked_pos:false ~site s)
      (Exn_continuation.extra_args exn);
    process_site site
  in
  let reject_if_trapped action used =
    if
      Option.is_some (Apply_cont.trap_action action)
      && not (Variable.Set.is_empty used)
    then Variable.Set.iter bad_candidate used
  in
  let rec walk node =
    match node with
    | Node_let (_bound_pattern, defining_expr, body) ->
      let site = ref Variable.Set.empty in
      process_named defining_expr site;
      process_site site;
      walk body
    | Node_nonrec (_cont, h, body) ->
      walk h.body;
      walk body
    | Node_rec (_invariant_params, handlers, body) ->
      List.iter (fun (_, h) -> walk h.body) handlers;
      walk body
    | Node_apply apply -> process_apply apply
    | Node_apply_cont apply_cont ->
      let used = process_apply_cont apply_cont in
      reject_if_trapped apply_cont used
    | Node_switch { condition_dbg = _; scrutinee; arms } ->
      let site = ref Variable.Set.empty in
      visit_simple ~naked_pos:false ~site scrutinee;
      process_site site;
      Target_ocaml_int.Map.iter
        (fun _ arm ->
          let action = Switch_arm.action arm in
          let has_trap = Option.is_some (Apply_cont.trap_action action) in
          let used = process_apply_cont ~trap_arm:has_trap action in
          reject_if_trapped action used)
        arms
  in
  walk node;
  let dissolve =
    Variable.Map.fold
      (fun v def acc ->
        match Variable.Map.find_opt v !box_ok with
        | Some true -> Variable.Map.add v def.box_arg acc
        | Some false | None -> acc)
      collected.box_defs Variable.Map.empty
  in
  let kind_compatible owner_kind arg =
    match classify_arg dissolve arg with
    | `Candidate k | `Box k | `Dissolved k ->
      K.Boxable_number.equal k owner_kind
    | `Other | `Non_id -> true
  in
  let convertible_without_unbox owner_kind arg =
    match classify_arg dissolve arg with
    | `Candidate k | `Dissolved k -> K.Boxable_number.equal k owner_kind
    | `Box _ | `Other | `Non_id -> false
  in
  List.iter
    (fun (owner, owner_kind, arg) ->
      if not (kind_compatible owner_kind arg) then bad_candidate owner)
    !naked_args;
  List.iter
    (fun (owner, owner_kind, arg) ->
      if not (convertible_without_unbox owner_kind arg) then bad_candidate owner)
    !trap_arm_args;
  { bad = !bad;
    boxed_sites = !boxed_sites;
    dissolve;
    unbox_naked = !unbox_naked
  }

let solve ~collected node =
  let candidates =
    Variable.Map.fold
      (fun v _ acc -> Variable.Set.add v acc)
      collected.candidate_kinds Variable.Set.empty
  in
  if Variable.Set.is_empty candidates
  then None
  else
    let rec loop naked =
      let { bad; boxed_sites; dissolve; unbox_naked } =
        analyze ~collected ~naked node
      in
      let naked' = Variable.Set.diff naked bad in
      if not (Variable.Set.equal naked naked')
      then loop naked'
      else
        let sites_of v =
          match Variable.Map.find_opt v boxed_sites with
          | None -> 0
          | Some n -> n
        in
        let naked_restricted =
          if collected.has_local_box
          then Variable.Set.filter (fun v -> sites_of v = 0) naked
          else naked
        in
        if not (Variable.Set.equal naked naked_restricted)
        then loop naked_restricted
        else
          let total_sites =
            Variable.Set.fold (fun v acc -> acc + sites_of v) naked 0
          in
          let dcount = Variable.Map.cardinal dissolve in
          if total_sites <= dcount
          then Some (naked, dissolve, unbox_naked)
          else
            let first = Variable.Set.choose naked in
            let worst =
              Variable.Set.fold
                (fun v best -> if sites_of v > sites_of best then v else best)
                naked first
            in
            loop (Variable.Set.remove worst naked)
    in
    match loop candidates with
    | Some (naked, _, _) when Variable.Set.is_empty naked -> None
    | result -> result

let rewrite ~alloc_region ~collected ~naked ~dissolve ~unbox_naked node =
  let new_table () = ref (Variable.Map.empty : Variable.t Variable.Map.t) in
  let fresh_naked =
    Variable.Set.fold
      (fun v acc ->
        let kind = Variable.Map.find v collected.candidate_kinds in
        let nv =
          Variable.create (Variable.name v) (K.Boxable_number.unboxed_kind kind)
        in
        Variable.Map.add v nv acc)
      naked Variable.Map.empty
  in
  let box_let_node tables ~body =
    Variable.Map.fold
      (fun v bv body ->
        let kind = Variable.Map.find v collected.candidate_kinds in
        let naked_var = Variable.Map.find v fresh_naked in
        let box_var =
          Bound_var.create bv Flambda_debug_uid.none Name_mode.normal
        in
        let prim =
          P.Unary
            ( P.Box_number (kind, Alloc_mode.For_allocations.heap ~alloc_region),
              Simple.var naked_var )
        in
        let named = Named.create_prim prim Debuginfo.none in
        Node_let (Bound_pattern.singleton box_var, named, body))
      !tables body
  in
  let map_simple (tables : Variable.t Variable.Map.t ref) s =
    match Simple.must_be_var s with
    | Some (v, coercion) when Coercion.is_id coercion -> (
      match Variable.Map.find_opt v fresh_naked with
      | Some _ -> (
        match Variable.Map.find_opt v !tables with
        | Some bv -> Simple.var bv
        | None ->
          let bv = Variable.create "boxed_param" K.value in
          tables := Variable.Map.add v bv !tables;
          Simple.var bv)
      | None -> s)
    | _ -> s
  in
  let unbox_let_node unboxes ~body =
    List.fold_left
      (fun body (v, kind, arg) ->
        let bound =
          Bound_var.create v Flambda_debug_uid.none Name_mode.normal
        in
        let prim = P.Unary (P.Unbox_number kind, arg) in
        let named = Named.create_prim prim Debuginfo.none in
        Node_let (Bound_pattern.singleton bound, named, body))
      body unboxes
  in
  let insert_unbox unboxes kind arg =
    let n =
      Variable.create "unboxed_param" (K.Boxable_number.unboxed_kind kind)
    in
    unboxes := (n, kind, arg) :: !unboxes;
    Simple.var n
  in
  let convert_naked_arg ~kind ~unboxes arg =
    match Simple.must_be_var arg with
    | Some (v, coercion) when Coercion.is_id coercion -> (
      match Variable.Map.find_opt v fresh_naked with
      | Some nv -> Simple.var nv
      | None -> (
        match Variable.Map.find_opt v dissolve with
        | Some s -> s
        | None -> insert_unbox unboxes kind arg))
    | _ -> insert_unbox unboxes kind arg
  in
  let rewrite_apply_cont (tables : Variable.t Variable.Map.t ref) action =
    let cont = Apply_cont.continuation action in
    let unboxes = ref [] in
    let args =
      List.mapi
        (fun j arg ->
          match param_at_arg collected ~naked cont j with
          | Some owner ->
            let kind = Variable.Map.find owner collected.candidate_kinds in
            convert_naked_arg ~kind ~unboxes arg
          | None -> map_simple tables arg)
        (Apply_cont.args action)
    in
    Apply_cont.update_args action ~args, !unboxes
  in
  let rewrite_named (tables : Variable.t Variable.Map.t ref) (named : Named.t) =
    match[@ocaml.warning "-fragile-match"] named with
    | Simple s -> Named.create_simple (map_simple tables s)
    | Prim (prim, dbg) ->
      Named.create_prim (map_prim_simples prim ~f:(map_simple tables)) dbg
    | (Set_of_closures _ | Static_consts _ | Rec_info _) as named -> named
  in
  let rewrite_unbox (tables : Variable.t Variable.Map.t ref) kind arg dbg =
    let unbox () =
      Named.create_prim
        (P.Unary (P.Unbox_number kind, map_simple tables arg))
        dbg
    in
    match Simple.must_be_var arg with
    | Some (v, coercion) when Coercion.is_id coercion -> (
      match Variable.Map.find_opt v unbox_naked with
      | Some kp when K.Boxable_number.equal kind kp ->
        Named.create_simple (Simple.var (Variable.Map.find v fresh_naked))
      | _ -> unbox ())
    | _ -> unbox ()
  in
  let rewrite_params params =
    Bound_parameters.create
      (List.map
         (fun bp ->
           let v = Bound_parameter.var bp in
           match Variable.Map.find_opt v fresh_naked with
           | Some nv ->
             let kind = Variable.Map.find v collected.candidate_kinds in
             let uid = snd (Bound_parameter.var_and_uid bp) in
             Bound_parameter.create nv
               (K.With_subkind.naked_of_boxable_number kind)
               uid
           | None -> bp)
         (Bound_parameters.to_list params))
  in
  let transform_params (h : handler) =
    if h.is_exn then h.params else rewrite_params h.params
  in
  let rec rewrite node =
    match node with
    | Node_let (bound_pattern, defining_expr, body) ->
      let body = rewrite body in
      let tables = new_table () in
      let defining' =
        match[@ocaml.warning "-fragile-match"] defining_expr with
        | Prim (P.Unary (P.Unbox_number kind, arg), dbg) ->
          rewrite_unbox tables kind arg dbg
        | _ -> rewrite_named tables defining_expr
      in
      box_let_node tables ~body:(Node_let (bound_pattern, defining', body))
    | Node_nonrec (cont, h, body) ->
      let h = { h with body = rewrite h.body } in
      Node_nonrec (cont, { h with params = transform_params h }, rewrite body)
    | Node_rec (invariant_params, handlers, body) ->
      let handlers =
        List.map
          (fun (cont, h) ->
            let h = { h with body = rewrite h.body } in
            cont, { h with params = transform_params h })
          handlers
      in
      Node_rec (invariant_params, handlers, rewrite body)
    | Node_apply apply ->
      let tables = new_table () in
      let args = List.map (map_simple tables) (Apply.args apply) in
      let apply =
        Apply.with_args apply args ~args_arity:(Apply.args_arity apply)
      in
      let call_kind =
        map_call_kind_simples (Apply.call_kind apply) ~f:(map_simple tables)
      in
      let apply = Apply.with_call_kind apply call_kind in
      let exn = Apply.exn_continuation apply in
      let extra_args =
        List.map
          (fun (s, k) -> map_simple tables s, k)
          (Exn_continuation.extra_args exn)
      in
      let exn =
        Exn_continuation.create
          ~exn_handler:(Exn_continuation.exn_handler exn)
          ~extra_args
      in
      let apply = Apply.with_exn_continuation apply exn in
      box_let_node tables ~body:(Node_apply apply)
    | Node_apply_cont apply_cont ->
      let tables = new_table () in
      let action', unboxes = rewrite_apply_cont tables apply_cont in
      let node = unbox_let_node unboxes ~body:(Node_apply_cont action') in
      box_let_node tables ~body:node
    | Node_switch { condition_dbg; scrutinee; arms } ->
      let scrut_tables = new_table () in
      let scrutinee = map_simple scrut_tables scrutinee in
      let wrappers = ref [] in
      let arms =
        Target_ocaml_int.Map.map
          (fun (arm : Switch_arm.t) ->
            let action = Switch_arm.action arm in
            let tables = new_table () in
            let action', unboxes = rewrite_apply_cont tables action in
            if
              Variable.Map.is_empty !tables
              && match unboxes with [] -> true | _ -> false
            then
              Switch_arm.create
                ~annotations:(Switch_arm.annotations arm)
                action'
            else
              let body =
                unbox_let_node unboxes
                  ~body:(box_let_node tables ~body:(Node_apply_cont action'))
              in
              let w = Continuation.create ~name:"boxed_param" () in
              let h =
                { params = Bound_parameters.empty;
                  body;
                  is_exn = false;
                  is_cold = false
                }
              in
              wrappers := (w, h) :: !wrappers;
              Switch_arm.create
                ~annotations:(Switch_arm.annotations arm)
                (Apply_cont.create w ~args:[]
                   ~dbg:(Apply_cont.debuginfo action)))
          arms
      in
      let node = Node_switch { condition_dbg; scrutinee; arms } in
      let node =
        List.fold_left
          (fun body (w, h) -> Node_nonrec (w, h, body))
          node !wrappers
      in
      box_let_node scrut_tables ~body:node
  in
  rewrite node

let rewrite_function ~alloc_region expr =
  match of_expr expr with
  | None -> expr
  | Some node -> (
    let collected = collect node in
    match solve ~collected node with
    | None -> expr
    | Some (naked, dissolve, unbox_naked) ->
      to_expr
        (rewrite ~alloc_region ~collected ~naked ~dissolve ~unbox_naked node))
