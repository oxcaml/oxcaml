(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                   Stephen Dolan, Jane Street, London                   *)
(*                    Zesen Qian, Jane Street, London                     *)
(*                                                                        *)
(*   Copyright 2024 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Allowance
open Solver_intf
module Fmt = Format_doc

module Solver_mono (H : Hint) (C : Lattices_mono) = struct
  type ('a, 'd) hint =
    | Apply :
        'd H.Morph.t * ('b, 'a, 'd) C.morph * ('b, 'd) ahint
        -> ('a, 'd) hint
    | Const : 'd H.Const.t -> ('a, 'd) hint
    | Branch : 'd branch * ('a, 'd) ahint * ('a, 'd) ahint -> ('a, 'd) hint
    constraint 'd = _ * _
  [@@ocaml.warning "-62"]

  and ('a, 'd) ahint = 'a * ('a, 'd) hint constraint 'd = _ * _

  type 'a error =
    { left : ('a, left_only) ahint;
      right : ('a, right_only) ahint
    }

  (** Hint used internally by the solver. This can be converted to [ahint] by
      [populate]. *)
  module Comp_hint = struct
    module Morph_hint = struct
      (** [('a, 'b, 'd) t] is a hint for a morphism from ['a] to ['b] with
          allowance ['d] *)
      type ('a, 'b, 'd) t =
        | Base : 'd H.Morph.t * ('a, 'b, 'd) C.morph -> ('a, 'b, 'd) t
        | Compose :
            ('b, 'c, 'l * 'r) t * ('a, 'b, 'l * 'r) t
            -> ('a, 'c, 'l * 'r) t
        | Id : ('a, 'a, 'l * 'r) t
            (** Short-hand for [Base (H.id, C.id)] to save memory *)
        | Adjoint_l :
            'b C.obj * ('a, 'b, 'l2 * allowed) t * H.Pinpoint.t option
            -> ('b, 'a, 'l * disallowed) t
            (** [Adjoint_l (dst, h, pinpoint)] denotes the left adjoint of [h].
                Unless [pinpoint] is supplied, the adjoint inherits its pinpoint
                from its argument. *)
        | Adjoint_r :
            'b C.obj * ('a, 'b, allowed * 'r2) t * H.Pinpoint.t option
            -> ('b, 'a, disallowed * 'r) t
            (** Same as [Adjoint_l], for the right adjoint. *)
        | Join :
            ('a, 'b, 'l * disallowed) t * ('a, 'b, 'l * disallowed) t
            -> ('a, 'b, 'l * disallowed) t
            (** Hint for the pointwise join of the two morphisms *)
        | Meet :
            ('a, 'b, disallowed * 'r) t * ('a, 'b, disallowed * 'r) t
            -> ('a, 'b, disallowed * 'r) t
            (** Hint for the pointwise meet of the two morphisms *)
        constraint 'd = _ * _
      [@@ocaml.warning "-62"]

      (** Composes two hint morphisms [f] and [g]. If [f] is [Id] we return [g]
          and vice-versa. Otherwise we return [Compose (f, g)]. *)
      let compose : type a b c l r.
          (b, c, l * r) t -> (a, b, l * r) t -> (a, c, l * r) t =
       fun m1 m2 ->
        match m1, m2 with Id, m -> m | m, Id -> m | _, _ -> Compose (m1, m2)

      let join h1 h2 = if h1 == h2 then h1 else Join (h1, h2)

      let meet h1 h2 = if h1 == h2 then h1 else Meet (h1, h2)

      include Magic_allow_disallow (struct
        type ('a, 'b, 'd) sided = ('a, 'b, 'd) t constraint 'd = 'l * 'r

        let rec allow_left : type l a b r.
            (a, b, allowed * r) t -> (a, b, l * r) t =
         fun h ->
          match h with
          | Id -> Id
          | Base (morph_hint, morph) ->
            Base (H.Morph.allow_left morph_hint, C.allow_left morph)
          | Compose (a_morph_hint, b_morph_hint) ->
            Compose (allow_left a_morph_hint, allow_left b_morph_hint)
          | Adjoint_l (dst, h, pinpoint) -> Adjoint_l (dst, h, pinpoint)
          | Join (h1, h2) -> Join (allow_left h1, allow_left h2)

        let rec allow_right : type a b l r.
            (a, b, l * allowed) t -> (a, b, l * r) t =
         fun h ->
          match h with
          | Id -> Id
          | Base (morph_hint, morph) ->
            Base (H.Morph.allow_right morph_hint, C.allow_right morph)
          | Compose (a_morph_hint, b_morph_hint) ->
            Compose (allow_right a_morph_hint, allow_right b_morph_hint)
          | Adjoint_r (dst, h, pinpoint) -> Adjoint_r (dst, h, pinpoint)
          | Meet (h1, h2) -> Meet (allow_right h1, allow_right h2)

        let rec disallow_left : type a b l r.
            (a, b, l * r) t -> (a, b, disallowed * r) t =
         fun h ->
          match h with
          | Id -> Id
          | Base (morph_hint, morph) ->
            Base (H.Morph.disallow_left morph_hint, C.disallow_left morph)
          | Compose (a_morph_hint, b_morph_hint) ->
            Compose (disallow_left a_morph_hint, disallow_left b_morph_hint)
          | Adjoint_l (dst, h, pinpoint) -> Adjoint_l (dst, h, pinpoint)
          | Adjoint_r (dst, h, pinpoint) -> Adjoint_r (dst, h, pinpoint)
          | Join (h1, h2) -> Join (disallow_left h1, disallow_left h2)
          | Meet (h1, h2) -> Meet (disallow_left h1, disallow_left h2)

        let rec disallow_right : type a b l r.
            (a, b, l * r) t -> (a, b, l * disallowed) t =
         fun h ->
          match h with
          | Id -> Id
          | Base (morph_hint, morph) ->
            Base (H.Morph.disallow_right morph_hint, C.disallow_right morph)
          | Compose (a_morph_hint, b_morph_hint) ->
            Compose (disallow_right a_morph_hint, disallow_right b_morph_hint)
          | Adjoint_l (dst, h, pinpoint) -> Adjoint_l (dst, h, pinpoint)
          | Adjoint_r (dst, h, pinpoint) -> Adjoint_r (dst, h, pinpoint)
          | Join (h1, h2) -> Join (disallow_right h1, disallow_right h2)
          | Meet (h1, h2) -> Meet (disallow_right h1, disallow_right h2)
      end)

      let left_adjoint : type a b l.
          ?pinpoint:H.Pinpoint.t ->
          b C.obj ->
          (a, b, l * allowed) t ->
          (b, a, allowed * disallowed) t =
       fun ?pinpoint b_obj h ->
        match h with
        | Id -> Id
        | Adjoint_r (_, h, _) -> disallow_right h
        | Base _ | Compose _ | Meet _ -> Adjoint_l (b_obj, h, pinpoint)

      let right_adjoint : type a b r.
          ?pinpoint:H.Pinpoint.t ->
          b C.obj ->
          (a, b, allowed * r) t ->
          (b, a, disallowed * allowed) t =
       fun ?pinpoint b_obj h ->
        match h with
        | Id -> Id
        | Adjoint_l (_, h, _) -> disallow_left h
        | Base _ | Compose _ | Join _ -> Adjoint_r (b_obj, h, pinpoint)

      let rec src : type a b l r. b C.obj -> (a, b, l * r) t -> a C.obj =
       fun dst -> function
        | Id -> dst
        | Base (_, morph) -> C.src dst morph
        | Compose (f, g) -> src (src dst f) g
        | Adjoint_l (dst, _, _) -> dst
        | Adjoint_r (dst, _, _) -> dst
        | Join (h1, _) -> src dst h1
        | Meet (h1, _) -> src dst h1

      let apply_pinpoint pinpoint (ahint, pp) =
        ahint, Option.value pinpoint ~default:pp

      (** [populate obj_a hint cont] expands [hint] into a chain of [Apply]
          nodes, computing the bound at each step. [cont] supplies the initial
          [ahint] and pinpoint at the source of [hint]. We return the resulting
          [ahint] and pinpoint at the destination [obj_a]. *)
      let rec populate : type b a l r.
          a C.obj ->
          (b, a, l * r) t ->
          (b C.obj -> (b, l * r) ahint * H.Pinpoint.t) ->
          (a, l * r) ahint * H.Pinpoint.t =
       fun obj_a hint cont ->
        match hint with
        | Id -> cont obj_a
        | Base (morph_hint, morph) ->
          let obj_b = C.src obj_a morph in
          let ahint, pp = cont obj_b in
          let a = C.apply obj_a morph (fst ahint) in
          (a, Apply (morph_hint, morph, ahint)), pp
        | Compose (h1, h2) ->
          populate obj_a h1 (fun obj_mid -> populate obj_mid h2 cont)
        | Join (h1, h2) ->
          let start = cont (src obj_a h1) in
          let ahint1, pp = populate obj_a h1 (fun _ -> start) in
          let ahint2, _ = populate obj_a h2 (fun _ -> start) in
          ( ( C.join obj_a (fst ahint1) (fst ahint2),
              Branch (Join, ahint1, ahint2) ),
            pp )
        | Meet (h1, h2) ->
          let start = cont (src obj_a h1) in
          let ahint1, pp = populate obj_a h1 (fun _ -> start) in
          let ahint2, _ = populate obj_a h2 (fun _ -> start) in
          ( ( C.meet obj_a (fst ahint1) (fst ahint2),
              Branch (Meet, ahint1, ahint2) ),
            pp )
        | Adjoint_l (dst, h, pinpoint) ->
          populate_adjoint_l obj_a dst h (fun obj ->
              apply_pinpoint pinpoint (cont obj))
        | Adjoint_r (dst, h, pinpoint) ->
          populate_adjoint_r obj_a dst h (fun obj ->
              apply_pinpoint pinpoint (cont obj))

      (** Like [populate], but for the left adjoint of [h]. Taking adjoints
          reverses composition, so for [Compose (f, g)] we apply the left
          adjoint of [f] before that of [g]. *)
      and populate_adjoint_l : type b a l l2.
          a C.obj ->
          b C.obj ->
          (a, b, l * allowed) t ->
          (b C.obj -> (b, l2 * disallowed) ahint * H.Pinpoint.t) ->
          (a, l2 * disallowed) ahint * H.Pinpoint.t =
       fun obj_a dst h cont ->
        match h with
        | Id -> cont obj_a
        | Adjoint_r (_, h, pinpoint) ->
          apply_pinpoint pinpoint
            (populate obj_a (allow_left (disallow_right h)) cont)
        | Base (morph_hint, morph) ->
          let ahint, pp = cont dst in
          let pp, morph_hint = H.Morph.left_adjoint pp morph_hint in
          let morph_hint = H.Morph.allow_left morph_hint in
          let morph = C.allow_left (C.left_adjoint dst morph) in
          let a = C.apply obj_a morph (fst ahint) in
          (a, Apply (morph_hint, morph, ahint)), pp
        | Compose (f, g) ->
          populate_adjoint_l obj_a (src dst f) g (fun obj_mid ->
              populate_adjoint_l obj_mid dst f cont)
        | Meet (h1, h2) ->
          let start = cont dst in
          let ahint1, pp = populate_adjoint_l obj_a dst h1 (fun _ -> start) in
          let ahint2, _ = populate_adjoint_l obj_a dst h2 (fun _ -> start) in
          ( ( C.join obj_a (fst ahint1) (fst ahint2),
              Branch (Join, ahint1, ahint2) ),
            pp )

      (** Like [populate_adjoint_l], but for the right adjoint of [h]. *)
      and populate_adjoint_r : type b a r r2.
          a C.obj ->
          b C.obj ->
          (a, b, allowed * r) t ->
          (b C.obj -> (b, disallowed * r2) ahint * H.Pinpoint.t) ->
          (a, disallowed * r2) ahint * H.Pinpoint.t =
       fun obj_a dst h cont ->
        match h with
        | Id -> cont obj_a
        | Adjoint_l (_, h, pinpoint) ->
          apply_pinpoint pinpoint
            (populate obj_a (allow_right (disallow_left h)) cont)
        | Base (morph_hint, morph) ->
          let ahint, pp = cont dst in
          let pp, morph_hint = H.Morph.right_adjoint pp morph_hint in
          let morph_hint = H.Morph.allow_right morph_hint in
          let morph = C.allow_right (C.right_adjoint dst morph) in
          let a = C.apply obj_a morph (fst ahint) in
          (a, Apply (morph_hint, morph, ahint)), pp
        | Compose (f, g) ->
          populate_adjoint_r obj_a (src dst f) g (fun obj_mid ->
              populate_adjoint_r obj_mid dst f cont)
        | Join (h1, h2) ->
          let start = cont dst in
          let ahint1, pp = populate_adjoint_r obj_a dst h1 (fun _ -> start) in
          let ahint2, _ = populate_adjoint_r obj_a dst h2 (fun _ -> start) in
          ( ( C.meet obj_a (fst ahint1) (fst ahint2),
              Branch (Meet, ahint1, ahint2) ),
            pp )
    end

    type ('a, 'd) t =
      | Apply : ('b, 'a, 'd) Morph_hint.t * ('b, 'd) t -> ('a, 'd) t
      | Const : 'd H.Const.t * 'a -> ('a, 'd) t
      | Branch : 'd branch * ('a, 'd) t * ('a, 'd) t -> ('a, 'd) t
      | Min : ('a, 'l * disallowed) t
          (** Short-hand for [Const (H.Const.min, C.min) to save memory] *)
      | Max : ('a, disallowed * 'r) t
          (** Short-hand for [Const (H.Const.max, C.max) to save memory] *)
      | Unknown : 'a -> ('a, 'l * 'r) t
          (** Short-hand for [Const (H.Const.unknown, a) to save memory] *)
      | Pinpointed : H.Pinpoint.t * ('a, 'l * 'r) t -> ('a, 'l * 'r) t
      constraint 'd = _ * _
    [@@ocaml.warning "-62"]

    include Magic_allow_disallow (struct
      type ('a, _, 'd) sided = ('a, 'd) t constraint 'd = 'l * 'r

      let rec allow_left : type a l r. (a, allowed * r) t -> (a, l * r) t =
        function
        | Apply (f_hint, h) -> Apply (Morph_hint.allow_left f_hint, allow_left h)
        | Const (h, c) -> Const (H.Const.allow_left h, c)
        | Branch (Join, h1, h2) -> Branch (Join, allow_left h1, allow_left h2)
        | Min -> Min
        | Unknown c -> Unknown c
        | Pinpointed (pp, h) -> Pinpointed (pp, allow_left h)

      let rec allow_right : type a l r. (a, l * allowed) t -> (a, l * r) t =
        function
        | Apply (f_hint, h) ->
          Apply (Morph_hint.allow_right f_hint, allow_right h)
        | Const (h, c) -> Const (H.Const.allow_right h, c)
        | Branch (Meet, h1, h2) -> Branch (Meet, allow_right h1, allow_right h2)
        | Max -> Max
        | Unknown c -> Unknown c
        | Pinpointed (pp, h) -> Pinpointed (pp, allow_right h)

      let rec disallow_left : type a l r. (a, l * r) t -> (a, disallowed * r) t
          = function
        | Apply (f_hint, h) ->
          Apply (Morph_hint.disallow_left f_hint, disallow_left h)
        | Const (h, c) -> Const (H.Const.disallow_left h, c)
        | Branch (Join, h1, h2) ->
          Branch (Join, disallow_left h1, disallow_left h2)
        | Branch (Meet, h1, h2) ->
          Branch (Meet, disallow_left h1, disallow_left h2)
        | Min -> Min
        | Max -> Max
        | Unknown c -> Unknown c
        | Pinpointed (pp, h) -> Pinpointed (pp, disallow_left h)

      let rec disallow_right : type a l r. (a, l * r) t -> (a, l * disallowed) t
          = function
        | Apply (f_hint, h) ->
          Apply (Morph_hint.disallow_right f_hint, disallow_right h)
        | Const (h, c) -> Const (H.Const.disallow_right h, c)
        | Branch (Join, h1, h2) ->
          Branch (Join, disallow_right h1, disallow_right h2)
        | Branch (Meet, h1, h2) ->
          Branch (Meet, disallow_right h1, disallow_right h2)
        | Min -> Min
        | Max -> Max
        | Unknown c -> Unknown c
        | Pinpointed (pp, h) -> Pinpointed (pp, disallow_right h)
    end)

    (** This is for removing compositions. This function doesn't contain any
        [assert false] as it is just for a straightforward transformation *)
    let rec populate : type a l r.
        a C.obj -> (a, l * r) t -> (a, l * r) ahint * H.Pinpoint.t =
     fun obj_a -> function
      | Min -> (C.min obj_a, Const H.Const.min), H.Pinpoint.unknown
      | Max -> (C.max obj_a, Const H.Const.max), H.Pinpoint.unknown
      | Unknown c -> (c, Const H.Const.unknown), H.Pinpoint.unknown
      | Const (const_hint, const) ->
        (const, Const const_hint), H.Pinpoint.unknown
      | Pinpointed (pp, hint) -> fst (populate obj_a hint), pp
      | Apply (morph_hint, hint) ->
        Morph_hint.populate obj_a morph_hint (fun src -> populate src hint)
      | Branch (b, hint1, hint2) -> (
        let ahint1, _ = populate obj_a hint1 in
        let ahint2, _ = populate obj_a hint2 in
        match b with
        | Join ->
          let a = C.join obj_a (fst ahint1) (fst ahint2) in
          (a, Branch (Join, ahint1, ahint2)), H.Pinpoint.unknown
        | Meet ->
          let a = C.meet obj_a (fst ahint1) (fst ahint2) in
          (a, Branch (Meet, ahint1, ahint2)), H.Pinpoint.unknown)
  end

  (* Arrows [f v] keyed by the id of [v]. A map holds at most one arrow per
     variable: adding an arrow on a variable that already has one combines the
     two morphisms with their pointwise join or meet, see [add_morphvar]. *)
  module VarMap = Map.Make (Int)

  (** Map the function to the list, and returns the first [Error] found; Returns
      [Ok ()] if no error. *)
  let find_error (f : 'x -> ('a, 'b) Result.t) (t : 'x VarMap.t) :
      ('a, 'b) Result.t =
    let r = ref (Ok ()) in
    let _ =
      VarMap.for_all
        (fun _ x ->
          match f x with
          | Ok () -> true
          | Error _ as e ->
            r := e;
            false)
        t
    in
    !r

  let var_map_to_list t = VarMap.fold (fun _ a xs -> a :: xs) t []

  type 'a var =
    { mutable level : int;
          (** The level of the variable. This has the same meaning as the level
              field of a [type_expr]. *)
      mutable vlower : 'a lmorphvar VarMap.t;
          (** A list of variables directly under the current variable. Each is a
              pair [f] [v], and we have [f v <= u] where [u] is the current
              variable. *)
      mutable vupper : 'a rmorphvar VarMap.t;
          (** A list of variables directly above the current variable. Each is a
              pair [f] [v], and we have [u <= f v] where [u] is the current
              variable. *)
      mutable lower : 'a;
          (** The *conservative* lower bound of the variable. Why conservative:
              if a user calls [submode c u] where [c] is some constant and [u]
              some variable, we can modify [u.lower] of course. Idealy we should
              also modify all [v.lower] where [v] is variable above [u].
              However, variables at a higher [level] are not reachable from [u].
              Therefore, the [lower] of higher variables are not updated
              immediately, hence conservative. Those [lower] of higher variables
              can be made precise later on demand, see [zap_to_floor_var_aux].
          *)
      mutable lower_hint : ('a, left_only) Comp_hint.t;
          (** Hints for [lower] *)
      mutable upper : 'a;
          (** The conservative upper bound of the variable. See [lower] to
              understand why the bound is conservative *)
      mutable upper_hint : ('a, right_only) Comp_hint.t;
          (** Hints for [upper] *)
      (* To summarize, INVARIANT:
         - For any variable [v], we have [v.lower <= v.upper].
         - Variables that have been fully constrained will have
         [v.lower = v.upper]. Note that adding a boolean field indicating that
         won't help much.
         - For any [v] and [f u \in v.vlower], [u.level <= v.level]
         - For any [v] and [f u \in v.vupper], [u.level < v.level]
         - For any [v] and [f u \in v.vlower], we have [f u.upper <= v.upper],
           but not necessarily [f u.lower <= v.lower].
         - For any [v] and [f u \in v.vupper], we have [v.lower <= f u.lower],
           but not necessarily [v.upper <= f u.upper].
         - for all [f u \in v.vlower] and [g w \in v.vupper] we
           have either [g'f \in w.vlower] or [f'g \in u.vupper]. *)
      id : int;  (** For identification/printing *)
      mutable subst : 'a var option;
          (** Similar to Tsubst in a type, the [subst] field holds an optional
              copy used during instantiation *)
      mutable gencopy : 'a var option
          (** Calls to [generalize_structure] creates additional copies to make
              sure the bounds of a generalize structure is rigid: [gencopy]
              caches such copies *)
    }

  and 'b lmorphvar = ('b, left_only) morphvar

  and 'b rmorphvar = ('b, right_only) morphvar

  and ('b, 'd) morphvar =
    | Amorphvar :
        'a var * ('a, 'b, 'd) C.morph * ('a, 'b, 'd) Comp_hint.Morph_hint.t
        -> ('b, 'd) morphvar
    constraint 'd = _ * _
  [@@ocaml.warning "-62"]

  type anyvar = Var : 'a var -> anyvar [@@unboxed]

  let get_key (Amorphvar (v, _, _)) = v.id

  module VarSet = Set.Make (Int)

  (** Joins two arrows [f v] and [g v] on the same variable into [(f join g) v].
  *)
  let join_morphvar : type a.
      a C.obj ->
      (a, left_only) morphvar ->
      (a, left_only) morphvar ->
      (a, left_only) morphvar =
   fun dst (Amorphvar (v, f, f_hint)) (Amorphvar (_, g, g_hint)) ->
    match C.equal_obj (C.src dst f) (C.src dst g) with
    | Misc.Is_eq ->
      Amorphvar
        (v, C.join_morph dst f g, Comp_hint.Morph_hint.join f_hint g_hint)
    | Misc.Is_not_eq ->
      Misc.fatal_error "Solver.join_morphvar: inconsistent source objects"

  (** Meets two arrows [f v] and [g v] on the same variable into [(f meet g) v].
  *)
  let meet_morphvar : type a.
      a C.obj ->
      (a, right_only) morphvar ->
      (a, right_only) morphvar ->
      (a, right_only) morphvar =
   fun dst (Amorphvar (v, f, f_hint)) (Amorphvar (_, g, g_hint)) ->
    match C.equal_obj (C.src dst f) (C.src dst g) with
    | Misc.Is_eq ->
      Amorphvar
        (v, C.meet_morph dst f g, Comp_hint.Morph_hint.meet f_hint g_hint)
    | Misc.Is_not_eq ->
      Misc.fatal_error "Solver.meet_morphvar: inconsistent source objects"

  (** Records the arrow [x] in [xs], combining it with [merge] ([join_morphvar]
      or [meet_morphvar]) with the arrow already on the same variable, if any.
  *)
  let add_morphvar merge dst x xs =
    VarMap.update (get_key x)
      (function None -> Some x | Some y -> Some (merge dst y x))
      xs

  (** Whether the arrow [x] is implied by the arrow in [xs] on the same
      variable: combining the two with [merge] gives back the recorded one. *)
  let morphvar_implied merge dst x xs =
    match VarMap.find_opt (get_key x) xs with
    | None -> false
    | Some (Amorphvar (_, g, _) as y) -> (
      let (Amorphvar (_, fg, _)) = merge dst y x in
      match C.equal_morph dst fg g with
      | Misc.Is_eq -> true
      | Misc.Is_not_eq -> false)

  let union_morphvars merge dst t0 t1 =
    VarMap.union (fun _ a b -> Some (merge dst a b)) t0 t1

  type change =
    | Cupper : 'a var * 'a * ('a, right_only) Comp_hint.t -> change
    | Clower : 'a var * 'a * ('a, left_only) Comp_hint.t -> change
    | Cvlower : 'a var * 'a lmorphvar VarMap.t -> change
    | Cvupper : 'a var * 'a rmorphvar VarMap.t -> change
    | Clevel : 'a var * int -> change
    | Cgencopy : 'a var * 'a var option -> change

  type changes = change list

  let undo_change = function
    | Cupper (v, upper, upper_hint) ->
      v.upper <- upper;
      v.upper_hint <- upper_hint
    | Clower (v, lower, lower_hint) ->
      v.lower <- lower;
      v.lower_hint <- lower_hint
    | Cvlower (v, vlower) -> v.vlower <- vlower
    | Cvupper (v, vupper) -> v.vupper <- vupper
    | Clevel (v, level) -> v.level <- level
    | Cgencopy (v, copy) -> v.gencopy <- copy

  let empty_changes = []

  let undo_changes l = List.iter undo_change l

  (** [append_changes l0 l1] returns a log that's equivalent to [l0] followed by
      [l1]. *)
  let append_changes l0 l1 = l1 @ l0

  type copy_change =
    | Coptcopy : 'a C.obj * int * 'a var * 'a var option -> copy_change

  type copy_scope = { mutable saved_copies : copy_change list }

  type ('a, 'd) mode =
    | Amode :
        'a * ('a, 'l * _) Comp_hint.t * ('a, _ * 'r) Comp_hint.t
        -> ('a, 'l * 'r) mode
    | Amodevar : ('a, 'd) morphvar -> ('a, 'd) mode
    | Amodejoin :
        'a
        * ('a, 'l * disallowed) Comp_hint.t
        * ('a, 'l * disallowed) morphvar VarMap.t
        -> ('a, 'l * disallowed) mode
        (** [Amodejoin a c [mv0, mv1, ..]] represents
            [a join mv0 join mv1 join ..] with the hint [c] for [a] (the
            morphvars have their own hints). *)
    | Amodemeet :
        'a
        * ('a, disallowed * 'r) Comp_hint.t
        * ('a, disallowed * 'r) morphvar VarMap.t
        -> ('a, disallowed * 'r) mode
        (** [Amodemeet a c [mv0, mv1, ..]] represents
            [a meet mv0 meet mv1 meet ..] with the hint [c] for [a] (the
            morphvars have their own hints). *)
    constraint 'd = _ * _
  [@@ocaml.warning "-62"]

  (** Levels *)
  let generic_level = Ident.highest_scope

  let rigid_level = generic_level - 1

  let rec effective_level v =
    match v.gencopy with
    | Some copy when copy.level <= v.level -> effective_level copy
    | Some _ | None -> v.level

  let fatal_if_rigid mutation v =
    if v.level = rigid_level
    then
      Misc.fatal_errorf "Solver: attempted to %s rigid mode variable %x"
        mutation v.id

  (** Prints a mode variable, including the set of variables related to it
      (recursively). To handle cycles, [traversed] is the set of variables that
      we have already printed and will be skipped. An example of cycle:

      Consider a lattice A containing three elements 0, 1, and 2 with the linear
      lattice structure: 0 < 1 < 2. Furthermore, we define a morphism
      {v
      f : A -> A
      f 0 = 0
      f 1 = 2
      f 2 = 2
      v}

      Note that f has a left adjoint, which allows us to write f on the LHS of
      submode. Say we create a unconstrained variable [x], and invoke submode:
      [f x <= x] this would result in adding (f, x) into the [vlower] of [x].
      That is, there will be a self-loop on [x]. *)
  let rec print_var : type a. ?traversed:VarSet.t -> a C.obj -> _ -> a var -> _
      =
   fun ?traversed obj ppf v ->
    Fmt.fprintf ppf "modevar#%x<%x>[%a .. %a]" v.id v.level (C.print obj)
      v.lower (C.print obj) v.upper;
    match traversed with
    | None -> ()
    | Some traversed ->
      if VarSet.mem v.id traversed
      then ()
      else if (not (VarMap.is_empty v.vlower)) || not (VarMap.is_empty v.vupper)
      then begin
        let traversed = VarSet.add v.id traversed in
        Fmt.fprintf ppf "{%a--%a}"
          (Fmt.pp_print_list (print_morphvar ~traversed obj))
          (var_map_to_list v.vlower)
          (Fmt.pp_print_list (print_morphvar ~traversed obj))
          (var_map_to_list v.vupper)
      end

  and print_morphvar : type a l r.
      ?traversed:VarSet.t -> a C.obj -> _ -> (a, l * r) morphvar -> _ =
   fun ?traversed dst ppf (Amorphvar (v, f, _)) ->
    let src = C.src dst f in
    Fmt.fprintf ppf "%a(%a)" (C.print_morph dst) f (print_var ?traversed src) v

  let print_raw : type a l r.
      ?verbose:bool -> a C.obj -> Fmt.formatter -> (a, l * r) mode -> unit =
   fun ?(verbose = false) (obj : a C.obj) ppf m ->
    let traversed = if verbose then Some VarSet.empty else None in
    match m with
    | Amode (a, _, _) -> C.print obj ppf a
    | Amodevar mv -> print_morphvar ?traversed obj ppf mv
    | Amodejoin (a, _, mvs) ->
      Fmt.fprintf ppf "join(%a,%a)" (C.print obj) a
        (Fmt.pp_print_list
           ~pp_sep:(fun ppf () -> Fmt.fprintf ppf ",")
           (print_morphvar ?traversed obj))
        (var_map_to_list mvs)
    | Amodemeet (a, _, mvs) ->
      Fmt.fprintf ppf "meet(%a,%a)" (C.print obj) a
        (Fmt.pp_print_list
           ~pp_sep:(fun ppf () -> Fmt.fprintf ppf ",")
           (print_morphvar ?traversed obj))
        (var_map_to_list mvs)

  module Morphvar = Magic_allow_disallow (struct
    type ('a, _, 'd) sided = ('a, 'd) morphvar constraint 'd = 'l * 'r

    let allow_left : type a l r.
        (a, allowed * r) morphvar -> (a, l * r) morphvar = function
      | Amorphvar (v, m, h) ->
        Amorphvar (v, C.allow_left m, Comp_hint.Morph_hint.allow_left h)

    let allow_right : type a l r.
        (a, l * allowed) morphvar -> (a, l * r) morphvar = function
      | Amorphvar (v, m, h) ->
        Amorphvar (v, C.allow_right m, Comp_hint.Morph_hint.allow_right h)

    let disallow_left : type a l r.
        (a, l * r) morphvar -> (a, disallowed * r) morphvar = function
      | Amorphvar (v, m, h) ->
        Amorphvar (v, C.disallow_left m, Comp_hint.Morph_hint.disallow_left h)

    let disallow_right : type a l r.
        (a, l * r) morphvar -> (a, l * disallowed) morphvar = function
      | Amorphvar (v, m, h) ->
        Amorphvar (v, C.disallow_right m, Comp_hint.Morph_hint.disallow_right h)
  end)

  include Magic_allow_disallow (struct
    type ('a, _, 'd) sided = ('a, 'd) mode constraint 'd = 'l * 'r

    let allow_left : type a l r. (a, allowed * r) mode -> (a, l * r) mode =
      function
      | Amode (c, h_lower, h_upper) ->
        Amode (c, Comp_hint.allow_left h_lower, h_upper)
      | Amodevar mv -> Amodevar (Morphvar.allow_left mv)
      | Amodejoin (c, h, mvs) ->
        Amodejoin (c, Comp_hint.allow_left h, VarMap.map Morphvar.allow_left mvs)

    let allow_right : type a l r. (a, l * allowed) mode -> (a, l * r) mode =
      function
      | Amode (c, h_lower, h_upper) ->
        Amode (c, h_lower, Comp_hint.allow_right h_upper)
      | Amodevar mv -> Amodevar (Morphvar.allow_right mv)
      | Amodemeet (c, h, mvs) ->
        Amodemeet
          (c, Comp_hint.allow_right h, VarMap.map Morphvar.allow_right mvs)

    let disallow_left : type a l r. (a, l * r) mode -> (a, disallowed * r) mode
        = function
      | Amode (c, h_lower, h_upper) ->
        Amode (c, Comp_hint.disallow_left h_lower, h_upper)
      | Amodevar mv -> Amodevar (Morphvar.disallow_left mv)
      | Amodejoin (c, h, mvs) ->
        Amodejoin
          (c, Comp_hint.disallow_left h, VarMap.map Morphvar.disallow_left mvs)
      | Amodemeet (c, h, mvs) ->
        Amodemeet (c, h, VarMap.map Morphvar.disallow_left mvs)

    let disallow_right : type a l r. (a, l * r) mode -> (a, l * disallowed) mode
        = function
      | Amode (c, h_lower, h_upper) ->
        Amode (c, h_lower, Comp_hint.disallow_right h_upper)
      | Amodevar mv -> Amodevar (Morphvar.disallow_right mv)
      | Amodejoin (c, h, mvs) ->
        Amodejoin (c, h, VarMap.map Morphvar.disallow_right mvs)
      | Amodemeet (c, h, mvs) ->
        Amodemeet
          (c, Comp_hint.disallow_right h, VarMap.map Morphvar.disallow_right mvs)
  end)

  let mlower dst (Amorphvar (var, morph, _hint)) = C.apply dst morph var.lower

  let mlower_hint (Amorphvar (var, _morph, hint)) : _ Comp_hint.t =
    Apply
      ( Comp_hint.Morph_hint.disallow_right hint,
        Comp_hint.disallow_right var.lower_hint )

  let mupper dst (Amorphvar (var, morph, _hint)) = C.apply dst morph var.upper

  let mupper_hint (Amorphvar (var, _morph, hint)) : _ Comp_hint.t =
    Apply
      ( Comp_hint.Morph_hint.disallow_left hint,
        Comp_hint.disallow_left var.upper_hint )

  let min (type a) (obj : a C.obj) =
    let c = C.min obj in
    Amode (c, Min, Unknown c)

  let max (type a) (obj : a C.obj) =
    let c = C.max obj in
    Amode (c, Unknown c, Max)

  let of_const _obj ?hint a =
    let hint : _ Comp_hint.t =
      match hint with None -> Unknown a | Some h -> Const (h, a)
    in
    Amode (a, hint, hint)

  let check_level_morphvar : type a l r. (a, l * r) morphvar -> int -> bool =
   fun (Amorphvar (v, _, _)) i -> v.level = i

  let check_const_or_level_0 : type a l r. (a, l * r) mode -> bool =
   fun m ->
    match m with
    | Amode _ -> true
    | Amodevar mv -> check_level_morphvar mv 0
    | Amodemeet (_, _, mvs) ->
      VarMap.for_all (fun _ mv -> check_level_morphvar mv 0) mvs
    | Amodejoin (_, _, mvs) ->
      VarMap.for_all (fun _ mv -> check_level_morphvar mv 0) mvs

  let check_generic_morphvar : type a l r. (a, l * r) morphvar -> bool =
   fun (Amorphvar (v, _, _)) -> effective_level v = generic_level

  let check_generic : type a l r. (a, l * r) mode -> bool =
   fun m ->
    match m with
    | Amode _ -> false
    | Amodevar mv -> check_generic_morphvar mv
    | Amodemeet (_, _, mvs) ->
      VarMap.exists (fun _ mv -> check_generic_morphvar mv) mvs
    | Amodejoin (_, _, mvs) ->
      VarMap.exists (fun _ mv -> check_generic_morphvar mv) mvs

  type var_iterator =
    { iter : 'a. 'a C.obj -> ('a, allowed * allowed) mode -> unit }
  [@@unboxed]

  let mode_iter : type a l r. a C.obj -> (a, l * r) mode -> var_iterator -> unit
      =
   fun dst m { iter } ->
    let iter_morphvar : type l' r'. (a, l' * r') morphvar -> unit =
     fun (Amorphvar (v, f, _f_hint)) ->
      let src = C.src dst f in
      iter src (Amodevar (Amorphvar (v, C.id, Id)))
    in
    match m with
    | Amode _ -> ()
    | Amodevar mv -> iter_morphvar mv
    | Amodejoin (_, _, mvs) -> VarMap.iter (fun _ mv -> iter_morphvar mv) mvs
    | Amodemeet (_, _, mvs) -> VarMap.iter (fun _ mv -> iter_morphvar mv) mvs

  type 'b packed_morph =
    | Packed_morph : ('a, 'b, 'd) C.morph -> 'b packed_morph

  let rec iter_covariant_morphvar : type a r.
      visited:(int, unit) Hashtbl.t ->
      a C.obj ->
      (id:int ->
      level:int ->
      morph:a packed_morph ->
      (a, allowed * disallowed) mode ->
      unit) ->
      (a, allowed * r) morphvar ->
      unit =
   fun ~visited dst iter (Amorphvar (v, f, f_hint)) ->
    if Hashtbl.mem visited v.id
    then ()
    else begin
      Hashtbl.add visited v.id ();
      VarMap.iter
        (fun _ (Amorphvar (u, g, g_hint)) ->
          let fg = C.compose dst (C.disallow_right f) g in
          let fg_hint =
            Comp_hint.Morph_hint.compose
              (Comp_hint.Morph_hint.disallow_right f_hint)
              g_hint
          in
          let mu = Amorphvar (u, fg, fg_hint) in
          iter ~id:u.id ~level:(effective_level u) ~morph:(Packed_morph fg)
            (Amodevar mu);
          iter_covariant_morphvar ~visited dst iter mu)
        v.vlower
    end

  let iter_covariant : type a r.
      a C.obj ->
      (a, allowed * r) mode ->
      (id:int ->
      level:int ->
      morph:a packed_morph ->
      (a, allowed * disallowed) mode ->
      unit) ->
      unit =
   fun dst m iter ->
    match m with
    | Amode _ -> ()
    | Amodevar mv ->
      let visited = Hashtbl.create 17 in
      iter_covariant_morphvar ~visited dst iter mv
    | Amodejoin (_, _, mvs) ->
      let visited = Hashtbl.create 17 in
      VarMap.iter (fun _ mv -> iter_covariant_morphvar ~visited dst iter mv) mvs

  let rec iter_contravariant_morphvar : type a l.
      visited:(int, unit) Hashtbl.t ->
      a C.obj ->
      (id:int ->
      level:int ->
      morph:a packed_morph ->
      (a, disallowed * allowed) mode ->
      unit) ->
      (a, l * allowed) morphvar ->
      unit =
   fun ~visited dst iter (Amorphvar (v, f, f_hint)) ->
    if Hashtbl.mem visited v.id
    then ()
    else begin
      Hashtbl.add visited v.id ();
      VarMap.iter
        (fun _ (Amorphvar (u, g, g_hint)) ->
          let fg = C.compose dst (C.disallow_left f) g in
          let fg_hint =
            Comp_hint.Morph_hint.compose
              (Comp_hint.Morph_hint.disallow_left f_hint)
              g_hint
          in
          let mu = Amorphvar (u, fg, fg_hint) in
          iter ~id:u.id ~level:(effective_level u) ~morph:(Packed_morph fg)
            (Amodevar mu);
          iter_contravariant_morphvar ~visited dst iter mu)
        v.vupper
    end

  let iter_contravariant : type a l.
      a C.obj ->
      (a, l * allowed) mode ->
      (id:int ->
      level:int ->
      morph:a packed_morph ->
      (a, disallowed * allowed) mode ->
      unit) ->
      unit =
   fun dst m iter ->
    match m with
    | Amode _ -> ()
    | Amodevar mv ->
      let visited = Hashtbl.create 17 in
      iter_contravariant_morphvar ~visited dst iter mv
    | Amodemeet (_, _, mvs) ->
      let visited = Hashtbl.create 17 in
      VarMap.iter
        (fun _ mv -> iter_contravariant_morphvar ~visited dst iter mv)
        mvs

  let apply_morphvar dst morph morph_hint (Amorphvar (var, morph', morph'_hint))
      =
    Amorphvar
      ( var,
        C.compose dst morph morph',
        Comp_hint.Morph_hint.compose morph_hint morph'_hint )

  let apply : type a b l r.
      b C.obj ->
      ?hint:(l * r) H.Morph.t ->
      (a, b, l * r) C.morph ->
      (a, l * r) mode ->
      (b, l * r) mode =
   fun dst ?(hint = H.Morph.unknown) morph m ->
    let hint = Comp_hint.Morph_hint.Base (hint, morph) in
    match m with
    | Amode (a, a_hint_lower, a_hint_upper) ->
      Amode
        ( C.apply dst morph a,
          Apply
            ( Comp_hint.Morph_hint.disallow_right hint,
              Comp_hint.disallow_right a_hint_lower ),
          Apply
            ( Comp_hint.Morph_hint.disallow_left hint,
              Comp_hint.disallow_left a_hint_upper ) )
    | Amodevar mv -> Amodevar (apply_morphvar dst morph hint mv)
    | Amodejoin (a, a_hint, vs) ->
      let hint = Comp_hint.Morph_hint.disallow_right hint in
      let vs =
        VarMap.fold
          (fun _ mv acc ->
            let mv = apply_morphvar dst morph hint mv in
            VarMap.add (get_key mv) mv acc)
          vs VarMap.empty
      in
      Amodejoin (C.apply dst morph a, Apply (hint, a_hint), vs)
    | Amodemeet (a, a_hint, vs) ->
      let hint = Comp_hint.Morph_hint.disallow_left hint in
      let vs =
        VarMap.fold
          (fun _ mv acc ->
            let mv = apply_morphvar dst morph hint mv in
            VarMap.add (get_key mv) mv acc)
          vs VarMap.empty
      in
      Amodemeet (C.apply dst morph a, Apply (hint, a_hint), vs)

  let hint_biased_join obj a a_hint b b_hint =
    (* A version of [hint_join] that assumes that a <= b is false,
       so won't perform this check. *)
    if C.le obj b a then a_hint else Comp_hint.Branch (Join, a_hint, b_hint)

  let hint_join obj a a_hint b b_hint =
    (* This just provides a minor optimization to avoid having unnecessarily-nested Branch hints.
       When a join, [join a b], is performed, the hint we use for the result should be a [Branch]
       if both arguments are relevant, but if we have that [a <= b] in the lattice structure then
       we don't really need to consider the hint for [a], and vice versa for [b]'s hint. *)
    if C.le obj a b then b_hint else hint_biased_join obj a a_hint b b_hint

  let hint_biased_meet obj a a_hint b b_hint =
    (* A version of [hint_meet] that assumes that a <= b is false,
       so won't perform this check. *)
    if C.le obj b a then b_hint else Comp_hint.Branch (Meet, a_hint, b_hint)

  let hint_meet obj a a_hint b b_hint =
    (* Comments for [hint_join] apply here similarly but the other way round
       (since this is for meet, not join) *)
    if C.le obj a b then a_hint else hint_biased_meet obj a a_hint b b_hint

  (** Calling [update_lower ~log obj v a a_hint] assumes that
      [not (a <= v.lower)]. Arguments are not checked and used directly. They
      must satisfy the INVARIANT listed above. *)
  let update_lower (type a) ~allow_rigid ~log (obj : a C.obj) v a a_hint =
    if not allow_rigid then fatal_if_rigid "update the lower bound of" v;
    (match log with
    | None -> ()
    | Some log -> log := Clower (v, v.lower, v.lower_hint) :: !log);
    v.lower <- C.join obj v.lower a;
    v.lower_hint <- hint_biased_join obj a a_hint v.lower v.lower_hint

  (** Calling [update_upper ~log obj v a a_hint] assumes that
      [not (v.upper <= a)]. Arguments are not checked and used directly. They
      must satisfy the INVARIANT listed above. *)
  let update_upper (type a) ~allow_rigid ~log (obj : a C.obj) v a a_hint =
    if not allow_rigid then fatal_if_rigid "update the upper bound of" v;
    (match log with
    | None -> ()
    | Some log -> log := Cupper (v, v.upper, v.upper_hint) :: !log);
    v.upper <- C.meet obj v.upper a;
    v.upper_hint <- hint_biased_meet obj v.upper v.upper_hint a a_hint

  (** Arguments are not checked and used directly. They must satisfy the
      INVARIANT listed above. *)
  let set_vlower ~allow_rigid ~log v vlower =
    if not allow_rigid
    then fatal_if_rigid "update lower variable constraints of" v;
    (match log with
    | None -> ()
    | Some log -> log := Cvlower (v, v.vlower) :: !log);
    v.vlower <- vlower

  (** Arguments are not checked and used directly. They must satisfy the
      INVARIANT listed above. *)
  let set_vupper ~allow_rigid ~log v vupper =
    if not allow_rigid
    then fatal_if_rigid "update upper variable constraints of" v;
    (match log with
    | None -> ()
    | Some log -> log := Cvupper (v, v.vupper) :: !log);
    v.vupper <- vupper

  (** Function used internally by copy, where [changes] maintains the cleanup
      once the copy is done. Unlike other setters, the [changes] is here
      mandatory *)
  let set_optcopy ~changes obj ~target_level v copy =
    changes.saved_copies
      <- Coptcopy (obj, target_level, v, v.subst) :: changes.saved_copies;
    v.subst <- copy

  (** Function used internally by generalize_structure to cache newly created
      copies *)
  let set_gencopy ~log v copy =
    fatal_if_rigid "update generic copy cache of" v;
    (match log with
    | None -> ()
    | Some log -> log := Cgencopy (v, v.gencopy) :: !log);
    v.gencopy <- copy

  (** When called, graph must be fixed so maintain INVARIANT *)
  let set_level ~allow_rigid ~log v level =
    if not allow_rigid then fatal_if_rigid "update the level of" v;
    (match log with
    | None -> ()
    | Some log -> log := Clevel (v, v.level) :: !log);
    v.level <- level

  (** Returns the lower bound of [v] implied by the constraint graph: the join
      of [v.lower] and the lower bounds of all variables reachable through
      [vlower] edges. The traversal stops as soon as the accumulated bound is
      above [stop]. *)
  let floor_reachable_morphvar : type b l r.
      b C.obj -> stop:b -> (b, l * r) morphvar -> b =
   fun dst ~stop (Amorphvar (v, m, _)) ->
    let src = C.src dst m in
    let rec search (Amorphvar (u, f, f_hint) as mv) ((lower, mvs) as acc) =
      if C.le dst stop (C.apply dst m lower)
      then acc
      else if morphvar_implied join_morphvar src mv mvs
      then acc
      else
        let lower = C.join src lower (mlower src mv) in
        let mvs = add_morphvar join_morphvar src mv mvs in
        VarMap.fold
          (fun _ (Amorphvar (w, g, g_hint)) acc ->
            let fg = C.compose src f g in
            let fg_hint = Comp_hint.Morph_hint.compose f_hint g_hint in
            search (Amorphvar (w, fg, fg_hint)) acc)
          u.vlower (lower, mvs)
    in
    let lower, _ =
      VarMap.fold
        (fun _ mv acc -> search mv acc)
        v.vlower (v.lower, VarMap.empty)
    in
    C.apply dst m lower

  let rigid_submode_cv : type a.
      a C.obj -> a -> a var -> (unit, a * (a, right_only) Comp_hint.t) Result.t
      =
   fun obj a v ->
    let lower =
      floor_reachable_morphvar obj ~stop:a
        (Amorphvar (v, C.id, Comp_hint.Morph_hint.Id))
    in
    if C.le obj a lower then Ok () else Error (lower, Comp_hint.Unknown lower)

  (** Returns the upper bound of [v] implied by the constraint graph: the meet
      of [v.upper] and the upper bounds of all variables reachable through
      [vupper] edges. The traversal stops as soon as the accumulated bound is
      below [stop]. *)
  let ceil_reachable_morphvar : type b l r.
      b C.obj -> stop:b -> (b, l * r) morphvar -> b =
   fun dst ~stop (Amorphvar (v, m, _)) ->
    let src = C.src dst m in
    let rec search (Amorphvar (u, f, f_hint) as mv) ((upper, mvs) as acc) =
      if C.le dst (C.apply dst m upper) stop
      then acc
      else if morphvar_implied meet_morphvar src mv mvs
      then acc
      else
        let upper = C.meet src upper (mupper src mv) in
        let mvs = add_morphvar meet_morphvar src mv mvs in
        VarMap.fold
          (fun _ (Amorphvar (w, g, g_hint)) acc ->
            let fg = C.compose src f g in
            let fg_hint = Comp_hint.Morph_hint.compose f_hint g_hint in
            search (Amorphvar (w, fg, fg_hint)) acc)
          u.vupper (upper, mvs)
    in
    let upper, _ =
      VarMap.fold
        (fun _ mv acc -> search mv acc)
        v.vupper (v.upper, VarMap.empty)
    in
    C.apply dst m upper

  let rigid_submode_vc : type a.
      a C.obj -> a var -> a -> (unit, a * (a, left_only) Comp_hint.t) Result.t =
   fun obj v a ->
    let upper =
      ceil_reachable_morphvar obj ~stop:a
        (Amorphvar (v, C.id, Comp_hint.Morph_hint.Id))
    in
    if C.le obj upper a then Ok () else Error (upper, Comp_hint.Unknown upper)

  (** Returns [Ok ()] if success; [Error x] if failed, and [x] is the next best
      (read: strictly lower) guess to replace the constant argument that MIGHT
      succeed. *)
  let rec submode_cv : type a.
      allow_rigid:bool ->
      log:_ ->
      a C.obj ->
      a ->
      (a, left_only) Comp_hint.t ->
      a var ->
      (unit, a * (a, right_only) Comp_hint.t) Result.t =
   fun (type a) ~allow_rigid ~log (obj : a C.obj) a' a'_hint v ->
    if C.le obj a' v.lower
    then Ok ()
    else if not (C.le obj a' v.upper)
    then Error (v.upper, v.upper_hint)
    else if (not allow_rigid) && v.level = rigid_level
    then rigid_submode_cv obj a' v
    else (
      update_lower ~allow_rigid ~log obj v a' a'_hint;
      let r =
        v.vupper
        |> find_error (fun mu ->
            let r = submode_cmv ~allow_rigid ~log obj a' a'_hint mu in
            (if Result.is_ok r
             then
               (* Optimization: update [v.upper] based on [mupper u].*)
               let mu_upper = mupper obj mu in
               if not (C.le obj v.upper mu_upper)
               then
                 update_upper ~allow_rigid ~log obj v mu_upper (mupper_hint mu));
            r)
      in
      r)

  and submode_cmv : type a l.
      allow_rigid:bool ->
      log:_ ->
      a C.obj ->
      a ->
      (a, left_only) Comp_hint.t ->
      (a, l * allowed) morphvar ->
      (unit, a * (a, right_only) Comp_hint.t) Result.t =
   fun ~allow_rigid ~log obj a a_hint (Amorphvar (v, f, f_hint) as mv) ->
    (* Fast failure path *)
    let mlower = mlower obj mv in
    let mupper = mupper obj mv in
    let mupper_hint = mupper_hint mv in
    if C.le obj a mlower
    then Ok ()
    else if not (C.le obj a mupper)
    then Error (mupper, mupper_hint)
    else
      (* Asking [a <= f v] is equivalent to asking [f' a <= v]. *)
      let f' = C.left_adjoint obj f in
      let src = C.src obj f in
      let f'_hint = Comp_hint.Morph_hint.left_adjoint obj f_hint in
      let a' = C.apply src f' a in
      let a'_hint = Comp_hint.Apply (f'_hint, a_hint) in
      match submode_cv ~allow_rigid ~log src a' a'_hint v with
      | Ok () -> Ok ()
      | Error (e, e_hint) ->
        Error
          ( C.apply obj f e,
            Comp_hint.Apply (Comp_hint.Morph_hint.disallow_left f_hint, e_hint)
          )

  (** Returns [Ok ()] if success; [Error x] if failed, and [x] is the next best
      (read: strictly higher) guess to replace the constant argument that MIGHT
      succeed. *)
  let rec submode_vc : type a.
      allow_rigid:bool ->
      log:_ ->
      a C.obj ->
      a var ->
      a ->
      (a, right_only) Comp_hint.t ->
      (unit, a * (a, left_only) Comp_hint.t) Result.t =
   fun (type a) ~allow_rigid ~log (obj : a C.obj) v a' a'_hint ->
    if C.le obj v.upper a'
    then Ok ()
    else if not (C.le obj v.lower a')
    then Error (v.lower, v.lower_hint)
    else if (not allow_rigid) && v.level = rigid_level
    then rigid_submode_vc obj v a'
    else (
      update_upper ~allow_rigid ~log obj v a' a'_hint;
      let r =
        v.vlower
        |> find_error (fun mu ->
            let r = submode_mvc ~allow_rigid ~log obj mu a' a'_hint in
            (if Result.is_ok r
             then
               (* Optimization: update [v.lower] based on [mlower u].*)
               let mu_lower = mlower obj mu in
               let mu_lower_hint = mlower_hint mu in
               if not (C.le obj mu_lower v.lower)
               then update_lower ~allow_rigid ~log obj v mu_lower mu_lower_hint);
            r)
      in
      r)

  and submode_mvc :
      'a 'r.
      allow_rigid:bool ->
      log:change list ref option ->
      'a C.obj ->
      ('a, allowed * 'r) morphvar ->
      'a ->
      ('a, right_only) Comp_hint.t ->
      (unit, 'a * ('a, left_only) Comp_hint.t) Result.t =
   fun ~allow_rigid ~log obj (Amorphvar (v, f, f_hint) as mv) a a_hint ->
    (* Fast failure path *)
    let mupper = mupper obj mv in
    let mlower = mlower obj mv in
    let mlower_hint = mlower_hint mv in
    if C.le obj mupper a
    then Ok ()
    else if not (C.le obj mlower a)
    then Error (mlower, mlower_hint)
    else
      let f' = C.right_adjoint obj f in
      let src = C.src obj f in
      let f'_hint = Comp_hint.Morph_hint.right_adjoint obj f_hint in
      let a' = C.apply src f' a in
      let a'_hint = Comp_hint.Apply (f'_hint, a_hint) in
      (* If [mlower] was precise, then the check
         [not (C.le obj (mlower obj mv) a)] should guarantee the following call
         to return [Ok ()]. However, [mlower] is not precise *)
      (* not using [Result.map_error] to avoid allocating closure *)
      match submode_vc ~allow_rigid ~log src v a' a'_hint with
      | Ok () -> Ok ()
      | Error (e, e_hint) ->
        Error
          ( C.apply obj f e,
            Apply (Comp_hint.Morph_hint.disallow_right f_hint, e_hint) )

  (** Zap [mv] to its lower bound. Returns the [log] of the zapping, in case the
      caller are only interested in the lower bound and wants to reverse the
      zapping.

      As mentioned in [var], [mlower mv] is not precise; to get the precise
      lower bound of [mv], we call [submode mv (mlower mv)]. This will propagate
      to all its children, which might fail because some children's lower bound
      [a] is more up-to-date than [mv]. In that case, we call [submode mv a]. We
      repeat this process until no failure, and we will get the precise lower
      bound.

      The loop is guaranteed to terminate, because for each iteration our
      guessed lower bound is strictly higher; and all lattices are finite. *)
  let zap_to_floor_morphvar_aux (type a r) (obj : a C.obj)
      (mv : (a, allowed * r) morphvar) =
    let rec loop lower =
      let log = ref empty_changes in
      (* We want a hint for why [lower] is low, but we only have hint for why [lower] is
         high. There is no good hint to use. *)
      let r =
        submode_mvc ~allow_rigid:true ~log:(Some log) obj mv lower
          (Unknown lower)
      in
      match r with
      | Ok () -> !log, lower
      | Error (a, _) ->
        undo_changes !log;
        loop (C.join obj a lower)
    in
    loop (mlower obj mv)

  (** Zap [mv] to its upper bound. Returns the [log] of the zapping, in case the
      caller are only interested in the lower bound and wants to reverse the
      zapping.

      [mupper mv] is not precise; to get the precise upper bound of [mv], we
      call [submode (mupper mv) mv ]. This will propagate to all its children,
      which might fail because some children's upper bound [a] is more
      up-to-date than [mv]. In that case, we call [submode a mv]. We repeat this
      process until no failure, and we will get the precise lower bound.

      The loop is guaranteed to terminate, because for each iteration our
      guessed lower bound is strictly higher; and all lattices are finite. *)
  let zap_to_ceil_morphvar_aux (type a l) (obj : a C.obj)
      (mv : (a, l * allowed) morphvar) =
    let rec loop upper =
      let log = ref empty_changes in
      let r =
        submode_cmv ~allow_rigid:true ~log:(Some log) obj upper (Unknown upper)
          mv
      in
      match r with
      | Ok () -> !log, upper
      | Error (a, _) ->
        undo_changes !log;
        loop (C.meet obj a upper)
    in
    loop (mupper obj mv)

  let eq_morphvar : type a l0 r0 l1 r1.
      a C.obj -> (a, l0 * r0) morphvar -> (a, l1 * r1) morphvar -> bool =
   fun dst (Amorphvar (v0, f0, _f0_hint) as mv0)
       (Amorphvar (v1, f1, _f1_hint) as mv1) ->
    (* To align l0/l1, r0/r1; The existing disallow_left/right] is for [mode],
       not [morphvar]. *)
    if v0.id <> v1.id
    then false
    else if
      Morphvar.(
        disallow_left (disallow_right mv0) == disallow_left (disallow_right mv1))
    then true
    else
      match C.equal_morph dst f0 f1 with
      | Misc.Is_not_eq -> false
      | Misc.Is_eq -> true

  (** Handles [f v <= g u] where both [v] and [u] are rigid. Neither variable
      can be mutated, so the constraint must already hold for all valuations of
      [v] and [u] within their bounds; we check that the optimal ceiling of
      [f v] is below the floor of [g u]. [v] is temporarily zapped to its
      ceiling to make its bounds precise; the zapping is reverted before
      returning. *)
  let submode_mvmv_rigid_both : type a b c l r.
      log:_ ->
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      (a, b, allowed * r) C.morph ->
      (a, b, allowed * r) Comp_hint.Morph_hint.t ->
      c var ->
      (c, b, l * allowed) C.morph ->
      (c, b, l * allowed) Comp_hint.Morph_hint.t ->
      (_, b * (b, _) Comp_hint.t * b * (b, _) Comp_hint.t) result =
   fun ~log:_ _pp dst v f _f_hint u g _g_hint ->
    let src_f = C.src dst f in
    let src_g = C.src dst g in
    let zap_log_v, ceil =
      zap_to_ceil_morphvar_aux src_f
        (Amorphvar (v, C.id, Comp_hint.Morph_hint.Id))
    in
    let zap_log_u, floor =
      zap_to_floor_morphvar_aux src_g
        (Amorphvar (u, C.id, Comp_hint.Morph_hint.Id))
    in
    undo_changes zap_log_u;
    undo_changes zap_log_v;
    let ceil = C.apply dst f ceil in
    let floor = C.apply dst g floor in
    if C.le dst ceil floor
    then Ok ()
    else Error (ceil, Comp_hint.Unknown ceil, floor, Comp_hint.Unknown floor)

  (** Handles [f v <= g u] where [u] is rigid but [v] is not. We cannot add the
      arrow [g' (f v)] to [u.vlower]; instead we enforce the constraint for
      every valuation of [u], namely [f v <= g (floor u)], by pushing
      [g (floor u)] onto [v] as an upper bound. *)
  let submode_mvmv_rigid_right : type a b c l r.
      log:_ ->
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      (a, b, allowed * r) C.morph ->
      (a, b, allowed * r) Comp_hint.Morph_hint.t ->
      c var ->
      (c, b, l * allowed) C.morph ->
      (c, b, l * allowed) Comp_hint.Morph_hint.t ->
      (_, b * (b, _) Comp_hint.t * b * (b, _) Comp_hint.t) result =
   fun ~log pp dst v f f_hint u g g_hint ->
    let floor =
      floor_reachable_morphvar dst ~stop:(C.max dst) (Amorphvar (u, g, g_hint))
    in
    match
      submode_mvc ~allow_rigid:false ~log dst
        (Amorphvar (v, f, f_hint))
        floor
        (Comp_hint.Pinpointed (pp, Unknown floor))
    with
    | Ok () -> Ok ()
    | Error (a, a_hint) -> Error (a, a_hint, floor, Comp_hint.Unknown floor)

  (** Handles [f v <= g u] where [v] is rigid but [u] is not. We cannot add the
      arrow [f' (g u)] to [v.vupper]; instead we enforce the constraint for
      every valuation of [v], namely [f (ceil v) <= g u], by pushing
      [f (ceil v)] onto [u] as a lower bound. *)
  let submode_mvmv_rigid_left : type a b c l r.
      log:_ ->
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      (a, b, allowed * r) C.morph ->
      (a, b, allowed * r) Comp_hint.Morph_hint.t ->
      c var ->
      (c, b, l * allowed) C.morph ->
      (c, b, l * allowed) Comp_hint.Morph_hint.t ->
      (_, b * (b, _) Comp_hint.t * b * (b, _) Comp_hint.t) result =
   fun ~log pp dst v f f_hint u g g_hint ->
    let ceil =
      ceil_reachable_morphvar dst ~stop:(C.min dst) (Amorphvar (v, f, f_hint))
    in
    match
      submode_cmv ~allow_rigid:false ~log dst ceil
        (Comp_hint.Pinpointed (pp, Unknown ceil))
        (Amorphvar (u, g, g_hint))
    with
    | Ok () -> Ok ()
    | Error (a, a_hint) -> Error (ceil, Comp_hint.Unknown ceil, a, a_hint)

  (** Computes the morphism [g'f] whose arrow [g'f v] [add_vlower] would record
      in [u.vlower] for the relationship [f v <= g u], along with its hint and
      whether the arrow is already recorded. *)
  let vlower_recorded : type a b c l r.
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      (a, b, allowed * r) C.morph ->
      (a, b, allowed * r) Comp_hint.Morph_hint.t ->
      c var ->
      (c, b, l * allowed) C.morph ->
      (c, b, l * allowed) Comp_hint.Morph_hint.t ->
      bool
      * (a, c, left_only) C.morph
      * (a, c, left_only) Comp_hint.Morph_hint.t =
   fun pp dst v f f_hint u g g_hint ->
    let g' = C.left_adjoint dst g in
    let src = C.src dst g in
    let g'_hint = Comp_hint.Morph_hint.left_adjoint ~pinpoint:pp dst g_hint in
    let g'f = C.compose src g' (C.disallow_right f) in
    let g'f_hint =
      Comp_hint.Morph_hint.compose g'_hint
        (Comp_hint.Morph_hint.disallow_right f_hint)
    in
    let x = Amorphvar (v, g'f, g'f_hint) in
    morphvar_implied join_morphvar src x u.vlower, g'f, g'f_hint

  (** Computes the morphism [f'g] whose arrow [f'g u] [add_vupper] would record
      in [v.vupper] for the relationship [f v <= g u], along with its hint and
      whether the arrow is already recorded. *)
  let vupper_recorded : type a b c l r.
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      (a, b, allowed * r) C.morph ->
      (a, b, allowed * r) Comp_hint.Morph_hint.t ->
      c var ->
      (c, b, l * allowed) C.morph ->
      (c, b, l * allowed) Comp_hint.Morph_hint.t ->
      bool
      * (c, a, right_only) C.morph
      * (c, a, right_only) Comp_hint.Morph_hint.t =
   fun pp dst v f f_hint u g g_hint ->
    let f' = C.right_adjoint dst f in
    let src = C.src dst f in
    let f'_hint = Comp_hint.Morph_hint.right_adjoint ~pinpoint:pp dst f_hint in
    let f'g = C.compose src f' (C.disallow_left g) in
    let f'g_hint =
      Comp_hint.Morph_hint.compose f'_hint
        (Comp_hint.Morph_hint.disallow_left g_hint)
    in
    let x = Amorphvar (u, f'g, f'g_hint) in
    morphvar_implied meet_morphvar src x v.vupper, f'g, f'g_hint

  let rec submode_mvmv : type a l r.
      allow_rigid:bool ->
      log:_ ->
      H.Pinpoint.t ->
      a C.obj ->
      (a, allowed * r) morphvar ->
      (a, l * allowed) morphvar ->
      (_, a * (a, _) Comp_hint.t * a * (a, _) Comp_hint.t) result =
   fun ~allow_rigid ~log pp dst (Amorphvar (v, f, f_hint) as mv)
       (Amorphvar (u, g, g_hint) as mu) ->
    if C.le dst (mupper dst mv) (mlower dst mu)
    then Ok ()
    else if eq_morphvar dst mv mu
    then Ok ()
    else
      let muupper = mupper dst mu in
      let muupper_hint = mupper_hint mu in
      (* The call f v <= g u translates to the following step:
         1. f v <= g u.upper
         2. f v.lower <= g u
         3. If v.level <= u.level, for all (h w) in u.vupper, g' (f v) <= h w
         4. If v.level <= u.level adding g' (f v) to u.vlower, where g' is the left adjoint of g
         5. If v.level > u.level, for all (h w) in v.vlower, h w <= f' (g u)
         6. If v.level > u.level adding f' (g u) to v.vupper, where f' is the right adjoint of f
         Steps 3 and 4 are implemented by [add_vlower], steps 5 and 6 by [add_vupper].
      *)
      match
        submode_mvc ~allow_rigid ~log dst mv muupper
          (Comp_hint.Pinpointed (pp, muupper_hint))
      with
      | Error (a, a_hint) -> Error (a, a_hint, muupper, muupper_hint)
      | Ok () -> (
        let mvlower = mlower dst mv in
        let mvlower_hint = mlower_hint mv in
        match
          submode_cmv ~allow_rigid ~log dst mvlower
            (Comp_hint.Pinpointed (pp, mvlower_hint))
            mu
        with
        | Error (a, a_hint) -> Error (mvlower, mvlower_hint, a, a_hint)
        | Ok () ->
          if v.level <= u.level
          then begin
            let recorded, g'f, g'f_hint =
              vlower_recorded pp dst v f f_hint u g g_hint
            in
            if recorded
            then Ok ()
            else if (not allow_rigid) && u.level = rigid_level
            then
              begin if v.level = rigid_level
              then submode_mvmv_rigid_both ~log pp dst v f f_hint u g g_hint
              else submode_mvmv_rigid_right ~log pp dst v f f_hint u g g_hint
              end
            else
              add_vlower ~allow_rigid ~log pp dst v g'f g'f_hint mv u g g_hint
          end
          else begin
            let recorded, f'g, f'g_hint =
              vupper_recorded pp dst v f f_hint u g g_hint
            in
            if recorded
            then Ok ()
            else if v.level = rigid_level
            then submode_mvmv_rigid_left ~log pp dst v f f_hint u g g_hint
            else
              add_vupper ~allow_rigid ~log pp dst v f f_hint u f'g f'g_hint mu
          end)

  (* Record the arrow [g'f v] (i.e. [g' (f v)]) in [u.vlower] for the
     relationship [f v <= g u]. The caller is responsible for checking that
     the arrow is not already recorded. *)
  and add_vlower : type a b c l r.
      allow_rigid:bool ->
      log:_ ->
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      (a, c, left_only) C.morph ->
      (a, c, left_only) Comp_hint.Morph_hint.t ->
      (b, allowed * r) morphvar ->
      c var ->
      (c, b, l * allowed) C.morph ->
      (c, b, l * allowed) Comp_hint.Morph_hint.t ->
      (_, b * (b, _) Comp_hint.t * b * (b, _) Comp_hint.t) result =
   fun ~allow_rigid ~log pp dst v g'f g'f_hint mv u g g_hint ->
    let src = C.src dst g in
    let x = Amorphvar (v, g'f, g'f_hint) in
    set_vlower ~allow_rigid ~log u (add_morphvar join_morphvar src x u.vlower);
    find_error
      (fun (Amorphvar (w, h, h_hint)) ->
        let gh = C.compose dst (C.disallow_left g) h in
        let gh_hint =
          Comp_hint.Morph_hint.compose
            (Comp_hint.Morph_hint.disallow_left g_hint)
            h_hint
        in
        let y = Amorphvar (w, gh, gh_hint) in
        submode_mvmv ~allow_rigid ~log pp dst mv y)
      u.vupper

  (* Record the arrow [f'g u] (i.e. [f' (g u)]) in [v.vupper] for the
     relationship [f v <= g u]. The caller is responsible for checking that
     the arrow is not already recorded. *)
  and add_vupper : type a b c l r.
      allow_rigid:bool ->
      log:_ ->
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      (a, b, allowed * r) C.morph ->
      (a, b, allowed * r) Comp_hint.Morph_hint.t ->
      c var ->
      (c, a, right_only) C.morph ->
      (c, a, right_only) Comp_hint.Morph_hint.t ->
      (b, l * allowed) morphvar ->
      (_, b * (b, _) Comp_hint.t * b * (b, _) Comp_hint.t) result =
   fun ~allow_rigid ~log pp dst v f f_hint u f'g f'g_hint mu ->
    let src = C.src dst f in
    let x = Amorphvar (u, f'g, f'g_hint) in
    set_vupper ~allow_rigid ~log v (add_morphvar meet_morphvar src x v.vupper);
    find_error
      (fun (Amorphvar (w, h, h_hint)) ->
        let fh = C.compose dst (C.disallow_right f) h in
        let fh_hint =
          Comp_hint.Morph_hint.compose
            (Comp_hint.Morph_hint.disallow_right f_hint)
            h_hint
        in
        let y = Amorphvar (w, fh, fh_hint) in
        submode_mvmv ~allow_rigid ~log pp dst y mu)
      v.vlower

  (* Tighten the lower bound of [u] based on the lower bound of [f' v].
  No recursion into [u.vuppers] *)
  let push_lower_bound : type a b r.
      allow_rigid:bool ->
      log:_ ->
      b C.obj ->
      a var ->
      (a, b, allowed * r) C.morph ->
      (a, b, allowed * r) Comp_hint.Morph_hint.t ->
      b var ->
      unit =
   fun ~allow_rigid ~log dst v f' f'_hint u ->
    let mv = Amorphvar (v, f', f'_hint) in
    let mlower = mlower dst mv in
    let mlower_hint = mlower_hint mv in
    if not (C.le dst mlower u.lower)
    then update_lower ~allow_rigid ~log dst u mlower mlower_hint

  (* Tighten the upper bound of [u] based on the upper bound of [f' v].
  No recursion into [u.vlowers] *)
  let push_upper_bound : type a b l.
      allow_rigid:bool ->
      log:_ ->
      b C.obj ->
      a var ->
      (a, b, l * allowed) C.morph ->
      (a, b, l * allowed) Comp_hint.Morph_hint.t ->
      b var ->
      unit =
   fun ~allow_rigid ~log dst v f' f'_hint u ->
    let mv = Amorphvar (v, f', f'_hint) in
    let mupper = mupper dst mv in
    let mupper_hint = mupper_hint mv in
    if not (C.le dst u.upper mupper)
    then update_upper ~allow_rigid ~log dst u mupper mupper_hint

  let add_vlower_nocheck : type a b r.
      allow_rigid:bool ->
      log:_ ->
      a C.obj ->
      a var ->
      b var ->
      (b, a, allowed * r) C.morph ->
      (b, a, allowed * r) Comp_hint.Morph_hint.t ->
      unit =
   fun ~allow_rigid ~log dst v u f f_hint ->
    let x =
      Amorphvar
        (u, C.disallow_right f, Comp_hint.Morph_hint.disallow_right f_hint)
    in
    if C.le dst (mupper dst x) v.lower
    then ()
    else if morphvar_implied join_morphvar dst x v.vlower
    then ()
    else
      set_vlower ~allow_rigid ~log v (add_morphvar join_morphvar dst x v.vlower)

  let add_vupper_nocheck : type a b l.
      allow_rigid:bool ->
      log:_ ->
      a C.obj ->
      a var ->
      b var ->
      (b, a, l * allowed) C.morph ->
      (b, a, l * allowed) Comp_hint.Morph_hint.t ->
      unit =
   fun ~allow_rigid ~log dst v u f f_hint ->
    let x =
      Amorphvar (u, C.disallow_left f, Comp_hint.Morph_hint.disallow_left f_hint)
    in
    if C.le dst v.upper (mlower dst x)
    then ()
    else if morphvar_implied meet_morphvar dst x v.vupper
    then ()
    else
      set_vupper ~allow_rigid ~log v (add_morphvar meet_morphvar dst x v.vupper)

  (* Proof of soundness for [add_vlower_reversed].

    [add_vlower_reversed] is not safe to call in general: its soundness
    depends on being called from [update_level_finalize].

    Let's recall the solver variable invariant, denoted INV(v):

     1) v.lower < v.upper
     2) ∀ (f, u) ∈ v.vlower: u.level ≤ v.level
     3) ∀ (f, u) ∈ v.vupper: u.level < v.level
     4) ∀ (f, u) ∈ v.vlower: f u.upper ≤ v.upper
     5) ∀ (f, u) ∈ v.vupper: v.lower ≤ f u.lower
     6) ∀ (f, u) ∈ v.vlower, (g, w) ∈ v.vupper:
       (g'f, u) ∈ w.vlower
     ∨ (f'g, w) ∈ u.vupper

    PRECONDITION: must be called from update_level_finalize where the
    following holds:
    1) u.level < v.level
    2) f v.upper < u.upper
    3) ∀ (g,w') ∈ u.vupper:
       w'.level < v.level ⇒ (f'g,w') ∈ v.vupper
       w'.level ≥ v.level ⇒ (g'f,v) ∈ w'.vlower

    ARGUMENT 1:
    We are tightening u.lower to f v.lower.
    PROOF OBLIGATION: ∀ (g,w’) ∈ u.vupper: f v.lower < g w’.lower

    By INV.3 we know that w’.level < u.level.
    By transitivity with P.1 we then know that w’level < v.level
    By P.3 we then know that (f’g,w’) ∈ v.vupper
    By INV.5 we then know that v.lower < f’g w’.lower
    By left adjoint we conclude: f v.lower < g w’.lower

    ARGUMENT 2:
    We are adding (fh,w) to u.vlower, (where `(h,w) ∈  without propagating
    or checking bounds.
    PROOF OBLIGATION:
       fh w.upper < u.upper
       ∀ (g,w’) ∈ u.vupper: (g’fh,w) ∈ w’.vlower ∨
                           (h’f’g,w’) ∈ w.vupper

    By P.2 we know that f v.upper < u.upper
    By INV.4 we know that h w.upper < v.upper
    By right adjoint we know that v.upper < f’ u.upper
    By transitivity we know that h w.upper < f’ u.upper
    By left adjoint we know that fh w.upper < u.upper

    The second proof obligation follows similarly.
    We know that (h,w) ∈ v.vlower.
    Introduce an arbitrary (g,w’) ∈ u.vupper.
    By P.3 and w’.level < v.level we know that (f’g,w’) ∈ v.vupper
    By P.6 we conclude our proof obligation holds.

  *)

  (* Add a vlower entry for the relation [f' u <= v], tighten the upper bound of [u],
  and recursively add relations to maintain invariant.
  The lower and upper bounds of [u] and [v] are not checked, upper bound is not pushed
  down [u.vlower] *)
  let rec add_vlower_reversed : type a b l.
      allow_rigid:bool ->
      log:_ ->
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      b var ->
      (a, b, l * allowed) C.morph ->
      (a, b, l * allowed) Comp_hint.Morph_hint.t ->
      unit =
   fun ~allow_rigid ~log pp dst v u f f_hint ->
    let f' = C.left_adjoint dst f in
    let src = C.src dst f in
    let f'_hint = Comp_hint.Morph_hint.left_adjoint ~pinpoint:pp dst f_hint in
    let x = Amorphvar (u, f', f'_hint) in
    if morphvar_implied join_morphvar src x v.vlower
    then ()
    else begin
      push_upper_bound ~allow_rigid ~log dst v f f_hint u;
      (* We are tightening u.lower to f v.lower.
           This is sound by ARGUMENT 1 above *)
      let vlower = add_morphvar join_morphvar src x v.vlower in
      set_vlower ~allow_rigid ~log v vlower;
      VarMap.iter
        (fun _ (Amorphvar (w, h, h_hint)) ->
          let fh = C.compose dst (C.disallow_left f) h in
          let fh_hint =
            Comp_hint.Morph_hint.compose
              (Comp_hint.Morph_hint.disallow_left f_hint)
              h_hint
          in
          if w.level < u.level
          then add_vupper_nocheck ~allow_rigid ~log dst u w fh fh_hint
          else add_vlower_reversed ~allow_rigid ~log pp dst w u fh fh_hint)
          (* We are adding (fh,w) to u.vlower without propagating or
               checking bounds. This is soud by ARGUMENT 2 above *)
        v.vupper
    end

  (* Add a vupper entry for the relation [v <= f' u], tighten the lower bound of [u],
    and recursively add relations to maintain invariant.
    The lower and upper bounds of [u] and [v] are not checked, lower bound is not pushed
    down [u.vupper] *)
  let rec add_vupper_reversed : type a b r.
      allow_rigid:bool ->
      log:_ ->
      H.Pinpoint.t ->
      b C.obj ->
      a var ->
      b var ->
      (a, b, allowed * r) C.morph ->
      (a, b, allowed * r) Comp_hint.Morph_hint.t ->
      unit =
   fun ~allow_rigid ~log pp dst v u f f_hint ->
    let f' = C.right_adjoint dst f in
    let src = C.src dst f in
    let f'_hint = Comp_hint.Morph_hint.right_adjoint ~pinpoint:pp dst f_hint in
    let x = Amorphvar (u, f', f'_hint) in
    if morphvar_implied meet_morphvar src x v.vupper
    then ()
    else begin
      push_lower_bound ~allow_rigid ~log dst v f f_hint u;
      let vupper = add_morphvar meet_morphvar src x v.vupper in
      set_vupper ~allow_rigid ~log v vupper;
      VarMap.iter
        (fun _ (Amorphvar (w, h, h_hint)) ->
          let fh = C.compose dst (C.disallow_right f) h in
          let fh_hint =
            Comp_hint.Morph_hint.compose
              (Comp_hint.Morph_hint.disallow_right f_hint)
              h_hint
          in
          if u.level < w.level
          then add_vupper_reversed ~allow_rigid ~log pp dst w u fh fh_hint
          else add_vlower_nocheck ~allow_rigid ~log dst u w fh fh_hint)
        v.vlower
    end

  let update_level_finalize : type a.
      allow_rigid:bool -> log:_ -> a C.obj -> int -> a var -> unit =
   fun ~allow_rigid ~log dst level u ->
    let vupper_lt, vupper_ge =
      VarMap.partition (fun _ (Amorphvar (v, _, _)) -> v.level < level) u.vupper
    in
    let vlower_le, vlower_gt =
      VarMap.partition
        (fun _ (Amorphvar (v, _, _)) -> v.level <= level)
        u.vlower
    in
    set_vlower ~allow_rigid ~log u vlower_le;
    set_vupper ~allow_rigid ~log u vupper_lt;
    VarMap.iter
      (fun _ (Amorphvar (v, f, f_hint)) ->
        add_vupper_reversed ~allow_rigid ~log H.Pinpoint.unknown dst v u f
          f_hint)
      vlower_gt;
    VarMap.iter
      (fun _ (Amorphvar (v, f, f_hint)) ->
        add_vlower_reversed ~allow_rigid ~log H.Pinpoint.unknown dst v u f
          f_hint)
      vupper_ge;
    (* optimization: if lower = upper, we can remove vuppers and vlowers since the
      information is as precise as it can get *)
    if C.le dst u.upper u.lower
    then begin
      set_vlower ~allow_rigid ~log u VarMap.empty;
      set_vupper ~allow_rigid ~log u VarMap.empty
    end

  let update_level_v : type a. log:_ -> a C.obj -> int -> a var -> unit =
   fun ~log dst level u ->
    if u.level > level
    then begin
      set_level ~allow_rigid:true ~log u level;
      update_level_finalize ~allow_rigid:true ~log dst level u
    end

  let vars = ref []

  let live_id = ref 0

  let next_live_id () =
    let id = !live_id in
    incr live_id;
    id

  (* Ids for persistent copies of variables (as stored in cmi files).
     This mirrors [Subst.new_type_id] for types. *)
  let persistent_id = ref (-1)

  (* Resets the counter for persistent copies *)
  let reset_persistent_id () = persistent_id := -1

  let next_persistent_id () =
    let id = !persistent_id in
    decr persistent_id;
    id

  let fresh ?(neg = false) ?upper ?upper_hint ?lower ?lower_hint ?vlower ?vupper
      ~level obj =
    let id = if neg then next_persistent_id () else next_live_id () in
    let upper, upper_hint =
      match upper, upper_hint with
      | None, None -> C.max obj, Comp_hint.Max
      | None, Some _ -> assert false
      | Some upper, None -> upper, Comp_hint.Unknown upper
      | Some upper, Some upper_hint -> upper, upper_hint
    in
    let lower, lower_hint =
      match lower, lower_hint with
      | None, None -> C.min obj, Comp_hint.Min
      | None, Some _ -> assert false
      | Some lower, None -> lower, Comp_hint.Unknown lower
      | Some lower, Some lower_hint -> lower, lower_hint
    in
    let vlower = Option.value vlower ~default:VarMap.empty in
    let vupper = Option.value vupper ~default:VarMap.empty in
    let gencopy = None in
    let subst = None in
    let var =
      { level;
        upper;
        upper_hint;
        lower;
        lower_hint;
        vlower;
        vupper;
        id;
        gencopy;
        subst
      }
    in
    vars := Var var :: !vars;
    var

  let unhint_morphvar (Amorphvar (v, f, _)) =
    Amorphvar (v, f, Comp_hint.Morph_hint.Base (H.Morph.unknown, f))

  let unhint_var v =
    v.upper_hint <- Comp_hint.Unknown v.upper;
    v.lower_hint <- Comp_hint.Unknown v.lower;
    v.vlower <- VarMap.map unhint_morphvar v.vlower;
    v.vupper <- VarMap.map unhint_morphvar v.vupper

  let erase_hints () = List.iter (fun (Var v) -> unhint_var v) !vars

  let forget_vars () =
    assert Config.merlin;
    vars := []

  type ('a, 'd) hint_raw = ('a, 'd) Comp_hint.t

  type 'a error_raw =
    { left : 'a;
      left_hint : ('a, left_only) hint_raw;
      right : 'a;
      right_hint : ('a, right_only) hint_raw
    }

  (* Moves every reachable variable from [u] such that
  [current_level] < [u.level] < [generic_level] to
  [generic_level + (u.level - current_level)], preserving the exact topology

  PRECONDITIONS: None
  POSTCONDITIONS:
    current_level < u.level < generic_level ==>
      Forall v in the reachable set of variables from u:
        v.level = generic_level + (v.level - current_level) *)
  let rec generalize_topology_v : type a.
      log:_ -> current_level:int -> a var -> unit =
   fun ~log ~current_level u ->
    if u.level <= current_level || u.level >= generic_level
    then ()
    else begin
      let new_level = generic_level + (u.level - current_level) in
      set_level ~allow_rigid:true ~log u new_level;
      let do_gen _ (Amorphvar (v, _f, _f_hint)) =
        generalize_topology_v ~log ~current_level v
      in
      VarMap.iter do_gen u.vupper;
      VarMap.iter do_gen u.vlower
    end

  (* creates a copy of the variable [u] such that [u] < [copy] and [copy] < [u] via
  submode, and lowers the [copy] to [current_level].
  The [copy] is cached in the [gencopy] of [u] *)
  let create_gencopy : type a.
      log:_ -> a C.obj -> current_level:int -> a var -> unit =
   fun ~log dst ~current_level u ->
    (* If bounds are already tight, there is no need to create a copy *)
    if (not (C.le dst u.upper u.lower)) && u.level = generic_level
    then begin
      let copy = fresh ~upper:u.upper ~lower:u.lower ~level:current_level dst in
      let ok1 =
        submode_mvmv ~allow_rigid:true ~log H.Pinpoint.unknown dst
          (Amorphvar (copy, C.id, Comp_hint.Morph_hint.Id))
          (Amorphvar (u, C.id, Comp_hint.Morph_hint.Id))
      in
      let ok2 =
        submode_mvmv ~allow_rigid:true ~log H.Pinpoint.unknown dst
          (Amorphvar (u, C.id, Comp_hint.Morph_hint.Id))
          (Amorphvar (copy, C.id, Comp_hint.Morph_hint.Id))
      in
      assert (Result.is_ok ok1 && Result.is_ok ok2);
      set_gencopy ~log copy u.gencopy;
      set_gencopy ~log u (Some copy)
    end

  let generalize_v : type a.
      log:_ -> a C.obj -> current_level:int -> a var -> unit =
   fun ~log dst ~current_level u ->
    generalize_topology_v ~log ~current_level u;
    update_level_v ~log dst generic_level u

  (* generalize_structure first moves a variable to generic_level (like generalize does).
     It then has three cases:
    (1) if bounds are tight, leave it as is
    (2) if bounds are fully open --- by virtue of having no
        vupper/vlower at or above the current level, and fully open
        conservative bounds --- we move it to current level
    (3) if bounds are non-trivial (neither tight nor fully open) we make a copy, keep the
        original var at generic_level, and mark the two variables as equivalent by adding
        constraint arrows via [add_vlower] and [add_vupper]

    PRECONDITIONS: None
    POSTCONDITIONS:
      u.level <= current_level ==> no changes to u
      current_level < u.level ==>
        ( (u.upper <= u.lower
              ==> u.vlower = Ø && u.vupper = Ø && u.level = generic_level)
          && (u.lower = min && u.upper = max
              && u does not have children at or above current_level
              ==> u.level = current_level)
          && (u.lower < u.upper
              && (u.lower != min || u.upper != max
                  || u has children at or above current_level)
              ==> u.level = generic_level && u.gencopy = v where v is a copy of u
                  where v.level = current_level && v <= u && u <= v)
        ) *)
  let generalize_structure_v : type a.
      log:_ -> a C.obj -> current_level:int -> a var -> unit =
   fun ~log dst ~current_level u ->
    (* if the following does not hold:
        current_level < u.level || u.level = generic_level
      [generalize_topology_v] and [update_level] do nothing. We check it here
      to optimize away the subsequent checks *)
    if u.level <= current_level || u.level = generic_level
    then ()
    else begin
      (* we optimize away vlower and vuppers if bounds are tight *)
      if C.le dst u.upper u.lower
      then begin
        set_vlower ~allow_rigid:true ~log u VarMap.empty;
        set_vupper ~allow_rigid:true ~log u VarMap.empty
      end;
      generalize_topology_v ~log ~current_level u;
      update_level_v ~log dst generic_level u;
      let vlower_above_current =
        VarMap.filter
          (fun _ (Amorphvar (v, _, _)) -> v.level >= current_level)
          u.vlower
      in
      let vupper_above_current =
        VarMap.filter
          (fun _ (Amorphvar (v, _, _)) -> v.level >= current_level)
          u.vupper
      in
      if C.le dst u.upper u.lower
      then ()
      else if
        C.le dst (C.max dst) u.upper
        && C.le dst u.lower (C.min dst)
        && VarMap.is_empty vlower_above_current
        && VarMap.is_empty vupper_above_current
      then
        (* the bounds are fully open *)
        update_level_v ~log dst current_level u
      else begin
        (* we create a copy of the now generalized variable at [current_level] *)
        create_gencopy ~log dst ~current_level u
      end
    end

  let generalize_topology (type a l r) ~current_level (a : (a, l * r) mode) ~log
      =
    match a with
    | Amodevar (Amorphvar (v, _f, _f_hint)) ->
      generalize_topology_v ~log ~current_level v
    | Amode _ -> ()
    | Amodejoin (_, _, mvs) ->
      VarMap.iter
        (fun _ (Amorphvar (v, _f, _f_hint)) ->
          generalize_topology_v ~log ~current_level v)
        mvs
    | Amodemeet (_, _, mvs) ->
      VarMap.iter
        (fun _ (Amorphvar (v, _f, _f_hint)) ->
          generalize_topology_v ~log ~current_level v)
        mvs

  let generalize (type a l r) ~current_level (obj : a C.obj)
      (a : (a, l * r) mode) ~log =
    match a with
    | Amodevar (Amorphvar (v, f, _f_hint)) ->
      let obj = C.src obj f in
      generalize_v ~log obj ~current_level v
    | Amode _ -> ()
    | Amodejoin (_, _, mvs) ->
      VarMap.iter
        (fun _ (Amorphvar (v, f, _f_hint)) ->
          let obj = C.src obj f in
          generalize_v ~log obj ~current_level v)
        mvs
    | Amodemeet (_, _, mvs) ->
      VarMap.iter
        (fun _ (Amorphvar (v, f, _f_hint)) ->
          let obj = C.src obj f in
          generalize_v ~log obj ~current_level v)
        mvs

  let generalize_structure (type a l r) ~current_level (obj : a C.obj)
      (a : (a, l * r) mode) ~log =
    match a with
    | Amodevar (Amorphvar (v, f, _f_hint)) ->
      let obj = C.src obj f in
      generalize_structure_v ~log obj ~current_level v
    | Amode _ -> ()
    | Amodejoin (_, _, mvs) ->
      VarMap.iter
        (fun _ (Amorphvar (v, f, _f_hint)) ->
          let obj = C.src obj f in
          generalize_structure_v ~log obj ~current_level v)
        mvs
    | Amodemeet (_, _, mvs) ->
      VarMap.iter
        (fun _ (Amorphvar (v, f, _f_hint)) ->
          let obj = C.src obj f in
          generalize_structure_v ~log obj ~current_level v)
        mvs

  let fresh_mode_copy_scope () = { saved_copies = [] }

  let undo_copy_change = function
    | Coptcopy (dst, update_to_level, v, copy) ->
      Option.iter
        (fun u ->
          update_level_finalize ~allow_rigid:true ~log:None dst update_to_level
            u)
        v.subst;
      v.subst <- copy

  let cleanup_mode_copy_scope l = List.iter undo_copy_change l.saved_copies

  let with_copy_scope f =
    let scope = fresh_mode_copy_scope () in
    Fun.protect
      ~finally:(fun () -> cleanup_mode_copy_scope scope)
      (fun () -> f scope)

  let rec trace_gencopy ~target_level v =
    match v.gencopy with
    | None -> None
    | Some v' when v'.level = target_level -> Some v'
    | Some v' -> trace_gencopy ~target_level v'

  let rec copy_v : type a.
      copy_scope:_ ->
      copy_from_level:int ->
      copy_below_level:int ->
      copy_to_level:int option ->
      cause:[`Save | `Restore | `Neither] ->
      a C.obj ->
      a var ->
      a var =
   fun ~copy_scope ~copy_from_level ~copy_below_level ~copy_to_level ~cause obj
       v ->
    let in_window = v.level >= copy_from_level && v.level < copy_below_level in
    if cause = `Restore then assert (v.id < 0);
    if not in_window
    then v
    else
      (* generalize_structure might have already created a copy, cached in [gencopy].
         If such a copy exist, we return it *)
      let target_level = Option.value copy_to_level ~default:v.level in
      let gencopy = trace_gencopy ~target_level v in
      begin match gencopy with
      | Some v' -> v'
      | None -> (
        match v.subst with
        | Some v' -> v'
        | None ->
          let copy =
            fresh ~neg:(cause = `Save) ~upper:v.upper ~lower:v.lower
              ~level:v.level obj
          in
          set_optcopy ~changes:copy_scope obj ~target_level v (Some copy);
          let vupper =
            VarMap.fold
              (fun _ (Amorphvar (u, f, f_hint)) acc ->
                let src = C.src obj f in
                let ucopy =
                  copy_v ~copy_scope ~copy_from_level ~copy_below_level
                    ~copy_to_level ~cause src u
                in
                let x = Amorphvar (ucopy, f, f_hint) in
                VarMap.add (get_key x) x acc)
              v.vupper VarMap.empty
          in
          let vlower =
            VarMap.fold
              (fun _ (Amorphvar (u, f, f_hint)) acc ->
                let src = C.src obj f in
                let ucopy =
                  copy_v ~copy_scope ~copy_from_level ~copy_below_level
                    ~copy_to_level ~cause src u
                in
                let x = Amorphvar (ucopy, f, f_hint) in
                VarMap.add (get_key x) x acc)
              v.vlower VarMap.empty
          in
          copy.vupper <- vupper;
          copy.vlower <- vlower;
          set_level ~allow_rigid:true ~log:None copy target_level;
          copy)
      end

  let copy (type a l r) ~copy_scope ~copy_from_level ~copy_below_level
      ?copy_to_level ?(cause = `Neither) (obj : a C.obj) (a : (a, l * r) mode) :
      (a, l * r) mode =
    (* We never want to copy variables above [generic_level]. *)
    assert (copy_below_level <= generic_level + 1);
    Option.iter
      (fun l ->
        (* If we copy to a specific level, the copy window must be size 1 to
       preserve graph invariants *)
        assert (copy_below_level - copy_from_level = 1);
        (* We never copy to levels above [generic_level] *)
        assert (l <= generic_level))
      copy_to_level;
    match a with
    | Amodevar (Amorphvar (v, f, f_hint)) ->
      let obj = C.src obj f in
      let vcopy =
        copy_v ~copy_scope ~copy_from_level ~copy_below_level ~copy_to_level
          ~cause obj v
      in
      if vcopy == v then a else Amodevar (Amorphvar (vcopy, f, f_hint))
    | Amode _ -> a
    | Amodejoin (a, a_hint, mvs) ->
      let mvscopy =
        VarMap.fold
          (fun _ (Amorphvar (v, f, f_hint)) acc ->
            let src = C.src obj f in
            let vcopy =
              copy_v ~copy_scope ~copy_from_level ~copy_below_level
                ~copy_to_level ~cause src v
            in
            let x = Amorphvar (vcopy, f, f_hint) in
            VarMap.add (get_key x) x acc)
          mvs VarMap.empty
      in
      Amodejoin (a, a_hint, mvscopy)
    | Amodemeet (a, a_hint, mvs) ->
      let mvscopy =
        VarMap.fold
          (fun _ (Amorphvar (v, f, f_hint)) acc ->
            let src = C.src obj f in
            let vcopy =
              copy_v ~copy_scope ~copy_from_level ~copy_below_level
                ~copy_to_level ~cause src v
            in
            let x = Amorphvar (vcopy, f, f_hint) in
            VarMap.add (get_key x) x acc)
          mvs VarMap.empty
      in
      Amodemeet (a, a_hint, mvscopy)

  let update_level (type a l r) (level : int) (obj : a C.obj)
      (a : (a, l * r) mode) ~log =
    match a with
    | Amodevar (Amorphvar (v, f, _)) ->
      let obj = C.src obj f in
      update_level_v ~log obj level v
    | Amode _ -> ()
    | Amodejoin (_, _, mvs) ->
      VarMap.iter
        (fun _ (Amorphvar (v, f, _)) ->
          let obj = C.src obj f in
          update_level_v ~log obj level v)
        mvs
    | Amodemeet (_, _, mvs) ->
      VarMap.iter
        (fun _ (Amorphvar (v, f, _)) ->
          let obj = C.src obj f in
          update_level_v ~log obj level v)
        mvs

  let submode (type a r l) (pp : H.Pinpoint.t) (obj : a C.obj)
      (a : (a, allowed * r) mode) (b : (a, l * allowed) mode) ~log =
    let submode_cc ~log:_ _pp obj left left_hint right right_hint =
      if C.le obj left right
      then Ok ()
      else Error { left; left_hint; right; right_hint }
    in
    let submode_mvc ~log pp obj v right right_hint =
      Result.map_error
        (fun (left, left_hint) -> { left; left_hint; right; right_hint })
        (submode_mvc ~allow_rigid:false ~log obj v right
           (Comp_hint.Pinpointed (pp, right_hint)))
    in
    let submode_cmv ~log pp obj left left_hint v =
      Result.map_error
        (fun (right, right_hint) -> { left; left_hint; right; right_hint })
        (submode_cmv ~allow_rigid:false ~log obj left
           (Comp_hint.Pinpointed (pp, left_hint))
           v)
    in
    let submode_mvmv ~log pp obj v u =
      Result.map_error
        (fun (left, left_hint, right, right_hint) ->
          { left; left_hint; right; right_hint })
        (submode_mvmv ~allow_rigid:false ~log pp obj v u)
    in
    match a, b with
    | ( Amode (left, left_hint_lower, _left_hint_upper),
        Amode (right, _right_hint_lower, right_hint_upper) ) ->
      submode_cc ~log pp obj left
        (Comp_hint.disallow_right left_hint_lower)
        right
        (Comp_hint.disallow_left right_hint_upper)
    | Amodevar v, Amode (right, _right_hint_lower, right_hint_upper) ->
      submode_mvc ~log pp obj v right (Comp_hint.disallow_left right_hint_upper)
    | Amode (left, left_hint_lower, _left_hint_upper), Amodevar v ->
      submode_cmv ~log pp obj left (Comp_hint.disallow_right left_hint_lower) v
    | Amodevar v, Amodevar u -> submode_mvmv ~log pp obj v u
    | Amode (a, a_hint_lower, _a_hint_upper), Amodemeet (b, b_hint, mvs) ->
      Result.bind
        (submode_cc ~log pp obj a
           (Comp_hint.disallow_right a_hint_lower)
           b b_hint)
        (fun () ->
          find_error
            (fun mv ->
              submode_cmv ~log pp obj a
                (Comp_hint.disallow_right a_hint_lower)
                mv)
            mvs)
    | Amodevar mv, Amodemeet (b, b_hint, mvs) ->
      Result.bind (submode_mvc ~log pp obj mv b b_hint) (fun () ->
          find_error (fun mv' -> submode_mvmv ~log pp obj mv mv') mvs)
    | Amodejoin (a, a_hint, mvs), Amode (b, _b_hint_lower, b_hint_upper) ->
      Result.bind
        (submode_cc ~log pp obj a a_hint b
           (Comp_hint.disallow_left b_hint_upper))
        (fun () ->
          find_error
            (fun mv' ->
              submode_mvc ~log pp obj mv' b
                (Comp_hint.disallow_left b_hint_upper))
            mvs)
    | Amodejoin (a, a_hint, mvs), Amodevar mv ->
      Result.bind (submode_cmv ~log pp obj a a_hint mv) (fun () ->
          find_error (fun mv' -> submode_mvmv ~log pp obj mv' mv) mvs)
    | Amodejoin (a, a_hint, mvs), Amodemeet (b, b_hint, mus) ->
      (* TODO: mabye create a intermediate variable? *)
      Result.bind (submode_cc ~log pp obj a a_hint b b_hint) (fun () ->
          Result.bind
            (find_error (fun mv -> submode_mvc ~log pp obj mv b b_hint) mvs)
            (fun () ->
              Result.bind
                (find_error (fun mu -> submode_cmv ~log pp obj a a_hint mu) mus)
                (fun () ->
                  find_error
                    (fun mu ->
                      find_error (fun mv -> submode_mvmv ~log pp obj mv mu) mvs)
                    mus)))

  let populate_hint obj a hint =
    let ahint, _ = Comp_hint.populate obj hint in
    assert (Misc.Le_result.equal ~le:(C.le obj) (fst ahint) a);
    ahint

  let populate_error obj { left; left_hint; right; right_hint } =
    let left = populate_hint obj left left_hint in
    let right = populate_hint obj right right_hint in
    { left; right }

  let join (type a r) obj l =
    let rec loop :
        a ->
        (a, allowed * disallowed) Comp_hint.t ->
        (a, allowed * disallowed) morphvar VarMap.t ->
        (a, allowed * r) mode list ->
        (a, allowed * disallowed) mode =
     fun a a_hint_lower mvs rest ->
      if C.le obj (C.max obj) a
      then
        (* In this case, [a] is the maximum element, and we can use
           [a_hint_lower] as the output's lower hint *)
        Amode (a, a_hint_lower, Max)
      else
        match rest with
        | [] -> Amodejoin (a, a_hint_lower, mvs)
        | mv :: xs -> (
          match disallow_right mv with
          | Amode (b, b_hint_lower, _b_hint_upper) ->
            loop (C.join obj a b)
              (hint_join obj a a_hint_lower b
                 (Comp_hint.disallow_right b_hint_lower))
              mvs xs
          (* some minor optimization: if [a] is lower than [mlower mv], we
              should keep the latter instead. This helps to fail early in
             [submode] *)
          | Amodevar mv ->
            let mvlower = mlower obj mv in
            loop (C.join obj a mvlower)
              (hint_join obj a a_hint_lower mvlower (mlower_hint mv))
              (add_morphvar join_morphvar obj mv mvs)
              xs
          | Amodejoin (b, b_hint, mvs') ->
            loop (C.join obj a b)
              (hint_join obj a a_hint_lower b b_hint)
              (union_morphvars join_morphvar obj mvs' mvs)
              xs)
    in
    loop (C.min obj) Min VarMap.empty l

  let meet (type a l) obj l =
    let rec loop :
        a ->
        (a, disallowed * allowed) Comp_hint.t ->
        (a, disallowed * allowed) morphvar VarMap.t ->
        (a, l * allowed) mode list ->
        (a, disallowed * allowed) mode =
     fun a a_hint_upper mvs rest ->
      if C.le obj a (C.min obj)
      then
        (* In this case, [a] is the minimum element, and we can use [a_hint_upper]
           as the output's upper hint *)
        Amode (a, Min, a_hint_upper)
      else
        match rest with
        | [] -> Amodemeet (a, a_hint_upper, mvs)
        | mv :: xs -> (
          match disallow_left mv with
          | Amode (b, _b_hint_lower, b_hint_upper) ->
            loop (C.meet obj a b)
              (hint_meet obj a a_hint_upper b
                 (Comp_hint.disallow_left b_hint_upper))
              mvs xs
            (* some minor optimization: if [a] is higher than [mupper mv], we should keep the latter instead. This helps to fail early in [submode_log] *)
          | Amodevar mv ->
            let mvupper = mupper obj mv in
            loop (C.meet obj a mvupper)
              (hint_meet obj a a_hint_upper mvupper (mupper_hint mv))
              (add_morphvar meet_morphvar obj mv mvs)
              xs
          | Amodemeet (b, b_hint, mvs') ->
            loop (C.meet obj a b)
              (hint_meet obj a a_hint_upper b b_hint)
              (union_morphvars meet_morphvar obj mvs' mvs)
              xs)
    in
    loop (C.max obj) Max VarMap.empty l

  let get_loose_ceil : type a l r. a C.obj -> (a, l * r) mode -> a =
   fun obj m ->
    match m with
    | Amode (a, _a_hint_lower, _a_hint_upper) -> a
    | Amodevar mv -> mupper obj mv
    | Amodemeet (a, _a_hint, mvs) ->
      VarMap.fold (fun _ mv acc -> C.meet obj acc (mupper obj mv)) mvs a
    | Amodejoin (a, _a_hint, mvs) ->
      VarMap.fold (fun _ mv acc -> C.join obj acc (mupper obj mv)) mvs a

  let get_loose_floor : type a l r. a C.obj -> (a, l * r) mode -> a =
   fun obj m ->
    match m with
    | Amode (a, _a_hint_lower, _a_hint_upper) -> a
    | Amodevar mv -> mlower obj mv
    | Amodejoin (a, _a_hint, mvs) ->
      VarMap.fold (fun _ mv acc -> C.join obj acc (mlower obj mv)) mvs a
    | Amodemeet (a, _a_hint, mvs) ->
      VarMap.fold (fun _ mv acc -> C.meet obj acc (mlower obj mv)) mvs a

  (** Zaps a morphvar to its floor and returns the floor. [commit] could be
      [Some log], in which case the zapping is appended to [log]; it could also
      be [None], in which case the zapping is reverted. The latter is useful
      when the caller only wants to know the floor without zapping. *)
  let zap_to_floor_morphvar obj mv ~commit =
    let log_, lower = zap_to_floor_morphvar_aux obj mv in
    (match commit with
    | None -> undo_changes log_
    | Some log -> log := append_changes !log log_);
    lower

  let zap_to_floor : type a r. a C.obj -> (a, allowed * r) mode -> log:_ -> a =
   fun obj m ~log ->
    match m with
    | Amode (a, _a_hint_lower, _a_hint_upper) -> a
    | Amodevar mv -> zap_to_floor_morphvar obj mv ~commit:log
    | Amodejoin (a, _a_hint, mvs) ->
      let floor =
        VarMap.fold
          (fun _ mv acc ->
            C.join obj acc (zap_to_floor_morphvar obj mv ~commit:None))
          mvs a
      in
      VarMap.iter
        (fun _ mv ->
          (* We want a hint for why [floor] is low. However, we only have hint
             for why [floor] is high. There is no hint to use. *)
          submode_mvc ~allow_rigid:true obj mv floor (Unknown floor) ~log
          |> Result.get_ok)
        mvs;
      floor

  (** Zaps a morphvar to its ceiling and returns the ceiling. [commit] could be
      [Some log], in which case the zapping is appended to [log]; it could also
      be [None], in which case the zapping is reverted. The latter is useful
      when the caller only wants to know the ceiling without zapping. *)
  let zap_to_ceil_morphvar obj mv ~commit =
    let log_, upper = zap_to_ceil_morphvar_aux obj mv in
    (match commit with
    | None -> undo_changes log_
    | Some log -> log := append_changes !log log_);
    upper

  let zap_to_ceil : type a l. a C.obj -> (a, l * allowed) mode -> log:_ -> a =
   fun obj m ~log ->
    match m with
    | Amode (a, _a_hint_lower, _a_hint_upper) -> a
    | Amodevar mv -> zap_to_ceil_morphvar obj mv ~commit:log
    | Amodemeet (a, _a_hint, mvs) ->
      let ceil =
        VarMap.fold
          (fun _ mv acc ->
            C.meet obj acc (zap_to_ceil_morphvar obj mv ~commit:None))
          mvs a
      in
      VarMap.iter
        (fun _ mv ->
          let ok =
            submode_cmv ~allow_rigid:true obj ceil (Unknown ceil) mv ~log
          in
          assert (Result.is_ok ok))
        mvs;
      ceil

  let get_floor : type a r. a C.obj -> (a, allowed * r) mode -> a =
   fun obj m ->
    match m with
    | Amode (a, _a_hint_lower, _a_hint_upper) -> a
    | Amodevar mv -> zap_to_floor_morphvar obj mv ~commit:None
    | Amodejoin (a, _a_hint, mvs) ->
      VarMap.fold
        (fun _ mv acc ->
          C.join obj acc (zap_to_floor_morphvar obj mv ~commit:None))
        mvs a

  let get_ceil : type a l. a C.obj -> (a, l * allowed) mode -> a =
   fun obj m ->
    match m with
    | Amode (a, _a_hint_lower, _a_hint_upper) -> a
    | Amodevar mv -> zap_to_ceil_morphvar obj mv ~commit:None
    | Amodemeet (a, _a_hint, mvs) ->
      VarMap.fold
        (fun _ mv acc ->
          C.meet obj acc (zap_to_ceil_morphvar obj mv ~commit:None))
        mvs a

  let to_const_exn obj m =
    let floor = get_floor obj m in
    let ceil = get_ceil obj m in
    if C.le obj ceil floor
    then ceil
    else
      Misc.fatal_errorf "mode is not tight: floor = %a, ceil = %a"
        (Fmt.compat (C.print obj))
        floor
        (Fmt.compat (C.print obj))
        ceil

  let to_of_const_exn : type a.
      a C.obj -> (a, allowed * allowed) mode -> (a, allowed * allowed) mode =
   fun obj m ->
    match m with
    | Amode _ -> m
    | Amodevar mv ->
      let a = to_const_exn obj m in
      Amode (a, mlower_hint mv, mupper_hint mv)

  let print : type a l r.
      ?verbose:bool -> a C.obj -> Fmt.formatter -> (a, l * r) mode -> unit =
   fun ?verbose (obj : a C.obj) ppf m ->
    let ceil = get_loose_ceil obj m in
    let floor = get_loose_floor obj m in
    if C.le obj ceil floor
    then C.print obj ppf ceil
    else print_raw ?verbose obj ppf m

  let newvar obj level =
    let u = fresh ~level obj in
    Amodevar (Amorphvar (u, C.id, Id))

  let newvar_above (type a r) (obj : a C.obj) (level : int)
      (m : (a, allowed * r) mode) ~log =
    match disallow_right m with
    | Amode (a, a_hint_lower, _a_hint_upper) ->
      if C.le obj (C.max obj) a
      then Amode (a, Comp_hint.allow_left a_hint_lower, Max), false
      else
        ( Amodevar
            (Amorphvar
               ( fresh ~lower:a
                   ~lower_hint:(Comp_hint.disallow_right a_hint_lower)
                   ~level obj,
                 C.id,
                 Id )),
          true )
    | Amodevar (Amorphvar (v, _, _) as mv) ->
      if v.level <= level
      then
        (* [~lower] is not precise (because [mlower mv] is not precise), but
         it doesn't need to be *)
        ( Amodevar
            (Amorphvar
               ( fresh ~lower:(mlower obj mv) ~lower_hint:(mlower_hint mv)
                   ~vlower:(VarMap.singleton (get_key mv) mv)
                   ~level obj,
                 C.id,
                 Id )),
          true )
      else
        let u = fresh ~level obj in
        let mu = Amorphvar (u, C.id, Id) in
        let ok =
          submode_mvmv ~allow_rigid:false ~log H.Pinpoint.unknown obj mv mu
        in
        assert (Result.is_ok ok);
        allow_right (Amodevar mu), true
    | Amodejoin (a, a_hint, mvs) ->
      if VarMap.for_all (fun _ (Amorphvar (v, _, _)) -> v.level <= level) mvs
      then
        (* [~lower] is not precise here, but it doesn't need to be *)
        ( Amodevar
            (Amorphvar
               ( fresh ~lower:a ~lower_hint:a_hint ~vlower:mvs ~level obj,
                 C.id,
                 Id )),
          true )
      else
        let u = fresh ~level obj in
        let mu = Amorphvar (u, C.id, Id) in
        submode_cmv ~allow_rigid:false obj ~log a a_hint mu |> Result.get_ok;
        VarMap.iter
          (fun _ mv ->
            let ok =
              submode_mvmv ~allow_rigid:false ~log H.Pinpoint.unknown obj mv mu
            in
            assert (Result.is_ok ok))
          mvs;
        allow_right (Amodevar mu), true

  let newvar_below (type a l) (obj : a C.obj) (level : int)
      (m : (a, l * allowed) mode) ~log =
    match disallow_left m with
    | Amode (a, _a_hint_lower, a_hint_upper) ->
      if C.le obj a (C.min obj)
      then Amode (a, Min, Comp_hint.allow_right a_hint_upper), false
      else
        ( Amodevar
            (Amorphvar
               ( fresh ~upper:a
                   ~upper_hint:(Comp_hint.disallow_left a_hint_upper)
                   ~level obj,
                 C.id,
                 Id )),
          true )
    | Amodevar (Amorphvar (v, _, _) as mv) ->
      if v.level < level
      then
        (* [~upper] is not precise (because [mupper mv] is not precise), but
         it doesn't need to be *)
        ( Amodevar
            (Amorphvar
               ( fresh ~upper:(mupper obj mv) ~upper_hint:(mupper_hint mv)
                   ~vupper:(VarMap.singleton (get_key mv) mv)
                   ~level obj,
                 C.id,
                 Id )),
          true )
      else
        let u = fresh ~level obj in
        let mu = Amorphvar (u, C.id, Id) in
        submode_mvmv ~allow_rigid:false H.Pinpoint.unknown obj ~log mu mv
        |> Result.get_ok;
        allow_left (Amodevar mu), true
    | Amodemeet (a, a_hint, mvs) ->
      if VarMap.for_all (fun _ (Amorphvar (v, _, _)) -> v.level < level) mvs
      then
        (* [~upper] is not precise here, but it doesn't need to be *)
        ( Amodevar
            (Amorphvar
               ( fresh ~upper:a ~upper_hint:a_hint ~vupper:mvs ~level obj,
                 C.id,
                 Id )),
          true )
      else
        let u = fresh ~level obj in
        let mu = Amorphvar (u, C.id, Id) in
        submode_mvc ~allow_rigid:false obj ~log mu a a_hint |> Result.get_ok;
        VarMap.iter
          (fun _ mv ->
            submode_mvmv ~allow_rigid:false H.Pinpoint.unknown obj ~log mu mv
            |> Result.get_ok)
          mvs;
        allow_left (Amodevar mu), true

  (** Exposed description of mode variables, used for printing generic mode
      variables *)
  module Desc = struct
    module Var = struct
      type 'a t = 'a var

      type ('b, 'd) t_with_morph =
        | Amorphvar : 'a t * ('a, 'b, 'd) C.morph -> ('b, 'd) t_with_morph

      module Head = struct
        type 'a t =
          { desc_id : int;
            desc_upper : 'a;
            desc_lower : 'a;
            desc_vlower : ('a, left_only) t_with_morph list;
            desc_level : int
          }

        let equal v1 v2 = v1.desc_id = v2.desc_id

        let hash v = Hashtbl.hash v.desc_id
      end

      let force : 'a C.obj -> 'a var -> 'a Head.t =
       fun obj v ->
        let desc_id = v.id in
        let desc_lower =
          get_floor obj
            (Amodevar (Amorphvar (v, C.id, Comp_hint.Morph_hint.Id)))
        in
        let desc_upper =
          get_ceil obj (Amodevar (Amorphvar (v, C.id, Comp_hint.Morph_hint.Id)))
        in
        (* let desc_lower = v.lower in
          let desc_upper = v.upper in *)
        let desc_vlower =
          let f (Amorphvar (a, f, _) : _ morphvar) = Amorphvar (a, f) in
          let vlower = VarMap.map f v.vlower in
          var_map_to_list vlower
        in
        let desc_level = effective_level v in
        { desc_id; desc_lower; desc_upper; desc_vlower; desc_level }
    end

    type ('b, 'd) morphvar =
      | Amorphvar : 'a Var.Head.t * ('a, 'b, 'd) C.morph -> ('b, 'd) morphvar

    type ('a, 'd) t =
      | Amode : 'a -> ('a, 'l * 'r) t
      | Amodevar : ('a, 'd) morphvar -> ('a, 'd) t
      | Amodejoin :
          'a * ('a, 'l * disallowed) morphvar list
          -> ('a, 'l * disallowed) t
      | Amodemeet :
          'a * ('a, disallowed * 'r) morphvar list
          -> ('a, disallowed * 'r) t

    let equal_morphvar : type a l r.
        a C.obj -> (a, l * r) morphvar -> (a, l * r) morphvar -> bool =
     fun obj (Amorphvar (v1, m1)) (Amorphvar (v2, m2)) ->
      let c = C.compare_morph obj m1 m2 in
      c = 0 && Var.Head.equal v1 v2

    let equal : type a l r. a C.obj -> (a, l * r) t -> (a, l * r) t -> bool =
     fun obj m1 m2 ->
      match m1, m2 with
      | Amode a1, Amode a2 -> C.equal obj a1 a2
      | Amodevar mv1, Amodevar mv2 -> equal_morphvar obj mv1 mv2
      | Amodejoin (a1, mv1), Amodejoin (a2, mv2) ->
        C.equal obj a1 a2 && List.for_all2 (equal_morphvar obj) mv1 mv2
      | Amodemeet (a1, mv1), Amodemeet (a2, mv2) ->
        C.equal obj a1 a2 && List.for_all2 (equal_morphvar obj) mv1 mv2
      | _, _ -> false

    let print_var : type a. a C.obj -> Fmt.formatter -> a Var.Head.t -> unit =
     fun obj ppf { desc_id; desc_upper; desc_lower; desc_level } ->
      Fmt.fprintf ppf "%x<%d>[%a--%a]" desc_id desc_level (C.print obj)
        desc_lower (C.print obj) desc_upper

    let print_morphvar : type a l r.
        a C.obj -> Fmt.formatter -> (a, l * r) morphvar -> unit =
     fun dst ppf mv ->
      let (Amorphvar (v, f)) = mv in
      let src = C.src dst f in
      Fmt.fprintf ppf "%a(%a)" (C.print_morph dst) f (print_var src) v

    let print : type a l r. a C.obj -> Fmt.formatter -> (a, l * r) t -> unit =
     fun obj ppf m ->
      match m with
      | Amode a -> C.print obj ppf a
      | Amodevar mv -> print_morphvar obj ppf mv
      | Amodejoin (a, mvs) ->
        Fmt.fprintf ppf "join(%a,%a)" (C.print obj) a
          (Fmt.pp_print_list
             ~pp_sep:(fun ppf () -> Fmt.fprintf ppf ",")
             (print_morphvar obj))
          mvs
      | Amodemeet (a, mvs) ->
        Fmt.fprintf ppf "meet(%a,%a)" (C.print obj) a
          (Fmt.pp_print_list
             ~pp_sep:(fun ppf () -> Fmt.fprintf ppf ",")
             (print_morphvar obj))
          mvs
  end

  let desc_morphvar : type a l r.
      a C.obj -> (a, l * r) morphvar -> (a, l * r) Desc.morphvar =
   fun dst (Amorphvar (v, f, _)) ->
    let src = C.src dst f in
    let v = Desc.Var.force src v in
    Desc.Amorphvar (v, f)

  let desc : type a l r. a C.obj -> (a, l * r) mode -> (a, l * r) Desc.t =
   fun dst m ->
    match m with
    | Amode (a, _, _) -> Desc.Amode a
    | Amodevar mv -> Desc.Amodevar (desc_morphvar dst mv)
    | Amodejoin (a, _, mvs) ->
      Desc.Amodejoin (a, var_map_to_list (VarMap.map (desc_morphvar dst) mvs))
    | Amodemeet (a, _, mvs) ->
      Desc.Amodemeet (a, var_map_to_list (VarMap.map (desc_morphvar dst) mvs))
end
[@@inline always]
