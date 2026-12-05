(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*  Xavier Leroy and Jerome Vouillon, projet Cristal, INRIA Rocquencourt  *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@tested]

(* Operations on core types *)

open Misc
open Asttypes
open Types
open Data_types
open Btype
open Errortrace
open Mode
open Local_store

let debug_ikind_crossing_mismatch =
  Sys.getenv_opt "OXCAML_IKIND_CROSSING_MISMATCH" <> None

(*
   General notes
   =============
   - As much sharing as possible should be kept : it makes types
     smaller and better abbreviated.
     When necessary, some sharing can be lost. Types will still be
     printed correctly (+++ TO DO...), and abbreviations defined by a
     class do not depend on sharing thanks to constrained
     abbreviations. (Of course, even if some sharing is lost, typing
     will still be correct.)
   - All nodes of a type have a level : that way, one knows whether a
     node need to be duplicated or not when instantiating a type.
   - Levels of a type are decreasing (generic level being considered
     as greatest).
   - The level of a type constructor is superior to the binding
     time of its path.
   - Recursive types without limitation should be handled (even if
     there is still an occur check). This avoid treating specially the
     case for objects, for instance. Furthermore, the occur check
     policy can then be easily changed.
*)

(**** Errors ****)

(* There are two classes of errortrace-related exceptions: *traces* and
   *errors*.  The former, whose names end with [_trace], contain
   [Errortrace.trace]s, representing traces that are currently being built; they
   are local to this file.  All the internal functions that implement
   unification, type equality, and moregen raise trace exceptions.  Once we are
   done, in the top level functions such as [unify], [equal], and [moregen], we
   catch the trace exceptions and transform them into the analogous error
   exception.  This indicates that we are done building the trace, and expect
   the error to flow out of unification, type equality, or moregen into
   surrounding code (with some few exceptions when these top-level functions are
   used as building blocks elsewhere.)  Only the error exceptions are exposed in
   [ctype.mli]; the trace exceptions are an implementation detail.  Any trace
   exception that escapes from a function in this file is a bug. *)

exception Unify_trace    of unification trace
exception Equality_trace of comparison  trace
exception Moregen_trace  of comparison  trace

exception Unify    of unification_error
exception Equality of equality_error
exception Moregen  of moregen_error
exception Subtype  of Subtype.error

exception Escape of type_expr escape

(* For local use: throw the appropriate exception.  Can be passed into local
   functions as a parameter *)
type _ trace_exn =
| Unify    : unification trace_exn
| Moregen  : comparison  trace_exn
| Equality : comparison  trace_exn

let raise_trace_for
      (type variant)
      (tr_exn : variant trace_exn)
      (tr     : variant trace) : 'a =
  match tr_exn with
  | Unify    -> raise (Unify_trace    tr)
  | Equality -> raise (Equality_trace tr)
  | Moregen  -> raise (Moregen_trace  tr)

(* Uses of this function are a bit suspicious, as we usually want to maintain
   trace information; sometimes it makes sense, however, since we're maintaining
   the trace at an outer exception handler. *)
let raise_unexplained_for tr_exn =
  raise_trace_for tr_exn []

let raise_for tr_exn e =
  raise_trace_for tr_exn [e]

(* Thrown from [moregen_kind] *)
exception Public_method_to_private_method

let escape kind = {kind; context = None}
let escape_exn kind = Escape (escape kind)
let scope_escape_exn ty = escape_exn (Equation ty)
let raise_escape_exn kind = raise (escape_exn kind)
let raise_scope_escape_exn ty = raise (scope_escape_exn ty)

exception Tags of label * label

let () =
  let open Format_doc in
  Location.register_error_of_exn
    (function
      | Tags (l, l') ->
          let pp_tag ppf s = fprintf ppf "`%s" s in
          let inline_tag = Misc.Style.as_inline_code pp_tag in
          Some
            Location.
              (errorf ~loc:(in_file !input_name)
                 "In this program,@ variant constructors@ %a and %a@ \
                  have the same hash value.@ Change one of them."
                 inline_tag l inline_tag l'
              )
      | _ -> None
    )

exception Cannot_expand

exception Cannot_apply

exception Cannot_subst

exception Cannot_unify_universal_variables

exception Out_of_scope_universal_variable

exception Incompatible

(**** Control tracing of GADT instances *)

let trace_gadt_instances = ref false
let check_trace_gadt_instances ?(force=false) env =
  not !trace_gadt_instances && (force || Env.has_local_constraints env) &&
  (trace_gadt_instances := true; cleanup_abbrev (); true)

let reset_trace_gadt_instances b =
  if b then trace_gadt_instances := false

let wrap_trace_gadt_instances ?force env f x =
  let b = check_trace_gadt_instances ?force env in
  Misc.try_finally (fun () -> f x)
    ~always:(fun () -> reset_trace_gadt_instances b)

(**** Abbreviations without parameters ****)
(* Shall reset after generalizing *)

let simple_abbrevs = ref Mnil

let proper_abbrevs tl abbrev =
  if tl <> [] || !trace_gadt_instances || !Clflags.principal
  then abbrev
  else simple_abbrevs

(**** Type level management ****)

let current_level = s_ref 0
let nongen_level = s_ref 0
let global_level = s_ref 0
let saved_level = s_ref []


(* merlin specific *)
type levels =
    { current_level: int;
      nongen_level: int;
      global_level: int; (* level assigned to a fresh 'a in user code *)
      saved_level: (int * int) list;
    }
let save_levels () =
  { current_level = !current_level;
    nongen_level = !nongen_level;
    global_level = !global_level;
    saved_level = !saved_level }
let set_levels l =
  current_level := l.current_level;
  nongen_level := l.nongen_level;
  global_level := l.global_level;
  saved_level := l.saved_level
(* end merlin specific *)

let get_current_level () = !current_level
let init_def level = current_level := level; nongen_level := level
let begin_def () =
  saved_level := (!current_level, !nongen_level) :: !saved_level;
  incr current_level; nongen_level := !current_level
let begin_class_def () =
  saved_level := (!current_level, !nongen_level) :: !saved_level;
  incr current_level
let raise_nongen_level () =
  saved_level := (!current_level, !nongen_level) :: !saved_level;
  nongen_level := !current_level
let end_def () =
  let (cl, nl) = List.hd !saved_level in
  saved_level := List.tl !saved_level;
  current_level := cl; nongen_level := nl
let create_scope () =
  let level = !current_level + 1 in
  init_def level;
  level

let wrap_end_def f = Misc.try_finally f ~always:end_def

let mark_persistent_in_quotations env =
  let scope = !current_level in
  (* Create a new scope to make sure we only capture what came before *)
  let _ = create_scope () in
  Env.mark_persistent_in_quotations ~scope env

(* [with_local_level_gen] handles both the scoping structure of levels
   and automatic generalization through pools (cf. btype.ml) *)
let with_local_level_gen ~begin_def ~structure ?before_generalize f =
  begin_def ();
  let level = !current_level in
  let result, pool, sort_pool =
    with_new_pool ~level:!current_level begin fun () ->
      let result = wrap_end_def f in
      Option.iter (fun g -> g result) before_generalize;
      result
    end
  in
  simple_abbrevs := Mnil;
  (* Nodes in [pool] were either created by the above calls to [f]
     and [before_generalize], or they were created before, generalized,
     and then added to the pool by [update_level].
     In the latter case, their level was already kept for backtracking
     by a call to [set_level] inside [update_level].
     Since backtracking can only go back to a snapshot taken before [f] was
     called, this means that either they did not exists in that snapshot,
     or that they original level is already stored, so that there is no need
     to register levels for backtracking when we change them with
     [Transient_expr.set_level] here *)
  List.iter begin fun ty ->
    (* Already generic nodes are not tracked *)
    if ty.level = generic_level then () else
    match ty.desc with
    | Tvar _ when structure ->
        (* In structure mode, we do do not generalize type variables,
           so we need to lower their level, and move them to an outer pool.
           The goal of this mode is to allow unsharing inner nodes
           without introducing polymorphism *)
        if ty.level >= level then Transient_expr.set_level ty !current_level;
        add_to_pool ~level:ty.level ty
    | Tlink _ -> ()
        (* If a node is no longer used as representative, no need
           to track it anymore *)
    | _ ->
        if ty.level < level then
          (* If a node was introduced locally, but its level was lowered
             through unification, keeping that node as representative,
             then we need to move it to an outer pool. *)
          add_to_pool ~level:ty.level ty
        else begin
          (* Generalize all remaining nodes *)
          Transient_expr.set_level ty generic_level;
          match ty.desc with
          | Tconstr (_, _, abbrev) when structure ->
              (* In structure mode, we drop abbreviations, as the goal of
                 this mode is to reduce sharing *)
              abbrev := Mnil
          | Tarrow ((_, marg, mret), _, _, _) when not structure ->
              With_locality.generalize_topology
                ~current_level:!current_level
                marg;
              With_locality.generalize_topology
                ~current_level:!current_level
                mret
          | _ -> ()
        end
  end pool;
  List.iter begin fun s ->
    let open Jkind_types.Sort in
    (* In contrast to types, which can be generalised implicitly, sort variables
       need to be explicitly generalized and instantiated in [Typecore].
       Hence, we lower all non-generic variables like type variables
       in [structure] mode. *)
    iter_var s ~f:(fun v ->
      let t = of_var v in
      if get_level t >= subject_level then () else
      begin match update_level !current_level t with
      | Ok () -> ()
      | Error Rigid ->
        Misc.fatal_error "Ctype.with_local_level_gen: rigid sort variable"
          [@untested] (* Not reached: needs a rigid sort variable to lower *)
      | Error (Escape _) ->
        Misc.fatal_error "Ctype.with_local_level_gen: kind escape"
          [@untested] (* Not reached: needs a local kind to escape here *)
      end;
      add_to_sort_pool ~level:(get_level t) t)
  end sort_pool;
  result

let with_local_level_generalize ~before_generalize f =
  with_local_level_gen ~begin_def ~structure:false ~before_generalize f
let with_local_level_generalize_if cond ~before_generalize f =
  if cond then with_local_level_generalize ~before_generalize f else f ()
let with_local_level_generalize_structure ~before_generalize f =
  with_local_level_gen ~begin_def ~structure:true ~before_generalize f
let with_local_level_generalize_structure_if cond ~before_generalize f =
  if cond then
    with_local_level_generalize_structure ~before_generalize f
  else f ()
let with_local_level_generalize_structure_if_principal ~before_generalize f =
  if !Clflags.principal then
    with_local_level_generalize_structure ~before_generalize f
  else f ()
let with_local_level_generalize_for_class ~before_generalize f =
  with_local_level_gen
    ~begin_def:begin_class_def ~structure:false ~before_generalize f

let with_local_level ?post f =
  begin_def ();
  let result = wrap_end_def f in
  Option.iter (fun g -> g result) post;
  result
let with_local_level_if cond f ~post =
  if cond then with_local_level f ~post else f ()
let with_local_level_iter f ~post =
  begin_def ();
  let (result, l) = wrap_end_def f in
  List.iter post l;
  result
let with_local_level_iter_if cond f ~post =
  if cond then with_local_level_iter f ~post else fst (f ())
let with_local_level_if_principal f ~post =
  with_local_level_if !Clflags.principal f ~post
let with_local_level_iter_if_principal f ~post =
  with_local_level_iter_if !Clflags.principal f ~post
let with_level ~level f =
  begin_def (); init_def level;
  wrap_end_def f
let with_level_if cond ~level f =
  if cond then with_level ~level f else f ()

let with_local_level_for_class ?post f =
  begin_class_def ();
  let result = wrap_end_def f in
  Option.iter (fun g -> g result) post;
  result

let with_raised_nongen_level f =
  raise_nongen_level ();
  wrap_end_def f


let reset_global_level () =
  global_level := !current_level
let increase_global_level () =
  let gl = !global_level in
  global_level := !current_level;
  gl
let restore_global_level gl =
  global_level := gl

(**** Some type creators ****)

(* Re-export generic type creators *)

let newty desc              = newty2 ~level:!current_level desc
let new_scoped_ty scope desc = newty3 ~level:!current_level ~scope desc

let newvar ?name jkind =
  newty2 ~level:!current_level (Tvar { name; jkind })
let new_rep_var ?name ~why () =
  let jkind, sort = Jkind.of_new_sort_var ~why ~level:!current_level in
  newvar ?name jkind, sort
let newvar2 ?name level jkind = newty2 ~level (Tvar { name; jkind })
let new_global_var ?name jkind =
  newty2 ~level:!global_level (Tvar { name; jkind })
let newstub ~scope jkind =
  newty3 ~level:!current_level ~scope (Tvar { name = None; jkind })

let newobj fields      = newty (Tobject (fields, ref None))

let newconstr path tyl = newty (Tconstr (path, tyl, ref Mnil))

let newmono ty = newty (Tpoly(ty, []))

let none = newty (Ttuple [])                (* Clearly ill-formed type *)

(**** Control variable stage in inference *)

let rec update_variable_stage stage_offset ty name jkind =
  if stage_offset = 0 then ()
  else if stage_offset < 0 then begin
    let v = newvar2 ?name (get_level ty) jkind in
    link_type ty (new_quote_ty v);
    update_variable_stage (stage_offset + 1) v name jkind
  end else begin
    let v = newvar2 ?name (get_level ty) jkind in
    link_type ty (new_splice_ty v);
    update_variable_stage (stage_offset - 1) v name jkind
  end

(**** information for [Typecore.unify_pat_*] ****)

module Pattern_env : sig
  type t = private
    { mutable env : Env.t;
      equations_scope : int;
      in_counterexample : bool;
      is_lpoly : bool; }
  val make:
    ?is_lpoly:bool
    -> Env.t -> equations_scope:int
    -> in_counterexample:bool -> t
  val copy: ?equations_scope:int -> t -> t
  val set_env: t -> Env.t -> unit
end = struct
  type t =
    { mutable env : Env.t;
      equations_scope : int;
      in_counterexample : bool;
      is_lpoly : bool; }
  let make ?(is_lpoly=false) env ~equations_scope ~in_counterexample =
    { env;
      equations_scope;
      in_counterexample;
      is_lpoly; }
  let copy ?equations_scope penv =
    let equations_scope =
      match equations_scope with None -> penv.equations_scope | Some s -> s in
    { penv with equations_scope }
  let set_env penv env = penv.env <- env
end

(**** unification mode ****)

type unification_environment =
  | Expression of
      { env : Env.t;
        in_subst : bool; }
    (* normal unification mode *)
  | Pattern of
      { penv : Pattern_env.t;
        equated_types : TypePairs.t;
        assume_injective : bool;
        unify_eq_set : TypePairs.t;
        pattern_stage : Env.stage; }
    (* GADT constraint unification mode:
       only used for type indices of GADT constructors
       during pattern matching.
       This allows adding local constraints. *)

let get_env = function
  | Expression {env} -> env
  | Pattern {penv} -> penv.env

let set_env uenv env =
  match uenv with
  | Expression _ ->
      invalid_arg "Ctype.set_env" [@untested] (* pattern mode only *)
  | Pattern {penv} -> Pattern_env.set_env penv env

let in_pattern_mode = function
  | Expression _ -> false
  | Pattern _ -> true

let get_equations_scope = function
  | Expression _ -> (invalid_arg "Ctype.get_equations_scope" [@untested])
  | Pattern r -> r.penv.equations_scope

let order_type_pair t1 t2 =
  if get_id t1 <= get_id t2 then (t1, t2) else (t2, t1)

let add_type_equality uenv t1 t2 =
  match uenv with
  | Expression _ -> (invalid_arg "Ctype.add_type_equality" [@untested])
  | Pattern r -> TypePairs.add r.unify_eq_set (order_type_pair t1 t2)

let unify_eq uenv t1 t2 =
  eq_type t1 t2 ||
  match uenv with
  | Expression _ -> false
  | Pattern r -> TypePairs.mem r.unify_eq_set (order_type_pair t1 t2)

(* unification during type constructor expansion:
   This mode disables the propagation of the level and scope of
   the row variable to the whole type during the unification.
   (see unify_{row, fields} and PR #11771) *)
let in_subst_mode = function
  | Expression {in_subst} -> in_subst
  | Pattern _ -> false

let can_generate_equations = function
  | Expression _ -> false
  | Pattern { penv; pattern_stage } ->
    Env.stage penv.env >= pattern_stage

(* Can only be called when generate_equations is true.  Tracks equations only to
   improve error messages. *)
let record_equation uenv t1 t2 =
  match uenv with
  | Expression _ ->
      invalid_arg "Ctype.record_equation" [@untested] (* pattern mode only *)
  | Pattern { equated_types } ->
      TypePairs.add equated_types (t1, t2)

let can_assume_injective = function
  | Expression _ -> false [@untested] (* if [can_generate_equations] *)
  | Pattern { assume_injective } -> assume_injective

let in_counterexample uenv =
  match uenv with
  | Expression _ -> false
  | Pattern { penv } -> penv.in_counterexample

let allow_recursive_equations uenv =
  !Clflags.recursive_types || in_counterexample uenv

(* Though without_* functions can be in a direct style,
   CPS clarifies the structure of the code better. *)
let without_assume_injective uenv f =
  match uenv with
  | Expression _ as uenv -> f uenv [@untested] (* pattern mode only *)
  | Pattern r -> f (Pattern { r with assume_injective = false })

(* In type checking, we only use [decr_stage] when we observe a spliced type.
   [Env.enter_splice] only fails when the splice would be initial-stage. Hence,
   no legitimate errors will ever be raised there and we can omit the [loc].

   For sanity, we have an extra assertion here. It fails when we [decr_stage]
   in a context where we lost track of the original stage or a bug in typing
   resulted in a mis-staged type expression.
   While unlikely, this can indicate a soundness bug if we have access to
   a local constraint (GADT equation) from the wrong stage. *)
let decr_stage env =
  if Int.equal 0 (Env.stage env :> int) then
    (fatal_errorf "Ctype.decr_stage: Stage decreased below the meta stage"
     [@untested]);
  Env.enter_splice ~loc:Location.none env

let incr_stage env =
  Env.enter_quote env

let iter_type_expr_with_stages f env fm ty =
  match get_desc ty with
  | Tquote ty ->
    f (incr_stage env) ty
  | Tsplice ty ->
    f (decr_stage env) ty
  | Tquote_eval ty ->
    f (incr_stage env) ty
  | _ ->
    iter_type_expr (f env) fm ty

let fold_type_expr_with_stages f env fm init ty =
  match get_desc ty with
  | Tquote ty ->
    f (incr_stage env) init ty
  | Tsplice ty ->
    f (decr_stage env) init ty
  | Tquote_eval ty ->
    f (incr_stage env) init ty
  | _ ->
    fold_type_expr (f env) fm init ty

(* CR metaprogramming jbachurski: We use this to adjust the environment while
   printing error messages. The original type may have been well-staged,
   but since we always print (non-unification) errors at stage 0, we should
   at least make sure nothing explodes if we find a splice (that would have
   been fine were the type at stage 1).

   The right way to address this is to track the stage in errors. With that
   done, this function can be removed, and some GADT-related errors improve.
   This is tracked by ticket 6726. *)
let contains_initial_stage_splice stage ty =
  let visited = ref TypeSet.empty in
  let rec loop acc ty =
    if TypeSet.mem ty !visited then false else begin
      visited := TypeSet.add ty !visited;
      let offset =
        match get_desc ty with
        | Tquote _ -> +1
        | Tsplice _ -> -1
        | Tquote_eval _ -> +1
        | _ -> 0
      in
      fold_type_expr
        (fun x y -> x || loop (acc + offset) y)
        (fun a _ -> a)
        (acc < 0) ty
    end
  in
  loop stage ty

(* Update unification environment stage *)
let unify_with_incr_stage uenv f =
  match uenv with
  | Expression e ->
    f (Expression { e with env = incr_stage e.env })
  | Pattern p ->
    Pattern_env.set_env p.penv (incr_stage p.penv.env);
    try
      let x = f (Pattern p) in
      Pattern_env.set_env p.penv (decr_stage p.penv.env);
      x
    with exn ->
      Pattern_env.set_env p.penv (decr_stage p.penv.env);
      raise exn

let unify_with_decr_stage uenv f =
  match uenv with
  | Expression e ->
    f (Expression { e with env = decr_stage e.env })
  | Pattern p ->
    Pattern_env.set_env p.penv (decr_stage p.penv.env);
    try
      let x = f (Pattern p) in
      Pattern_env.set_env p.penv (incr_stage p.penv.env);
      x
    with exn ->
      Pattern_env.set_env p.penv (incr_stage p.penv.env);
      raise exn

(* Unification generally must check that the jkinds of the two types being
   unified agree.  However, sometimes we need to delay these jkind
   checks, and this is tracked by the [jkind_unification_mode] in [lmode].

   - [Perform_checks] is the usual case where we just do the checks.

   - [Delay_checks] is for when we want to delay checks to be performed later.
     Unification sometimes occurs before the checking for circular /
     ill-founded types.  Jkind checking does things that blow up on those
     types.  So we save the checks that would be done and do them after the
     circularity checking.
*)
type jkind_unification_mode =
  | Perform_checks
  | Delay_checks of (type_expr * jkind_r) list ref

let lmode = ref Perform_checks

let delay_jkind_checks_in f =
  let r = ref [] in
  Misc.protect_refs [Misc.R (lmode, Delay_checks r)] f;
  !r

(*** Checks for type definitions ***)

let rec in_current_module = function
  | Path.Pident _ -> true
  | Path.Pdot _ | Path.Papply _ -> false
  | Path.Pextra_ty (p, _) -> in_current_module p

let in_pervasives p =
  in_current_module p &&
  try ignore (Env.find_type p (Lazy.force Env.initial)); true
  with Not_found -> false

let is_datatype decl=
  match decl.type_kind with
  | Type_record _ | Type_record_unboxed_product _ | Type_variant _
  | Type_open -> true
  | Type_abstract _ -> false


                  (**********************************************)
                  (*  Miscellaneous operations on object types  *)
                  (**********************************************)

(* Note:
   We need to maintain some invariants:
   * cty_self must be a Tobject
   * ...
*)

(**** Object field manipulation. ****)

let object_fields ty =
  match get_desc ty with
    Tobject (fields, _) -> fields
  | _                   -> assert false (* callers pass an object *)

let flatten_fields ty =
  let rec flatten l ty =
    match get_desc ty with
      Tfield(s, k, ty1, ty2) ->
        flatten ((s, k, ty1)::l) ty2
    | _ ->
        (l, ty)
  in
    let (l, r) = flatten [] ty in
    (List.sort (fun (n, _, _) (n', _, _) -> compare n n') l, r)

let build_fields level =
  List.fold_right
    (fun (s, k, ty1) ty2 -> newty2 ~level (Tfield(s, k, ty1, ty2)))

let associate_fields fields1 fields2 =
  let rec associate p s s' =
    function
      (l, []) ->
        (List.rev p, (List.rev s) @ l, List.rev s')
    | ([], l') ->
        (List.rev p, List.rev s, (List.rev s') @ l')
    | ((n, k, t)::r, (n', k', t')::r') when n = n' ->
        associate ((n, k, t, k', t')::p) s s' (r, r')
    | ((n, k, t)::r, ((n', _k', _t')::_ as l')) when n < n' ->
        associate p ((n, k, t)::s) s' (r, l')
    | (((_n, _k, _t)::_ as l), (n', k', t')::r') (* when n > n' *) ->
        associate p s ((n', k', t')::s') (l, r')
  in
  associate [] [] [] (fields1, fields2)

(**** Check whether an object is open ****)

(* +++ The abbreviation should eventually be expanded *)
let rec object_row ty =
  match get_desc ty with
    Tobject (t, _)     -> object_row t
  | Tfield(_, _, _, t) -> object_row t
  | _ -> ty

let opened_object ty =
  match get_desc (object_row ty) with
  | Tvar _  | Tunivar _ | Tconstr _ -> true
  | _                               -> false

let concrete_object ty =
  match get_desc (object_row ty) with
  | Tvar _             -> false [@untested] (* [mcomp_fields] asserts *)
  | _                  -> true

(**** Row variable of an object type ****)

let rec fields_row_variable ty =
  match get_desc ty with
  | Tfield (_, _, _, ty) -> fields_row_variable ty
  | Tvar _               -> ty
  | _                    ->
      assert false (* object rows end in a variable *)

(**** Object name manipulation ****)
(* +++ Bientot obsolete *)

let set_object_name id params ty =
  match get_desc ty with
  | Tobject (fi, nm) ->
      let rv = fields_row_variable fi in
      set_name nm (Some (Path.Pident id, rv::params))
  | Tconstr (_, _, _) -> ()
  | _ -> fatal_error "Ctype.set_object_name" [@untested]

let remove_object_name ty =
  match get_desc ty with
    Tobject (_, nm)   -> set_name nm None
  | Tconstr (_, _, _) -> ()
  | _                 -> fatal_error "Ctype.remove_object_name" [@untested]

                  (*******************************************)
                  (*  Miscellaneous operations on row types  *)
                  (*******************************************)

let sort_row_fields = List.sort (fun (p,_) (q,_) -> compare p q)

let rec merge_rf r1 r2 pairs fi1 fi2 =
  match fi1, fi2 with
    (l1,f1 as p1)::fi1', (l2,f2 as p2)::fi2' ->
      if l1 = l2 then merge_rf r1 r2 ((l1,f1,f2)::pairs) fi1' fi2' else
      if l1 < l2 then merge_rf (p1::r1) r2 pairs fi1' fi2 else
      merge_rf r1 (p2::r2) pairs fi1 fi2'
  | [], _ -> (List.rev r1, List.rev_append r2 fi2, pairs)
  | _, [] -> (List.rev_append r1 fi1, List.rev r2, pairs)

let merge_row_fields fi1 fi2 =
  match fi1, fi2 with
    [], _ | _, [] -> (fi1, fi2, [])
  | [p1], _ when not (List.mem_assoc (fst p1) fi2) -> (fi1, fi2, [])
  | _, [p2] when not (List.mem_assoc (fst p2) fi1) -> (fi1, fi2, [])
  | _ -> merge_rf [] [] [] (sort_row_fields fi1) (sort_row_fields fi2)

let rec filter_row_fields erase = function
    [] -> []
  | (_l,f as p)::fi ->
      let fi = filter_row_fields erase fi in
      match row_field_repr f with
        Rabsent -> fi
      | Reither(_,_,false) when erase ->
          link_row_field_ext ~inside:f rf_absent; fi
      | _ -> p :: fi

(* Ensure all mode variables are fully determined *)
let remove_mode_and_jkind_variables ~zap_scope ty =
  let visited = ref TypeSet.empty in
  let rec go ty =
    if TypeSet.mem ty !visited then () else begin
      visited := TypeSet.add ty !visited;
      match get_desc ty with
      | Tvar { jkind } -> Jkind.default_to_scannable jkind
      | Tunivar { jkind } -> Jkind.default_to_scannable jkind
      | Tarrow ((_,marg,mret),targ,tret,_) ->
         if Language_extension.(is_at_least Mode_polymorphism Alpha) then begin
          With_locality.add_mode_to_zap_scope ~arg:true marg zap_scope;
          With_locality.add_mode_to_zap_scope ~arg:false mret zap_scope
         end else begin
          With_locality.zap_to_legacy_force ~arg:true marg |> ignore;
          With_locality.zap_to_legacy_force ~arg:false mret |> ignore
         end;
         go targ; go tret
      | _ -> iter_type_expr go (Fun.const ()) ty
    end
  in go ty

                    (**************************************)
                    (*  Check genericity of type schemes  *)
                    (**************************************)

type variable_kind = Row_variable | Type_variable
exception Non_closed of type_expr * variable_kind

(* [free_vars] walks over the variables of the input type expression. It
   is used for several different things in the type-checker, with the
   following bells and whistles:
   - If [env] is Some typing environment, types in the environment
     are expanded to check whether the apparently-free variable would vanish
     during expansion.
   - We do not count "virtual" free variables -- free variables stored in
     the abbreviation of an object type that has been expanded (we store
     the abbreviations for use when displaying the type).

   [free_vars] accumulates its answer in a monoid-like structure, with
   an initial element [init] and a combining function [add_one], passing
   [add_one] information about whether the variable is a normal type variable
   or a row variable. [add_one] also received jkind information about [Tvar]s
   (but not [Tconstr]s that are expanded).

   It is marked [@inline] so that calls to [add_one] are not indirect.
 *)
let[@inline] free_vars ~init ~add_one ?env mark tys =
  let rec fv ~kind acc ty =
    if not (try_mark_node mark ty) then acc
    else match get_desc ty, env with
      | Tvar { jkind; _ }, _ ->
          add_one ty (Some jkind) kind acc
      | Tconstr (path, tl, _), Some env ->
          let acc =
            match Env.find_type_expansion path env with
            | exception Not_found -> acc
            | (_, body, _) ->
                if get_level body = generic_level then acc
                else add_one ty None kind acc
          in
          List.fold_left (fv ~kind:Type_variable) acc tl
      | Tobject (ty, _), _ ->
          (* ignoring the second parameter of [Tobject] amounts to not
             counting "virtual free variables". *)
          fv ~kind:Row_variable acc ty
      | Tfield (_, _, ty1, ty2), _ ->
          let acc = fv ~kind:Type_variable acc ty1 in
          fv ~kind:Row_variable acc ty2
      | Tvariant row, _ ->
          let acc = fold_row (fv ~kind:Type_variable) acc row in
          if static_row row then acc
          else fv ~kind:Row_variable acc (row_more row)
      | _    ->
          fold_type_expr (fv ~kind) (fun acc _ -> acc) acc ty
  in
  List.fold_left (fv ~kind:Type_variable) init tys

let free_variables ?env ty =
  let add_one ty _jkind _kind acc = ty :: acc in
  with_type_mark (fun mark -> free_vars ~init:[] ~add_one ?env mark [ty])

let free_variables_list ?env tyl =
  let add_one ty _jkind _kind acc = ty :: acc in
  with_type_mark (fun mark -> free_vars ~init:[] ~add_one ?env mark tyl)

let free_non_row_variables_of_list tyl =
  let add_one ty _jkind kind acc =
    match kind with
    | Type_variable -> ty :: acc
    | Row_variable -> acc
  in
  with_type_mark (fun mark -> free_vars ~init:[] ~add_one mark tyl)

let free_variable_set_of_list env tys =
  let add_one ty jkind _kind acc =
    match jkind with
    | None -> (* not a Tvar *) acc
    | Some _jkind -> TypeSet.add ty acc
  in
  with_type_mark (fun mark ->
    free_vars ~init:TypeSet.empty ~add_one ~env mark tys)

let exists_free_variable f ty =
  let exception Exists in
  let add_one ty jkind _kind _acc =
    match jkind with
    | Some jkind when f ty jkind -> raise Exists
    | Some _ -> ()
    | None ->
      assert false
      (* this only happens passing ~env to [free_vars] *)
  in
  with_type_mark (fun mark ->
    try free_vars ~init:() ~add_one mark [ty]; false
    with Exists -> true)

let closed_type ?env mark ty =
  let add_one ty _jkind kind _acc = raise (Non_closed (ty, kind)) in
  free_vars ~init:() ~add_one ?env mark [ty]

let closed_type_expr ?env ty =
  with_type_mark (fun mark ->
    try closed_type ?env mark ty; true
    with Non_closed _ -> false)

let close_type ~zap_scope mark ty =
  remove_mode_and_jkind_variables ~zap_scope ty;
  closed_type mark ty

let closed_parameterized_type params ty =
  with_type_mark begin fun mark ->
    List.iter (mark_type mark) params;
    try
      With_locality.with_zap_scope
        (fun ~zap_scope -> close_type ~zap_scope mark ty);
    true with Non_closed _ -> false
  end

let closed_type_decl ~zap_scope decl =
  with_type_mark begin fun mark -> try
    List.iter (mark_type mark) decl.type_params;
    List.iter (remove_mode_and_jkind_variables ~zap_scope) decl.type_params;
    begin match decl.type_kind with
      Type_abstract _ ->
        ()
    | Type_variant (v, _rep, _) ->
        List.iter
          (fun {cd_args; cd_res; _} ->
            match cd_res with
            | Some res_ty ->
                (* gadts cannot have free type variables, but they might
                   have undefaulted sort variables; these lines default
                   them. Test case: typing-layouts-gadt-sort-var/test.ml *)
                begin match cd_args with
                | Cstr_tuple l -> List.iter (fun ca ->
                    remove_mode_and_jkind_variables ~zap_scope ca.ca_type) l
                | Cstr_record l -> List.iter (fun l ->
                    remove_mode_and_jkind_variables ~zap_scope l.ld_type) l
                end;
                remove_mode_and_jkind_variables ~zap_scope res_ty
            | None ->
              List.iter (close_type mark ~zap_scope)
                (tys_of_constr_args cd_args)
          )
          v
    | Type_record(r, _rep, _) ->
        List.iter (fun l -> close_type mark ~zap_scope l.ld_type) r
    | Type_record_unboxed_product(r, _rep, _) ->
        List.iter (fun l -> close_type mark ~zap_scope l.ld_type) r
    | Type_open -> ()
    end;
    begin match decl.type_manifest with
      None    -> ()
    | Some ty -> close_type mark ~zap_scope ty
    end;
    None
  with Non_closed (ty, _) ->
    Some ty
  end

let closed_extension_constructor ~zap_scope ext =
  with_type_mark begin fun mark -> try
    List.iter (mark_type mark) ext.ext_type_params;
    begin match ext.ext_ret_type with
    | Some res_ty ->
        (* gadts cannot have free type variables, but they might
           have undefaulted sort variables; these lines default
           them. Test case: typing-layouts-gadt-sort-var/test_extensible.ml *)
        iter_type_expr_cstr_args
          (remove_mode_and_jkind_variables ~zap_scope)
          ext.ext_args;
        remove_mode_and_jkind_variables ~zap_scope res_ty
    | None ->
        iter_type_expr_cstr_args (close_type mark ~zap_scope) ext.ext_args
    end;
    None
  with Non_closed (ty, _) ->
    Some ty
  end

type closed_class_failure = {
  free_variable: type_expr * variable_kind;
  meth: string;
  meth_ty: type_expr;
}
exception CCFailure of closed_class_failure

let closed_class ~zap_scope params sign =
  with_type_mark begin fun mark ->
  List.iter (mark_type mark) params;
  mark_node mark sign.csig_self_row;
  try
    Meths.iter
      (fun lab (priv, _, ty) ->
        if priv = Mpublic then begin
          try close_type ~zap_scope mark ty
          with Non_closed (ty0, variable_kind) ->
            raise (CCFailure {
              free_variable = (ty0, variable_kind);
              meth = lab;
              meth_ty = ty;
            })
        end)
      sign.csig_meths;
    None
  with CCFailure reason ->
    Some reason
  end

                            (**********************)
                            (*  Type duplication  *)
                            (**********************)


(* Duplicate a type, preserving only type variables *)
let duplicate_type ty =
  Subst.type_expr Subst.identity ty

(* Same, for class types *)
let duplicate_class_type ty =
  Subst.class_type Subst.identity ty


                         (*****************************)
                         (*  Type level manipulation  *)
                         (*****************************)

let rec lower_all ty =
  if get_level ty > !current_level then begin
    set_level ty !current_level;
    begin match get_desc ty with
    | Tvar { jkind } -> (
      match Jkind.update_level Env.empty !current_level jkind with
      | Ok None -> ()
      | Ok (Some jkind) -> set_var_jkind ty jkind [@untested]
        (* Not reached: needs a variable of a local kind alias in an open
           object type under a quote *)
      | Error Rigid ->
        Misc.fatal_error "Ctype.lower_all: rigid sort variable in generalize"
          [@untested] (* Not reached: needs a rigid sort variable to lower *)
      | Error (Escape _) ->
        Misc.fatal_error "Ctype.lower_all: kind escape in generalize"
          [@untested] (* Not reached: needs a local kind to escape here *))
    | _ -> ()
    end;
    iter_type_expr lower_all (Mode.With_locality.update_level !current_level) ty
  end

(*
   It would be a bit more efficient to remove abbreviation expansions
   rather than generalizing them: these expansions will usually not be
   used anymore. However, this is not possible in the general case, as
   [expand_abbrev] (via [subst]) requires these expansions to be
   preserved. Does it worth duplicating this code ?
*)
let rec generalize stage_offset ty =
  let level = get_level ty in
  let current_level = !current_level in
  if (level > current_level) && (level <> generic_level) then begin
    set_level ty generic_level;
    begin match get_desc ty with
    (* Keep track of [stage_offset] *)
    | Tquote ty' ->
        generalize (stage_offset + 1) ty'
    | Tquote_eval ty' ->
        generalize (stage_offset + 1) ty'
    | Tsplice ty' ->
        generalize (stage_offset - 1) ty'
    (* Normalize the variable to be at [stage_offset = 0] *)
    | Tvar name ->
        update_variable_stage stage_offset ty name.name name.jkind;
        Jkind.generalize ~current_level name.jkind
    (* Do not generalize cross-stage row-polymorphic types, as we cannot
       quote or splice row variables.
       Weak type variables that arise here are considered cross-stage,
       so we do not update their stages by recursing. *)
    (* CR metaprogramming jbachurski: We should fix this, as this is not only
       incomplete, but also order-dependent. Polymorphic variants seem
       particularly tricky.
       This problem is independent from beta-reducing evaluations on
       open row types. *)
    | Tobject _ | Tvariant _ when stage_offset <> 0 && is_Tvar (proxy ty) ->
        lower_all ty
    (* recur into abbrev for the speed *)
    | Tconstr (_, _, abbrev) ->
        (* [iter_type_expr] only applies [mgen] to arrows *)
        let[@untested] mgen m =
          Mode.With_locality.generalize ~current_level m
        in
        iter_abbrev (generalize stage_offset) !abbrev;
        iter_type_expr (generalize stage_offset) mgen ty
    | _ ->

      let mgen m = Mode.With_locality.generalize ~current_level m in
      iter_type_expr (generalize stage_offset) mgen ty
    end;
  end

let generalize ty =
  simple_abbrevs := Mnil;
  generalize 0 ty

(* Generalize the structure and lower the variables *)

let rec generalize_structure ty =
  let level = get_level ty in
  let current_level = !current_level in
  if level <> generic_level && level > current_level then
    match get_desc ty with
    | Tvar { jkind } -> (
      set_level ty current_level;
      match Jkind.update_level Env.empty current_level jkind with
      | Ok None -> ()
      | Ok (Some jkind) -> set_var_jkind ty jkind [@untested]
        (* Not reached: leaving the scope of a local kind alias expands it
           first *)
      | Error Rigid ->
        Misc.fatal_error "Ctype.generalize_structure: rigid sort variable"
          [@untested] (* Not reached: needs a rigid sort variable to lower *)
      | Error (Escape _) ->
        Misc.fatal_error "Ctype.generalize_structure: kind escape"
          [@untested] (* Not reached: needs a local kind to escape here *))
    | _ ->
      begin match get_desc ty with
        Tconstr (_, _, abbrev) ->
          abbrev := Mnil
      | _ -> ()
      end;
      set_level ty generic_level;
      let mgen m = Mode.With_locality.generalize_structure ~current_level m in
      iter_type_expr generalize_structure mgen ty

let generalize_structure ty =
  simple_abbrevs := Mnil;
  generalize_structure ty

(*
   Build a copy of a type in which nodes reachable through a path composed
   only of Tarrow, Tmod, Tpoly, Ttuple, Trepr, Tpackage and Tconstr, and whose
   level was no lower than [!current_level], are at [generic_level].
   This is different from [with_local_level_gen], which generalizes in place,
   and only nodes with a level higher than [!current_level].
   This is used for typing classes, to indicate which types have been
   inferred in the first pass, and can be considered as "known" during the
   second pass.
 *)

let rec copy_spine copy_scope ty =
  match get_desc ty with
  | Tsubst (ty, _) -> ty
  | Tvar _
  | Tfield _
  | Tnil
  | Tvariant _
  | Tobject _
  | Tlink _
  | Tunivar _
  | Tquote _
  | Tsplice _
  | Tquote_eval _
  | Tof_kind _
  | Tbox _ -> ty
  | ( Tarrow _ | Tpoly _ | Trepr _ | Ttuple _ | Tunboxed_tuple _ | Tpackage _
    | Tconstr _ | Tmod _ ) as desc ->
      let level = get_level ty in
      let current_level = !current_level in
      if level < current_level || level = generic_level then ty else
      let t =
        newgenstub ~scope:(get_scope ty) (Jkind.Builtin.any ~why:Dummy_jkind)
      in
      For_copy.redirect_desc copy_scope ty (Tsubst (t, None));
      let copy_rec = copy_spine copy_scope in
      let desc' = match desc with
      | Tarrow ((lbl, marg, mret), ty1, ty2, _) ->
          Tarrow
            ((lbl, marg, mret),
             copy_rec ty1,
             copy_rec ty2,
             commu_ok)
      | Tpoly (ty', tvl) ->
          Tpoly (copy_rec ty', tvl)
      | Trepr (ty', sl) ->
          Trepr (copy_rec ty', sl)
      | Ttuple tyl ->
          Ttuple (List.map (fun (lbl, ty) -> (lbl, copy_rec ty)) tyl)
      | Tunboxed_tuple tyl ->
          Tunboxed_tuple (List.map (fun (lbl, ty) -> (lbl, copy_rec ty)) tyl)
      | Tpackage {pack_path; pack_cstrs} ->
          let fl = List.map (fun (n, ty) -> n, copy_rec ty) pack_cstrs in
          Tpackage {pack_path; pack_cstrs = fl}
      | Tconstr (path, tyl, _) ->
          Tconstr (path, List.map copy_rec tyl, ref Mnil)
      | Tmod (ty, mod_bounds) ->
          (* [Tmod] only occurs in with-bounds, never in method types *)
          Tmod (copy_rec ty, mod_bounds) [@untested]
      | _ -> assert false (* covers the spine *)
      in
      Transient_expr.set_stub_desc t desc';
      t

let copy_spine ty =
  For_copy.with_scope (fun copy_scope -> copy_spine copy_scope ty)

let forward_try_expand_safe = (* Forward declaration *)
  ref ((fun _env _ty -> assert false) [@untested])

(*
   Lower the levels of a type (assume [level] is not
   [generic_level]).
*)

let rec normalize_package_path env p =
  let t =
    try (Env.find_modtype_lazy p env).mtd_type
    with Not_found -> None
  in
  match t with
  | Some (Mty_ident p) -> normalize_package_path env p
  | Some (Mty_signature _ | Mty_functor _ | Mty_alias _ | Mty_strengthen _ | Mty_for_hole) | None ->
      match p with
        Path.Pdot (p1, s) ->
          (* For module aliases *)
          let p1' = Env.normalize_module_path None env p1 in
          if Path.same p1 p1' then p else
          normalize_package_path env (Path.Pdot (p1', s))
      | _ -> p

let rec check_scope_escape mark env level ty =
  let orig_level = get_level ty in
  if try_mark_node mark ty then begin
    if level < get_scope ty then
      raise_scope_escape_exn ty;
    begin match get_desc ty with
    | Tconstr (p, _, _) when level < Path.scope p ->
        begin match !forward_try_expand_safe env ty with
        | ty' ->
            check_scope_escape mark env level ty'
        | exception Cannot_expand ->
            raise_escape_exn (Constructor (Type, p))
        end
    | Tpackage ({pack_path = p} as pack) when level < Path.scope p ->
        let p' = normalize_package_path env p in
        if Path.same p p' then raise_escape_exn (Module_type p);
        check_scope_escape mark env level
          (newty2 ~level:orig_level
            (Tpackage {pack with pack_path = p'}))
    | _ ->
        iter_type_expr_with_stages
          (fun env -> check_scope_escape mark env level) env (Fun.const ()) ty
    end;
  end

let check_scope_escape env level ty =
  with_type_mark begin fun mark -> try
    check_scope_escape mark env level ty
  with Escape e ->
    raise (Escape { e with context = Some ty })
  end

let rec update_scope scope ty =
  if get_scope ty < scope then begin
    if get_level ty < scope then raise_scope_escape_exn ty;
    set_scope ty scope;
    (* Only recurse in principal mode as this is not necessary for soundness *)
    if !Clflags.principal then
      iter_type_expr (update_scope scope) (Fun.const ()) ty
  end

let update_scope_for tr_exn scope ty =
  try
    update_scope scope ty
  with Escape e -> raise_for tr_exn (Escape e)

(* Note: the level of a type constructor must be greater than its binding
    time. That way, a type constructor cannot escape the scope of its
    definition, as would be the case in
      let x = ref []
      module M = struct type t let _ = (x : t list ref) end
    (without this constraint, the type system would actually be unsound.)
*)

let rec update_level env level expand ty =
  let ty_level = get_level ty in
  if ty_level > level then begin
    if level < get_scope ty then raise_scope_escape_exn ty;
    let set_level () =
      set_level ty level;
      if ty_level = generic_level then
        add_to_pool ~level (Transient_expr.repr ty)
    in
    match get_desc ty with
      Tconstr(p, _tl, _abbrev) when level < Path.scope p ->
        (* Try first to replace an abbreviation by its expansion. *)
        begin try
          let ty' = !forward_try_expand_safe env ty in
          link_type ty ty';
          update_level env level expand ty'
        with Cannot_expand ->
          raise_escape_exn (Constructor (Type, p))
        end
    | Tconstr(p, (_ :: _ as tl), _) ->
        let variance =
          try (Env.find_type p env).type_variance
          with Not_found -> List.map (fun _ -> Variance.unknown) tl in
        let needs_expand =
          expand ||
          List.exists2
            (fun var ty -> Variance.is_null var && get_level ty > level)
            variance tl
        in
        begin try
          if not needs_expand then raise_notrace Cannot_expand;
          let ty' = !forward_try_expand_safe env ty in
          link_type ty ty';
          update_level env level expand ty'
        with Cannot_expand ->
          set_level ();
          iter_type_expr (update_level env level expand)
            (Mode.With_locality.update_level level) ty
        end
    | Tpackage ({pack_path = p} as pack) when level < Path.scope p ->
        let p' = normalize_package_path env p in
        if Path.same p p' then raise_escape_exn (Module_type p);
        set_type_desc ty (Tpackage {pack with pack_path = p'});
        update_level env level expand ty
    | Tobject (_, ({contents=Some(p, _tl)} as nm))
      when level < Path.scope p ->
        set_name nm None;
        update_level env level expand ty
    | Tvariant row ->
        begin match row_name row with
        | Some (p, _tl) when level < Path.scope p ->
            set_type_desc ty (Tvariant (set_row_name row None))
        | _ -> ()
        end;
        set_level ();
        iter_type_expr (update_level env level expand)
          (Mode.With_locality.update_level level) ty
    | Tfield(lab, _, ty1, _)
      when lab = dummy_method && level < get_scope ty1 ->
        raise_escape_exn Self
    | Tvar { jkind } | Tunivar { jkind } | Tof_kind jkind -> (
      set_level ();
      match Jkind.update_level env level jkind with
      | Ok None -> ()
      | Ok (Some jkind) -> set_jkind ty jkind
      | Error Rigid ->
        Misc.fatal_error "Ctype.update_level: rigid sort variable"
          [@untested] (* Not reached: needs a rigid sort variable to lower *)
      | Error (Escape path) ->
        raise_escape_exn (Constructor (Kind, path)))
    | _ ->
        set_level ();
        (* XXX what about abbreviations in Tconstr ? *)
        iter_type_expr_with_stages
          (fun env -> update_level env level expand) env
          (Mode.With_locality.update_level level) ty
  end

(* First try without expanding, then expand everything,
   to avoid combinatorial blow-up *)
let update_level env level ty =
  if get_level ty > level then begin
    let snap = snapshot () in
    try
      update_level env level false ty
    with Escape _ ->
      backtrack snap;
      update_level env level true ty
  end

let update_level_for tr_exn env level ty =
  try
    update_level env level ty
  with Escape e -> raise_for tr_exn (Escape e)

(* Lower level of type variables inside contravariant branches *)

let rec lower_contravariant env var_level visited contra ty =
  let must_visit =
    get_level ty > var_level &&
    match Hashtbl.find visited (get_id ty) with
    | done_contra -> contra && not done_contra
    | exception Not_found -> true
  in
  if must_visit then begin
    Hashtbl.add visited (get_id ty) contra;
    let lower_rec = lower_contravariant env var_level visited in
    match get_desc ty with
      Tvar { jkind } ->
        if contra then begin
          set_level ty var_level;
          match Jkind.update_level env var_level jkind with
          | Ok None -> ()
          | Ok (Some jkind) -> set_var_jkind ty jkind [@untested]
            (* Not reached: leaving the scope of a local kind alias expands
               it first *)
          | Error Rigid ->
            Misc.fatal_error
              "Ctype.lower_contravariant: rigid sort variable"
                [@untested]
                (* Not reached: needs a rigid sort variable to lower *)
          | Error (Escape path) ->
            raise_escape_exn (Constructor (Kind, path)) [@untested]
              (* Not reached: leaving the scope of a local abstract kind
                 fails first *)
        end
    | Tconstr (_, [], _) -> ()
    | Tconstr (path, tyl, _abbrev) ->
       let variance, maybe_expand =
         try
           let typ = Env.find_type path env in
           typ.type_variance,
           type_kind_is_abstract typ
          with Not_found ->
            (* See testsuite/tests/typing-missing-cmi-2 for an example *)
            List.map (fun _ -> Variance.unknown) tyl,
            false
        in
        if List.for_all Variance.is_null variance then () else
          let not_expanded () =
            List.iter2
              (fun v t ->
                if Variance.is_null v then () [@untested]
                  (* Not reached: needs a constructor with a parameter of
                     null variance *)
                  else
                  if Variance.(mem May_weak v)
                  then lower_rec true t
                  else lower_rec contra t)
              variance tyl in
          if maybe_expand then (* we expand cautiously to avoid missing cmis *)
            match !forward_try_expand_safe env ty with
            | ty -> lower_rec contra ty
            | exception Cannot_expand -> not_expanded ()
          else not_expanded ()
    | Tpackage p ->
        List.iter (fun (_n, ty) -> lower_rec true ty) p.pack_cstrs
    | Tarrow ((_, m1, m2), t1, t2, _) ->
        Mode.With_locality.update_level var_level m1;
        if contra then Mode.With_locality.update_level var_level m2;
        lower_rec true t1;
        lower_rec contra t2
    | _ ->
        iter_type_expr_with_stages
          (fun env -> lower_contravariant env var_level visited contra)
          env (Fun.const ()) ty
  end

let lower_variables_only env level ty =
  simple_abbrevs := Mnil;
  lower_contravariant env level (Hashtbl.create 7) true ty

let lower_contravariant env ty =
  simple_abbrevs := Mnil;
  lower_contravariant env !nongen_level (Hashtbl.create 7) false ty

let rec generalize_class_type gen =
  function
    Cty_constr (_, params, cty) ->
      List.iter gen params;
      generalize_class_type gen cty
  | Cty_signature csig ->
      gen csig.csig_self;
      gen csig.csig_self_row;
      Vars.iter (fun _ (_, _, ty) -> gen ty) csig.csig_vars;
      Meths.iter (fun _ (_, _, ty) -> gen ty) csig.csig_meths
  | Cty_arrow (_, ty, cty) ->
      gen ty;
      generalize_class_type gen cty

let generalize_class_type_structure cty =
  generalize_class_type generalize_structure cty

(* Only generalize the type ty0 in ty *)
let limited_generalize ty0 ~inside:ty =
  let graph = TypeHash.create 17 in
  let roots = ref [] in

  let rec inverse pty ty =
    match TypeHash.find_opt graph ty with
    | Some parents -> parents := pty @ !parents
    | None ->
        let level = get_level ty in
        if level > !current_level then begin
          TypeHash.add graph ty (ref pty);
          (* XXX: why generic_level needs to be a root *)
          if (level = generic_level) || eq_type ty ty0 then
            roots := ty :: !roots;
          iter_type_expr (inverse [ty]) (Fun.const ()) ty
        end
  in

  let rec generalize_parents ~is_root ty =
    if is_root || get_level ty <> generic_level then begin
      set_level ty generic_level;
      List.iter (generalize_parents ~is_root:false) !(TypeHash.find graph ty);
      (* Special case for rows: must generalize the row variable *)
      match get_desc ty with
        Tvariant row ->
          let more = row_more row in
          let lv = get_level more in
          if (TypeHash.mem graph more || lv > !current_level)
              && lv <> generic_level then set_level more generic_level
      | _ -> ()
    end
  in

  inverse [] ty;
  List.iter (generalize_parents ~is_root:true) !roots;
  TypeHash.iter
    (fun ty _ ->
       if get_level ty <> generic_level then
         set_level ty !current_level)
    graph

let limited_generalize_class_type rv ~inside:cty =
  generalize_class_type (fun inside -> limited_generalize rv ~inside) cty

(* Compute statically the free univars of all nodes in a type *)
(* This avoids doing it repeatedly during instantiation *)

type inv_type_expr =
    { inv_type : type_expr;
      mutable inv_parents : inv_type_expr list }

let rec inv_type hash pty ty =
  try
    let inv = TypeHash.find hash ty in
    inv.inv_parents <- pty @ inv.inv_parents
  with Not_found ->
    let inv = { inv_type = ty; inv_parents = pty } in
    TypeHash.add hash ty inv;
    iter_type_expr (inv_type hash [inv]) (Fun.const ()) ty

let compute_univars ty =
  let inverted = TypeHash.create 17 in
  inv_type inverted [] ty;
  let node_univars = TypeHash.create 17 in
  let rec add_univar univ inv =
    match get_desc inv.inv_type with
      Tpoly (_ty, tl) when List.memq (get_id univ) (List.map get_id tl) -> ()
    | _ ->
        try
          let univs = TypeHash.find node_univars inv.inv_type in
          if not (TypeSet.mem univ !univs) then begin
            univs := TypeSet.add univ !univs;
            List.iter (add_univar univ) inv.inv_parents
          end
        with Not_found ->
          TypeHash.add node_univars inv.inv_type (ref(TypeSet.singleton univ));
          List.iter (add_univar univ) inv.inv_parents
  in
  TypeHash.iter (fun ty inv -> if is_Tunivar ty then add_univar ty inv)
    inverted;
  fun ty ->
    try !(TypeHash.find node_univars ty) with Not_found -> TypeSet.empty


let fully_generic ty =
  with_type_mark begin fun mark ->
    let rec aux ty =
      if try_mark_node mark ty then
        if get_level ty = generic_level then
          iter_type_expr aux (Fun.const ()) ty
        else raise Exit
    in
    try aux ty; true with Exit -> false
  end


                              (*******************)
                              (*  Instantiation  *)
                              (*******************)


let rec find_repr p1 =
  function
    Mnil ->
      None
  | Mcons (Public, p2, ty, _, _) when Path.same p1 p2 ->
      Some ty
  | Mcons (_, _, _, _, rem) ->
      find_repr p1 rem
  | Mlink {contents = rem} ->
      find_repr p1 rem

(*
   Generic nodes are duplicated, while non-generic nodes are left
   as-is.

   During instantiation, the result of copying a generic node is
   "cached" in-place by temporarily mutating the node description by
   a stub [Tsubst (newvar ())] using [For_copy.redirect_desc]. The
   scope of this mutation is determined by the [copy_scope] parameter,
   and the [For_copy.with_scope] helper is in charge of creating a new
   scope and performing the necessary book-keeping -- in particular
   reverting the in-place updates after the instantiation is done. *)

let abbreviations = ref (ref Mnil)
  (* Abbreviation memorized. *)

(* partial: we may not wish to copy the non generic types
   before we call type_pat *)
let rec copy ?partial ?keep_names ?(instantiate_modes = true) copy_scope ty =
  let copy = copy ?partial ?keep_names ~instantiate_modes copy_scope in
  match get_desc ty with
    Tsubst (ty, _) -> ty
  | desc ->
    let level = get_level ty in
    if level <> generic_level && partial = None then ty else
    (* We only forget types that are non generic and do not contain
       free univars *)
    let forget =
      if level = generic_level then generic_level else
      match partial with
        None -> assert false (* checked above *)
      | Some (free_univars, keep) ->
          if not (is_Tpoly ty) && TypeSet.is_empty (free_univars ty) then
            if keep then level else !current_level
          else generic_level
    in
    if forget <> generic_level then
      (* Using jkind "any" is ok here: We're forgetting the type because it
         will be unified with the original later. *)
      newty2 ~level:forget
        (Tvar { name = None; jkind = Jkind.Builtin.any ~why:Dummy_jkind })
    else
    let t = newstub ~scope:(get_scope ty) (Jkind.Builtin.any ~why:Dummy_jkind) in
    For_copy.redirect_desc copy_scope ty (Tsubst (t, None));
    let desc' =
      match desc with
      | Tconstr (p, tl, _) ->
          let abbrevs = proper_abbrevs tl !abbreviations in
          begin match find_repr p !abbrevs with
            Some ty when not (eq_type ty t) ->
              Tlink ty
          | _ ->
          (*
             One must allocate a new reference, so that abbrevia-
             tions belonging to different branches of a type are
             independent.
             Moreover, a reference containing a [Mcons] must be
             aliased, so that the memorized expansion of an abbrevi-
             ation can be released by changing the content of just
             one reference.
          *)
              Tconstr (p, List.map copy tl,
                       ref (match !(!abbreviations) with
                              Mcons _ -> Mlink !abbreviations
                            | abbrev  -> abbrev))
          end
      | Tvariant row ->
          let more = row_more row in
          let mored = get_desc more in
          (* We must substitute in a subtle way *)
          (* Tsubst takes a tuple containing the row var and the variant *)
          begin match mored with
            Tsubst (_, Some ty2) ->
              (* This variant type has been already copied *)
              (* Change the stub to avoid Tlink in the new type *)
              For_copy.redirect_desc copy_scope ty (Tsubst (ty2, None));
              Tlink ty2
          | _ ->
              (* If the row variable is not generic, we must keep it *)
              let keep = get_level more <> generic_level && partial = None in
              let more' =
                match mored with
                  Tsubst (ty, None) -> ty
                  (* TODO: is this case possible?
                     possibly an interaction with (copy more) below? *)
                | Tconstr _ | Tquote _ | Tsplice _ | Tnil | Tof_kind _
                | Tbox _ ->
                    copy more
                | Tvar _ | Tunivar _ ->
                    if keep then more else newty mored
                |  _ -> assert false (* no other [row_more] *)
              in
              let row =
                match get_desc more' with (* PR#6163 *)
                  Tconstr (x,_,_) when not (is_fixed row) ->
                    let Row {fields; more; closed; name} = row_repr row in
                    create_row ~fields ~more ~closed ~name
                      ~fixed:(Some (Reified x))
                | _ -> row
              in
              (* Open row if partial for pattern and contains Reither *)
              let more', row =
                match partial with
                  Some (free_univars, false) ->
                    let not_reither (_, f) =
                      match row_field_repr f with
                        Reither _ -> false
                      | _ -> true
                    in
                    let fields = row_fields row in
                    if row_closed row && not (is_fixed row)
                    && TypeSet.is_empty (free_univars ty)
                    && not (List.for_all not_reither fields) then
                      let more' = newvar (Jkind.Builtin.value ~why:Row_variable) in
                      (more',
                       create_row ~fields:(List.filter not_reither fields)
                         ~more:more' ~closed:false ~fixed:None ~name:None)
                    else (more', row)
                | _ -> (more', row)
              in
              (* Register new type first for recursion *)
              For_copy.redirect_desc copy_scope more
                (Tsubst(more', Some t));
              (* Return a new copy *)
              Tvariant (copy_row copy true row keep more')
          end
      | Tvar { name; jkind } ->
          let name = if keep_names = Some true then name else None in
          Tvar { name; jkind = Jkind.instance jkind }
      | Tunivar { name; jkind } ->
          Tunivar { name; jkind = Jkind.instance jkind }
      | Tobject (ty1, _) when partial <> None ->
          Tobject (copy ty1, ref None)
      | _ ->
        let copy_mode =
          if instantiate_modes
          then
            For_copy.mode_instantiate copy_scope
              ~current_level:!current_level
          else Fun.id
        in
        copy_type_desc ?keep_names copy copy_mode desc
    in
    Transient_expr.set_stub_desc t desc';
    t

(**** Variants of instantiations ****)

let instance_aux ?partial ~instantiate_modes sch =
  let partial =
    match partial with
      None -> None
    | Some keep -> Some (compute_univars sch, keep)
  in
  For_copy.with_scope (fun copy_scope ->
    copy ?partial ~instantiate_modes copy_scope sch)

let instance ?partial sch =
  instance_aux ?partial ~instantiate_modes:true sch

let generic_instance_aux ~instantiate_modes sch =
  with_level ~level:generic_level (fun () ->
    instance_aux ~instantiate_modes sch)

let generic_instance sch =
  generic_instance_aux ~instantiate_modes:true sch

let instance_list schl =
  For_copy.with_scope (fun copy_scope ->
    List.map (fun t -> copy copy_scope t) schl)

(* Create unique names to new type constructors.
   Used for existential types and local constraints. *)
let get_new_abstract_name env s =
  let name index =
    if index = 0 && s <> "" && s.[String.length s - 1] <> '$' then s else
    Printf.sprintf "%s%d" s index
  in
  let check index =
    match Env.find_type_by_name (Longident.Lident (name index)) env with
    | _ -> false
    | exception Not_found -> true
  in
  let index = Misc.find_first_mono check in
  name index

let new_local_type ?(loc = Location.none) ?manifest_and_scope origin jkind =
  let manifest, expansion_scope =
    match manifest_and_scope with
      None -> None, Btype.lowest_level
    | Some (ty, scope) -> Some ty, scope
  in
  {
    type_params = [];
    type_arity = 0;
    type_kind = Type_abstract origin;
    type_jkind = Jkind.disallow_right jkind;
    type_ikind = Types.ikinds_todo "new_local_type";
    type_private = Public;
    type_manifest = manifest;
    type_variance = [];
    type_separability = [];
    type_is_newtype = true;
    type_expansion_scope = expansion_scope;
    type_loc = loc;
    type_attributes = [];
    type_unboxed_default = false;
    type_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
    type_unboxed_version = None;
  }

let new_local_jkind ?(loc = Location.none) ?manifest () =
  {
    jkind_manifest = manifest;
    jkind_attributes = [];
    jkind_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
    jkind_loc = loc;
  }

let existential_name name_counter ty =
  let name =
    match get_desc ty with
    | Tvar { name = Some name } -> name
    | _ ->
        let name = Misc.letter_of_int !name_counter in
        incr name_counter;
        name
  in
  "$" ^ name

type existential_treatment =
  | Keep_existentials_flexible
  | Make_existentials_abstract of Pattern_env.t

let instance_constructor existential_treatment cstr =
  For_copy.with_scope (fun copy_scope ->
    let name_counter = ref 0 in
    let declared_jkind_of existential =
      match get_desc existential with
      | Tvar { jkind } -> jkind
      | Tvariant _ -> Jkind.Builtin.value ~why:Row_variable [@untested]
          (* Existential row variable. Unused: [Datarepr] only takes the
             [Tvar]s of the arguments as existentials. *)
      | _ -> Misc.fatal_error "Ctype.instance_constructor" [@untested]
    in
    let copy_existential =
      match existential_treatment with
      | Keep_existentials_flexible ->
          fun existential ->
            (copy copy_scope existential, declared_jkind_of existential)
      | Make_existentials_abstract penv ->
          fun existential ->
            (* CR layouts v1.5: Add test case that hits this once we have syntax
               for it *)
            let jkind = declared_jkind_of existential in
            let decl = new_local_type (Existential cstr.cstr_name) jkind in
            let name = existential_name name_counter existential in
            let env = penv.env in
            let fresh_constr_scope = penv.equations_scope in
            let (id, new_env) =
              Env.enter_type (get_new_abstract_name env name) decl env
                ~scope:fresh_constr_scope in
            Pattern_env.set_env penv new_env;
            let to_unify = newty (Tconstr (Path.Pident id,[],ref Mnil)) in
            let tv = copy copy_scope existential in
            assert (is_Tvar tv);
            link_type tv to_unify;
            (tv, jkind)
    in
    let ty_ex = List.map copy_existential cstr.cstr_existentials in
    let ty_res = copy copy_scope cstr.cstr_res in
    let ty_args =
      List.map (fun ca -> {ca with ca_type = copy copy_scope ca.ca_type})
        cstr.cstr_args
    in
    (ty_args, ty_res, ty_ex)
  )

let instance_parameterized_type ?keep_names sch_args sch =
  For_copy.with_scope (fun copy_scope ->
    let ty_args = List.map (fun t -> copy ?keep_names copy_scope t) sch_args in
    let ty = copy copy_scope sch in
    (ty_args, ty)
  )

let instance_parameterized_kind args jkind =
  For_copy.with_scope (fun copy_scope ->
    let ty_args = List.map (fun t -> copy copy_scope t) args in
    let jkind = Jkind.map_type_expr (copy copy_scope) jkind in
    (ty_args, jkind)
  )

let map_unsafe_mode_crossing f umc =
  { umc with unsafe_with_bounds = Jkind.With_bounds.map_type_expr f umc.unsafe_with_bounds }

(* [map_kind f kind] maps [f] over all the types in [kind]. [f] must preserve jkinds *)
let map_kind f = function
  | (Type_abstract _ | Type_open) as k -> k
  | Type_variant (cl, rep, mc) ->
      Type_variant (
        List.map
          (fun c ->
             {c with
              cd_args = map_type_expr_cstr_args f c.cd_args;
              cd_res = Option.map f c.cd_res
             })
          cl, rep, Option.map (map_unsafe_mode_crossing f) mc)
  | Type_record (fl, rr, mc) ->
      Type_record (
        List.map
          (fun l ->
             {l with ld_type = f l.ld_type}
          ) fl, rr, Option.map (map_unsafe_mode_crossing f) mc)
  | Type_record_unboxed_product (fl, rr, mc) ->
      Type_record_unboxed_product (
        List.map
          (fun l ->
             {l with ld_type = f l.ld_type}
          ) fl, rr, Option.map (map_unsafe_mode_crossing f) mc)


let instance_declaration decl =
  For_copy.with_scope (fun copy_scope ->
    let copy = copy ~keep_names:true copy_scope in
    let rec instance decl =
      {
        decl with
        type_params = List.map copy decl.type_params;
        type_manifest = Option.map copy decl.type_manifest;
        type_kind = map_kind copy decl.type_kind;
        type_jkind = Jkind.map_type_expr copy decl.type_jkind;
        type_unboxed_version = Option.map instance decl.type_unboxed_version;
      }
    in
    instance decl
  )

let generic_instance_declaration decl =
  with_level ~level:generic_level (fun () -> instance_declaration decl)

let instance_class params cty =
  let rec copy_class_type copy_scope = function
    | Cty_constr (path, tyl, cty) ->
        let tyl' = List.map (copy copy_scope) tyl in
        let cty' = copy_class_type copy_scope cty in
        Cty_constr (path, tyl', cty')
    | Cty_signature sign ->
        Cty_signature
          {csig_self = copy copy_scope sign.csig_self;
           csig_self_row = copy copy_scope sign.csig_self_row;
           csig_vars =
             Vars.map
               (function (m, v, ty) -> (m, v, copy copy_scope ty))
               sign.csig_vars;
           csig_meths =
             Meths.map
               (function (p, v, ty) -> (p, v, copy copy_scope ty))
               sign.csig_meths}
    | Cty_arrow (l, ty, cty) ->
        Cty_arrow (l, copy copy_scope ty, copy_class_type copy_scope cty)
  in
  For_copy.with_scope (fun copy_scope ->
    let params' = List.map (copy copy_scope) params in
    let cty' = copy_class_type copy_scope cty in
    (params', cty')
  )

(**** Instantiation for types with free universal variables ****)

(* [copy_sep] is used to instantiate first-class polymorphic types.
   * It first makes a separate copy of the type as a graph, omitting nodes
     that have no free univars (considering only univars in [bound_univars]).
   * In this first pass, [visited] is used as a mapping for previously visited
     nodes, and must already contain all the [bound_univars].
   * The remaining (univar-closed) parts of the type are then instantiated
     with [copy] using a common [copy_scope], unless [partial] is [true]
     in which case they are kept as-is. Note that the identity of unbound
     univars is not going to be preserved if [partial] is [false].
   The reason to work in two passes lies in recursive types such as:
     [let h (x : < m : 'a. < n : 'a; p : 'b > > as 'b) = x#m]
   The type of [x#m] should be:
     [ < n : 'c; p : < m : 'a. < n : 'a; p : 'b > > as 'b > ]
   I.e., the universal type variable ['a] is both instantiated as a fresh
   type variable ['c] when outside of its binder, and kept as universal
   when under its binder.
 *)
let copy_sep ~copy_scope ~fixed ~partial ~bound_univars
    ~(visited : type_expr TypeHash.t) sch =
  let free = compute_univars sch in
  let delayed_copies = ref [] in
  let add_delayed_copy t ty =
    delayed_copies :=
      (fun () -> Transient_expr.set_stub_desc t (Tlink (copy copy_scope ty))) ::
      !delayed_copies
  in
  let rec copy_rec ~bound_univars ~may_share (ty : type_expr) =
    let bound_univars =
      match get_desc ty with
      | Tpoly (_, tl) -> List.fold_right TypeSet.add tl bound_univars
      | _ -> bound_univars
    in
    let copy_rec = copy_rec ~bound_univars in
    let univars = TypeSet.inter (free ty) bound_univars in
    if is_Tvar ty || may_share && TypeSet.is_empty univars then
      if partial || get_level ty <> generic_level then ty else
      (* jkind not consulted during copy_sep, so Any is safe *)
      let t = newstub ~scope:(get_scope ty) (Jkind.Builtin.any ~why:Dummy_jkind) in
      add_delayed_copy t ty;
      t
    else try
      TypeHash.find visited ty
    with Not_found -> begin
      let t = newstub ~scope:(get_scope ty) (Jkind.Builtin.any ~why:Dummy_jkind) in
      TypeHash.add visited ty t;
      let desc' =
        match get_desc ty with
        | Tvariant row ->
            let more = row_more row in
            (* We shall really check the level on the row variable *)
            let keep =
              is_Tvar more && get_level more <> generic_level
            in
            (* In that case we should keep the original, but we still
               call copy to correct the levels *)
            if keep then
              (add_delayed_copy t ty;
               Tvar { name = None;
                      jkind = Jkind.for_non_float ~why:Polymorphic_variant })
            else
            let more' = copy_rec ~may_share:false more in
            let fixed' = fixed && (is_Tvar more || is_Tunivar more) in
            let row =
              copy_row (copy_rec ~may_share:true) fixed' row keep more' in
            Tvariant row
        | Tfield (p, k, ty1, ty2) ->
            (* the kind is kept aliased, see Btype.copy_type_desc *)
            Tfield (p, field_kind_internal_repr k,
                    copy_rec ~may_share:true ty1,
                    copy_rec ~may_share:false ty2)
        | desc ->
          let copy_mode =
            For_copy.mode_instantiate copy_scope ~current_level:!current_level
          in
          copy_type_desc (copy_rec ~may_share:true) copy_mode desc
      in
      Transient_expr.set_stub_desc t desc';
      t
    end
  in
  let ty = copy_rec ~bound_univars ~may_share:true sch in
  List.iter (fun force -> force ()) !delayed_copies;
  ty

let instance_poly' copy_scope
    ~keep_names ~fixed ~partial ~copy_var univars sch =
  (* In order to compute univars below, [sch] should not contain [Tsubst] *)
  let copy_var =
    Option.value copy_var
      ~default:
        (fun ty ->
          match get_desc ty with
            Tunivar { name; jkind } ->
              if keep_names then newty (Tvar { name; jkind }) else newvar jkind
          | _ -> assert false)
  in
  let vars = List.map copy_var univars in
  let visited = TypeHash.create 17 in
  List.iter2 (TypeHash.add visited) univars vars;
  let bound_univars = List.fold_right TypeSet.add univars TypeSet.empty in
  let ty = copy_sep ~copy_scope ~fixed ~partial ~bound_univars ~visited sch in
  vars, ty

let instance_poly_fixed ?(keep_names=false) univars sch =
  For_copy.with_scope (fun copy_scope ->
    instance_poly' copy_scope
      ~keep_names ~fixed:true ~partial:false ~copy_var:None univars sch
  )

let instance_poly ?(keep_names=false) univars sch =
  For_copy.with_scope (fun copy_scope ->
    snd (instance_poly' copy_scope
      ~keep_names ~fixed:false ~partial:false ~copy_var:None univars sch)
  )

(** The body of a [Tpoly] will likely have references to the [Tunivar]s bound in
    it. When asking for the jkind of a [Tpoly], we don't want to let those
    vars escape the scope. To resolve this, we substitute all occurrences of
    them with a [Tof_kind]. *)
let instance_poly_for_jkind univars sch =
  (* avoid copying when there is nothing to instantiate *)
  if List.is_empty univars then sch else
  (* Note [Tunivar best-ness]
     ~~~~~~~~~~~~~~~~~~~~~~~~
     [Tof_kind]s are always treated as having "best" quality. We've exhaustively
     looked through all the ways in which [Tpoly] is used in the compiler, and
     as of the time of writing this comment, it can only occur as the type of:
      - a let binding / value description
      - a function parameter
      - a record field
      - a method of a class/object
      In all these cases, it is true that we can never learn more about the
      type of the univars it binds, so it's sound to give them "best".

      But it's also plausible that in the future we will decide to assign
      mod-bounds to the jkind of a [Tunivar] (internal ticket 5746). Since we do
      not do this but still mark "best", this change could cause some programs
      to stop type-checking. But we think the probability of people writing such
      programs is low, so it should be easy to cross that bridge if/when we come
      to it. *)
  (* Replace a univar in [sch] with a [Tof_jkind]s. *)
  let copy_var ty =
    match get_desc ty with
    | Tunivar { name = _; jkind } ->
      (* CR layouts v2.8: We can likely do better here. We suspect that it is
         sound to use the bottom jkind here rather than the jkind bound on the
         univar. However, the utility of this is not clear, as most univars
         occur within arrow types (or an abstract type that is really an arrow),
         whose jkind is (at the moment) independent of the types in the
         arrow. Internal ticket 5746. *)
      newgenty (Tof_kind jkind)
    | _ ->
      Misc.fatal_error "Ctype.instance_poly_for_jkind: expected Tunivar"
      [@untested]
  in
  For_copy.with_scope (fun copy_scope ->
    let _, ty =
      instance_poly' copy_scope ~keep_names:false ~fixed:false ~partial:false
        ~copy_var:(Some copy_var) univars sch
    in
    ty
  )

let () = Ikind.instance_poly_for_jkind' := instance_poly_for_jkind

let instance_label_type' copy_scope ~fixed lbl_arg =
  match get_desc lbl_arg with
    Tpoly (ty, tl) ->
      instance_poly' copy_scope
        ~keep_names:false ~copy_var:None ~fixed ~partial:false tl ty
  | _ ->
      [], copy copy_scope lbl_arg

let instance_label' copy_scope ~fixed lbl =
  let vars, ty_arg = instance_label_type' copy_scope ~fixed lbl.lbl_arg in
  (* call [copy] after [instance_poly] to avoid introducing [Tsubst] *)
  let ty_res = copy copy_scope lbl.lbl_res in
  (vars, ty_arg, ty_res)

let instance_label ~fixed lbl =
  For_copy.with_scope (fun copy_scope -> instance_label' copy_scope ~fixed lbl)

let instance_labels ~fixed ?representative lbls =
  For_copy.with_scope (fun copy_scope ->
    let vars_and_ty_args =
      Array.map
        (fun lbl -> instance_label_type' copy_scope ~fixed lbl.lbl_arg)
        lbls
    in
    let lbl =
      (* Typing recovery calls this function with an empty lbls
          (since lbl_all is empty for dummy labels). In the compiler,
          this function assumes the array is non-empty to get the
          result type. But in Typing Recovery, we explicitly pass
          representative to avoid an index-out-of-bounds exception. *)
      match representative with
      | None -> lbls.(0)
      | Some l -> l
    in
    let ty_res = copy copy_scope lbl.lbl_res in
    (vars_and_ty_args, ty_res)
    )

let instance_label_declarations ~fixed lds ~params =
  For_copy.with_scope (fun copy_scope ->
    let vars_and_ty_args =
      Array.map
        (fun ld -> instance_label_type' copy_scope ~fixed ld.ld_type)
        lds
    in
    let params = List.map (copy copy_scope) params in
    (vars_and_ty_args, params)
  )

(* CR dkalinichenko: we must vary yieldingness together with locality to get
   sane behavior around [@local_opt]. Remove once we have mode polymorphism. *)
let prim_mode' mvars = function
  | Primitive.Prim_global, _ ->
    Locality.allow_right Locality.global, None
  | Primitive.Prim_local, _ ->
    Locality.allow_right Locality.local, None
  | Primitive.Prim_poly, _ ->
    match mvars with
    | Some (mvar_l, (mvar_f, mvar_y)) -> mvar_l, Some (mvar_f, mvar_y)
    | None -> assert false (* given for [Prim_poly] *)

(* Exported version. *)
let prim_mode mvar prim ~level =
  let mvar = Option.map
    (fun mvar_l -> mvar_l, (Forkable.newvar level, Yielding.newvar level)) mvar
  in
  fst (prim_mode' mvar prim)

(** Returns a new mode variable whose locality is the given locality and
    whose yieldingness is the given yieldingness, while all other axes are
    from the given [m]. This function is too specific to be put in [mode.ml] *)
let with_locality_and_forkable_yielding (locality, fy) m =
  let forkable = Option.map fst fy in
  let yielding = Option.map snd fy in
  let m' = With_locality.newvar 0 in
  Locality.equate_exn (With_locality.proj_comonadic Areality m') locality;
  let forkable =
    Option.value ~default:(With_locality.proj_comonadic Forkable m) forkable
  in
  let yielding =
    Option.value ~default:(With_locality.proj_comonadic Yielding m) yielding
  in
  Forkable.equate_exn (With_locality.proj_comonadic Forkable m') forkable;
  Yielding.equate_exn (With_locality.proj_comonadic Yielding m') yielding;
  let c =
    { With_locality.Comonadic.Const.max with
      areality = Locality.Const.min;
      forkable = Forkable.Const.min;
      yielding = Yielding.Const.min}
  in
  With_locality.submode_exn (With_locality.meet_const c m') m;
  With_locality.submode_exn (With_locality.meet_const c m) m';
  m'

(* When user writes an (uncurried) arrow type [A -> B -> C], the corresponding
implementation is typically [fun a b -> ...], in which case [fun b -> ...] will
close over [a] and partially apply the original function. Therefore, we let the
comonadic axes of [B -> C] reflect that.
On the other hand, the monadic axes of [fun b -> ...] won't be constrained by
this (but maybe constrained by other things); therefore, we take it to be legacy
for compatibility. *)
let curry_mode (type r)
    (alloc : (allowed * r) With_locality.Comonadic.t)
    (arg : With_locality.lr) : With_locality.Comonadic.l =
  With_locality.Comonadic.join
    [(With_locality.close_over arg).comonadic;
     With_locality.Comonadic.disallow_right alloc]

let curry_mode_const alloc arg : With_locality.Const.t =
  let acc =
    With_locality.Comonadic.Const.join
      (With_locality.Const.close_over arg)
      (With_locality.Const.partial_apply alloc)
  in
  With_locality.Const.merge
    { comonadic = acc; monadic = With_locality.Monadic.Const.legacy }

module Curry_mode = struct
  type t =
    | Const of With_locality.Const.t
    | Variable of
        { comonadic : With_locality.Comonadic.l;
          areality : Locality.Const.t }

  let comonadic = function
    | Const c ->
      With_locality.Comonadic.of_const (With_locality.Const.partial_apply c)
    | Variable { comonadic; _ } -> comonadic

  let areality = function
    | Const c -> c.areality
    | Variable { areality; _ } -> areality

  let mode ~level = function
    | Const c -> With_locality.of_const c
    | Variable { comonadic; _ } ->
      let comonadic, _ =
        With_locality.Comonadic.newvar_above level comonadic
      in
      { comonadic; monadic = With_locality.Monadic.newvar level }

  let add_arg t marg ~upper_areality =
    let areality = Locality.Const.join (areality t) upper_areality in
    let pinned =
      With_locality.Comonadic.of_const
        { With_locality.Comonadic.Const.min with areality }
    in
    Variable
      { comonadic =
          With_locality.Comonadic.join [curry_mode (comonadic t) marg; pinned];
        areality }

  let add_const_arg t (arg : With_locality.Const.t) =
    match t with
    | Const c -> Const (curry_mode_const c arg)
    | Variable _ ->
      add_arg t (With_locality.of_const arg) ~upper_areality:arg.areality
end

let rec instance_prim_locals locals mvar_l mvar_y macc (loc, yld) ty =
  match locals, get_desc ty with
  | l :: locals, Tarrow ((lbl,marg,mret),arg,ret,commu) ->
     let marg = with_locality_and_forkable_yielding
      (prim_mode' (Some (mvar_l, mvar_y)) l) marg
     in
     let macc =
       With_locality.join [
        With_locality.disallow_right mret;
        With_locality.close_over marg;
        With_locality.partial_apply macc
       ]
     in
     let mret =
       match locals with
       | [] ->
         with_locality_and_forkable_yielding
           (loc, yld) mret
       | _ :: _ ->
          (* curried arrow *)
          let mret', _ =
            With_locality.newvar_above (get_current_level ()) macc
          in
          mret'
     in
     let ret = instance_prim_locals locals mvar_l mvar_y macc (loc, yld) ret in
     newty2 ~level:(get_level ty) (Tarrow ((lbl,marg,mret),arg,ret, commu))
  | _ :: _, _ -> assert false (* one per argument *)
  | [], _ ->
     ty

(* This function makes a copy of [ty] if [desc] is marked [prim_is_layout_poly]
   AND at least one generic type variable with jkind [any] is present. The
   function returns [ty] unchanged otherwise.

   When making the copy, all generic type variables with jkind [any] will be
   modified to have a sort var jkind. The same sort var will be used for all
   such rewrites.

   The copy should also have the same level information as [ty].  This is done
   in three steps:
   1. Change [ty] directly within a copy scope to have the sort var in place of
      jkind [any].
   2. Call [generic_instance] on this modified [ty] to make the actual copy we
      return (non-generic & generic levels should be preserved).
   3. Exit the copy scope thus restoring [ty] to its original state.

   No non-generic type variables should be present in [ty] due to it being the
   type of an external declaration. However, the code is written without
   relaying this assumption. *)
let instance_prim_layout env (desc : Primitive.description) ty =
  if not desc.prim_is_layout_poly
  then ty, None
  else
  let new_sort = ref None in
  let get_sort () =
    match !new_sort with
    | Some sort -> sort
    | None ->
      let sort = Jkind.Sort.(of_var (new_var ~level:!current_level)) in
      new_sort := Some sort;
      sort
  in
  (* Instantiate a jkind with layout
     [any <scannable axes> <addressability>] to one with
     ['s <scannable axes> <addressability>], where all ['s] are shared. *)
  (* CR-someday layout-polymorphism: It's somewhat odd that this function
     decides to instantiate variables for [any] and [any]-under-[addressable],
     but not [any] under products or [box].

     There is no obvious choice here, given that the design of [@layout_poly]
     does not allow specifying *which* sort variables are equivalent. For
     example, if we instantiated sort variables under products, then the
     following hypothetical primitive would only support unboxed pairs whose
     components have the same sorts.
     {[
       external usnd : ('a : any) ('b : any). #('a * 'b) -> 'b
     ]}

     We should probably instead just replace [@layout_poly] with "real" layout
     polymorphism.
  *)
  let instance_sort_var_for_lpoly_jkind jkind =
    let rec instance_layout
      : Jkind.Sort.t Jkind.Layout.t -> _ option = function
      | Any sa -> Some (Jkind.Layout.Sort (get_sort (), sa))
      | Addressable layout ->
        Option.map
          (fun l -> Jkind.Layout.Addressable l)
          (instance_layout layout)
      | Sort _ | Product _ | Box _ -> None
    in
    match Jkind.extract_layout env jkind with
    | Error _ -> None
    | Ok layout ->
      Option.map
        (fun layout ->
          Jkind.History.update_reason
            (Jkind.set_layout jkind layout)
            (Concrete_creation Layout_poly_in_external))
        (instance_layout layout)
  in
  For_copy.with_scope (fun copy_scope ->
    let rec inner mark ty =
      let level = get_level ty in
      (* only change type vars on generic_level to avoid modifying ones captured
         from an outer scope *)
      if level = generic_level && try_mark_node mark ty then begin
        begin match get_desc ty with
        | Tvar ({ jkind; _ } as r) -> (
          match instance_sort_var_for_lpoly_jkind jkind with
          | Some jkind ->
            For_copy.redirect_desc copy_scope ty (Tvar {r with jkind})
          | None -> ())
        | Tunivar ({ jkind; _ } as r) -> (
          match instance_sort_var_for_lpoly_jkind jkind with
          | Some jkind ->
            For_copy.redirect_desc copy_scope ty (Tunivar {r with jkind})
          | None -> ())
        | _ -> ()
        end;
        iter_type_expr (inner mark) (Fun.const ()) ty
      end
    in
    with_type_mark (fun mark -> inner mark ty);
    match !new_sort with
    | Some sort ->
      (* We don't want to lower the type vars from generic_level due to usages
         in [includecore.ml]. This means an extra [instance] call is needed in
         [type_ident], but we only hit it if it's layout polymorphic. *)
      generic_instance ty, Some sort
    | None -> ty, None)


let instance_prim_mode (desc : Primitive.description) ty =
  let is_poly = function Primitive.Prim_poly, _ -> true | _ -> false in
  if is_poly desc.prim_native_repr_res ||
       List.exists is_poly desc.prim_native_repr_args then
    let mode_l = Locality.newvar 0 in
    let mode_fy = Forkable.newvar 0, Yielding.newvar 0 in
    let finalret =
      prim_mode' (Some (mode_l, mode_fy)) desc.prim_native_repr_res
    in
    instance_prim_locals
      desc.prim_native_repr_args
      mode_l
      mode_fy
      (With_locality.disallow_right With_locality.legacy)
      finalret
      ty,
    Some mode_l, Some mode_fy
  else
    ty, None, None

let instance_prim env (desc : Primitive.description) ty =
  let ty, sort = instance_prim_layout env desc ty in
  let ty, mode_l, mode_y = instance_prim_mode desc ty in
  ty, mode_l, mode_y, sort

(**** Instantiation with parameter substitution ****)

(* NB: since this is [unify_var], it raises [Unify], not [Unify_trace] *)
let unify_var' = (* Forward declaration *)
  ref ((fun _env _ty1 _ty2 -> assert false) [@untested])

let subst env level priv abbrev oty params args body =
  if List.length params <> List.length args then raise Cannot_subst;
  with_level ~level begin fun () ->
    let body0 = newvar (Jkind.Builtin.any ~why:Dummy_jkind) in        (* Stub *)
    let undo_abbrev =
      match oty with
      | None -> fun () -> () (* No abbreviation added *)
      | Some ty ->
          match get_desc ty with
            Tconstr (path, tl, _) ->
              let abbrev = proper_abbrevs tl abbrev in
              memorize_abbrev abbrev priv path ty body0;
              fun () -> forget_abbrev abbrev path
          | _ -> assert false
    in
    abbreviations := abbrev;
    let (params', body') = instance_parameterized_type params body in
    abbreviations := ref Mnil;
    let uenv = Expression {env; in_subst = true} in
    try
      !unify_var' uenv body0 body';
      List.iter2 (!unify_var' uenv) params' args;
      body'
    with Unify _ ->
      undo_abbrev ();
      raise Cannot_subst
  end

let jkind_subst env level params args jkind =
  (* CR layouts v2.8: This function is used a lot, but there is a better way.
     In the vastly common case, the params are a list of distinct Tvars. In that
     scenario, we can likely build a copy_scope that will just perform the
     substitution during the copy, avoiding copying the params and then unifying
     them. Though we should measure, this should be a nice little speedup.
     Internal ticket 5105. *)
  (* The arguments of a type constructor match its parameters. *)
  if List.length params <> List.length args then raise Cannot_subst [@untested];
  let old_level = !current_level in
  current_level := level;
  let (params', jkind') = instance_parameterized_kind params jkind in
  let uenv = Expression {env; in_subst = true} in
  try
    List.iter2 (!unify_var' uenv) params' args;
    current_level := old_level;
    (* CR layouts v2.8: It's plausibly worth immediately calling [Jkind.normalize
       ~mode:Require_best] on this jkind, so that if we do multiple things with it down
       the road we don't have to normalize each time. But doing so in a way that avoids
       looping (when normalize calls [jkind_subst] itself) is nontrivial.
       Internal ticket 5106. *)
    jkind'
  with Unify _ ->
    current_level := old_level;
    raise Cannot_subst

(* CR layouts: Can we actually just always ignore jkinds in apply/subst?

   It seems like almost, but there may be cases where it would forget
   information.  We thought the below would be one such case, but it actually
   works even if we skip the check.  Work out why.

   (* Trying to hit a bad subst case *)
   type 'a t = string * 'a
   type 'b s = 'b * int constraint 'b = 'a t

   type ('a : immediate) u = Imm of 'a

   (* Trying to get unification to drop jkind information and get this thing to
      accept values *)
   let foo (x : 'a) =
     ignore (Imm x);
     ignore (fun (y : (string * 'a) s) : (_ * int) -> y);
     ()

   let _ = foo "hi"
*)
(*
   Default to generic level. Usually, only the shape of the type matters, not
   whether it is generic or not. [generic_level] might be somewhat slower, but
   it ensures invariants on types are enforced (decreasing levels), and we don't
   care about efficiency here.
*)
let apply ?(use_current_level = false) env params body args =
  simple_abbrevs := Mnil;
  let level = if use_current_level then !current_level else generic_level in
  try
    subst env level Public (ref Mnil) None params args body
  with
    Cannot_subst -> raise Cannot_apply

                              (****************************)
                              (*  Abbreviation expansion  *)
                              (****************************)

(*
   If the environment has changed, memorized expansions might not
   be correct anymore, and so we flush the cache. The test used
   checks whether any of types, modules, or local constraints have
   been changed.
*)
let previous_env = ref Env.empty
(*let string_of_kind = function Public -> "public" | Private -> "private"*)
let check_abbrev_env env =
  if not (Env.same_type_declarations env !previous_env) then begin
    (* prerr_endline "cleanup expansion cache"; *)
    cleanup_abbrev ();
    simple_abbrevs := Mnil;
    previous_env := env
  end


(* Expand an abbreviation. The expansion is memorized. *)
(*
   Assume the level is greater than the path binding time of the
   expanded abbreviation.
*)
(*
   An abbreviation expansion will fail in either of these cases:
   1. The type constructor does not correspond to a manifest type.
   2. The type constructor is defined in an external file, and this
      file is not in the path (missing -I options).
   3. The type constructor is not in the "local" environment. This can
      happens when a non-generic type variable has been instantiated
      afterwards to the not yet defined type constructor. (Actually,
      this cannot happen at the moment due to the strong constraints
      between type levels and constructor binding time.)
   4. The expansion requires the expansion of another abbreviation,
      and this other expansion fails.
*)
let expand_abbrev_gen kind find_type_expansion env ty =
  let path, args, abbrev = match get_desc ty with
  | Tconstr (path,args,abbrev) -> path, args, abbrev
  | _ -> assert false
  in
  check_abbrev_env env;
  let level = get_level ty in
  let scope = get_scope ty in
  let lookup_abbrev = proper_abbrevs args abbrev in
  let expansion =
    (* first look for an existing expansion *)
    match find_expans kind path !lookup_abbrev with
    | None -> None
    | Some ty' -> try
        (* prerr_endline
           ("found a "^string_of_kind kind^" expansion for "^Path.name path);*)
        if level <> generic_level then update_level env level ty';
        update_scope scope ty';
        Some ty'
    with Escape _ ->
      (* in case of Escape, discard the stale expansion and re-expand *)
      forget_abbrev lookup_abbrev path;
      None
  in
  begin match expansion with
  | Some ty' -> ty'
  | None ->
      (* attempt to (re-)expand *)
      match find_type_expansion path env with
      | exception Not_found ->
          (* another way to expand is to normalize the path itself *)
          let path' = Env.normalize_type_path None env path in
          if Path.same path path' then raise_notrace Cannot_expand
          else newty2 ~level (Tconstr (path', args, abbrev))
      | (params, body, lv) ->
          (* prerr_endline
             ("add a "^string_of_kind kind^" expansion for "^Path.name path);*)
          let ty' =
            try
              subst env level kind abbrev (Some ty) params args body
            with Cannot_subst -> raise_escape_exn Constraint
          in
          (* For gadts, remember type as non exportable *)
          (* The ambiguous level registered for ty' should be the highest *)
          (* if !trace_gadt_instances then begin *)
          let scope = Int.max lv (get_scope ty) in
          update_scope scope ty;
          update_scope scope ty';
          ty'
  end

(* Expand respecting privacy *)
let expand_abbrev env ty =
  expand_abbrev_gen Public Env.find_type_expansion env ty

(* Expand once the head of a type *)
let expand_head_once env ty =
  try
    expand_abbrev env ty
  with Cannot_expand | Escape _ -> assert false

(* Check whether a type can be expanded *)
let safe_abbrev env ty =
  let snap = Btype.snapshot () in
  try ignore (expand_abbrev env ty); true with
    Cannot_expand ->
      (* The only caller checks [generic_abbrev] first *)
      (Btype.backtrack snap;
       false) [@untested]
  | Escape _ ->
      Btype.backtrack snap;
      cleanup_abbrev ();
      false

let rec try_expand_once_gen expand_abbrev env ty =
  match get_desc ty with
    Tconstr _ -> expand_abbrev env ty
  | Tquote t ->
      try_expand_once_gen expand_abbrev (incr_stage env) t |> new_quote_ty
  | Tsplice t ->
      try_expand_once_gen expand_abbrev (decr_stage env) t |> new_splice_ty
  | Tquote_eval t ->
      try_expand_once_gen expand_abbrev (incr_stage env) t |> new_quote_eval_ty
  | Tbox t ->
      try_expand_once_gen expand_abbrev env t |> new_box_ty
  | _ -> raise_notrace Cannot_expand

let unbox_ty env ty =
  match get_desc ty with
  | Tconstr (p, args, _) ->
    let pu = Path.unboxed_version p in
    begin match Env.find_type pu env with
    | _ -> Some (newty2 ~level:(get_level ty) (Tconstr (pu, args, ref Mnil)))
    | exception Not_found -> None
    end
  | _ ->
    simple_unbox_ty ty

let is_unboxable_ty env ty = unbox_ty env ty |> Option.is_some

(* Only valid on types that pass [is_unboxable_ty] *)
let unbox_ty_exn env ty =
  match unbox_ty env ty with
  | Some ty -> ty
  | None -> invalid_arg "not unboxable" [@untested] (* precondition *)

(* Expand the head of a type once.
   Raise Cannot_expand if the type cannot be expanded.
   May raise Escape, if a recursion was hidden in the type. *)
let try_expand_once = try_expand_once_gen expand_abbrev

(* This one only raises Cannot_expand *)
let try_expand_safe env ty =
  let snap = Btype.snapshot () in
  try try_expand_once env ty
  with Escape _ ->
    Btype.backtrack snap; cleanup_abbrev (); raise_notrace Cannot_expand

(* Note [Beta normal form]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~

   Rewriting is used in typing of quotes, splices and evaluations.
   We use it to normalise types with respect to the set of equations given by:
   * Quote-splice isomorphism (<[$(t)]> = t and t = $(<[t]>)).
   * Preservation of concrete types by eval (like [<[int]> eval = int] and
       [<[s -> t]> eval = <[s]> eval -> <[t]> eval]).
   To simplify our setting (restraining the expressive power of our system),
   we restrict the preservation equations to only be at next-stage-kinded types,
   e.g. <[value]> but not <[<[value]>]>.

   The available rewrites conveniently take the form of beta-reductions.
   After applying beta-reductions exhaustively, we end up with the normal form
   described in this note.

   Since quotes and splices are inverses, we will for convenience write
   [<[ t ]>^-1 = $t] and [$^-1 t = <[t]>].

   It turns out that it is much more natural to beta-reduce [eval] in the form
   [t qeval = <[t]> eval], hence we use the [Tquote_eval _] type former.

   For any type expression [t] after full head-rewriting, it is of the form
   [t = <[t' qeval^n]>^m] for natural [n], integer [m] and type expression [t'].
   If [n > 0], then [t'] is irreducible, and has to be one of the following:
   * Type variable,
   * Type constructor that is not persistent,
   * Quote-kinded type. *)

(* Perform one of the following head-position beta reductions via rewrites:
   * Reduce a quoted-eval through a concrete (persistent) type constructor.
   * Cancel a quote-splice pair.
   * Simplify a [Tbox] over a type with a unboxed version. *)
let rec try_reduce_once env t =
  match get_desc t with
  | Tquote_eval t ->
    try_reduce_quote_eval env t |> newty2 ~level:(get_level t)
  | Tbox t ->
    try_reduce_box t |> newty2 ~level:(get_level t)
  | Tsplice t -> begin
    match get_desc t with
    (* [$<[ t ]>] ==> [t] ]>] *)
    | Tquote t ->
      t
    (* reduce in subterm *)
    | Tsplice _ -> try_reduce_once (decr_stage env) t |> new_splice_ty
    | Tquote_eval _ -> try_reduce_once (decr_stage env) t |> new_splice_ty
    | _ -> raise_notrace Cannot_expand
    end
  | Tquote t -> begin
    match get_desc t with
    (* [<[ $t ]>] ==> [t] ]>] *)
    | Tsplice t ->
      t
    (* reduce in subterm *)
    | Tquote _ -> try_reduce_once (incr_stage env) t |> new_quote_ty
    | Tquote_eval _ -> try_reduce_once (incr_stage env) t |> new_quote_ty
    | _ -> raise_notrace Cannot_expand
    end
  | _ -> raise_notrace Cannot_expand

(** Apply a reduction step on [<[t]> eval].
    [copy_persistent] relies on this function to always return copies,
    and to behave well on ill-staged types. *)
and try_reduce_quote_eval env t =
  let path_must_be_persistent env path =
    if not (Env.path_is_persistent_in_quotations env path) then
      raise_notrace Cannot_expand
  in
  (* Unreachable: [try_reduce_poly] is only applied to [Tquote_eval]s. *)
  let try_reduce_poly env t =
    if is_Tpoly t then (try_reduce_once env t [@untested]) else t
  in
  match get_desc t with
  | Tvar _ | Tunivar _ -> raise_notrace Cannot_expand
  (* [<[t1 -> t2]> eval]  ==>  [<[t1]> eval -> <[t2]> eval] *)
  | Tarrow (a, t1, t2, c) ->
    (* Reduce the parameter type's [Tpoly] immediately *)
    let t1' = new_quote_eval_ty t1 |> try_reduce_once env in
    let t2' = new_quote_eval_ty t2 in
    Tarrow (a, t1', t2', c)
  (* [<[t1 * t2]> eval]  ==>  [<[t1]> eval * <[t2]> eval] *)
  | Ttuple tl ->
    Ttuple (List.map (fun (l, t) -> (l, new_quote_eval_ty t)) tl)
  (* [<[t box]> eval]  ==>  [<[t]> eval box] *)
  | Tbox t ->
    Tbox (new_quote_eval_ty t)
  (* [<[#(t1 * t2)]> eval]  ==>  [#(<[t1]> eval * <[t2]> eval)] *)
  | Tunboxed_tuple tl ->
    Tunboxed_tuple (List.map (fun (l, t) -> (l, new_quote_eval_ty t)) tl)
  (* [<[(t1, t2) typ]> eval]  ==>  [(<[t1]> eval, <[t2]> eval) typ] *)
  | Tconstr (p, tl, a) ->
    path_must_be_persistent env p;
    Tconstr (p, List.map new_quote_eval_ty tl, a)
  | Tmod (ty, mod_bounds) ->
    Tmod (new_quote_eval_ty ty, mod_bounds)
  (* [<[ < .. > ]> eval]  ==>  [< <[..]> eval >] *)
  | Tobject (t, ct) ->
    (* Attempt to reduce the field list immediately:
       - If the object type is open, then its tail ([Tvar] or [Tunivar])
         will [raise_notrace Cannot_expand]. [Cannot_expand] propagates to here
         so the [Tobject] does not reduce at all.
         Alternatively, the object type has a private row type given by
         a [Tconstr], in which case we will reduce if it is persistent.
       - If the object type is closed, its final element is a [Tnil] and
         the entire [Tobject] will reduce just fine. *)
    (* CR metaprogramming jbachurski: As for [Tvariant], it would be nicer
       to support open object types here. *)
    Tobject (
      try_reduce_once env (new_quote_eval_ty t),
      ref (
        Option.map
          (fun (p, tl) ->
            (path_must_be_persistent env p;
            p, List.map new_quote_eval_ty tl) [@untested]
              (* Not reached: needs an object type with a class path under
                 eval *)
              )
          !ct))
  (* [<[ < a: t, .. > ]> eval] ==> [<a : <[t]> eval, <[..]> eval >] *)
  | Tfield (s, k, t_method, t_rest) ->
    Tfield (
      s, k,
      (* If the method type's [Tpoly] is present, we reduce it. *)
      try_reduce_poly env (new_quote_eval_ty t_method),
      (* Immediately reduce other fields to make sure we don't get stuck. *)
      try_reduce_once env (new_quote_eval_ty t_rest))
  | Tnil -> Tnil
  (* reduce in subterm *)
  | Tquote _ | Tsplice _ | Tquote_eval _ ->
    Tquote_eval (try_reduce_once (incr_stage env) t)
  (* [<[ < > ]> eval] ==> [< >] *)
  (* [<[ [ `A of t ... ] | ]> eval] ==> [ [ `A of <[t]> eval | ... ] ] *)
  | Tvariant row ->
    (* Immediately beta-reduce [more] -- only reduces closed variant types *)
    (* CR metaprogramming jbachurski: We should not need a restriction to
       closed row types, and allow having [Tquote_eval] on row variables.
       As is, this is incomplete and order-dependent. Same for [Tobject]. *)
    let more = row_more row |> new_quote_eval_ty |> try_reduce_once env in
    Tvariant (copy_row new_quote_eval_ty true row false more)
  (* [<['a. t]> eval] ==> ['b. (<[{$'b/'a} t]> eval)],
      where {t/x} is a substitution of t for x. *)
  | Tpoly (t, tl) ->
    (* We quantify again, but with the univars [tl'] at an outer stage.
        This means all instances of univars [tl] have to be replaced
        by a corresponding instance in [tl'] spliced. *)
    let copy tv =
      newty3 ~level:(get_level tv) ~scope:(get_scope tv) (get_desc tv)
      |> new_splice_ty
    in
    let tl', t' =
      For_copy.with_scope (fun copy_scope ->
        instance_poly' copy_scope ~keep_names:true
          ~fixed:false ~partial:true ~copy_var:(Some copy) tl t)
    in
    let tl' =
      List.map
        (fun t ->
           match get_desc t with
           | Tsplice uv -> uv
           | _ -> assert false)
        tl'
    in
    Tpoly (new_quote_eval_ty t', tl')
  (* [<[(sort 'a). t]> eval] ==> [(sort 'a). <[t]> eval] *)
  | Trepr (t, sl) ->
    Trepr (new_quote_eval_ty t, sl)
  (*  [<[ module S with type typ = t ]> eval]
      ==> [module S with type typ = <[t]> eval] *)
  | Tpackage { pack_path; pack_cstrs } ->
    path_must_be_persistent env pack_path;
    Tpackage { pack_path;
               pack_cstrs =
                 List.map (fun (n, t) -> n, new_quote_eval_ty t) pack_cstrs }
  (* It is safe not to expand [Tof_kind], and we do not need to currently *)
  | Tof_kind _ -> raise_notrace Cannot_expand
  | Tlink _ | Tsubst _ -> assert false

and try_reduce_box t =
  match get_desc t with
  (* [t# box] ==> [t] *)
  | Tconstr (p, args, _) ->
    begin match Path.boxed_version p with
    | Some boxed_p -> Tconstr (boxed_p, args, ref Mnil)
    | None -> raise_notrace Cannot_expand
    end
  (* [#(t1 * t2) box] ==> [t1 * t2] *)
  | Tunboxed_tuple tys -> Ttuple tys
  | _ -> raise_notrace Cannot_expand

(* Perform head-position reductions exhaustively til the normal form. *)
let rec try_reduce env ty =
  let ty' = try_reduce_once env ty in
  try try_reduce env ty'
  with Cannot_expand -> ty'

(** Deeply reduce all [Tquote_eval]s appearing in a type.
    The resulting type does not contain any [Tquote_eval]s and has no sharing.
    Raises [Cannot_expand] on failure. *)
let rec try_full_reduce_quote_eval_desc env = function
  | Tquote_eval t ->
    try_reduce_quote_eval env t |> try_full_reduce_quote_eval_desc env
  | Tvariant row ->
    (* unimplemented by [copy_type_desc], follows [try_reduce_quote_eval] *)
    Tvariant (
      copy_row (try_full_reduce_quote_eval env) true row false (row_more row))
  | t ->
    copy_type_desc (try_full_reduce_quote_eval env) Fun.id t
and try_full_reduce_quote_eval env t =
  try_full_reduce_quote_eval_desc env (get_desc t)
  |> newty3 ~level:(get_level t) ~scope:(get_scope t)

(* [Predef]'s [eval] and [box] are special -- we want to always expand it in
   [reduce_head], so we special-case its abbreviation expansion there. *)
let expand_reducible_abbrevs env ty =
  match get_desc ty with
  | Tconstr (path, [_], _) when Path.same path Predef.path_eval
                             || Path.same path Predef.path_box ->
    try_expand_once env ty
  | _ -> raise_notrace Cannot_expand


let try_expand_reducible_abbrevs_once =
   try_expand_once_gen expand_reducible_abbrevs

(* Fully expand the head of a type. *)
let try_expand_head ?(fuel = 5000)
    (try_once : Env.t -> type_expr -> type_expr) (env : Env.t) ty =
  (* Merlin-jst: we give this function a fuel parameter because this function sometimes
     loops forever. See tests tests/test-dirs/type-enclosing/issue1335.t
     and tests/test-dirs/type-enclosing/issue1755.t

     This issue is resolved in upstream Merlin, but the upstream Merlin maintainers are
     unsure why (they believe is was due to merging changes in Printtyp when merging
     5.2 compiler changes). This is a cheap and dirty solution to prevent crashing. *)
  let rec loop try_once env ty ~fuel =
    if fuel <= 0 then raise Cannot_expand;
    let ty' = try_once env ty in
    if ty == ty' then ty' else
    try loop try_once env ty' ~fuel:(fuel - 1)
    with Cannot_expand ->
      try try_reduce env ty'
      with Cannot_expand -> ty'
  in
  try loop try_once env ty ~fuel
  with Cannot_expand -> try_reduce env ty

let reduce_head ~expand_reducible_abbrevs env ty =
  let try_once =
    if expand_reducible_abbrevs
    then try_expand_reducible_abbrevs_once
    else (fun _env _ty -> raise_notrace Cannot_expand)
  in
  try try_expand_head try_once env ty
  with Cannot_expand -> ty

(* Unsafe full expansion, may raise [Unify [Escape _]]. *)
let expand_head_unif env ty =
  try
    try_expand_head try_expand_once env ty
  with
  | Cannot_expand -> ty
  | Escape e -> raise_for Unify (Escape e)

(* Safe version of expand_head, never fails *)
let expand_head env ty =
  try try_expand_head try_expand_safe env ty
  with Cannot_expand -> ty

let _ = forward_try_expand_safe := try_expand_safe


(* Expand until we find a non-abstract type declaration,
   use try_expand_safe to avoid raising "Unify _" when
   called on recursive types
 *)

type typedecl_extraction_result =
  | Typedecl of Path.t * Path.t * type_declaration
  | Has_no_typedecl
  | May_have_typedecl

let rec extract_concrete_typedecl env ty =
  match get_desc ty with
    Tconstr (p, _, _) ->
      begin match Env.find_type p env with
      | exception Not_found -> May_have_typedecl
      | decl ->
          if not (type_kind_is_abstract decl) then Typedecl(p, p, decl)
          else begin
            match try_expand_safe env ty with
            | exception Cannot_expand -> May_have_typedecl
            | ty ->
                match extract_concrete_typedecl env ty with
                | Typedecl(_, p', decl) -> Typedecl(p, p', decl)
                | Has_no_typedecl -> Has_no_typedecl
                | May_have_typedecl -> May_have_typedecl
          end
      end
  | Tpoly(ty, _) -> extract_concrete_typedecl env ty
  | Tmod _ ->
    Misc.fatal_error "Ctype.extract_concrete_typedecl: unexpected Tmod"
    [@untested]
  | Trepr _ -> Has_no_typedecl
  | Tquote ty -> extract_concrete_typedecl (incr_stage env) ty
  | Tsplice ty -> extract_concrete_typedecl (decr_stage env) ty
  | Tquote_eval ty -> extract_concrete_typedecl (incr_stage env) ty
  | Tbox inner ->
      begin match try_expand_head try_expand_safe env ty with
      | ty -> extract_concrete_typedecl env ty
      | exception Cannot_expand ->
          match extract_concrete_typedecl env inner with
          | May_have_typedecl -> May_have_typedecl
          (* If [inner] has a concrete typedecl, [inner box] can never
             expand further: types with concrete kinds cannot be refined
             by GADT equations (see [is_instantiable]). *)
          | Typedecl _ | Has_no_typedecl -> Has_no_typedecl
      end
  | Tarrow _ | Ttuple _ | Tunboxed_tuple _ | Tobject _ | Tfield _ | Tnil
  | Tvariant _ | Tpackage _ | Tof_kind _ -> Has_no_typedecl
  | Tvar _ | Tunivar _ -> May_have_typedecl
  | Tlink _ | Tsubst _ -> assert false

(* Implementing function [expand_head_opt], the compiler's own version of
   [expand_head] used for type-based optimisations.
   [expand_head_opt] uses [Env.find_type_expansion_opt] to access the
   manifest type information of private abstract data types which is
   normally hidden to the type-checker out of the implementation module of
   the private abbreviation. *)

let expand_abbrev_opt env ty =
  expand_abbrev_gen Private Env.find_type_expansion_opt env ty

let safe_abbrev_opt env ty =
  let snap = Btype.snapshot () in
  try ignore (expand_abbrev_opt env ty); true
  with Cannot_expand | Escape _ ->
    Btype.backtrack snap;
    false

let try_expand_once_opt = try_expand_once_gen expand_abbrev_opt

let try_expand_safe_opt env ty =
  let snap = Btype.snapshot () in
  try try_expand_once_opt env ty
  with Escape _ ->
    Btype.backtrack snap; raise_notrace Cannot_expand

let expand_head_opt env ty =
  try try_expand_head try_expand_safe_opt env ty with Cannot_expand -> ty

let create_yielding_mode_l yielding =
  let yielding =
    if Language_extension.(is_at_least Mode_polymorphism Alpha)
    then fst (Yielding.newvar_above 0 yielding)
    else yielding
  in
  Yielding.disallow_right yielding

let prim_params_yielding env ty ~arity =
  let rec arg_yieldings acc ty n =
    if n <= 0 then Some acc
    else
      match get_desc (expand_head_opt env ty) with
      | Tarrow ((_, marg, _), _, ret, _) ->
        let yielding =
          Yielding.disallow_right (With_locality.proj_comonadic Yielding marg)
        in
        arg_yieldings (yielding :: acc) ret (n - 1)
      | _ -> None
  in
  match arg_yieldings [] ty arity with
  | None | Some [] -> Yielding.disallow_right Yielding.max
  | Some (_ :: _ as yieldings) ->
    create_yielding_mode_l (Yielding.join yieldings)

let is_principal ty =
  not !Clflags.principal || get_level ty >= subject_level

type unwrapped_type_expr =
  { ty : type_expr
  ; wrapping : Jkind.Unboxed_field_transformation.t
  ; or_null : unwrapped_or_null option;
  }

and unwrapped_or_null =
  { decl : type_declaration
  ; args : type_expr list
  ; prev : unwrapped_type_expr
  }

let mk_unwrapped_type_expr ty =
  { ty; wrapping = Jkind.Unboxed_field_transformation.id; or_null = None }

type unbox_result =
  (* unboxing process made a step: either an unboxing, a removal of a [Tpoly],
     or an unboxed [or_null] type *)
  | Stepped of unwrapped_type_expr
  (* unboxing process unboxed a product. Invariant: length >= 2 *)
  | Stepped_record_unboxed_product of unwrapped_type_expr list
  (* no step to make; we're all done here *)
  | Final_result
  (* definition not in environment: missing cmi *)
  | Missing of Path.t

(* We pass in [ty] as an [unwrapped_type_expr], which represents the state of a
   process of unwrapping before we do this extra step. This allows us to
   backtrack in case an [or_null] we unwrap here cannot be re-applied, such as
   for:

     let rec bad () : float# or_null = Null

   Although this is ill-typed, we don't realize this when we typecheck it with
   [type_approx], which we use for recursive functions. This gets us into
   trouble when [type_approx] calls [type_jkind], which could then unwrap and
   re-wrap an invalid application of [or_null] like the above. So, to avoid
   needing to consider invalid applications of [or_null], we use the previous
   [unwrapped_type_expr] as a fallback. *)
let unbox_once env ty =
  match get_desc ty.ty with
  | Tconstr (p, args, _) ->
    begin match Env.find_type p env with
    | exception Not_found -> Missing p
    | decl ->
      let apply ty2 ~extra_substs =
        let extra_params, extra_args = List.split extra_substs in
        (* put extras first as they're often empty. *)
        apply env (extra_params @ decl.type_params) ty2 (extra_args @ args)
      in
      begin match find_unboxed_type decl with
      | Some (ty2, modality, mutability) ->
        let extra_substs =
          match Env.find_type_descrs p env with
          | Type_variant ([ ({ cstr_generalized = true } as cstr) ], _, _) ->
            (* Unboxed GADT wrappers need the same B1-B4 projection as boxed
               GADTs, but projected onto the instantiated head arguments of the
               wrapper type rather than the declaration parameters. *)
            Btype.Jkind0.gadt_payload_subst
              ~projected_params:args
              ~cstr_res:(Some cstr.cstr_res)
              ~payload_tys:[ty2]
              ~get_free_vars:(free_variable_set_of_list env)
          | Type_variant ([{ cstr_generalized = false }], _, _) -> []
          | Type_variant (_not_one, _, _) ->
            Misc.fatal_error "Ctype.unbox_once: not just one constructor"
            [@untested]
          | Type_abstract _ | Type_record _
          | Type_record_unboxed_product _ | Type_open -> []
          | exception Not_found ->
            (* but we found it earlier! *)
            Misc.fatal_error "Ctype.unbox_once: expected to find [p] in [env]"
            [@untested]
        in
        Stepped
          { ty = apply ty2 ~extra_substs;
            wrapping =
              Jkind.Unboxed_field_transformation.of_field ~mutability ~modality;
            or_null = None }
      | None -> begin match decl.type_kind with
        | Type_record_unboxed_product ([_], _, _) ->
          (* [find_unboxed_type] would have returned [Some] *)
          Misc.fatal_error "Ctype.unbox_once" [@untested]
        | Type_record_unboxed_product
            ((_::_::_ as lbls), _, _) ->
          Stepped_record_unboxed_product
            (List.map (fun ld ->
                 { ty = apply ld.ld_type ~extra_substs:[];
                   wrapping = Jkind.Unboxed_field_transformation.of_label ld;
                   or_null = None }) lbls)
        | Type_record_unboxed_product ([], _, _) ->
          Misc.fatal_error "Ctype.unboxed_once: fieldless record" [@untested]
        | Type_variant (cstrs, Variant_with_null, _) ->
          begin match Datarepr.find_variant_with_null_payload cstrs with
          | Some
              { payload_cstr = { cd_res; _ };
                payload_arg = { ca_type; ca_modalities = modality; _ } } ->
            let extra_substs =
              Btype.Jkind0.gadt_payload_subst
                ~projected_params:args ~cstr_res:cd_res
                ~payload_tys:[ca_type]
                ~get_free_vars:(free_variable_set_of_list env)
            in
            Stepped
              { ty = apply ca_type ~extra_substs;
                wrapping =
                  Jkind.Unboxed_field_transformation.of_modality modality;
                or_null = Some { decl; args; prev = ty } }
          | None ->
            Misc.fatal_error "Invalid constructor for Variant_with_null"
            [@untested]
          end
        | Type_abstract _ | Type_record _ | Type_variant _ | Type_open ->
          Final_result
        end
      end
    end
  | Tpoly (ty, univars) ->
    Stepped (mk_unwrapped_type_expr (instance_poly_for_jkind univars ty))
  | Tmod (ty, _) -> Stepped (mk_unwrapped_type_expr ty)
  | _ -> Final_result

let contained_without_boxing env ty =
  match get_desc ty with
  | Tconstr (p, args, _) ->
    begin match Env.find_type p env with
    | { type_kind = Type_variant (cstrs, Variant_with_null, _);
        type_params; _ } ->
      (* Both constructors' arguments are contained without boxing. We
         don't step to the payload with [unbox_once] here: which
         constructor is the null constructor is only known once
         [update_decl_jkind] has filled in the argument sorts, and the
         callers of this function run before that on the current
         recursive group. Returning the arguments of both constructors
         does not depend on constructor order or sorts. *)
      List.concat_map
        (fun (cstr : constructor_declaration) ->
           match cstr.cd_args with
           | Cstr_tuple cargs ->
             let payload_tys =
               List.map (fun (carg : constructor_argument) -> carg.ca_type)
                 cargs
             in
             let extra_substs =
               Btype.Jkind0.gadt_payload_subst
                 ~projected_params:args ~cstr_res:cstr.cd_res ~payload_tys
                 ~get_free_vars:(free_variable_set_of_list env)
             in
             let extra_params, extra_args = List.split extra_substs in
             List.map
               (fun ty ->
                  apply env (extra_params @ type_params) ty (extra_args @ args))
               payload_tys
           | Cstr_record _ ->
             (* [Typedecl] rejects [@@or_null] constructors with record
                arguments ("each constructor must be nullary or unary"). *)
             [] [@untested])
        cstrs
    | _ | exception Not_found ->
      begin match unbox_once env (mk_unwrapped_type_expr ty) with
      | Stepped { ty; wrapping = _; or_null = _ } -> [ty]
      | Stepped_record_unboxed_product tys ->
        List.map (fun { ty; _ } -> ty) tys
      | Final_result | Missing _ -> []
      end
    end
  | Tunboxed_tuple labeled_tys ->
    List.map snd labeled_tys
  | Tpoly (ty, _) -> [ty]
  | Tmod (ty, _) -> [ty]
  | Trepr (_, _) ->
    (* The callers pass components of type declarations, which can't be
       [Trepr]: [repr_] is only accepted at the top of the type of a value or
       a method, and [Typedecl] rejects it in fields. *)
    (Misc.fatal_error "Ctype.contained_without_boxing: repr" [@untested])
  | Tvar _ | Tarrow _ | Ttuple _ | Tobject _ | Tfield _ | Tnil | Tlink _
  | Tsubst _ | Tvariant _ | Tunivar _ | Tpackage _ | Tof_kind _ | Tbox _
  | Tquote _ | Tsplice _ | Tquote_eval _ -> []

(* We use ty_prev to track the last type for which we found a definition,
   allowing us to return a type for which a definition was found even if
   we eventually bottom out at a missing cmi file, or otherwise. *)
let rec get_unboxed_type_representation ~wrapping ~or_null env ty_prev ty fuel =
  match get_desc ty with
  | Tmod (ty, _) ->
    (* Mode bounds do not affect the runtime representation, so [Tmod]
       wrappers are transparent here, at no fuel cost. In particular a [Tmod]
       must never be returned from this function: it carries no definition, so
       it may not become [ty_prev] (the missing-cmi fallback, whose kind could
       then only be estimated as [any]), and representation-oriented consumers
       such as [Typeopt.classify] expect never to see one. *)
    get_unboxed_type_representation ~wrapping ~or_null env ty_prev ty fuel
  | _ ->
  if fuel < 0 then Error { ty; wrapping; or_null }
  else
    (* We use expand_head_opt version of expand_head to get access
       to the manifest type of private abbreviations. *)
    let ty = expand_head_opt env ty in
    match unbox_once env { ty; wrapping; or_null } with
    | Stepped { ty = ty2; wrapping = wrapping2; or_null = or_null2 } ->
      let wrapping =
        Jkind.Unboxed_field_transformation.nest ~outer:wrapping ~inner:wrapping2
      in
      begin match or_null, or_null2 with
      | None, or_null | or_null, None ->
        get_unboxed_type_representation ~wrapping ~or_null env ty ty2 (fuel - 1)
      | Some _, Some _ ->
        (* Nested or-nulls are possible as a result of [Typecore.type_approx] *)
        Ok { ty = ty_prev; wrapping; or_null }
      end
    | Stepped_record_unboxed_product _ | Final_result ->
      Ok { ty; wrapping; or_null }
    | Missing _ -> Ok { ty = ty_prev; wrapping; or_null }

let get_unboxed_type_representation env ty =
  (* Do not give too much fuel: PR#7424 *)
  get_unboxed_type_representation
    ~wrapping:Jkind.Unboxed_field_transformation.id ~or_null:None env ty ty 100

let get_unboxed_type_approximation env ty =
  match get_unboxed_type_representation env ty with
  | Ok ty | Error ty -> ty

let unwrap_until_or_null env ty =
  let unwrapped_ty = get_unboxed_type_approximation env ty in
  match unwrapped_ty.or_null with
  | Some { prev; _ } -> prev.ty
  | None -> unwrapped_ty.ty


(* forward declarations *)
let type_equal' = ref ((fun _ _ _ -> Misc.fatal_error "type_equal") [@untested])
let type_jkind_purely_if_principal' =
  ref ((fun _ _ -> Misc.fatal_error "type_jkind_purely_if_principal")
       [@untested])

(* Helper functions for creating jkind contexts *)
let mk_is_abstract env p =
  match Env.find_type p env with
  | exception Not_found ->
    (* [p]'s declaration is unavailable, most likely because its cmi is
       missing. Treat [p] as abstract so normalization never skips it. *)
    true
  | decl ->
    match decl.type_kind with
    | Type_abstract _ ->
      (* Check if it's truly abstract (no manifest) or just an abbreviation *)
      begin match decl.type_manifest with
      | None -> true  (* Truly abstract - no manifest *)
      | Some _ -> false  (* Type abbreviation - has manifest *)
      end
    | Type_variant _ | Type_record _ | Type_open
    | Type_record_unboxed_product _ -> false

let mk_jkind_context env jkind_of_type =
  let lookup_type p =
    match Env.find_type p env with
    | decl -> Some decl
    | exception Not_found -> None
  in
  { Jkind.jkind_of_type;
    is_abstract = mk_is_abstract env;
    lookup_type;
  }

let apply_layout_wrapping_l ~env
      ~unwrapped_ty:{ ty = _; or_null; wrapping = _ }
      jkind : (_, unwrapped_type_expr) Result.t =
  let get_layout jkind =
    match Jkind.extract_layout env jkind with
    | Ok l -> l
    | Error _ -> Jkind_types.Layout.Any Jkind_types.Scannable_axes.max
  in
  match or_null with
  | Some { prev; _ } ->
    (* The layout on ['a or_null] is imprecise - it's always [scannable]. But
        when ['a] is [non_float]/[non_pointer64]/[non_pointer], we can give
        ['a or_null] the same separability (per [Jkind.apply_or_null_l]). So
        here we recompute the layout based on the inner jkind. *)
    begin match Jkind.apply_or_null_l env jkind with
    | Ok jkind -> Ok (get_layout jkind)
    | Error () -> Error prev
    end
  | None ->
    Ok (get_layout jkind)

let apply_jkind_wrapping_l ~env ~level
          ~unwrapped_ty:{ ty; or_null; wrapping } jkind =
  begin
    match or_null with
    | Some { decl; args; _ } ->
      (* The declaration supplies the mode crossing behavior of the
         [or_null]-like type. The stored arguments instantiate that behavior
         for the wrapper that was unwrapped. *)
      begin match
        apply_layout_wrapping_l ~env
          ~unwrapped_ty:{ ty; wrapping; or_null } jkind
      with
      | Ok layout ->
        let instance_jkind =
          jkind_subst env level decl.type_params args decl.type_jkind
        in
        Ok (Jkind.set_layout instance_jkind layout)
      | Error _ as e -> e
      end
    | None -> Ok jkind
  end
  |> Result.map (Jkind.Unboxed_field_transformation.apply_l wrapping)

(* Given some unwrapped type [t] and kind [k], try to produce some [t'] and
   [k'] such that the constraint [t : k] can be reduced to [t' : k'] (where the
   latter implies the former).

   Fails if no [t] could have kind [k]. *)
let apply_jkind_wrapping_r ~env ~unwrapped_ty:{ ty; wrapping; or_null } jkind =
  let jkind =
    if Option.is_some or_null then
      (* The testsuite passes if we replace the body of this [then] with
         [assert false]. But we don't have a principled reason why (one likely
         exists by thinking sufficiently hard about the sole callsite in
         [constrain_type_jkind].) *)
      (* Unreachable: the sole caller, [product] in [constrain_type_jkind],
         passes the components of unboxed records and tuples, which are built
         with [or_null = None]. *)
      (Jkind.apply_or_null_r env jkind [@untested])
    else
      Ok jkind
  in
  Result.bind jkind (fun jkind ->
    Jkind.Unboxed_field_transformation.apply_r wrapping jkind
    |> Result.map (fun jkind -> ty, jkind))

let maybe_expand_component env ty ~expand_components =
  match expand_components with
  | false -> mk_unwrapped_type_expr ty
  | true -> get_unboxed_type_approximation env ty

let unify' = (* Forward declaration *)
  ref ((fun _env _t1 _t2 -> assert false) [@untested])

(* We parameterize [estimate_type_jkind] by a function
   [expand_component] because some callers want expansion of types and others
   don't.

   [ignore_mod_bounds] is for an optimization in [constrain_type_jkind]. When
   [true], [constrain_type_jkind] only cares about the layout of the jkind and
   not its mod-bounds, so we don't perform a substitution into the
   with-bounds. *)
let rec compute_ty_wrapping_layout ~expand_components ~ignore_mod_bounds env
          unwrapped_ty =
  let jkind =
    (* CR layouts v2.8: This pretty ridiculous use of [estimate_type_jkind]
        just to throw most of it away will go away once we get [layout_of].
        Internal ticket 2912. *)
    estimate_type_jkind ~expand_components ~ignore_mod_bounds env
      unwrapped_ty.ty
  in
  match apply_layout_wrapping_l ~env ~unwrapped_ty jkind with
  | Ok layout -> (unwrapped_ty.ty, unwrapped_ty.wrapping), layout
  | Error prev_unwrapped_ty ->
    compute_ty_wrapping_layout ~expand_components ~ignore_mod_bounds env
      prev_unwrapped_ty
and estimate_type_jkind ~expand_components ~ignore_mod_bounds env ty =
  match get_desc ty with
  | Tvar { jkind } -> Jkind.disallow_right jkind
  | Tarrow _ -> Jkind.for_arrow
  | Ttuple elts -> Jkind.for_boxed_tuple elts
  | Tunboxed_tuple ltys ->
      let tys = List.map snd ltys in
      estimate_unboxed_product_jkind ~expand_components ~ignore_mod_bounds env
        (List.map (fun ty -> ty, Jkind.Unboxed_field_transformation.id) tys)
        ~why:Jkind_intf.History.Unboxed_tuple
  | Tconstr (p, args, _) -> begin try
      let type_decl = Env.find_type p env in
      let jkind =
        match type_decl.type_kind with
        | Type_record_unboxed_product
            (lbls, Record_unboxed_product_undetermined, _)
          when expand_components ->
          (* This is an unboxed product with at least one [any] field, so we
             need to recompute the jkind if we want it to be precise *)
          let label_params_and_tys, record_params =
            instance_label_declarations ~fixed:false (Array.of_list lbls)
              ~params:type_decl.type_params
          in
          let uenv = Expression { env; in_subst = false } in
          begin try
            List.iter2 (!unify' uenv) record_params args
          with
          | Unify_trace _ ->
            (* Shouldn't happen, since [record_params] should just be type
               variables *)
            (Misc.fatal_errorf "failed to unify %a"
               (Format_doc.compat Path.print) p [@untested])
          end;
          let fields =
            List.map2
              (fun lbl (_, ty) ->
                 ty, Jkind.Unboxed_field_transformation.of_label lbl)
              lbls (Array.to_list label_params_and_tys)
          in
          estimate_unboxed_product_jkind ~expand_components ~ignore_mod_bounds
            env fields ~why:Jkind_intf.History.Unboxed_record
        | _ -> type_decl.type_jkind
      in
      (* Checking [has_with_bounds] here is needed for correctness, because
         intersection types sometimes do not unify with themselves. Removing
         this check causes typing-misc/pr7937.ml to fail. *)
      if not ignore_mod_bounds
         && Jkind.has_with_bounds jkind
         && List.compare_length_with args 0 <> 0
      then
        let level = get_level ty in
        (* CR layouts v2.8: We could possibly skip this substitution if we're
           called from [constrain_type_jkind]; the jkind returned without
           substing is just weaker than the one we would get by substing.
           Internal ticket 5107. *)
        jkind_subst env level type_decl.type_params args jkind
      else
        jkind
    with
    (* CR layouts v2.8: It will be confusing when a [Cannot_subst] leads to
       a [Missing_cmi]. Internal ticket 5109. *)
    | Cannot_subst | Not_found -> Jkind.Builtin.any ~why:(Missing_cmi p)
    end
  | Tmod (ty, mod_bounds) ->
    let jkind =
      estimate_type_jkind ~expand_components ~ignore_mod_bounds env ty
    in
    if ignore_mod_bounds
    then jkind
    else
      { jkind with
        jkind =
          { jkind.jkind with
            mod_bounds =
              Jkind0.Mod_bounds.meet jkind.jkind.mod_bounds mod_bounds
          }
      }
  | Tobject _ -> Jkind.for_object
  | Tfield _ -> Jkind.Builtin.value ~why:Tfield
   (* CR quoted-kinds jbachurski: These quote/splice the jkind. *)
  | Tquote ty ->
    estimate_type_jkind ~expand_components ~ignore_mod_bounds (incr_stage env)
      ty
    |> Jkind.map_type_expr new_quote_ty
  | Tsplice ty ->
    estimate_type_jkind ~expand_components ~ignore_mod_bounds (decr_stage env)
      ty
    |> Jkind.map_type_expr new_splice_ty
  | Tquote_eval ty ->
    estimate_type_jkind ~expand_components ~ignore_mod_bounds (incr_stage env)
      ty
    |> Jkind.map_type_expr new_quote_ty
  | Tbox _ -> Jkind.Builtin.value ~why:Boxed
  | Tnil -> Jkind.Builtin.value ~why:Tnil
  | Tlink _ | Tsubst _ -> assert false
  | Tvariant row ->
     Jkind.for_boxed_row row
  | Tunivar { jkind } -> Jkind.disallow_right jkind
  | Tpoly (ty, univars) ->
    (* The jkind of [ty] might mention the variables bound in this [Tpoly]
       node, and so just returning it here would be wrong. Instead, we need
       to eliminate these variables. We do this by replacing them with
       [Tof_kind]s. *)
    instance_poly_for_jkind univars ty
    |> estimate_type_jkind ~expand_components ~ignore_mod_bounds env
  | Trepr (ty, _sort_vars) ->
    estimate_type_jkind ~expand_components ~ignore_mod_bounds env ty
  | Tof_kind jkind ->
    (* A [Tof_kind] is substitued for existential [Tvar]s or [Tunivar]s bound in
       a [Tpoly] that would escape their scope. In both cases, we can never
       learn more about about the type of the [Tvar] or [Tunivar] (see note
       [Tunivar best-ness]), so it is safe to mark is as best. *)
    Jkind.mark_best jkind
  | Tpackage _ -> Jkind.for_non_float ~why:First_class_module
and estimate_unboxed_product_jkind
      ~expand_components ~ignore_mod_bounds ~why env fields =
  let fields, layouts =
    List.map
      (fun (ty, wrapping) ->
         let (ty, inner_wrapping), layout =
           compute_ty_wrapping_layout ~expand_components ~ignore_mod_bounds env
             (maybe_expand_component env ty ~expand_components)
         in
         (ty,
          Jkind.Unboxed_field_transformation.nest ~outer:wrapping
            ~inner:inner_wrapping),
         layout)
      fields
    |> List.split
  in
  Jkind.product_of_fields ~why fields layouts

let rec estimate_type_jkind_unwrapped
      level ~expand_components ~ignore_mod_bounds env ~unwrapped_ty =
  match
    estimate_type_jkind ~expand_components ~ignore_mod_bounds env
      unwrapped_ty.ty
    |> apply_jkind_wrapping_l ~env ~level ~unwrapped_ty
  with
  | Ok jkind -> jkind
  | Error prev_unwrapped_ty ->
    estimate_type_jkind_unwrapped level ~expand_components ~ignore_mod_bounds
      env ~unwrapped_ty:prev_unwrapped_ty

let type_jkind ~ignore_mod_bounds env ty =
  let unwrapped_ty = get_unboxed_type_approximation env ty in
  estimate_type_jkind_unwrapped (get_level ty) ~unwrapped_ty
    ~expand_components:true ~ignore_mod_bounds env

let type_jkind_base env ty =
  let jkind = type_jkind ~ignore_mod_bounds:true env ty in
  jkind.jkind.base

let type_jkind env ty =
  type_jkind ~ignore_mod_bounds:false env ty

(* CR layouts v2.8: This function is quite suspect. See Jane Street internal
   gdoc titled "Let's kill type_jkind_purely". Internal ticket 3782. *)
let type_jkind_purely env ty =
  if !Clflags.principal || Env.has_local_constraints env then
    (* We snapshot to keep this pure; see the test in [typing-local/crossing.ml]
       that mentions snapshotting for an example. *)
    let snap = Btype.snapshot () in
    let jkind = type_jkind env ty in
    Btype.backtrack snap;
    jkind
  else
    type_jkind env ty

(* CR layouts v2.8: It's possible we can remove this function if we change
   [jkind_subst] to not substitute non-principal things. Investigate.
   Internal ticket 5111. *)
let type_jkind_purely_if_principal env ty =
  match is_principal ty with
  | true -> Some (type_jkind_purely env ty)
  | false -> None
let () = type_jkind_purely_if_principal' := type_jkind_purely_if_principal

let estimate_type_jkind =
  estimate_type_jkind ~expand_components:false

(* After type_jkind_purely_if_principal is defined, we can use it directly *)
let mk_jkind_context_check_principal env =
  mk_jkind_context env (type_jkind_purely_if_principal env)

(* For cases where we always want Some (type_jkind_purely env ty) *)
let mk_jkind_context_always_principal env =
  mk_jkind_context env (fun ty -> Some (type_jkind_purely env ty))

(**** checking jkind relationships ****)

(* The ~allow_mutation argument controls what effects this may have on `ty`. If
   true, then we will update the jkind of type variables to make the check true,
   if possible.  If false, we won't (but will still instantiate sort variables).
 *)
let constrain_type_jkind ~allow_mutation env ty jkind =
  (* The [expanded] argument says whether we've already tried [expand_head_opt].

     The "fuel" argument is used because we're duplicating the loop of
     `get_unboxed_type_representation`, but performing jkind checking at each
     step.  This allows to check examples like:

       type 'a t = 'a list
       type s = { lbl : s t } [@@unboxed]

     Here, we want to see [s t] has jkind value, and this only requires
     expanding once to see [t] is list and [s] is irrelevant.  But calling
     [get_unboxed_type_representation] itself would otherwise get into a nasty
     loop trying to also expand [s], and then performing jkind checking to
     ensure it's a valid argument to [t].  (We believe there are still loops
     like this that can occur, though, and may need a more principled solution
     later).

     As this unboxed types, it might also encounter modalities. These modalities
     are accommodated by changing [jkind], the expected jkind of the type.
     Trying to apply the modality to the jkind extracted from [ty] would be
     wrong, as it would incorrectly change the jkind on a [Tvar] to mode-cross
     more than necessary.  *)
  let rec loop ~fuel ~expanded env ty ty's_jkind jkind =
    let type_equal = !type_equal' env in
    let context = mk_jkind_context_check_principal env in
    (* Just succeed if we're comparing against [any] *)
    if Jkind.is_obviously_max jkind then Ok () else
    if fuel < 0 then
      Error (
        Jkind.Violation.of_ ~context env (
          Not_a_subjkind (ty's_jkind, jkind, [Constrain_ran_out_of_fuel])))
    else
    match get_desc ty with
    (* The [ty's_jkind] we get here is an **r** jkind, necessary for
       the call to [intersection_or_error]. And even if [ty] has unbound
       variables, [ty's_jkind] can't have any variables in it, so we're OK. *)
    | Tvar { jkind = ty's_jkind } when allow_mutation ->
       (* Mutable tyvars are special in at least two ways:

          1) Suppose we're processing [type 'a t = 'a list]. The ['a] on the
          left will be born with an [Unannotated_type_parameter] history and a
          sort variable as its jkind. When unifying with the arguments to
          [list], we'll need to change that jkind to be [value]. But we want to
          do this update by changing the type variable, not just by filling in
          the sort variable: the former preserves history (improving error
          messages), while the latter does not.  (If you're reading this in a
          future where sorts track their own history, then this reason no longer
          applies; delete this bullet.)

          2) Suppose we're checking whether ['a : value] has jkind float64. This
          would be possible if those two jkinds had an intersection. And so an
          error message should complain about the lack of intersection, not the
          lack of subjkinding.

          Because of these reasons, we pull out the mutable tyvar case and treat
          it first.
        *)
        let open Misc.Stdlib.Monad.Result.Syntax in
        let* ty's_new_jkind =
          Jkind.intersection_or_error ~type_equal ~context
            ~reason:Tyvar_refinement_intersection env
            ty's_jkind jkind
        in
        let+ ty's_new_jkind =
          Jkind.update_level env (get_level ty) ty's_new_jkind
          |> Result.map (Option.value ~default:ty's_new_jkind)
          |> Result.map_error (fun error ->
            Jkind.Violation.of_ ~context env (
              Not_a_subjkind (ty's_jkind, jkind,
              [Layout_disagreement (Level error)])))
        in
        set_var_jkind ty ty's_new_jkind

    (* Handle the [Tpoly] case out here so [Tvar]s wrapped in [Tpoly]s can get
       the treatment above. *)
    | Tpoly (t, _) ->
      (* [t] probably contains variables that will escapes their scope here. But
         comparing these variables in jkinds is fine, and they can't escape from
         this function (except harmlessly in error messages), so we don't do
         anything special to handle them.

         But if we ever choose to substitute min mod-bounds for [Tunivar]s, we
         must do so here. Internal ticket 5746. *)
      loop ~fuel ~expanded:false env t ty's_jkind jkind

    (* CR metaprogramming jbachurski: These should update the stage, which
       means this function should pass the context explicitly. *)
    (* CR quoted-kinds jbachurski: These quote/splice [ty's_jkind]. *)
    | Tquote ty ->
      loop ~fuel ~expanded (incr_stage env) ty ty's_jkind jkind
    | Tsplice ty ->
      loop ~fuel ~expanded (decr_stage env) ty ty's_jkind jkind
    | Tquote_eval ty ->
      loop ~fuel ~expanded (incr_stage env) ty ty's_jkind jkind

    | _ ->
       if !Clflags.ikinds_debug
       then begin[@untested] (* -ikinds-debug output only *)
         Format.eprintf
           "@[<v>[ikind-ctype] constrain_type_jkind: sub_or_intersect call@,\
            [ikind-ctype]   lhs(ty_jkind)=%a@,\
            [ikind-ctype]   rhs(bound)=%a@]@."
           (Format_doc.compat (Jkind.format env))
           ty's_jkind
           (Format_doc.compat (Jkind.format env))
           jkind
       end;
       let sub_result =
         Ikind.sub_or_intersect ~type_equal ~context env
           ty's_jkind jkind
       in
       if !Clflags.ikinds_debug
       then begin[@untested] (* -ikinds-debug output only *)
         Format.eprintf
           "[ikind-ctype] constrain_type_jkind: sub_or_intersect=%s@."
           (match sub_result with
            | Sub -> "Sub"
            | Disjoint _ -> "Disjoint"
            | May_have_intersection _ -> "May_have_intersection")
       end;
       match sub_result with
       | Sub -> Ok ()
       | Disjoint sub_failure_reasons ->
          (* Reporting that [ty's_jkind] must be a subjkind of [jkind] is not
             always right.  Suppose we had [type ('a : word) t = 'a] and we were
             checking ['a t] against [value]. Then it would be enough for [word]
             and [value] to have an intersection, not for one to be a subjkind
             of another. But getting this reporting correct would require
             arbitrary amounts of expansion and looking through [@@unboxed]
             types. So we don't, settling for the slightly worse error
             message. *)
          Error (Jkind.Violation.of_ ~context env
                   (Not_a_subjkind (ty's_jkind, jkind,
                                    Nonempty_list.to_list sub_failure_reasons)))
        | May_have_intersection sub_failure_reasons ->
           if !Clflags.ikinds_debug
           then begin[@untested] (* -ikinds-debug output only *)
             let verbosity =
               Jkind.Format_verbosity.Expanded_with_all_mod_bounds
             in
             Format.eprintf
               "@[<v>[ikind-ctype] constrain_type_jkind: may_intersect \
                reasons=[%s]@,\
                [ikind-ctype]   lhs(verbose)=%a@,\
                [ikind-ctype]   rhs(verbose)=%a@,\
                [ikind-ctype]   lhs.mod_bounds=%a@,\
                [ikind-ctype]   rhs.mod_bounds=%a@,\
                [ikind-ctype]   lhs.with_bounds=%a@,\
                [ikind-ctype]   rhs.with_bounds=%a@]@."
               (String.concat ", "
                  (List.map
                     (fun (reason : Jkind.Sub_failure_reason.t) ->
                        match reason with
                        | Axis_disagreement (Jkind_axis.Axis.Pack axis) ->
                          "Axis_disagreement("
                          ^ Jkind_axis.Axis.name axis
                          ^ ")"
                        | Layout_disagreement _ -> "Layout_disagreement"
                        | With_bounds_on_left -> "With_bounds_on_left"
                        | Constrain_ran_out_of_fuel ->
                          "Constrain_ran_out_of_fuel")
                     (Misc.Nonempty_list.to_list sub_failure_reasons)))
               (Format_doc.compat
                  (Jkind.format_verbose ~verbosity env))
               ty's_jkind
               (Format_doc.compat
                  (Jkind.format_verbose ~verbosity env))
               jkind
               Jkind.Mod_bounds.debug_print
               ty's_jkind.jkind.mod_bounds
               Jkind.Mod_bounds.debug_print
               jkind.jkind.mod_bounds
               Jkind.With_bounds.debug_print
               ty's_jkind.jkind.with_bounds
               Jkind.With_bounds.debug_print
               jkind.jkind.with_bounds;
           end;
           let sub_failure_reasons = Nonempty_list.to_list sub_failure_reasons in
           (* Reports [ty] failing [jkind] using the more precise
              [ty's_best_jkind], re-running the check to get precise reasons *)
           let report_best_jkind ty's_best_jkind =
             let ty's_best_jkind =
               { ty's_best_jkind with history = ty's_jkind.history }
             in
             match
               Ikind.sub_or_error ~type_equal ~context env ty's_best_jkind jkind
             with
             | Error violation -> Error violation (* better failure reasons *)
             | Ok () ->
               Error (Jkind.Violation.of_ ~context env
                        (Not_a_subjkind (ty's_jkind, jkind,
                                         sub_failure_reasons))) [@untested]
                                           (* Not reached: needs a best kind
                                              that is a subkind when the kind
                                              is not *)
           in
           let product ~fuel unwrapped_tys =
             let num_components = List.length unwrapped_tys in
             let recur ty's_jkinds jkinds =
               let results =
                 Misc.Stdlib.List.map3
                   (fun unwrapped_ty ty's_jkind jkind ->
                      match apply_jkind_wrapping_r ~env jkind ~unwrapped_ty with
                      | Error () ->
                        (* Unreachable: [unwrapped_ty.or_null] is [None] (see
                           [apply_jkind_wrapping_r]), and then it can't fail. *)
                        Error
                          (Jkind.Violation.of_ ~context env
                             (Not_a_subjkind
                                (ty's_jkind, jkind, sub_failure_reasons)))
                        [@untested]
                      | Ok (ty, jkind) ->
                      match Jkind.extract_layout env ty's_jkind with
                      | Ok (Any _) ->
                        (* We re-estimate in this case rather than reuse the
                           components of [ty's_jkind] because an unboxed record
                           with an [any] field has a product-of-[any]s kind on
                           the declaration, and we won't be able to
                           [decompose_product] on one of those [any]s if it
                           itself is a product. So this estimation for each
                           field reveals one layer deeper of the layout tree. *)
                        (* CR-someday rtjoa: The above should be solved with
                           layout_of instead. *)
                        estimate_jkind_and_loop ~fuel ~expanded:false env ty
                          jkind
                      | _ ->
                        (* In this case, there's nothing to gain by
                           re-estimating: either it's already a product and we
                           will successfully recurse into it, or it's not a
                           product and (because it's not [any]) re-estimating
                           won't change that. *)
                        loop ~fuel ~expanded:false env ty ty's_jkind jkind)
                   unwrapped_tys ty's_jkinds jkinds
               in
               if List.for_all Result.is_ok results
               then Ok ()
               else
                 (* [ty's_jkind] may be an approximation that we tried to refine
                    when we recursed. We're in an error case anyway so just do
                    the easy, slow thing of recomputing the jkind now.

                    Previously, we used to just use [ty's_jkind], but with any
                    fields, this became more approximate for types in the
                    temporary environment, which now use a product of anys
                    rather than a product of sort variables.
                 *)
                 let ty's_best_jkind =
                   let fields =
                     List.map (fun { ty; wrapping } -> ty, wrapping)
                       unwrapped_tys
                   in
                   let layouts =
                     Misc.Stdlib.List.map_option
                       (fun ({ ty; _ } as unwrapped_ty) ->
                          type_jkind_purely env ty (* Here we recompute the
                                                      jkind more accurately *)
                          |> apply_layout_wrapping_l ~env ~unwrapped_ty
                          |> Result.to_option)
                       unwrapped_tys
                   in
                   match layouts with
                   | Some layouts ->
                     (* This [why] might be wrong, but [report_best_jkind]
                        fixes it. *)
                     Jkind.product_of_fields ~why:Unboxed_record fields
                       layouts
                   | None ->
                     (* We failed to refine. This is just for error reporting
                        anyway. *)
                     (* Unreachable: [apply_layout_wrapping_l] only fails for
                        an [or_null], and the components of a product have
                        [or_null = None]. *)
                     ty's_jkind [@untested]
                 in
                 report_best_jkind ty's_best_jkind
             in
             begin match Jkind.decompose_product env ty's_jkind,
                         Jkind.decompose_product env jkind with
             | Some ty's_jkinds, Some jkinds
                  when List.length ty's_jkinds = num_components
                       && List.length jkinds = num_components ->
               recur ty's_jkinds jkinds
             | Some ty's_jkinds, None
                  when Jkind.has_layout_any env jkind
                    && List.length ty's_jkinds = num_components ->
               (* Even though [jkind] has layout any, it still might have
                  mode-crossing restrictions, so we recur, just duplicating
                  the jkind. *)
               recur ty's_jkinds (List.init num_components (fun _ -> jkind))
             | _ ->
               (* Products don't line up. This is only possible if [ty] was
                  given a jkind annotation of the wrong product arity.
               *)
               Error (Jkind.Violation.of_ ~context env
                  (Not_a_subjkind (ty's_jkind, jkind, sub_failure_reasons)))
             end
          in
          let or_null ~fuel ty wrapping =
            let error () =
              Error (Jkind.Violation.of_ ~context env
                (Not_a_subjkind (ty's_jkind, jkind, sub_failure_reasons)))
            in
            match
              Result.bind
                (Jkind.Unboxed_field_transformation.apply_r wrapping jkind)
                (Jkind.apply_or_null_r env)
            with
            | Ok jkind ->
              (match
                estimate_jkind_and_loop ~fuel ~expanded:false env ty jkind
              with
              | Ok () -> Ok ()
              | Error _ ->
                (* CR or_null:
                   Since [constrain_type_jkind] reports errors for the original
                   type on the left, return the original error.
                   We could do something smarter here, updating the [loop]-ed
                   error to have correct jkinds. *)
                error ())
            | Error () ->
              (* CR or_null:
                 [_ or_null] fails against a non-null jkind.
                 We could still estimate the kind on the left better. *)
              error ()
          in
          let requirements =
            Ikind.type_var_requirements ~type_equal ~context ~allow_mutation
              env ty ty's_jkind jkind
          in
          match requirements, get_desc ty with
          | Ok requirements, _ ->
            List.fold_left
              (fun result (tvar, mod_bounds) ->
                 Result.bind result (fun () ->
                   loop ~fuel ~expanded:false env tvar ty's_jkind
                     (Jkind.of_mod_bounds ~history:jkind.history mod_bounds)))
              (Ok ()) requirements
          | Error error, Tconstr _ ->
             if not expanded
             then
               let ty = expand_head_opt env ty in
               estimate_jkind_and_loop ~fuel ~expanded:true env ty jkind
             else
               begin match unbox_once env (mk_unwrapped_type_expr ty) with
               | Missing path ->
                 Error (Jkind.Violation.of_ ~context ~missing_cmi:path env
                          (Not_a_subjkind (ty's_jkind, jkind,
                                           sub_failure_reasons)))
               | Final_result ->
                 Error error
               | Stepped { ty; wrapping; or_null = None } ->
                 begin match
                   Jkind.Unboxed_field_transformation.apply_r wrapping jkind
                 with
                 | Ok inner_jkind ->
                   begin match
                     estimate_jkind_and_loop ~fuel:(fuel - 1) ~expanded:false
                       env ty inner_jkind
                   with
                   | Ok () -> Ok ()
                   | Error inner_error ->
                     (* The [loop]-ed error is about [ty] and a requirement
                        transformed by [wrapping], so we translate it back. *)
                     Jkind.Unboxed_field_transformation.unapply_violation
                       ~context env wrapping ~history:ty's_jkind.history
                       jkind inner_error
                     |> Option.value ~default:error
                     |> Result.error
                   end
                 | Error () ->
                   (* [error] compares the first approximation [ty's_jkind]
                      against [jkind], so it may report a mismatch that looking
                      through would resolve. We recompute to report the most
                      accurate error in this case (e.g. some bad crossing) *)
                   type_jkind_purely env ty
                   |> Jkind.Unboxed_field_transformation.apply_l wrapping
                   |> report_best_jkind
                 end
               | Stepped { ty; wrapping; or_null = Some _ } ->
                 or_null ~fuel:(fuel - 1) ty wrapping
               | Stepped_record_unboxed_product unwrapped_tys ->
                 product ~fuel:(fuel - 1) unwrapped_tys
               end
          | Error _, Tunboxed_tuple ltys ->
            (* Note: here we "duplicate" the fuel, which may seem like cheating.
               Fuel counts expansions, and its purpose is to guard against
               infinitely expanding a recursive type. In a wide tuple, we many
               need to expand many types shallowly, and that's fine. *)
            product ~fuel (List.map (fun (_, ty) ->
              mk_unwrapped_type_expr ty) ltys)
          | Error error, _ -> Error error
  and estimate_jkind_and_loop ~fuel ~expanded env ty jkind : _ result =
    (* If [jkind]'s bound's are all max, then we immediately know that the
       mod-bounds already agree. But in such a case, we may still need to
       constrain layouts. So we still continue, but we avoid performing any
       substitutions into the with-bounds while in [estimate_type_jkind]. These
       substitutions can be expensive if there are many with-bounds, and this
       case gets hit a lot (the v1 safety check always hits this case). *)
    let jkind = Jkind.fully_expand_aliases env jkind in
    let ignore_mod_bounds = Jkind.mod_bounds_are_obviously_max jkind in
    let ty's_jkind = estimate_type_jkind ~ignore_mod_bounds env ty in
    loop ~fuel ~expanded env ty ty's_jkind jkind
  in
  estimate_jkind_and_loop ~fuel:100 ~expanded:false env ty
    (Jkind.disallow_left jkind)

let estimate_type_jkind = estimate_type_jkind ~ignore_mod_bounds:false

let () = Jkind.set_estimate_type_jkind estimate_type_jkind

let type_jkind_and_sort ~why ~allow_mutation env ty =
  let jkind, sort = Jkind.of_new_sort_var ~level:!current_level ~why in
  match constrain_type_jkind ~allow_mutation env ty jkind with
  | Ok _ -> Ok (Jkind.allow_left jkind, sort)
  | Error _ as e -> e

let type_sort ~why ~allow_mutation env ty =
  type_jkind_and_sort ~why ~allow_mutation env ty
  |> Result.map snd

let () =
  Env.type_sort := type_sort

let check_type_jkind env ty jkind =
  constrain_type_jkind ~allow_mutation:false env ty jkind

let constrain_type_jkind env ty jkind =
  constrain_type_jkind ~allow_mutation:true env ty jkind

let () =
  Env.constrain_type_jkind := constrain_type_jkind

let check_type_externality env ty ext =
  let upper_bound =
    Jkind.set_externality_upper_bound (Jkind.Builtin.any ~why:Dummy_jkind) ext
  in
  match check_type_jkind env ty upper_bound with
  | Ok () -> true
  | Error _ -> false

let check_type_nullability env ty null =
  let upper_bound =
    Jkind.Builtin.any_with_nullability null ~why:Dummy_jkind
  in
  match check_type_jkind env ty upper_bound with
  | Ok () -> true
  | Error _ -> false

let check_type_separability env ty sep =
  let upper_bound =
    Jkind.Builtin.any_with_separability sep ~why:Dummy_jkind
  in
  match check_type_jkind env ty upper_bound with
  | Ok () -> true
  | Error _ -> false

let is_always_gc_ignorable env ty =
  check_type_externality env ty
    (Jkind_axis.Externality.upper_bound_if_is_always_gc_ignorable ())

let constrain_type_jkind_exn env texn ty jkind =
  match constrain_type_jkind env ty jkind with
  | Ok _ -> ()
  | Error err -> raise_for texn (Bad_jkind (ty,err))


(* Note: Because [estimate_type_jkind] actually returns an upper bound, this
   function computes an inaccurate intersection in some cases.

   This is OK because of where it is used, which is related to gadt equations.
   The question we're trying to answer there is not really "is this
   intersection inhabited" but rather "do we know for sure that this
   intersection is uninhabited".  It's fine to call the intersection non-empty
   in some cases where its not (this will happen when pattern matching on a
   "false" GADT pattern), but not to say the intersection is empty if it isn't.
*)
let rec intersect_type_jkind ~reason env ty1 jkind2 =
  match get_desc ty1 with
  | Tpoly (ty, _) ->
    (* Unreachable: the only caller is [add_jkind_equation], for an equation
       between an abstract type and [ty1], and unification only meets a
       [Tpoly] against another [Tpoly] (arrow arguments are always [Tpoly]s,
       as are method types). *)
    (intersect_type_jkind ~reason env ty jkind2 [@untested])
  | _ ->
    (* [intersect_type_jkind] is called rarely, so we don't bother with trying
       to avoid this call as in [constrain_type_jkind] *)
    let type_equal = !type_equal' env in
    let jkind1 = type_jkind env ty1 in
    let context = mk_jkind_context_check_principal env in
    let jkind1 = Jkind.round_up ~context env jkind1 in
    let jkind2 = Jkind.round_up ~context env jkind2 in
    (* This is strange, in that we're rounding up and then computing an
       intersection. So we might find an intersection where there isn't really
       one. See the comment above this function arguing why this is OK here. *)
    (* CR layouts v2.8: Think about doing better, but it's probably not worth
       it. Internal ticket 5112. *)
    match jkind1, jkind2 with
    | Some jkind1, Some jkind2 ->
      Jkind.intersection ~type_equal ~context ~reason env jkind1 jkind2
    | _, _ -> Jkind.Unknown

(* See comment on [jkind_unification_mode] *)
let unification_jkind_check uenv ty jkind =
  (* If we assume the original type is well-kinded, then we don't need to check
     jkinds in substitution. And checking here can actually cause a loop with
     with-kinds, in test case typing-misc/constraints.ml, because substitution
     is used in [estimate_type_jkind], used in [constrain_type_jkind]. *)
  if not (in_subst_mode uenv) then
    match !lmode with
    | Perform_checks -> constrain_type_jkind_exn (get_env uenv) Unify ty jkind
    | Delay_checks r -> r := (ty,jkind) :: !r

let check_and_update_generalized_ty_jkind ?name ~loc ty =
  let generalization_check level jkind =
    if level = generic_level then
      Jkind.History.(update_reason jkind (Generalized (name, loc)))
    else jkind
  in
  let rec inner mark ty =
    let level = get_level ty in
    if try_mark_node mark ty then begin
      begin match get_desc ty with
      | Tvar ({ jkind; _ } as r) ->
        let new_jkind = generalization_check level jkind in
        set_type_desc ty (Tvar {r with jkind = new_jkind})
      | Tunivar ({ jkind; _ } as r) ->
        let new_jkind = generalization_check level jkind in
        set_type_desc ty (Tunivar {r with jkind = new_jkind})
      | _ -> ()
      end;
      iter_type_expr (inner mark) (Fun.const ()) ty
    end
  in
  with_type_mark (fun mark -> inner mark ty)

(* Recursively expand the head of a type.
   Also expand #-types.

   Error printing relies on [full_expand] returning exactly its input (i.e., a
   physically equal type) when nothing changes. *)
let full_expand ~may_forget_scope env ty =
  let ty =
    if may_forget_scope then
      try expand_head_unif env ty with Unify_trace _ ->
        (* #10277: forget scopes when printing trace *)
        with_level ~level:(get_level ty) begin fun () ->
          (* The same as [expand_head], except in the failing case we return the
           *original* type, not [duplicate_type ty].*)
          try try_expand_head try_expand_safe env (duplicate_type ty) with
          | Cannot_expand -> ty
        end
    else expand_head env ty
  in
  match get_desc ty with
    Tobject (fi, {contents = Some (_, v::_)}) when is_Tvar v ->
      newty2 ~level:(get_level ty) (Tobject (fi, ref None))
  | _ ->
      ty

(*
   Check whether the abbreviation expands to a well-defined type.
   During the typing of a class, abbreviations for correspondings
   types expand to non-generic types.
*)
let generic_abbrev env path =
  try
    let (_, body, _) = Env.find_type_expansion path env in
    get_level body = generic_level
  with
    Not_found ->
      false

let generic_private_abbrev env path =
  try
    match Env.find_type path env with
      {type_kind = Type_abstract _;
       type_private = Private;
       type_manifest = Some body} ->
         get_level body = generic_level
    | _ -> false
  with Not_found -> false

let is_contractive_with_rectypes_decl p decl =
  in_pervasives p && decl.type_manifest = None || is_datatype decl

let is_contractive_with_rectypes env p =
  match Env.find_type p env with
  | decl -> is_contractive_with_rectypes_decl p decl
  | exception Not_found -> false [@untested]
    (* Not reached: needs -rectypes and a missing cmi *)


                              (*****************)
                              (*  Occur check  *)
                              (*****************)


exception Occur

let rec occur_fast visited allow_recursive ty0 ty =
  if try_mark_node visited ty then begin
    if eq_type ty ty0 then raise Occur;
    begin match get_desc ty with
    | Tconstr(_, _ :: _, _abbrev) ->
        iter_type_expr
          (occur_fast visited allow_recursive ty0) (Fun.const ()) ty
    | Tobject _ | Tvariant _ ->
        ()
    | _ ->
        if not allow_recursive then begin
          iter_type_expr
            (occur_fast visited allow_recursive ty0) (Fun.const ()) ty
        end
    end
  end

let rec occur_precise env visited occurs allow_recursive ty0 ty =
  if not (try_mark_node visited ty) then not_marked_node occurs ty
  else begin
    let safe =
      if eq_type ty ty0 then false
      else begin
        match get_desc ty with
        | Tconstr(_, [], _) -> true
        | Tconstr(p, tl, _abbrev) ->
            begin match Env.find_type p env with
            | exception Not_found ->
                fold_type_expr
                  (fun acc ty ->
                     occur_precise env visited occurs allow_recursive ty0 ty
                     && acc)
                  (fun acc _ -> acc [@untested]
                    (* Not reached: needs an argument of a missing type that
                       is safe *)
                    ) true ty
            | decl ->
                if allow_recursive && is_contractive_with_rectypes_decl p decl
                then true
                else
                  List.fold_left2
                    (fun acc v t ->
                       if Variance.(mem May_noncontractive v) then
                         occur_precise env visited occurs allow_recursive ty0 t
                         && acc
                       else
                         acc)
                    true decl.type_variance tl
            end
        | Tobject _ | Tvariant _ ->
            true
        | _ ->
            if allow_recursive then true else begin
              fold_type_expr_with_stages
                (fun env acc ty ->
                   occur_precise env visited occurs allow_recursive ty0 ty
                   && acc)
                env (fun acc _ -> acc) true ty
            end
      end
    in
    if not safe then mark_node occurs ty;
    safe
  end

let rec occur_with_expansion
    env visited_with_expansion visited_precise occurs allow_recursive ty0 ty =
  if try_mark_node visited_with_expansion ty then begin
    (* Nodes not yet seen by [occur_precise] were created by an expansion.
       Classify them first, so that we only expand abbreviations whose
       arguments are known to contain [ty0]. *)
    let unsafe =
      if not_marked_node visited_precise ty then
        not (occur_precise env visited_precise occurs allow_recursive ty0 ty)
      else marked_node occurs ty
    in
    if unsafe then begin
      if eq_type ty ty0 then raise Occur;
      begin match get_desc ty with
      | Tconstr(p, ((_ :: _) as tl), _) ->
          begin match Env.find_type p env with
          | exception Not_found ->
              iter_type_expr
                (occur_with_expansion
                   env visited_with_expansion visited_precise
                   occurs allow_recursive ty0)
                (Fun.const ()) ty
          | decl ->
              if allow_recursive && is_contractive_with_rectypes_decl p decl
              then () [@untested]
                (* Not reached: needs recursive types the precise check
                   cannot decide *)
              else begin
                match try_expand_head try_expand_safe env ty with
                | ty' ->
                    occur_with_expansion
                      env visited_with_expansion visited_precise
                      occurs allow_recursive ty0 ty'
                | exception Cannot_expand ->
                    List.iter2
                      (fun v t ->
                         if Variance.(mem May_noncontractive v) then
                           occur_with_expansion
                             env visited_with_expansion visited_precise
                             occurs allow_recursive ty0 t else () [@untested]
                               (* Not reached: needs recursive types the
                                  precise check cannot decide *)
                               )
                      decl.type_variance tl
              end
          end
      | Tobject _ | Tvariant _ ->
          () [@untested]
            (* Not reached: needs recursive types the precise check cannot
               decide *)
      | _ ->
          if not allow_recursive then begin
            iter_type_expr_with_stages
              (fun env ->
                 occur_with_expansion
                   env visited_with_expansion visited_precise
                   occurs allow_recursive ty0)
              env (Fun.const ()) ty
          end else () [@untested]
            (* Not reached: needs recursive types the precise check cannot
               decide *)
      end
    end
  end

let occur_full env allow_recursive ty0 ty =
  match
    with_type_mark (fun visited ->
      occur_fast visited allow_recursive ty0 ty)
  with
  | () -> ()
  | exception Occur ->
      with_type_mark (fun visited_precise ->
        with_type_mark (fun occurs ->
          let safe =
            occur_precise env visited_precise occurs allow_recursive ty0 ty
          in
          if not safe then begin
            with_type_mark (fun visited_with_expansion ->
              occur_with_expansion env visited_with_expansion
                visited_precise occurs allow_recursive ty0 ty)
          end))

let type_changed = ref false (* trace possible changes to the studied type *)

let merge r b = if b then r := true

let occur uenv ty0 ty =
  let env = get_env uenv in
  let allow_recursive = allow_recursive_equations uenv in
  let old = !type_changed in
  try
    while
      type_changed := false;
      if not (eq_type ty0 ty) then begin
        occur_full env allow_recursive ty0 ty
      end else () [@untested]
        (* Not reached: the occur check is never asked about a type and
           itself *)
        ;
      !type_changed
    do () [@untested]
      (* Not reached: needs an occur check that changes the type it checks *)
      (* prerr_endline "changed" *) done;
    merge type_changed old
  with exn ->
    merge type_changed old;
    raise exn

let occur_for tr_exn uenv t1 t2 =
  try
    occur uenv t1 t2
  with Occur -> raise_for tr_exn (Rec_occur(t1, t2))

let occur_in env ty0 t =
  try occur (Expression {env; in_subst = false}) ty0 t; false with Occur -> true

(* Check that a local constraint is well-founded *)
(* PR#6405: not needed since we allow recursion and work on normalized types *)
(* PR#6992: we actually need it for contractiveness *)
(* This is a simplified version of occur, only for the rectypes case *)

let rec local_non_recursive_abbrev ~allow_rec strict visited env p ty =
  (*Format.eprintf "@[Check %s =@ %a@]@." (Path.name p) !Btype.print_raw ty;*)
  if not (List.memq (get_id ty) visited) then begin
    match get_desc ty with
      Tconstr(p', args, _abbrev) ->
        if Path.same p p' then raise Occur;
        if allow_rec
           && not strict && is_contractive_with_rectypes env p' then () else
        let visited = get_id ty :: visited in
        begin try
          (* try expanding, since [p] could be hidden *)
          local_non_recursive_abbrev ~allow_rec strict visited env p
            (try_expand_head try_expand_safe_opt env ty)
        with Cannot_expand ->
          let params, variance =
            match Env.find_type p' env with
            | decl -> decl.type_params, decl.type_variance
            | exception Not_found ->
                let variance = List.map (fun _ -> Variance.unknown) args in
                args, variance
          in
          Stdlib.List.iter3
            (fun tv ty v ->
               if strict || Variance.(mem May_noncontractive v) then begin
                 let strict = strict || not (is_Tvar tv) in
                 local_non_recursive_abbrev ~allow_rec strict visited env p ty
               end)
            params args variance
        end
    | Tobject _ | Tvariant _ when not strict ->
        ()
    | _ ->
        if strict || not allow_rec then (* PR#7374 *)
          let visited = get_id ty :: visited in
          iter_type_expr_with_stages
            (fun env ->
              local_non_recursive_abbrev
               ~allow_rec true visited env p)
            env
            (Fun.const ()) ty
  end

let local_non_recursive_abbrev uenv p ty =
  let env = get_env uenv in
  let allow_rec = allow_recursive_equations uenv in
  try (* PR#7397: need to check trace_gadt_instances *)
    wrap_trace_gadt_instances env
      (local_non_recursive_abbrev ~allow_rec false [] env p) ty;
    true
  with Occur -> false


                   (*****************************)
                   (*  Polymorphic Unification  *)
                   (*****************************)

(* Polymorphic unification is hard in the presence of recursive types.  A
   correctness argument for the approach below can be made by reference to
   "Numbering matters: first-order canonical forms for second-order recursive
   types" (ICFP'04) by Gauthier & Pottier. That work describes putting numbers
   on nodes; we do not do that here, but instead make a decision about whether
   to abort or continue based on the comparison of the numbers if we calculated
   them. A different approach would actually store the relevant numbers in the
   [Tpoly] nodes. (The algorithm here actually pre-dates that paper, which was
   developed independently. But reading and understanding the paper will help
   guide intuition for reading this algorithm nonetheless.) *)

(* Since we cannot duplicate universal variables, unification must
   be done at meta-level, using bindings in univar_pairs *)
(* Invariant: [jkind1] and [jkind2] (newly added) have to be the
   jkinds of Tunivar [t1] and [t2] respectively.

   They carry redundant information but are added to save two calls to
   [get_desc] which are usually performed already at the call site. *)
let unify_univar env t1 t2 jkind1 jkind2 pairs =
  if Result.is_error (Jkind.equal env jkind1 jkind2) then
    raise Cannot_unify_universal_variables;
  let rec inner t1 t2 = function
    (cl1, cl2) :: rem ->
      let find_univ t cl =
        List.find_map (fun (t', r) ->
          if eq_type t t' then Some r else None
        ) cl
      in
      begin match find_univ t1 cl1, find_univ t2 cl2 with
        Some {contents=Some t'2}, Some _ when eq_type t2 t'2 ->
          ()
      | Some({contents=None} as r1), Some({contents=None} as r2) ->
          set_univar r1 t2; set_univar r2 t1
      | None, None ->
        inner t1 t2 rem
      | _ ->
          raise Cannot_unify_universal_variables
      end
  | [] ->
      raise Out_of_scope_universal_variable
  in
  inner t1 t2 pairs

(* The same as [unify_univar], but raises the appropriate exception instead of
   [Cannot_unify_universal_variables] *)
let unify_univar_for (type a) (tr_exn : a trace_exn) env t1 t2 jkind1 jkind2
      univar_pairs =
  try unify_univar env t1 t2 jkind1 jkind2 univar_pairs with
  | Cannot_unify_universal_variables -> raise_unexplained_for tr_exn
  | Out_of_scope_universal_variable ->
      (* Allow unscoped univars when checking for equality, since one
         might want to compare arbitrary subparts of types, ignoring scopes;
         see Typedecl_variance (#13514) for instance *)
      match tr_exn with
      | Equality -> raise_unexplained_for tr_exn
      | _ ->
        fatal_error "Ctype.unify_univar_for: univar not in scope" [@untested]

(* Test the occurrence of free univars in a type *)
(* That's way too expensive. Must do some kind of caching *)
(* If [inj_only=true], only check injective positions *)
let occur_univar ?(inj_only=false) env ty =
  let visited = ref TypeMap.empty in
  with_type_mark begin fun mark ->
  let rec occur_rec env bound ty =
    if not_marked_node mark ty then
      if TypeSet.is_empty bound then
        (mark_node mark ty; occur_desc env bound ty)
      else try
        let bound' = TypeMap.find ty !visited in
        if not (TypeSet.subset bound' bound) then begin
          visited := TypeMap.add ty (TypeSet.inter bound bound') !visited;
          occur_desc env bound ty
        end
      with Not_found ->
        visited := TypeMap.add ty bound !visited;
        occur_desc env bound ty
  and occur_desc env bound ty =
      match get_desc ty with
        Tunivar _ ->
          if not (TypeSet.mem ty bound) then
            raise_escape_exn (Univ ty)
      | Tpoly (ty, tyl) ->
          let bound = List.fold_right TypeSet.add tyl bound in
          occur_rec env bound ty
      | Trepr (ty, _sort_vars) ->
          (* Sort variables are not type expressions, so we don't add them
             to bound *)
          occur_rec env bound ty
      | Tconstr (_, [], _) -> ()
      | Tconstr (p, tl, _) ->
          begin try
            let td = Env.find_type p env in
            List.iter2
              (fun t v ->
                (* The null variance only occurs in type abbreviations and
                   corresponds to type variables that do not occur in the
                   definition (expansion would erase them completely).
                   The type-checker consistently ignores type expressions
                   in this position. Physical expansion, as done in `occur`,
                   would be costly here, since we need to check inside
                   object and variant types too. *)
                if Variance.(if inj_only then mem Inj v else not (is_null v))
                then occur_rec env bound t)
              tl td.type_variance
          with Not_found ->
            if not inj_only then List.iter (occur_rec env bound) tl
          end
      | _ ->
          iter_type_expr_with_stages
            (fun env -> occur_rec env bound) env (Fun.const ()) ty
  in
  occur_rec env TypeSet.empty ty
  end

let has_free_univars env ty =
  try occur_univar ~inj_only:false env ty; false with Escape _ -> true
let has_injective_univars env ty =
  try occur_univar ~inj_only:true env ty; false with Escape _ -> true

let occur_univar_for tr_exn env ty =
  try
    occur_univar env ty
  with Escape e -> raise_for tr_exn (Escape e)

(* Grouping univars by families according to their binders *)
let add_univars =
  List.fold_left (fun s (t,_) -> TypeSet.add t s)

let get_univar_family univar_pairs univars =
  if univars = [] then TypeSet.empty [@untested] (* never called on [] *) else
  let insert s = function
      cl1, (_::_ as cl2) ->
        if List.exists (fun (t1,_) -> TypeSet.mem t1 s) cl1 then
          add_univars s cl2
        else s
    | _ -> s
  in
  let s = List.fold_right TypeSet.add univars TypeSet.empty in
  List.fold_left insert s univar_pairs

(* Whether a family of univars escapes from a type *)
let univars_escape env univar_pairs vl ty =
  let family = get_univar_family univar_pairs vl in
  with_type_mark begin fun mark ->
  let rec occur env t =
    if try_mark_node mark t then begin
      match get_desc t with
        Tpoly (t, tl) ->
          if List.exists (fun t -> TypeSet.mem t family) tl then ()
          else occur env t
      | Tunivar _ -> if TypeSet.mem t family then raise_escape_exn (Univ t)
      | Tconstr (_, [], _) -> ()
      | Tconstr (p, tl, _) ->
          begin try
            let td = Env.find_type p env in
            List.iter2
              (* see occur_univar *)
              (fun t v -> if not (Variance.is_null v) then occur env t)
              tl td.type_variance
          with Not_found ->
            List.iter (occur env) tl
          end
      | _ ->
          iter_type_expr_with_stages occur env (Fun.const ()) t
    end
  in
  occur env ty
  end

let univar_pairs = ref []

let with_univar_pairs pairs f =
  let old = !univar_pairs in
  univar_pairs := pairs;
  Misc.try_finally f
    ~always:(fun () -> univar_pairs := old)

(* Wrapper checking that no variable escapes and updating univar_pairs *)
let enter_poly env t1 tl1 t2 tl2 f =
  let old_univars = !univar_pairs in
  let known_univars =
    List.fold_left (fun s (cl,_) -> add_univars s cl)
      TypeSet.empty old_univars
  in
  if List.exists (fun t -> TypeSet.mem t known_univars) tl1 then
     univars_escape env old_univars tl1 (newty(Tpoly(t2,tl2)));
  if List.exists (fun t -> TypeSet.mem t known_univars) tl2 then
    univars_escape env old_univars tl2 (newty(Tpoly(t1,tl1)));
  let cl1 = List.map (fun t -> t, ref None) tl1
  and cl2 = List.map (fun t -> t, ref None) tl2 in
  with_univar_pairs
    ((cl1,cl2) :: (cl2,cl1) :: old_univars)
    (fun () -> f t1 t2)

let enter_poly_for tr_exn env t1 tl1 t2 tl2 f =
  try
    enter_poly env t1 tl1 t2 tl2 f
  with Escape e -> raise_for tr_exn (Escape e)

(**** Instantiate a generic type into a poly type ***)

let polyfy env ty vars =
  let subst_univar copy_scope ty =
    match get_desc ty with
    | Tvar { name; jkind } when get_level ty = generic_level ->
        let t = newty (Tunivar { name; jkind }) in
        For_copy.redirect_desc copy_scope ty (Tsubst (t, None));
        Some t
    | _ -> None
  in
  (* need to expand twice? cf. Ctype.unify2 *)
  let vars = List.map (expand_head env) vars in
  let vars = List.map (expand_head env) vars in
  For_copy.with_scope (fun copy_scope ->
    let vars' = List.filter_map (subst_univar copy_scope) vars in
    let ty = copy copy_scope ty in
    let ty = newty2 ~level:(get_level ty) (Tpoly(ty, vars')) in
    let complete = List.length vars = List.length vars' in
    ty, complete
  )

(* assumption: [ty] is fully generalized. *)
let reify_univars env ty =
  let vars = free_variables ty in
  let ty, _ = polyfy env ty vars in
  ty

                              (*****************)
                              (*  Unification  *)
                              (*****************)



let rec has_cached_expansion p abbrev =
  match abbrev with
    Mnil                    -> false
  | Mcons(_, p', _, _, rem) -> Path.same p p' || has_cached_expansion p rem
  | Mlink rem               -> has_cached_expansion p !rem

(**** Transform error trace ****)
(* +++ Move it to some other place ? *)
(* That's hard to do because it relies on the expansion machinery in Ctype,
   but still might be nice. *)

let expand_type env ty =
  (* If the type contains initial-stage splices, then we enter some future stage
     where all splices are valid. *)
  (* CR metaprogramming jbachurski: Remove [contains_initial_stage_splice] and
     track the stage in errors so we don't need this. *)
  let env =
    if contains_initial_stage_splice (Env.stage env :> int) ty
    then Env.enter_future env
    else env
  in
  { ty       = ty;
    expanded = full_expand ~may_forget_scope:true env ty }

let expand_any_trace map env trace =
  map (expand_type env) trace

let expand_trace env trace =
  expand_any_trace Errortrace.map env trace

let expand_subtype_trace env trace =
  expand_any_trace Subtype.map env trace

let expand_to_unification_error env trace =
  unification_error ~trace:(expand_trace env trace)

let expand_to_equality_error env trace subst =
  equality_error ~trace:(expand_trace env trace) ~subst

let expand_to_moregen_error env trace =
  moregen_error ~trace:(expand_trace env trace)

(* [expand_trace] and the [expand_to_*_error] functions take care of most of the
   expansion in this file, but we occasionally need to build [Errortrace.error]s
   in other ways/elsewhere, so we expose some machinery for doing so
*)

(* Equivalent to [expand_trace env [Diff {got; expected}]] for a single
   element *)
let expanded_diff env ~got ~expected =
  Diff (map_diff (expand_type env) {got; expected})

(* Diff while transforming a [type_expr] into an [expanded_type] without
   expanding *)
let unexpanded_diff ~got ~expected =
  Diff (map_diff trivial_expansion {got; expected})

(**** Unification ****)

(* Return whether [t0] occurs in [ty]. Objects are also traversed. *)
let rec deep_occur_rec mark t0 ty =
  if get_level ty >= get_level t0 && try_mark_node mark ty then begin
    if eq_type ty t0 then raise Occur;
    iter_type_expr (deep_occur_rec mark t0) (Fun.const ()) ty
  end

let deep_occur t0 ty =
  try
    with_type_mark (fun mark -> deep_occur_rec mark t0 ty);
    false
  with
  | Occur -> true

let deep_occur_list t0 tyl =
  try
    with_type_mark (fun mark -> List.iter (deep_occur_rec mark t0) tyl);
    false
  with
  | Occur -> true

(* a local constraint can be added only if the rhs
   of the constraint does not contain any Tvars.
   They need to be removed using this function
    This function is called only in [Pattern] mode. *)
let reify uenv t =
  let fresh_constr_scope = get_equations_scope uenv in
  let create_fresh_constr lev name jkind =
    let name = match name with Some s -> "$'"^s | _ -> "$" in
    let decl = new_local_type Definition jkind in
    let env = get_env uenv in
    let new_name =
      (* unique names are needed only for error messages *)
      if in_counterexample uenv then name else get_new_abstract_name env name
    in
    let (id, new_env) =
      Env.enter_type new_name decl env ~scope:fresh_constr_scope in
    let path = Path.Pident id in
    let t = newty2 ~level:lev (Tconstr (path,[],ref Mnil)) in
    set_env uenv new_env;
    path, t
  in
  let visited = ref TypeSet.empty in
  let rec iterator ty =
    if TypeSet.mem ty !visited then () else begin
      visited := TypeSet.add ty !visited;
      match get_desc ty with
        Tvar { name; jkind } ->
          let level = get_level ty in
          let path, t = create_fresh_constr level name jkind in
          link_type ty t;
          if level < fresh_constr_scope then
            raise_for Unify (Escape (escape (Constructor (Type, path))))
      | Tvariant r ->
          if not (static_row r) then begin
            if is_fixed r then iterator (row_more r) else
            let m = row_more r in
            match get_desc m with
              Tvar { name; jkind }  ->
                let level = get_level m in
                let path, t = create_fresh_constr level name jkind in
                let row =
                  let fixed = Some (Reified path) in
                  create_row ~fields:[] ~more:t ~fixed
                    ~name:(row_name r) ~closed:(row_closed r) in
                link_type m (newty2 ~level (Tvariant row));
                if level < fresh_constr_scope then
                  raise_for Unify (Escape (escape (Constructor (Type, path))))
            | _ -> assert false
          end;
          iter_row iterator r
      | _ ->
          iter_type_expr iterator (Fun.const ()) ty
    end
  in
  iterator t

let find_expansion_scope env path =
  match Env.find_type path env with
  | { type_manifest = None ; _ } | exception Not_found -> generic_level
  | decl -> decl.type_expansion_scope

let non_aliasable p decl =
  (* in_pervasives p ||  (subsumed by in_current_module) *)
  in_current_module p && not decl.type_is_newtype

(* This checks whether a gadt equation can be added for a type.

   The `for_jkind_eqn` parameter indicates whether this is an equation that
   just modifies a jkind, or a normal gadt equation (see add_jkind_equation).

   In the jkind case, we don't check that the type is not non_aliasable.  The
   non_aliasable check serves two purposes for gadt equations, neither of which
   is needed in the jkind case:

   1) It restricts gadt equations for abstract types defined in the current
   module.  This is actually unnecessary even for normal gadt equations and may
   change in the future (see upstream PR 8900).

   2) It restricts gadt equations on pervasives, which a hacky implementation of
   the fact that every type in the initial environment is incompatible with
   every other type.  But it's fine to refine the jkind of these types (and we
   want to in some cases, like giving int32 the jkind immediate64 on
   appropriate platforms).

   CR layouts: the non_aliasable check could really be combined with the
   type_kind_is_abstract check, and both could be guarded by ~for_jkind_eqn, allowing
   the refinement of jkinds of data types.  Write some tests cases and make
   that change.
*)
let is_instantiable env ~for_jkind_eqn p =
  try
    let decl = Env.find_type p env in
    type_kind_is_abstract decl &&
    decl.type_private = Public &&
    decl.type_arity = 0 &&
    decl.type_manifest = None &&
    (for_jkind_eqn || not (non_aliasable p decl))
  with Not_found -> false

(* Checks if a type is a type variable under some quotes or splices *)
let rec is_flexible_ty ty =
  match get_desc ty with
  | Tvar _ -> true
  | Tquote ty' -> is_flexible_ty ty'
  | Tsplice ty' -> is_flexible_ty ty'
  | _ -> false

let is_aliasable p decl =
  not (non_aliasable p decl) && not (is_datatype decl)

(* Checks if a type is an aliasable type under some quotes or splices *)
let rec is_aliasable_ty env ty =
  match get_desc ty with
  | Tconstr (p, _, _) -> Env.find_type p env |> is_aliasable p
  | Tquote ty' -> is_aliasable_ty (incr_stage env) ty'
  | Tsplice ty' -> is_aliasable_ty (decr_stage env) ty'
  | _ -> false

let copy_persistent env ty =
  try_full_reduce_quote_eval env (new_quote_eval_ty ty)

let is_persistent_ty env ty =
  match copy_persistent env ty with
  | _ -> true
  | exception Cannot_expand -> false

let compatible_paths p1 p2 =
  let open Predef in
  Path.same p1 p2 ||
  Path.same p1 path_bytes && Path.same p2 path_string ||
  Path.same p1 path_string && Path.same p2 path_bytes

let equivalent_with_nolabels l1 l2 =
  l1 = l2 || (match l1, l2 with
  | (Nolabel | Labelled _), (Nolabel | Labelled _) -> true
  | _ -> false)

(* Two labels are considered compatible under certain conditions.
  - they are the same
  - in classic mode, only optional labels are relavant
  - in pattern mode, we act as if we were in classic mode. If not, interactions
    with GADTs from files compiled in classic mode would be unsound.
*)
let compatible_labels ~in_pattern_mode l1 l2 =
  l1 = l2
  || (!Clflags.classic || in_pattern_mode)
      && equivalent_with_nolabels l1 l2

let eq_labels error_mode ~in_pattern_mode l1 l2 =
  if not (compatible_labels ~in_pattern_mode l1 l2) then
    raise_for error_mode (Function_label_mismatch {got=l1; expected=l2})

(* Check for datatypes carefully; see PR#6348 *)
let rec expands_to_datatype env ty =
  match get_desc ty with
    Tconstr (p, _, _) ->
      begin try
        is_datatype (Env.find_type p env) ||
        expands_to_datatype env (try_expand_safe env ty)
      with Not_found | Cannot_expand -> false
      end
  | _ -> false

(* the [tk] means we're comparing a type against a jkind; axes do
   not matter, so a jkind extracted from a type_declaration does
   not need to be substed *)
let may_have_jkind_intersection_tk env ty jkind =
  Jkind.may_have_intersection env (type_jkind env ty) jkind

(* [mcomp] tests if two types are "compatible" -- i.e., if there could
   exist a witness of their equality. This is distinct from [eqtype],
   which checks if two types *are*  exactly the same.
   [mcomp] is used to decide whether GADT cases are unreachable.
   The existence of a witness is necessarily an incomplete property,
   i.e. there exists types for which we cannot tell if an equality
   witness could exist or not. Typically, this is the case for
   abstract types, which could be equal to anything, depending on
   their actual definition. As a result [mcomp] overapproximates
   compatibilty, i.e. when it says that two types are incompatible, we
   are sure that there exists no equality witness, but if it does not
   say so, there is no guarantee that such a witness could exist.
 *)

(* [mcomp type_pairs subst env t1 t2] should not raise an
   exception if it is possible that t1 and t2 are actually
   equal, assuming the types in type_pairs are equal and
   that the mapping subst holds.
   Assumes that both t1 and t2 do not contain any tvars
   and that both their objects and variants are closed
 *)

let rec mcomp type_pairs env t1 t2 =
  let check_jkinds ty jkind =
    if not (may_have_jkind_intersection_tk env ty
              (Jkind.disallow_right jkind))
    then raise Incompatible
  in
  if eq_type t1 t2 then () else
  match (get_desc t1, get_desc t2, t1, t2) with
  | (Tvar { jkind }, _, _, other)
  | (_, Tvar { jkind }, other, _) -> check_jkinds other jkind
  | (Tconstr (p1, [], _), Tconstr (p2, [], _), _, _) when Path.same p1 p2 ->
      ()
  | _ ->
      let t1' = expand_head_opt env t1 in
      let t2' = expand_head_opt env t2 in
      (* Expansion may have changed the representative of the types... *)
      if eq_type t1' t2' then () else
      if not (TypePairs.mem type_pairs (t1', t2')) then begin
        TypePairs.add type_pairs (t1', t2');
        (* [target1] indicates we should unwrap all quotes/splices from [t1'].
            Analogously [target2] and [t2'].
            We choose the target so that it is flexible if possible,
            and aliasable otherwise. If both are flexible (or aliasable),
            then we arbitrarily choose [t1'].
            If both types are not flexible nor aliasable, they are rigid
            and we compare them structurally. *)
        let flexible1 = is_flexible_ty t1' in
        let flexible2 = is_flexible_ty t2' in
        let aliasable1 = is_aliasable_ty env t1' in
        let aliasable2 = is_aliasable_ty env t2' in
        let neither_flexible = not flexible1 && not flexible2 in
        let target1 = flexible1 || (neither_flexible && aliasable1) in
        let target2 = not target1 && (flexible2 || aliasable2) in
        match (get_desc t1', get_desc t2', t1', t2') with
        | (Tquote s1, _, _, _)  when target1 ->
          mcomp type_pairs (incr_stage env) s1 (new_splice_ty t2')
        | (Tsplice s1, _, _, _) when target1 ->
          mcomp type_pairs (decr_stage env) s1 (new_quote_ty t2')
        | (_, Tquote s2, _, _)  when target2 ->
          mcomp type_pairs (incr_stage env) (new_splice_ty t1') s2
        | (_, Tsplice s2, _, _) when target2 ->
          mcomp type_pairs (decr_stage env) (new_quote_ty t1') s2
        (* Flexible cases *)
        (* - If [flexible1], then [t1'] is now a [Tvar].
           - If [flexible2], then [t2'] is now a [Tvar]. *)
        | (Tvar { jkind }, _, _, other)
        | (_, Tvar { jkind }, other, _)  -> check_jkinds other jkind
        (* Aliasable cases *)
        (* - If [aliasable1], then [is_aliasable t1'] and [t1'] is [Tconstr]. *)
        (* - If [aliasable2], then [is_aliasable t2'] and [t2'] is [Tconstr]. *)
        | (Tconstr (p1, tl1, _), Tconstr (p2, tl2, _), _, _) ->
            mcomp_type_decl type_pairs env p1 p2 tl1 tl2
        | (Tconstr (_, [], _), _, _, _) when has_injective_univars env t2' ->
            raise Incompatible
        | (_, Tconstr (_, [], _), _, _) when has_injective_univars env t1' ->
            raise Incompatible
        | (Tconstr (p, _, _), _, _, other) | (_, Tconstr (p, _, _), other, _) ->
            begin try
              let decl = Env.find_type p env in
              if not (is_aliasable p decl &&
                      may_have_jkind_intersection_tk env
                        other decl.type_jkind)
              then raise Incompatible
            with Not_found ->
              (* Unreachable: [is_aliasable_ty] above has already looked up
                 [p] in [env], raising [Not_found] out of [mcomp] if it is
                 missing (a bug: see the test
                 typing-missing-cmi-3/gadt_equation_missing_type.ml). *)
              () [@untested]
            end
        (* Rigid cases -- neither side is flexible nor aliasable *)
        | (Tarrow ((l1,_,_), t1, u1, _), Tarrow ((l2,_,_), t2, u2, _), _, _)
          when compatible_labels ~in_pattern_mode:true l1 l2 ->
            mcomp type_pairs env t1 t2;
            mcomp type_pairs env u1 u2;
        | (Ttuple tl1, Ttuple tl2, _, _) ->
            mcomp_labeled_list type_pairs env tl1 tl2
        (*
        | (Tpackage (p1, n1, tl1), Tpackage (p2, n2, tl2)) when n1 = n2 ->
            mcomp_list type_pairs env tl1 tl2
        *)
        | (Tpackage _, Tpackage _, _, _) -> ()
        | (Tvariant row1, Tvariant row2, _, _) ->
            mcomp_row type_pairs env row1 row2
        | (Tobject (fi1, _), Tobject (fi2, _), _, _) ->
            mcomp_fields type_pairs env fi1 fi2
        | (Tfield _, Tfield _, _, _) ->       (* Actually unused *)
            mcomp_fields type_pairs env t1' t2' [@untested]
        | (Tnil, Tnil, _, _) ->
            ()
        | (Tquote t1, Tquote t2, _, _) ->
            mcomp type_pairs (incr_stage env) t1 t2
        | (Tsplice t1, Tsplice t2, _, _) ->
            mcomp type_pairs (decr_stage env) t1 t2
        | (Tquote_eval t1, Tquote_eval t2, _, _) ->
            mcomp type_pairs (incr_stage env) t1 t2
        | (Tbox t1, Tbox t2, _, _) ->
            mcomp type_pairs env t1 t2
        | (Tbox t, _, _, _) when is_unboxable_ty env t2' ->
          mcomp type_pairs env t (unbox_ty_exn env t2')
        | (_, Tbox t, _, _) when is_unboxable_ty env t1' ->
          mcomp type_pairs env (unbox_ty_exn env t1') t
        | (Tpoly (t1, []), Tpoly (t2, []), _, _) ->
            mcomp type_pairs env t1 t2
        | (Tpoly (t1, tl1), Tpoly (t2, tl2), _, _) ->
            (try
               enter_poly env
                 t1 tl1 t2 tl2 (mcomp type_pairs env)
             with Escape _ -> raise Incompatible)
        | (Trepr (t1, sort_vars1), Trepr (t2, sort_vars2), _, _) ->
            (* For layout-polymorphic types, establish correspondence between
               sort variables positionally, then compare the bodies. *)
            (try
              let pairs = List.combine sort_vars1 sort_vars2 in
              Jkind_types.Sort.enter_repr pairs
                (fun () -> mcomp type_pairs env t1 t2)
            with Invalid_argument _ -> raise Incompatible)
        | (Tunivar {jkind=jkind1}, Tunivar {jkind=jkind2}, _, _) ->
            begin try unify_univar env t1' t2' jkind1 jkind2 !univar_pairs with
            | Cannot_unify_universal_variables -> raise Incompatible
            | Out_of_scope_universal_variable -> ()
            end
        | (_, _, _, _) ->
            raise Incompatible
      end

and mcomp_list type_pairs env tl1 tl2 =
  if List.length tl1 <> List.length tl2 then
    raise Incompatible;
  List.iter2 (mcomp type_pairs env) tl1 tl2

and mcomp_labeled_list type_pairs env labeled_tl1 labeled_tl2 =
  if 0 <> List.compare_lengths labeled_tl1 labeled_tl2 then
    raise Incompatible;
  List.iter2
    (fun (label1, ty1) (label2, ty2) ->
      if not (Option.equal String.equal label1 label2) then
        raise Incompatible;
      mcomp type_pairs env ty1 ty2)
    labeled_tl1 labeled_tl2

and mcomp_fields type_pairs env ty1 ty2 =
  if not (concrete_object ty1 && concrete_object ty2) then
    assert false (* called on the fields of [Tobject]s *);
  let (fields2, rest2) = flatten_fields ty2 in
  let (fields1, rest1) = flatten_fields ty1 in
  let (pairs, miss1, miss2) = associate_fields fields1 fields2 in
  let has_present =
    List.exists (fun (_, k, _) -> field_kind_repr k = Fpublic) in
  mcomp type_pairs env rest1 rest2;
  if has_present miss1  && get_desc (object_row ty2) = Tnil
  || has_present miss2  && get_desc (object_row ty1) = Tnil
  then raise Incompatible;
  List.iter
    (function (_n, k1, t1, k2, t2) ->
       mcomp_kind k1 k2;
       mcomp type_pairs env t1 t2)
    pairs

and mcomp_kind k1 k2 =
  let k1 = field_kind_repr k1 in
  let k2 = field_kind_repr k2 in
  match k1, k2 with
    (Fpublic, Fabsent)
  | (Fabsent, Fpublic) ->
      (* Unreachable: the kinds are those of fields found by [flatten_fields],
         and [get_desc] skips absent fields. *)
      raise Incompatible [@untested]
  | _                  -> ()

and mcomp_row type_pairs env row1 row2 =
  let r1, r2, pairs = merge_row_fields (row_fields row1) (row_fields row2) in
  let cannot_erase (_,f) =
    match row_field_repr f with
      Rpresent _ -> true
    | Rabsent | Reither _ -> false
  in
  if row_closed row1 && List.exists cannot_erase r2
  || row_closed row2 && List.exists cannot_erase r1 then raise Incompatible;
  List.iter
    (fun (_,f1,f2) ->
      match row_field_repr f1, row_field_repr f2 with
      | Rpresent None, (Rpresent (Some _) | Reither (_, _::_, _) | Rabsent)
      | Rpresent (Some _), (Rpresent None | Reither (true, _, _) | Rabsent)
      | (Reither (_, _::_, _) | Rabsent), Rpresent None
      | (Reither (true, _, _) | Rabsent), Rpresent (Some _) ->
          raise Incompatible
      | Rpresent(Some t1), Rpresent(Some t2) ->
          mcomp type_pairs env t1 t2
      | Rpresent(Some t1), Reither(false, tl2, _) ->
          List.iter (mcomp type_pairs env t1) tl2
      | Reither(false, tl1, _), Rpresent(Some t2) ->
          List.iter (mcomp type_pairs env t2) tl1
      | _ -> ())
    pairs

and mcomp_unsafe_mode_crossing type_pairs env umc1 umc2 =
  match umc1, umc2 with
  | None, None -> ()
  | Some _, None -> raise Incompatible
  | None, Some _ -> raise Incompatible
  | Some umc1, Some umc2 ->
    if
      Jkind.equal_unsafe_mode_crossing
        ~type_equal:(fun ty1 ty2 ->
          match mcomp type_pairs env ty1 ty2 with
          | () -> true
          | exception Incompatible -> false)
        ~context:(mk_jkind_context_always_principal env)
        env
        umc1 umc2
      then ()
      else raise Incompatible

and mcomp_type_decl type_pairs env p1 p2 tl1 tl2 =
  try
    let decl = Env.find_type p1 env in
    let decl' = Env.find_type p2 env in
    let check_jkinds () =
      if not (Jkind.may_have_intersection env
                decl.type_jkind decl'.type_jkind)
      then raise Incompatible
    in
    if compatible_paths p1 p2 then begin
      let inj =
        try List.map Variance.(mem Inj) (Env.find_type p1 env).type_variance
        with Not_found -> List.map (fun _ -> false) tl1 [@untested] (* found *)
      in
      List.iter2
        (fun i (t1,t2) -> if i then mcomp type_pairs env t1 t2)
        inj (List.combine tl1 tl2)
    end else if non_aliasable p1 decl && non_aliasable p2 decl' then
      raise Incompatible
    else
      match decl.type_kind, decl'.type_kind with
      | Type_record (lst,r,umc), Type_record (lst',r',umc')
        when equal_record_representation_up_to_scannable_axes r r'
        ->
          mcomp_list type_pairs env tl1 tl2;
          mcomp_record_description type_pairs env lst lst';
          mcomp_unsafe_mode_crossing type_pairs env umc umc'
      | Type_record_unboxed_product (lst,r,umc),
        Type_record_unboxed_product (lst',r',umc')
        when equal_record_unboxed_product_representation_up_to_scannable_axes
               r r' ->
          mcomp_list type_pairs env tl1 tl2;
          mcomp_record_description type_pairs env lst lst';
          mcomp_unsafe_mode_crossing type_pairs env umc umc'
      | Type_variant (v1,r,umc), Type_variant (v2,r',umc')
        when equal_variant_representation_up_to_scannable_axes r r' ->
          mcomp_list type_pairs env tl1 tl2;
          mcomp_variant_description type_pairs env v1 v2;
          mcomp_unsafe_mode_crossing type_pairs env umc umc'
      | Type_open, Type_open ->
          mcomp_list type_pairs env tl1 tl2
      | Type_abstract _, Type_abstract _ -> check_jkinds ()
      | Type_abstract _, _ when not (non_aliasable p1 decl)-> check_jkinds ()
      | _, Type_abstract _ when not (non_aliasable p2 decl') -> check_jkinds ()
      | _ -> raise Incompatible
  with Not_found -> ()

and mcomp_type_option type_pairs env t t' =
  match t, t' with
    None, None -> ()
  | Some t, Some t' -> mcomp type_pairs env t t'
  | _ -> raise Incompatible

and mcomp_variant_description type_pairs env xs ys =
  let rec iter = fun x y ->
    match x, y with
    | c1 :: xs, c2 :: ys   ->
      mcomp_type_option type_pairs env c1.cd_res c2.cd_res;
      begin match c1.cd_args, c2.cd_args with
      | Cstr_tuple l1, Cstr_tuple l2 -> mcomp_tuple_description type_pairs env l1 l2
      | Cstr_record l1, Cstr_record l2 ->
          mcomp_record_description type_pairs env l1 l2
      | _ -> raise Incompatible
      end;
     if Ident.name c1.cd_id = Ident.name c2.cd_id
      then iter xs ys
      else raise Incompatible
    | [],[] -> ()
    | _ ->
      (* Unreachable: the caller checks that the representations are equal,
         and a variant's representation determines its number of
         constructors ([Variant_boxed] has one element per constructor,
         [Variant_unboxed] is for one constructor, [Variant_with_null] for
         two). *)
      raise Incompatible [@untested]
  in
  iter xs ys

and mcomp_tuple_description type_pairs env =
  let rec iter x y =
    match x, y with
    | {ca_type=ty1; ca_modalities=gf1; _} :: xs, {ca_type=ty2; ca_modalities=gf2} :: ys ->
      mcomp type_pairs env ty1 ty2;
      if gf1 = gf2
      then iter xs ys
      else raise Incompatible
    | [], [] -> ()
    | _ -> raise Incompatible
  in
  iter

and mcomp_record_description type_pairs env =
  let rec iter x y =
    match x, y with
    | l1 :: xs, l2 :: ys ->
        mcomp type_pairs env l1.ld_type l2.ld_type;
        if Ident.name l1.ld_id = Ident.name l2.ld_id &&
           l1.ld_mutable = l2.ld_mutable &&
           l1.ld_modalities = l2.ld_modalities
        then iter xs ys
        else raise Incompatible
    | [], [] -> ()
    | _ -> raise Incompatible
  in
  iter

let mcomp env t1 t2 =
  mcomp (TypePairs.create 4) env t1 t2

let mcomp_for tr_exn env t1 t2 =
  try
    mcomp env t1 t2
  with Incompatible -> raise_unexplained_for tr_exn

(* Real unification *)

let find_lowest_level ty =
  let lowest = ref generic_level in
  with_type_mark begin fun mark ->
    let rec find ty =
      if try_mark_node mark ty then begin
        let level = get_level ty in
        if level < !lowest then lowest := level;
        iter_type_expr find (Fun.const ()) ty
      end
    in find ty
  end;
  !lowest

let jkind_of_abstract_type_declaration env p =
  try
    (* CR layouts: This lookup duplicates work already done in is_instantiable,
       which guards the case of unify3 that reaches this function.  Would be
       nice to eliminate the duplication, but is seems tricky to do so without
       complicating unify3. *)
    let typ = Env.find_type p env in
    typ.type_jkind
  with
    Not_found -> assert false

let add_jkind_equation ~reason uenv destination jkind1 =
  (* Here we check whether the source and destination jkinds intersect.  If
     they don't, we can give a type error.  If they do, and destination is
     abstract, we can improve type checking by assigning destination that
     jkind.

     If we can't determine whether they intersect (due to abstract kinds), we
     conservatively assume they might intersect (so no error), but we don't
     refine the type since we don't know the intersection. *)
  let env = get_env uenv in
  match
    intersect_type_jkind ~reason env destination jkind1
  with
  | Jkind.No_intersection err -> raise_for Unify (Bad_jkind (destination,err))
  | Jkind.Unknown -> ()
  | Jkind.Intersection jkind -> begin
      match get_desc destination with
      | Tconstr (p, _, _)
        when is_instantiable ~for_jkind_eqn:true env p ->
        begin
          try
            let decl = Env.find_type p env in
            (* CR layouts v2.8: We might be able to do better here. Internal
               ticket 5112. *)
            match Jkind.try_allow_r jkind, Jkind.try_allow_r decl.type_jkind with
            | Some jkind, Some decl_jkind
                when Result.is_error (Jkind.equal env jkind decl_jkind) ->
               let refined_decl =
                 { decl with type_jkind = Jkind.disallow_right jkind }
               in
               set_env uenv
                 (Env.add_local_constraint ~stage:(Env.stage env) p
                    refined_decl env)
            | _ -> ()
          with
            Not_found ->
              (* Unreachable: [is_instantiable] found [p] in [env]. *)
              () [@untested]
        end
      | _ -> ()
    end

(* This function can be called only in [Pattern] mode. *)
let add_gadt_equation uenv source destination =
  (* Format.eprintf "@[add_gadt_equation %s %a@]@."
    (Path.name source) !Btype.print_raw destination; *)
  let env = get_env uenv in
  if has_free_univars env destination then
    occur_univar ~inj_only:true env destination
  else if local_non_recursive_abbrev uenv source destination then begin
    let destination = duplicate_type destination in
    let expansion_scope =
      Int.max (Path.scope source) (get_equations_scope uenv)
    in
    let type_origin =
      match Env.find_type source env with
      | decl -> type_origin decl
      | exception Not_found -> assert false
    in
    (* Recording the actual jkind here is required, not just for efficiency.
       When we check the jkind later, we may not be able to see the local
       equation because of its scope. *)
    let jkind = jkind_of_abstract_type_declaration env source in
    let jkind = match Jkind.try_allow_r jkind with
      | None -> Misc.fatal_errorf "Abstract kind with [with]: %a"
                  (Format_doc.compat (Jkind.format env))
                  jkind
      | Some jkind -> jkind
    in
    add_jkind_equation ~reason:(Gadt_equation source)
      uenv destination jkind;
    (* Adding a jkind equation may change the uenv. *)
    let env = get_env uenv in
    let decl =
      new_local_type
        ~manifest_and_scope:(destination, expansion_scope)
        type_origin
        jkind
    in
    set_env uenv
      (Env.add_local_constraint ~stage:(Env.stage env) source decl env);
    cleanup_abbrev ()
  end

let eq_package_path env p1 p2 =
  Path.same p1 p2 ||
  Path.same (normalize_package_path env p1) (normalize_package_path env p2)

let nondep_type' = ref ((fun _ _ _ -> assert false) [@untested])
let package_subtype = ref ((fun _ _ _ -> assert false) [@untested])

exception Nondep_cannot_erase of Ident.t

let nondep_instance env level id ty =
  let ty = !nondep_type' env [id] ty in
  if level = generic_level then duplicate_type ty else
  with_level ~level (fun () -> instance ty)

(* Find the type paths nl1 in the module type pack2, and add them to the
   list (nl2, tl2). raise Not_found if impossible *)
let complete_type_list ?(allow_absent=false) env fl1 lv2 pack2 =
  (* This is morally WRONG: we're adding a (dummy) module without a scope in the
     environment. However no operation which cares about levels/scopes is going
     to happen while this module exists.
     The only operations that happen are:
     - Env.find_type_by_name
     - nondep_instance
     None of which check the scope.

     It'd be nice if we avoided creating such temporary dummy modules and broken
     environments though. *)
  let id2 = Ident.create_local "Pkg" in
  let env' = Env.add_module id2 Mp_present (Mty_ident pack2.pack_path) env in
  let rec complete fl1 fl2 =
    match fl1, fl2 with
      [], _ -> fl2
    | (n, _) :: nl, (n2, _ as nt2) :: ntl' when n >= n2 ->
        nt2 :: complete (if n = n2 then nl else fl1) ntl'
    | (n, _) :: nl, _ ->
        let lid = "Pkg" :: n in
        let lid = Option.get (Longident.unflatten lid) in
        match Env.find_type_by_name lid env' with
        | (_, {type_arity = 0; type_kind = Type_abstract _;
               type_private = Public; type_manifest = Some t2}) ->
            begin match nondep_instance env' lv2 id2 t2 with
            | t -> (n, t) :: complete nl fl2
            | exception Nondep_cannot_erase _ ->
                if allow_absent then
                  complete nl fl2
                else
                  raise Exit
            end
        | (_, {type_arity = 0; type_kind = Type_abstract _;
               type_private = Public; type_manifest = None})
          when allow_absent ->
            complete nl fl2
        | _ -> raise Exit
        | exception Not_found when allow_absent->
            complete nl fl2
  in
  match complete fl1 pack2.pack_cstrs with
  | res -> res
  | exception Exit -> raise Not_found

(* Checks if a type is an instantiable type under some quotes.
   Note that types under splices are not instantiable, as they are erased. *)
let rec is_instantiable_ty uenv ty =
  match get_desc ty with
  | Tconstr (path, [], _) ->
      can_generate_equations uenv &&
      is_instantiable (get_env uenv) ~for_jkind_eqn:false path
  | Tquote ty' ->
    unify_with_incr_stage uenv (fun uenv ->
      is_instantiable_ty uenv ty')
  | Tsplice ty' ->
    unify_with_decr_stage uenv (fun uenv ->
      is_instantiable_ty uenv ty')
  | _ -> false

(* Checks if a type is equatable under some quotes or splices *)
let rec is_equatable_ty ty =
  match get_desc ty with
  | Tconstr (_, _, _) -> true
  | Tquote ty' -> is_equatable_ty ty'
  | Tsplice ty' -> is_equatable_ty ty'
  | _ -> false

(* Gives the scope at which the type can be instantiated. Returns -1 if
   the type is not instantiable. *)
let rec instantiable_scope ty =
  match get_desc ty with
  | Tconstr (path, [], _) -> Path.scope path
  | Tquote ty' -> instantiable_scope ty'
  | Tsplice ty' -> instantiable_scope ty'
  | _ ->
    (* Unreachable: [unify3] only asks for the scope of types that
       [is_instantiable_ty] accepts, which have the shape above. *)
    -1 [@untested]

(* raise Not_found rather than Unify if the module types are incompatible *)
let compare_package env unify_list lv1 pack1 lv2 pack2 =
  let ntl2 = complete_type_list env pack1.pack_cstrs lv2 pack2
  and ntl1 = complete_type_list env pack2.pack_cstrs lv1 pack1 in
  unify_list (List.map snd ntl1) (List.map snd ntl2);
  if eq_package_path env pack1.pack_path pack2.pack_path then Ok ()
  else Result.bind
      (!package_subtype env pack1 pack2)
      (fun () -> !package_subtype env pack2 pack1)

let unify_mode_with_locality_for tr_exn a b =
  match With_locality.equate a b with
  | Ok () -> ()
  | Error _ -> raise_unexplained_for tr_exn

(* force unification in Reither when one side has a non-conjunctive type *)
(* Code smell: this could also be put in unification_environment.
   Only modified by expand_head_rigid, but the corresponding unification
   environment is built in subst. *)
let rigid_variants = ref false

let unify1_var uenv t1 t2 =
  let jkind = match get_desc t1 with
    | Tvar { jkind } -> jkind
    | _ -> assert false
  in
  occur_for Unify uenv t1 t2;
  let env = get_env uenv in
  match
    occur_univar_for Unify env t2;
    unification_jkind_check uenv t2 (Jkind.disallow_left jkind)
  with
  | () ->
      begin
        try
          update_level env (get_level t1) t2;
          update_scope (get_scope t1) t2;
        with Escape e ->
          raise_for Unify (Escape e)
      end;
      link_type t1 t2;
      true
  | exception Unify_trace _ when in_pattern_mode uenv ->
      false

(* Called from unify3 *)
let unify3_var uenv jkind1 t1' t2 t2' =
  occur_for Unify uenv t1' t2;
  (* There are two possible ways forward here. Either the variable [t1']
     will succeed in unifying with [t2], in which case we're done; or
     the unification fails, in which case we want to add a GADT equation.
     But in that second case, we want to pretend that we were making a
     GADT equation all along, so we don't want any evidence of having
     attempted the unification (which might, say, fill in a sort variable).
     We thus backtrack in the GADT equation case. *)
  let snap = snapshot () in
  match
    occur_univar_for Unify (get_env uenv) t2;
    unification_jkind_check uenv t2' (Jkind.disallow_left jkind1)
  with
  | () -> link_type t1' t2
  | exception Unify_trace _ when in_pattern_mode uenv ->
      backtrack snap;
      reify uenv t1';
      reify uenv t2';
      if can_generate_equations uenv then begin
        begin match get_desc t2' with
        | Tconstr(path,[],_)
          when is_instantiable (get_env uenv) ~for_jkind_eqn:false path ->
            add_gadt_equation uenv path t1'
              (* This is necessary because a failed kind-check above
                 might meaningfully refine a type constructor *)
        | _ ->
          occur_univar ~inj_only:true (get_env uenv) t2';
          mcomp_for Unify (get_env uenv) t1' t2'
            (* the call to [mcomp] can be skipped in the other case in this
               [match] because [add_gadt_equation] checks for jkind
               intersection, which is the only interesting check in [mcomp]
               when one side is a variable. We could pull that check out
               here specially, but it seems simpler not to. *)
        end;
        record_equation uenv t1' t2'
      end

(*
   1. When unifying two non-abbreviated types, one type is made a link
      to the other. When unifying an abbreviated type with a
      non-abbreviated type, the non-abbreviated type is made a link to
      the other one. When unifying to abbreviated types, these two
      types are kept distincts, but they are made to (temporally)
      expand to the same type.
   2. Abbreviations with at least one parameter are systematically
      expanded. The overhead does not seem too high, and that way
      abbreviations where some parameters does not appear in the
      expansion, such as ['a t = int], are correctly handled. In
      particular, for this example, unifying ['a t] with ['b t] keeps
      ['a] and ['b] distincts. (Is it really important ?)
   3. Unifying an abbreviation ['a t = 'a] with ['a] should not yield
      ['a t as 'a]. Indeed, the type variable would otherwise be lost.
      This problem occurs for abbreviations expanding to a type
      variable, but also to many other constrained abbreviations (for
      instance, [(< x : 'a > -> unit) t = <x : 'a>]). The solution is
      that, if an abbreviation is unified with some subpart of its
      parameters, then the parameter actually does not get
      abbreviated.  It would be possible to check whether some
      information is indeed lost, but it probably does not worth it.
*)

let rec unify uenv t1 t2 =
  (* First step: special cases (optimizations) *)
  if unify_eq uenv t1 t2 then () else
  let reset_tracing = check_trace_gadt_instances (get_env uenv) in

  try
    type_changed := true;
    begin match (get_desc t1, get_desc t2) with
      (Tconstr _, Tvar _) when deep_occur t2 t1 ->
        unify2 uenv t1 t2
    | (Tvar _, Tconstr _) when deep_occur t1 t2 ->
        unify2 uenv t1 t2
    | (Tquote _, Tvar _) when deep_occur t2 t1 ->
        unify2 uenv t1 t2
    | (Tvar _, Tquote _) when deep_occur t1 t2 ->
        unify2 uenv t1 t2
    | (Tsplice _, Tvar _) when deep_occur t2 t1 ->
        unify2 uenv t1 t2
    | (Tvar _, Tsplice _) when deep_occur t1 t2 ->
        unify2 uenv t1 t2
    | (Tvar _, _) ->
        if unify1_var uenv t1 t2 then () else unify2 uenv t1 t2
    | (_, Tvar _) ->
        if unify1_var uenv t2 t1 then () else unify2 uenv t1 t2
    | (Tunivar { jkind = k1 }, Tunivar { jkind = k2 }) ->
        unify_univar_for Unify (get_env uenv) t1 t2 k1 k2 !univar_pairs;
        update_level_for Unify (get_env uenv) (get_level t1) t2;
        update_scope_for Unify (get_scope t1) t2;
        link_type t1 t2
    | (Tconstr (p1, [], a1), Tconstr (p2, [], a2))
          when Path.same p1 p2
            (* This optimization assumes that t1 does not expand to t2
               (and conversely), so we fall back to the general case
               when any of the types has a cached expansion. *)
            && not (has_cached_expansion p1 !a1
                 || has_cached_expansion p2 !a2) ->
        update_level_for Unify (get_env uenv) (get_level t1) t2;
        update_scope_for Unify (get_scope t1) t2;
        link_type t1 t2
    | (Tconstr _, Tconstr _) when Env.has_local_constraints (get_env uenv) ->
        unify2_rec uenv t1 t1 t2 t2
    | _ ->
        unify2 uenv t1 t2
    end;
    reset_trace_gadt_instances reset_tracing;
  with
  | Unify_trace trace ->
    reset_trace_gadt_instances reset_tracing;
    raise_trace_for Unify (Diff {got = t1; expected = t2} :: trace)
  | exn ->
    reset_trace_gadt_instances reset_tracing;
    raise exn

and unify2 uenv t1 t2 = unify2_expand uenv t1 t1 t2 t2

and unify2_rec uenv t10 t1 t20 t2 =
  if unify_eq uenv t1 t2 then () else
  try match (get_desc t1, get_desc t2) with
  | (Tconstr (p1, tl1, a1), Tconstr (p2, tl2, a2)) ->
      if Path.same p1 p2 && tl1 = [] && tl2 = []
      && not (has_cached_expansion p1 !a1 || has_cached_expansion p2 !a2)
      then begin
        update_level_for Unify (get_env uenv) (get_level t1) t2;
        update_scope_for Unify (get_scope t1) t2;
        link_type t1 t2
      end else
        let env = get_env uenv in
        if find_expansion_scope env p1 > find_expansion_scope env p2
        then unify2_rec uenv t10 t1 t20 (try_expand_safe env t2)
        else unify2_rec uenv t10 (try_expand_safe env t1) t20 t2
  | _ ->
      raise_notrace Cannot_expand
  with Cannot_expand ->
    unify2_expand uenv t10 t1 t20 t2

and unify2_expand uenv t1 t1' t2 t2' =
  (* Second step: expansion of abbreviations *)
  (* Expansion may change the representative of the types. *)
  let env = get_env uenv in
  ignore (expand_head_unif env t1');
  ignore (expand_head_unif env t2');
  let t1' = expand_head_unif env t1' in
  let t2' = expand_head_unif env t2' in
  let lv = Int.min (get_level t1') (get_level t2') in
  let scope = Int.max (get_scope t1') (get_scope t2') in
  update_level_for Unify env lv t2;
  update_level_for Unify env lv t1;
  update_scope_for Unify scope t2;
  update_scope_for Unify scope t1;
  if unify_eq uenv t1' t2' then () else

  let t1, t2 =
    if !Clflags.principal
    && (find_lowest_level t1' < lv || find_lowest_level t2' < lv) then
      (* Expand abbreviations hiding a lower level *)
      (* Should also do it for parameterized types, after unification... *)
      (match get_desc t1 with Tconstr (_, [], _) -> t1' | _ -> t1),
      (match get_desc t2 with Tconstr (_, [], _) -> t2' | _ -> t2)
    else (t1, t2)
  in
  if unify_eq uenv t1 t1' || not (unify_eq uenv t2 t2') then
    unify3 uenv t1 t1' t2 t2'
  else
    try unify3 uenv t2 t2' t1 t1' with Unify_trace trace ->
      raise_trace_for Unify (swap_trace trace)

and unify3 uenv t1 t1' t2 t2' =
  (* Third step: truly unification *)
  (* Assumes either [t1 == t1'] or [t2 != t2'] *)
  let tt1' = Transient_expr.repr t1' in
  let d1 = tt1'.desc and d2 = get_desc t2' in
  let create_recursion =
    (not (eq_type t2 t2')) && (deep_occur t1'  t2) in
  begin match (d1, d2) with (* handle vars and univars specially *)
    (Tunivar { jkind = k1 }, Tunivar { jkind = k2 }) ->
      unify_univar_for Unify (get_env uenv) t1' t2' k1 k2 !univar_pairs;
      link_type t1' t2'
  | (Tvar { jkind }, _) ->
      unify3_var uenv jkind t1' t2 t2'
  | (_, Tvar { jkind }) ->
      unify3_var uenv jkind t2' t1 t1'
  | (Tquote t1, Tquote t2) ->
      unify_with_incr_stage uenv (fun uenv -> unify uenv t1 t2)
  | (Tsplice t1, Tsplice t2) ->
      unify_with_decr_stage uenv (fun uenv -> unify uenv t1 t2)
  | (Tquote_eval t1, Tquote_eval t2) ->
      unify_with_incr_stage uenv (fun uenv -> unify uenv t1 t2)
  | (Tsplice s1, _) when is_flexible_ty s1 ->
      unify_with_decr_stage uenv (fun uenv -> unify uenv s1 (new_quote_ty t2'))
  | (Tquote s1, _) when is_flexible_ty s1 ->
      unify_with_incr_stage uenv (fun uenv -> unify uenv s1 (new_splice_ty t2'))
  | (_, Tsplice s2) when is_flexible_ty s2 ->
      unify_with_decr_stage uenv (fun uenv -> unify uenv (new_quote_ty t1') s2)
  | (_, Tquote s2) when is_flexible_ty s2 ->
      unify_with_incr_stage uenv (fun uenv -> unify uenv (new_splice_ty t1') s2)
  | (Tquote_eval t1, _) when is_persistent_ty (get_env uenv) t2' ->
      let t2' = copy_persistent (get_env uenv) t2' in
      unify_with_incr_stage uenv (fun uenv -> unify uenv t1 t2')
  | (_, Tquote_eval t2) when is_persistent_ty (get_env uenv) t1' ->
      let t1' = copy_persistent (get_env uenv) t1' in
      unify_with_incr_stage uenv (fun uenv -> unify uenv t1' t2)
  | (Tbox t1, Tbox t2) ->
      unify uenv t1 t2
  | (_, Tbox t2) when is_unboxable_ty (get_env uenv) t1' ->
      unify uenv (unbox_ty_exn (get_env uenv) t1') t2
  | (Tbox t1, _) when is_unboxable_ty (get_env uenv) t2' ->
      unify uenv t1 (unbox_ty_exn (get_env uenv) t2)
  | (Tfield _, Tfield _) -> (* special case for GADTs *)
      unify_fields uenv t1' t2'
  | _ ->
    if in_pattern_mode uenv then
      add_type_equality uenv t1' t2'
    else begin
      occur_for Unify uenv t1' t2;
      link_type t1' t2
    end;
    try
      begin match (d1, d2) with
        (Tarrow ((l1,a1,r1), t1, u1, c1), Tarrow ((l2,a2,r2), t2, u2, c2)) ->
          eq_labels Unify ~in_pattern_mode:(in_pattern_mode uenv) l1 l2;
          unify_mode_with_locality_for Unify a1 a2;
          unify_mode_with_locality_for Unify r1 r2;
          unify uenv t1 t2; unify uenv u1 u2;
          begin match is_commu_ok c1, is_commu_ok c2 with
          | false, true -> set_commu_ok c1
          | true, false -> set_commu_ok c2
          | false, false -> link_commu ~inside:c1 c2
          | true, true -> ()
          end
      | (Ttuple labeled_tl1, Ttuple labeled_tl2) ->
          unify_labeled_list uenv labeled_tl1 labeled_tl2
      | (Tunboxed_tuple labeled_tl1, Tunboxed_tuple labeled_tl2) ->
          unify_labeled_list uenv labeled_tl1 labeled_tl2
      | (Tconstr (p1, tl1, _), Tconstr (p2, tl2, _)) when Path.same p1 p2 ->
          if not (can_generate_equations uenv) then
            unify_list uenv tl1 tl2
          else if can_assume_injective uenv then
            without_assume_injective uenv (fun uenv -> unify_list uenv tl1 tl2)
          else if in_current_module p1 (* || in_pervasives p1 *)
               || List.exists (expands_to_datatype (get_env uenv)) [t1'; t1; t2]
          then
            unify_list uenv tl1 tl2
          else
            let inj =
              try List.map Variance.(mem Inj)
                    (Env.find_type p1 (get_env uenv)).type_variance
              with Not_found -> List.map (fun _ -> false) tl1
            in
            List.iter2
              (fun i (t1, t2) ->
                if i then unify uenv t1 t2 else begin
                  reify uenv t1;
                  reify uenv t2
                end)
              inj (List.combine tl1 tl2)
      | (Tconstr (path,[],_),
         Tconstr (path',[],_))
        when can_generate_equations uenv &&
        let env = get_env uenv in
        is_instantiable env ~for_jkind_eqn:false path
        && is_instantiable env ~for_jkind_eqn:false path' ->
          let source, destination =
            if Path.scope path > Path.scope path'
            then  path , t2'
            else  path', t1'
          in
          record_equation uenv t1' t2';
          add_gadt_equation uenv source destination
      | (Tconstr (path,[],_), _)
        when can_generate_equations uenv
          && is_instantiable (get_env uenv) ~for_jkind_eqn:false path ->
          reify uenv t2';
          record_equation uenv t1' t2';
          add_gadt_equation uenv path t2'
      | (_, Tconstr (path,[],_))
        when can_generate_equations uenv
          && is_instantiable (get_env uenv) ~for_jkind_eqn:false path ->
          reify uenv t1';
          record_equation uenv t1' t2';
          add_gadt_equation uenv path t1'
      (* Ordering of scopes is asymmetric to ensure we consistently
         move quotes/splices to the same side.
         [is_instantiable_ty] will check if we [can_generate_equations]
         at the stage of the instantiable type. *)
      | (Tsplice s1, _)
        when is_instantiable_ty uenv t1'
          && (not (is_instantiable_ty uenv t2')
              || instantiable_scope s1 > instantiable_scope t2') ->
          unify_with_decr_stage uenv
            (fun uenv -> unify uenv s1 (new_quote_ty t2'))
      | (Tquote s1, _)
        when is_instantiable_ty uenv t1'
          && (not (is_instantiable_ty uenv t2')
              || instantiable_scope s1 > instantiable_scope t2') ->
          unify_with_incr_stage uenv
            (fun uenv -> unify uenv s1 (new_splice_ty t2'))
      | (_, Tsplice s2)
        when is_instantiable_ty uenv t2'
          && (not (is_instantiable_ty uenv t1')
              || instantiable_scope s2 >= instantiable_scope t1') ->
          unify_with_decr_stage uenv
            (fun uenv -> unify uenv (new_quote_ty t1') s2)
      | (_, Tquote s2)
        when is_instantiable_ty uenv t2'
          && (not (is_instantiable_ty uenv t1')
              || instantiable_scope s2 >= instantiable_scope t1') ->
          unify_with_incr_stage uenv
            (fun uenv -> unify uenv (new_splice_ty t1') s2)
      | (Tconstr (_,_,_), _) | (_, Tconstr (_,_,_))
      | (Tquote _, _) | (Tsplice _, _)
      | (_, Tquote _) | (_, Tsplice _)
        when in_pattern_mode uenv
          && (is_equatable_ty t1 || is_equatable_ty t2) ->
          reify uenv t1';
          reify uenv t2';
          if can_generate_equations uenv then (
            mcomp_for Unify (get_env uenv) t1' t2';
            record_equation uenv t1' t2'
          )
      | (Tobject (fi1, nm1), Tobject (fi2, _)) ->
          unify_fields uenv fi1 fi2;
          (* Type [t2'] may have been instantiated by [unify_fields] *)
          (* XXX One should do some kind of unification... *)
          begin match get_desc t2' with
            Tobject (_, {contents = Some (_, va::_)}) when
              (match get_desc va with
                Tvar _|Tunivar _|Tnil -> true | _ -> false) -> ()
          | Tobject (_, nm2) -> set_name nm2 !nm1
          | _ -> ()
          end
      | (Tvariant row1, Tvariant row2) ->
          if not (in_pattern_mode uenv) then
            unify_row uenv row1 row2
          else begin
            let snap = snapshot () in
            try unify_row uenv row1 row2
            with Unify_trace _ ->
              backtrack snap;
              reify uenv t1';
              reify uenv t2';
              if can_generate_equations uenv then (
                mcomp_for Unify (get_env uenv) t1' t2';
                record_equation uenv t1' t2'
              )
          end
      | (Tfield(f,kind,_,rem), Tnil) | (Tnil, Tfield(f,kind,_,rem)) ->
          begin match field_kind_repr kind with
            Fprivate when f <> dummy_method ->
              link_kind ~inside:kind field_absent;
              if d2 = Tnil then unify uenv rem t2'
              else unify uenv (newgenty Tnil) rem
          | _      ->
              if f = dummy_method then
                raise_for Unify (Obj Self_cannot_be_closed)
              else if d1 = Tnil then
                raise_for Unify (Obj (Missing_field(First, f)))
              else
                raise_for Unify (Obj (Missing_field(Second, f)))
          end
      | (Tnil, Tnil) ->
          ()
      | (Tpoly (t1, []), Tpoly (t2, [])) ->
          unify uenv t1 t2
      | (Tpoly (t1, tl1), Tpoly (t2, tl2)) ->
          enter_poly_for Unify (get_env uenv) t1 tl1 t2 tl2
            (unify uenv)
      | (Trepr (t1, sort_vars1), Trepr (t2, sort_vars2)) ->
          (* For layout-polymorphic types, establish correspondence between
             sort variables positionally, then unify the bodies. *)
          (try
            let pairs = List.combine sort_vars1 sort_vars2 in
            Jkind_types.Sort.enter_repr pairs
              (fun () -> unify uenv t1 t2)
          with Invalid_argument _ -> raise_unexplained_for Unify)
      | (Tpackage pack1, Tpackage pack2) ->
          unify_package uenv (get_level t1) pack1 (get_level t2) pack2
      | (Tnil,  Tconstr _ ) ->
          raise_for Unify (Obj (Abstract_row Second))
      | (Tconstr _,  Tnil ) ->
          raise_for Unify (Obj (Abstract_row First))
      | (_, _) -> raise_unexplained_for Unify
      end;
      (* XXX Commentaires + changer "create_recursion"
         ||| Comments + change "create_recursion" *)
      if create_recursion then
        match get_desc t2 with
          Tconstr (p, tl, abbrev) ->
            forget_abbrev abbrev p;
            let t2'' = expand_head_unif (get_env uenv) t2 in
            if not (closed_parameterized_type tl t2'') then
              link_type t2 t2'
        | _ ->
            () (* t2 has already been expanded by update_level *)
    with Unify_trace trace ->
      Transient_expr.set_desc tt1' d1;
      raise_trace_for Unify trace
  end

and unify_list env tl1 tl2 =
  if List.length tl1 <> List.length tl2 then
    (* Unreachable: a type constructor is always applied to as many arguments
       as its arity, and [compare_package] completes both lists of
       constraints to the same names. *)
    (raise_unexplained_for Unify [@untested]);
  List.iter2 (unify env) tl1 tl2

and unify_labeled_list env labeled_tl1 labeled_tl2 =
  if 0 <> List.compare_lengths labeled_tl1 labeled_tl2 then
    raise_unexplained_for Unify;
  List.iter2
    (fun (label1, ty1) (label2, ty2) ->
      if not (Option.equal String.equal label1 label2) then begin
        let diff = { Errortrace.got=label1; expected=label2} in
        raise_for Unify (Errortrace.Tuple_label_mismatch diff)
      end;
      unify env ty1 ty2)
    labeled_tl1 labeled_tl2

and unify_package uenv lvl1 pack1 lvl2 pack2 =
  match
    compare_package (get_env uenv) (unify_list uenv) lvl1 pack1 lvl2 pack2
  with
  | Ok () -> ()
  | Error fm_err ->
      if not (in_pattern_mode uenv) then
        raise_for Unify (Errortrace.First_class_module fm_err);
      List.iter (fun (_n, ty) -> reify uenv ty)
        (pack1.pack_cstrs @ pack2.pack_cstrs);
  | exception Not_found ->
    if not (in_pattern_mode uenv) then raise_unexplained_for Unify;
    List.iter (fun (_n, ty) -> reify uenv ty)
        (pack1.pack_cstrs @ pack2.pack_cstrs);
    (* if !generate_equations then List.iter2 (mcomp !env) tl1 tl2 *)

(* Build a fresh row variable for unification *)
and make_rowvar level use1 rest1 use2 rest2  =
  let set_name ty name =
    match get_desc ty with
      Tvar { name = None; jkind } -> set_type_desc ty (Tvar { name; jkind })
    | _ -> ()
  in
  let name =
    match get_desc rest1, get_desc rest2 with
      Tvar { name = Some _ as name1 }, Tvar { name = Some _ as name2 } ->
        if get_level rest1 <= get_level rest2 then name1 else name2
    | Tvar { name = Some _ as name }, _ ->
        if use2 then set_name rest2 name; name
    | _, Tvar { name = Some _ as name } ->
        if use1 then set_name rest2 name; name
    | _ -> None
  in
  if use1 then rest1 else
  if use2 then rest2
  else newty2 ~level (Tvar { name; jkind = Jkind.Builtin.value ~why:Row_variable })

and unify_fields uenv ty1 ty2 =          (* Optimization *)
  let (fields1, rest1) = flatten_fields ty1
  and (fields2, rest2) = flatten_fields ty2 in
  let (pairs, miss1, miss2) = associate_fields fields1 fields2 in
  let l1 = get_level ty1 and l2 = get_level ty2 in
  let va = make_rowvar (Int.min l1 l2) (miss2=[]) rest1 (miss1=[]) rest2 in
  let tr1 = Transient_expr.repr rest1 and tr2 = Transient_expr.repr rest2 in
  let d1 = tr1.desc and d2 = tr2.desc in
  try
    unify uenv (build_fields l1 miss1 va) rest2;
    unify uenv rest1 (build_fields l2 miss2 va);
    List.iter
      (fun (name, k1, t1, k2, t2) ->
        unify_kind k1 k2;
        try
          if !trace_gadt_instances && not (in_subst_mode uenv) then begin
            (* in_subst_mode: see PR#11771 *)
            update_level_for Unify (get_env uenv) (get_level va) t1;
            update_scope_for Unify (get_scope va) t1
          end;
          unify uenv t1 t2
        with Unify_trace trace ->
          raise_trace_for Unify
            (incompatible_fields ~name ~got:t1 ~expected:t2 :: trace)
      )
      pairs
  with exn ->
    Transient_expr.set_desc tr1 d1;
    Transient_expr.set_desc tr2 d2;
    raise exn

and unify_kind k1 k2 =
  match field_kind_repr k1, field_kind_repr k2 with
    (Fprivate, (Fprivate | Fpublic)) -> link_kind ~inside:k1 k2
  | (Fpublic, Fprivate)              -> link_kind ~inside:k2 k1
  | (Fpublic, Fpublic)               -> ()
  | _                                -> assert false

and unify_row uenv row1 row2 =
  let Row {fields = row1_fields; more = rm1;
           closed = row1_closed; name = row1_name} = row_repr row1 in
  let Row {fields = row2_fields; more = rm2;
           closed = row2_closed; name = row2_name} = row_repr row2 in
  if unify_eq uenv rm1 rm2 then () else
  let r1, r2, pairs = merge_row_fields row1_fields row2_fields in
  if r1 <> [] && r2 <> [] then begin
    let ht = Hashtbl.create (List.length r1) in
    List.iter (fun (l,_) -> Hashtbl.add ht (hash_variant l) l) r1;
    List.iter
      (fun (l,_) ->
        try raise (Tags(l, Hashtbl.find ht (hash_variant l)))
        with Not_found -> ())
      r2
  end;
  let fixed1 = fixed_explanation row1 and fixed2 = fixed_explanation row2 in
  let more = match fixed1, fixed2 with
    | Some _, Some _ -> if get_level rm2 < get_level rm1 then rm2 else rm1
    | Some _, None -> rm1
    | None, Some _ -> rm2
    | None, None ->
        newty2 ~level:(Int.min (get_level rm1) (get_level rm2))
          (Tvar { name = None; jkind = Jkind.Builtin.value ~why:Row_variable })
  in
  let fixed = merge_fixed_explanation fixed1 fixed2
  and closed = row1_closed || row2_closed in
  let keep switch =
    List.for_all
      (fun (_,f1,f2) ->
        let f1, f2 = switch f1 f2 in
        row_field_repr f1 = Rabsent || row_field_repr f2 <> Rabsent)
      pairs
  in
  let empty fields =
    List.for_all (fun (_,f) -> row_field_repr f = Rabsent) fields in
  (* Check whether we are going to build an empty type *)
  if closed && (empty r1 || row2_closed) && (empty r2 || row1_closed)
  && List.for_all
      (fun (_,f1,f2) ->
        row_field_repr f1 = Rabsent || row_field_repr f2 = Rabsent)
      pairs
  then raise_for Unify (Variant No_intersection);
  let name =
    if row1_name <> None && (row1_closed || empty r2) &&
      (not row2_closed || keep (fun f1 f2 -> f1, f2) && empty r1)
    then row1_name
    else if row2_name <> None && (row2_closed || empty r1) &&
      (not row1_closed || keep (fun f1 f2 -> f2, f1) && empty r2)
    then row2_name
    else None
  in
  let set_more pos row rest =
    let rest =
      if closed then
        filter_row_fields (row_closed row) rest
      else rest in
    begin match fixed_explanation row with
      | None ->
          if rest <> [] && row_closed row then
            raise_for Unify (Variant (No_tags(pos,rest)))
      | Some fixed ->
          if closed && not (row_closed row) then
            raise_for Unify (Variant (Fixed_row(pos,Cannot_be_closed,fixed)))
          else if rest <> [] then
            let case = Cannot_add_tags (List.map fst rest) in
            raise_for Unify (Variant (Fixed_row(pos,case,fixed)))
    end;
    (* The following test is not principal... should rather use Tnil *)
    let rm = row_more row in
    (*if !trace_gadt_instances && rm.desc = Tnil then () else*)
    if !trace_gadt_instances && not (in_subst_mode uenv) then
      (* in_subst_mode: see PR#11771 *)
      update_level_for Unify (get_env uenv) (get_level rm)
        (newgenty (Tvariant row));
    if has_fixed_explanation row then
      if eq_type more rm then () else
      if is_Tvar rm then link_type rm more else unify uenv rm more
    else
      let ty =
        newgenty (Tvariant
                    (create_row ~fields:rest ~more ~closed ~fixed ~name))
      in
      update_level_for Unify (get_env uenv) (get_level rm) ty;
      update_scope_for Unify (get_scope rm) ty;
      link_type rm ty
  in
  let tm1 = Transient_expr.repr rm1 and tm2 = Transient_expr.repr rm2 in
  let md1 = tm1.desc and md2 = tm2.desc in
  begin try
    set_more Second row2 r1;
    set_more First row1 r2;
    List.iter
      (fun (l,f1,f2) ->
        try unify_row_field uenv fixed1 fixed2 rm1 rm2 l f1 f2
        with Unify_trace trace ->
          raise_trace_for Unify (Variant (Incompatible_types_for l) :: trace)
      )
      pairs;
    if static_row row1 then begin
      let rm = row_more row1 in
      if is_Tvar rm then link_type rm (newty2 ~level:(get_level rm) Tnil)
    end
  with exn ->
    Transient_expr.set_desc tm1 md1;
    Transient_expr.set_desc tm2 md2;
    raise exn
  end

and unify_row_field uenv fixed1 fixed2 rm1 rm2 l f1 f2 =
  let if_not_fixed (pos,fixed) f =
    match fixed with
    | None -> f ()
    | Some fix ->
        let tr = [Variant(Fixed_row(pos,Cannot_add_tags [l],fix))] in
        raise_trace_for Unify tr in
  let first = First, fixed1 and second = Second, fixed2 in
  let either_fixed = match fixed1, fixed2 with
    | None, None -> false
    | _ -> true in
  if f1 == f2 then () else
  match row_field_repr f1, row_field_repr f2 with
    Rpresent(Some t1), Rpresent(Some t2) -> unify uenv t1 t2
  | Rpresent None, Rpresent None -> ()
  | Reither(c1, tl1, m1), Reither(c2, tl2, m2) ->
      if eq_row_field_ext f1 f2 then () else
      let no_arg = c1 || c2 and matched = m1 || m2 in
      if either_fixed && not no_arg
      && List.length tl1 = List.length tl2 then begin
        (* PR#7496 *)
        let f = rf_either [] ~no_arg ~matched in
        link_row_field_ext ~inside:f1 f; link_row_field_ext ~inside:f2 f;
        List.iter2 (unify uenv) tl1 tl2
      end
      else let redo =
        (m1 || m2 || either_fixed ||
         !rigid_variants && (List.length tl1 = 1 || List.length tl2 = 1)) &&
        begin match tl1 @ tl2 with [] -> false
        | t1 :: tl ->
            if no_arg then raise_unexplained_for Unify;
            Types.changed_row_field_exts [f1;f2] (fun () ->
                List.iter (unify uenv t1) tl
              )
        end in
      if redo then unify_row_field uenv fixed1 fixed2 rm1 rm2 l f1 f2 else
      let remq tl =
        List.filter (fun ty -> not (List.exists (eq_type ty) tl)) in
      let tl1' = remq tl2 tl1 and tl2' = remq tl1 tl2 in
      (* PR#6744 *)
      let env = get_env uenv in
      let (tlu1,tl1') = List.partition (has_free_univars env) tl1'
      and (tlu2,tl2') = List.partition (has_free_univars env) tl2' in
      begin match tlu1, tlu2 with
        [], [] -> ()
      | (tu1::tlu1), _ :: _ ->
          (* Attempt to merge all the types containing univars *)
          List.iter (unify uenv tu1) (tlu1@tlu2)
      | (tu::_, []) | ([], tu::_) ->
          occur_univar_for Unify env tu
      end;
      (* Is this handling of levels really principal? *)
      let update_levels rm =
        let env = get_env uenv in
        List.iter
          (fun ty ->
            update_level_for Unify env (get_level rm) ty;
            update_scope_for Unify (get_scope rm) ty)
      in
      update_levels rm2 tl1';
      update_levels rm1 tl2';
      let f1' = rf_either tl2' ~no_arg ~matched in
      let f2' = rf_either tl1' ~use_ext_of:f1' ~no_arg ~matched in
      link_row_field_ext ~inside:f1 f1'; link_row_field_ext ~inside:f2 f2';
  | Reither(_, _, false), Rabsent ->
      if_not_fixed first (fun () -> link_row_field_ext ~inside:f1 f2)
  | Rabsent, Reither(_, _, false) ->
      if_not_fixed second (fun () -> link_row_field_ext ~inside:f2 f1)
  | Rabsent, Rabsent -> ()
  | Reither(false, tl, _), Rpresent(Some t2) ->
      if_not_fixed first (fun () ->
          let s = snapshot () in
          link_row_field_ext ~inside:f1 f2;
          update_level_for Unify (get_env uenv) (get_level rm1) t2;
          update_scope_for Unify (get_scope rm1) t2;
          (try List.iter (fun t1 -> unify uenv t1 t2) tl
           with exn -> undo_first_change_after s; raise exn)
        )
  | Rpresent(Some t1), Reither(false, tl, _) ->
      if_not_fixed second (fun () ->
          let s = snapshot () in
          link_row_field_ext ~inside:f2 f1;
          update_level_for Unify (get_env uenv) (get_level rm2) t1;
          update_scope_for Unify (get_scope rm2) t1;
          (try List.iter (unify uenv t1) tl
           with exn -> undo_first_change_after s; raise exn)
        )
  | Reither(true, [], _), Rpresent None ->
      if_not_fixed first (fun () -> link_row_field_ext ~inside:f1 f2)
  | Rpresent None, Reither(true, [], _) ->
      if_not_fixed second (fun () -> link_row_field_ext ~inside:f2 f1)
  | Rabsent, (Rpresent _ | Reither(_,_,true)) ->
      raise_trace_for Unify [Variant(No_tags(First, [l,f1]))]
  | (Rpresent _ | Reither (_,_,true)), Rabsent ->
      raise_trace_for Unify [Variant(No_tags(Second, [l,f2]))]
  | (Rpresent (Some _) | Reither(false,_,_)),
    (Rpresent None | Reither(true,_,_))
  | (Rpresent None | Reither(true,_,_)),
    (Rpresent (Some _) | Reither(false,_,_)) ->
      (* constructor arity mismatch: 0 <> 1 *)
      raise_unexplained_for Unify
  | Reither(true, _ :: _, _ ), Rpresent _
  | Rpresent _ , Reither(true, _ :: _, _ ) ->
      (* inconsistent conjunction on a non-absent field *)
      raise_unexplained_for Unify

let _ = unify' := unify

let unify uenv ty1 ty2 =
  let snap = Btype.snapshot () in
  try
    unify uenv ty1 ty2
  with
    Unify_trace trace ->
      undo_compress snap;
      raise (Unify (expand_to_unification_error (get_env uenv) trace))

let unify_gadt (penv : Pattern_env.t) ~pat:ty1 ~expected:ty2 =
  let equated_types = TypePairs.create 0 in
  let do_unify_gadt () =
    let uenv = Pattern
        { penv;
          equated_types;
          assume_injective = true;
          unify_eq_set = TypePairs.create 11;
          pattern_stage = Env.stage penv.env; }
    in
    unify uenv ty1 ty2;
    equated_types
  in
  let no_leak = penv.in_counterexample || closed_type_expr ty2 in
  if no_leak then with_univar_pairs [] do_unify_gadt else
  let snap = Btype.snapshot () in
  try
    (* If there are free variables, first try normal unification *)
    let uenv = Expression {env = penv.env; in_subst = false} in
    with_univar_pairs [] (fun () -> unify uenv ty1 ty2);
    equated_types
  with Unify _ ->
    (* If it fails, retry in pattern mode *)
    Btype.backtrack snap;
    with_univar_pairs [] do_unify_gadt

let unify_var uenv t1 t2 =
  if eq_type t1 t2 then () else
  match get_desc t1, get_desc t2 with
    Tvar _, Tconstr _ when deep_occur t1 t2 ->
      unify uenv t1 t2
  | Tvar { jkind }, _ ->
      let env = get_env uenv in
      let reset_tracing = check_trace_gadt_instances env in
      begin try
        occur_for Unify uenv t1 t2;
        update_level_for Unify env (get_level t1) t2;
        update_scope_for Unify (get_scope t1) t2;
        unification_jkind_check uenv t2 (Jkind.disallow_left jkind);
        link_type t1 t2;
        reset_trace_gadt_instances reset_tracing;
      with
      | Unify_trace trace ->
        reset_trace_gadt_instances reset_tracing;
        raise (Unify (expand_to_unification_error
                        env
                        (Diff { got = t1; expected = t2 } :: trace)))
      | exn ->
        (* Exception safety: only runs if something other than a
           unification failure escapes from the body, which no known input
           does (environment lookups of missing types are handled inside) *)
        (reset_trace_gadt_instances reset_tracing;
         raise exn) [@untested]
      end
  | _ ->
      unify uenv t1 t2

let _ = unify_var' := unify_var

(* the final versions of unification functions *)
let unify_var env ty1 ty2 =
  unify_var (Expression {env; in_subst = false}) ty1 ty2

let unify_pairs env ty1 ty2 pairs =
  with_univar_pairs pairs (fun () ->
    unify (Expression {env; in_subst = false}) ty1 ty2)

let unify env ty1 ty2 =
  unify_pairs env ty1 ty2 []

let unify_delaying_jkind_checks env ty1 ty2 =
  delay_jkind_checks_in (fun () ->
    unify_pairs env ty1 ty2 [])

(* Lower the level of a type to the current level *)
let enforce_current_level env ty =
  unify_var env (newvar (Jkind.Builtin.any ~why:Dummy_jkind)) ty


(**** Special cases of unification ****)

let expand_head_trace env t =
  wrap_trace_gadt_instances env (expand_head_unif env) t

(*
   Unify [t] and [l:'a -> 'b]. Return ['a] and ['b].
   In [-nolabels] mode, label mismatch is accepted when
   (1) the requested label is ""
   (2) the original label is not optional
*)

type filter_arrow_failure =
  | Unification_error of unification_error
  | Label_mismatch of
      { got           : arg_label
      ; expected      : arg_label
      ; expected_type : type_expr
      }
  | Not_a_function
  | Jkind_error of type_expr * Jkind.Violation.t

exception Filter_arrow_failed of filter_arrow_failure

type filtered_arrow =
  { ty_arg : type_expr;
    arg_mode : Mode.With_locality.lr;
    ty_ret : type_expr;
    ret_mode : Mode.With_locality.lr
  }

let filter_arrow env t l ~force_tpoly =
  let function_type level =
    let k_arg = Jkind.Builtin.any ~why:Inside_of_Tarrow in
    let k_res = Jkind.Builtin.any ~why:Inside_of_Tarrow in
    let ty_arg =
      if not force_tpoly then begin
        assert (not (is_optional l));
        newvar2 level k_arg
      end else begin
        let t1 =
          if is_optional l then
            newty2 ~level
              (Tconstr(Predef.path_option,
                       [newvar2 level Predef.optional_argument_jkind],
                       ref Mnil))
          else if is_position l then
            newty2 ~level (Tconstr (Predef.path_lexing_position, [], ref Mnil))
          else
            newvar2 level k_arg
        in
        newty2 ~level (Tpoly(t1, []))
      end
    in
    let ty_ret = newvar2 level k_res in
    let arg_mode = With_locality.newvar level in
    let ret_mode = With_locality.newvar level in
    let t' =
      newty2 ~level (Tarrow ((l, arg_mode, ret_mode), ty_arg, ty_ret, commu_ok))
    in
    t', { ty_arg; arg_mode; ty_ret; ret_mode }
  in
  let t =
    try expand_head_trace env t
    with Unify_trace trace ->
      let t', _ = function_type (get_level t) in
      raise (Filter_arrow_failed
               (Unification_error
                  (expand_to_unification_error
                     env
                     (Diff { got = t'; expected = t } :: trace))))
  in
  match get_desc t with
    Tvar { jkind } ->
      let t', arrow_desc = function_type (get_level t) in
      begin match constrain_type_jkind env t' (Jkind.disallow_left jkind) with
      | Ok _ -> ()
      | Error err ->
        raise (Filter_arrow_failed
                 (Unification_error
                    (expand_to_unification_error
                       env
                       [Bad_jkind (t',err)])))
      end;
      link_type t t';
      arrow_desc
  | Tarrow((l', arg_mode, ret_mode), ty_arg, ty_ret, _) ->
      if l = l' || !Clflags.classic && l = Nolabel &&
        equivalent_with_nolabels l l'
      then
        { ty_arg; arg_mode; ty_ret; ret_mode }
      else raise (Filter_arrow_failed
                    (Label_mismatch
                       { got = l; expected = l'; expected_type = t }))
  | _ ->
      raise (Filter_arrow_failed Not_a_function)

exception Filter_mono_failed

let filter_mono ty =
  match get_desc ty with
  | Tpoly(ty, []) -> ty
  | Tpoly _ -> raise Filter_mono_failed
  | _ -> assert false (* callers pass a [Tpoly] *)

exception Filter_arrow_mono_failed

let filter_arrow_mono env t l =
  match filter_arrow env t l ~force_tpoly:true with
  | exception Filter_arrow_failed _ -> raise Filter_arrow_mono_failed
  | {ty_arg; _} as farr ->
      match filter_mono ty_arg with
      | exception Filter_mono_failed -> raise Filter_arrow_mono_failed
      | ty_arg -> { farr with ty_arg }

type filter_method_failure =
  | Unification_error of unification_error
  | Not_a_method
  | Not_an_object of type_expr
  | Not_a_value of Jkind.Violation.t

exception Filter_method_failed of filter_method_failure

(* Used by [filter_method]. *)
let rec filter_method_field env name ty =
  let method_type ~level =
      let ty1 = newvar2 level (Jkind.Builtin.value ~why:Object_field) in
      let ty2 = newvar2 level (Jkind.Builtin.value ~why:Row_variable) in
      let ty' = newty2 ~level (Tfield (name, field_public, ty1, ty2)) in
      ty', ty1
  in
  let ty =
    try expand_head_trace env ty
    with Unify_trace trace ->
      let level = get_level ty in
      let ty', _ = method_type ~level in
      raise (Filter_method_failed
               (Unification_error
                  (expand_to_unification_error
                     env
                     (Diff { got = ty; expected = ty' } :: trace))))
  in
  match get_desc ty with
  | Tvar _ ->
      let level = get_level ty in
      let ty', ty1 = method_type ~level in
      link_type ty ty';
      ty1
  | Tfield(n, kind, ty1, ty2) ->
      if n = name then begin
        unify_kind kind field_public;
        ty1
      end else
        filter_method_field env name ty2
  | _ ->
      raise (Filter_method_failed Not_a_method)

(* Unify [ty] and [< name : 'a; .. >]. Return ['a]. *)
let filter_method env name ty =
  let object_type ~level ~scope =
      let ty1 = newvar2 level (Jkind.Builtin.value ~why:Row_variable) in
      let ty' = newty3 ~level ~scope (Tobject (ty1, ref None)) in
      let ty_meth = filter_method_field env name ty1 in
      (ty', ty_meth)
  in
  let ty =
    try expand_head_trace env ty
    with Unify_trace trace ->
      let level = get_level ty in
      let scope = get_scope ty in
      let ty', _ = object_type ~level ~scope in
      raise (Filter_method_failed
               (Unification_error
                  (expand_to_unification_error
                     env
                     (Diff { got = ty; expected = ty' } :: trace))))
  in
  match get_desc ty with
  | Tvar _ ->
      let level = get_level ty in
      let scope = get_scope ty in
      let ty', ty_meth = object_type ~level ~scope in
      begin match
        constrain_type_jkind env ty (Jkind.Builtin.value ~why:Object)
      with
      | Ok _ -> ()
      | Error err -> raise (Filter_method_failed (Not_a_value err))
      end;
      link_type ty ty';
      ty_meth
  | Tobject(f, _) ->
      filter_method_field env name f
  | _ ->
      raise (Filter_method_failed (Not_an_object ty))

exception Filter_method_row_failed

let rec filter_method_row env name priv ty =
  let ty = expand_head env ty in
  match get_desc ty with
  | Tvar _ ->
      let level = get_level ty in
      let field = newvar2 level (Jkind.Builtin.value ~why:Object_field) in
      let row = newvar2 level (Jkind.Builtin.value ~why:Row_variable) in
      let kind, priv =
        match priv with
        | Private ->
            let kind = field_private () in
            kind, Mprivate kind
        | Public ->
            field_public, Mpublic
      in
      let ty' = newty2 ~level (Tfield (name, kind, field, row)) in
      link_type ty ty';
      priv, field, row
  | Tfield(n, kind, ty1, ty2) ->
      if n = name then begin
        let priv =
          match priv with
          | Public ->
              unify_kind kind field_public;
              Mpublic
          | Private -> Mprivate kind
        in
        priv, ty1, ty2
      end else begin
        let level = get_level ty in
        let priv, field, row = filter_method_row env name priv ty2 in
        let row = newty2 ~level (Tfield (n, kind, ty1, row)) in
        priv, field, row
      end
  | Tnil ->
      if name = Btype.dummy_method then
        (* Unreachable: [add_dummy_method] is applied to the rows of class
           signatures, which are never closed: only immediate objects are,
           and they have no dummy method. *)
        (raise Filter_method_row_failed [@untested])
      else begin
        match priv with
        | Public -> raise Filter_method_row_failed
        | Private ->
          let level = get_level ty in
          let kind = field_absent in
          Mprivate kind, newvar2 level (Jkind.Builtin.value ~why:Object_field), ty
      end
  | _ ->
      raise Filter_method_row_failed

(* Operations on class signatures *)

let new_class_signature () =
  let row = newvar (Jkind.Builtin.value ~why:Row_variable) in
  let self = newobj row in
  { csig_self = self;
    csig_self_row = row;
    csig_vars = Vars.empty;
    csig_meths = Meths.empty; }

let add_dummy_method env ~scope sign =
  let _, ty, row =
    filter_method_row env dummy_method Private sign.csig_self_row
  in
  unify env ty (new_scoped_ty scope (Ttuple []));
  sign.csig_self_row <- row

type add_method_failure =
  | Unexpected_method
  | Type_mismatch of Errortrace.unification_error

exception Add_method_failed of add_method_failure

let add_method env label priv virt ty sign =
  let meths = sign.csig_meths in
  let priv, virt =
    match Meths.find label meths with
    | (priv', virt', ty') -> begin
        let priv =
          match priv' with
          | Mpublic -> Mpublic
          | Mprivate k ->
            match priv with
            | Public ->
                begin match field_kind_repr k with
                | Fpublic -> ()
                | Fprivate -> link_kind ~inside:k field_public
                | Fabsent -> assert false
                end;
                Mpublic
            | Private -> priv'
        in
        let virt =
          match virt' with
          | Concrete -> Concrete
          | Virtual -> virt
        in
        match unify env ty ty' with
        | () -> priv, virt
        | exception Unify trace ->
            raise (Add_method_failed (Type_mismatch trace))
      end
    | exception Not_found -> begin
        let priv, ty', row =
          match filter_method_row env label priv sign.csig_self_row with
          | priv, ty', row ->
              priv, ty', row
          | exception Filter_method_row_failed ->
              raise (Add_method_failed Unexpected_method)
        in
        match unify env ty ty' with
        | () ->
            sign.csig_self_row <- row;
            priv, virt
        | exception Unify trace ->
            raise (Add_method_failed (Type_mismatch trace))
      end
  in
  let meths = Meths.add label (priv, virt, ty) meths in
  sign.csig_meths <- meths

type add_instance_variable_failure =
  | Mutability_mismatch of mutable_flag
  | Type_mismatch of Errortrace.unification_error

exception Add_instance_variable_failed of add_instance_variable_failure

let check_mutability (mut : mutable_flag) (mut' : mutable_flag) =
  match mut, mut' with
  | Mutable, Mutable -> ()
  | Immutable, Immutable -> ()
  | Mutable, Immutable | Immutable, Mutable ->
      raise (Add_instance_variable_failed (Mutability_mismatch mut))

let add_instance_variable ~strict env label mut virt ty sign =
  let vars = sign.csig_vars in
  let virt =
    match Vars.find label vars with
    | (mut', virt', ty') ->
        let virt =
          match virt' with
          | Concrete -> Concrete
          | Virtual -> virt
        in
        if strict then begin
          check_mutability mut mut';
          match unify env ty ty' with
          | () -> ()
          | exception Unify trace ->
              raise (Add_instance_variable_failed (Type_mismatch trace))
        end;
        virt
    | exception Not_found -> virt
  in
  let vars = Vars.add label (mut, virt, ty) vars in
  sign.csig_vars <- vars

type inherit_class_signature_failure =
  | Self_type_mismatch of Errortrace.unification_error
  | Method of label * add_method_failure
  | Instance_variable of label * add_instance_variable_failure

exception Inherit_class_signature_failed of inherit_class_signature_failure

let unify_self_types env sign1 sign2 =
  let self_type1 = sign1.csig_self in
  let self_type2 = sign2.csig_self in
  match unify env self_type1 self_type2 with
  | () -> ()
  | exception Unify err -> begin
      match err.trace with
      | Errortrace.Diff _ :: Errortrace.Incompatible_fields {name; _} :: rem ->
          let err = Errortrace.unification_error ~trace:rem in
          let failure = Method (name, Type_mismatch err) in
          raise (Inherit_class_signature_failed failure)
      | _ ->
          raise (Inherit_class_signature_failed (Self_type_mismatch err))
    end

(* Unify components of sign2 into sign1 *)
let inherit_class_signature ~strict env sign1 sign2 =
  unify_self_types env sign1 sign2;
  Meths.iter
    (fun label (priv, virt, ty) ->
       let priv =
         match priv with
         | Mpublic -> Public
         | Mprivate kind ->
             assert (field_kind_repr kind = Fabsent);
             Private
       in
       match add_method env label priv virt ty sign1 with
       | () -> ()
       | exception Add_method_failed failure ->
           let failure = Method(label, failure) in
           raise (Inherit_class_signature_failed failure))
    sign2.csig_meths;
  Vars.iter
    (fun label (mut, virt, ty) ->
       match add_instance_variable ~strict env label mut virt ty sign1 with
       | () -> ()
       | exception Add_instance_variable_failed failure ->
           let failure = Instance_variable(label, failure) in
           raise (Inherit_class_signature_failed failure))
    sign2.csig_vars

let update_class_signature env sign =
  let self = expand_head env sign.Types.csig_self in
  let fields, row = flatten_fields (object_fields self) in
  let meths, implicitly_public, implicitly_declared =
    List.fold_left
      (fun (meths, implicitly_public, implicitly_declared) (lab, k, ty) ->
         if lab = dummy_method then
           meths, implicitly_public, implicitly_declared
         else begin
           match Meths.find lab meths with
           | priv, virt, ty' ->
               let meths, implicitly_public =
                 match priv, field_kind_repr k with
                 | Mpublic, _ -> meths, implicitly_public
                 | Mprivate _, Fpublic ->
                     let meths = Meths.add lab (Mpublic, virt, ty') meths in
                     let implicitly_public = lab :: implicitly_public in
                     meths, implicitly_public
                 | Mprivate _, _ -> meths, implicitly_public
               in
               meths, implicitly_public, implicitly_declared
           | exception Not_found ->
               let meths, implicitly_declared =
                 match field_kind_repr k with
                 | Fpublic ->
                     let meths = Meths.add lab (Mpublic, Virtual, ty) meths in
                     let implicitly_declared = lab :: implicitly_declared in
                     meths, implicitly_declared
                 | Fprivate ->
                     let meths =
                       Meths.add lab (Mprivate k, Virtual, ty) meths
                     in
                     let implicitly_declared = lab :: implicitly_declared in
                     meths, implicitly_declared
                 | Fabsent ->
                     (* Unreachable: [flatten_fields] reads the fields with
                        [get_desc], and [Types.repr] skips the fields whose
                        kind is absent *)
                     (meths, implicitly_declared) [@untested]
               in
               meths, implicitly_public, implicitly_declared
         end)
      (sign.csig_meths, [], []) fields
  in
  sign.csig_meths <- meths;
  sign.csig_self_row <- row;
  implicitly_public, implicitly_declared

let hide_private_methods env sign =
  let self = expand_head env sign.Types.csig_self in
  let fields, _ = flatten_fields (object_fields self) in
  List.iter
    (fun (_, k, _) ->
       match field_kind_repr k with
       | Fprivate -> link_kind ~inside:k field_absent
       | _    -> ())
    fields

let close_class_signature env sign =
  let rec close env ty =
    let ty = expand_head env ty in
    match get_desc ty with
    | Tvar _ ->
        let level = get_level ty in
        link_type ty (newty2 ~level Tnil); true
    | Tfield(lab, _, _, _) when lab = dummy_method ->
        false
    | Tfield(_, _, _, ty') -> close env ty'
    | Tnil -> true
    | _ -> assert false
  in
  let self = expand_head env sign.csig_self in
  close env (object_fields self)

let generalize_class_signature_spine sign =
  (* Generalize the spine of methods *)
  sign.csig_meths <-
    Meths.map (fun (priv, virt, ty) -> priv, virt, copy_spine ty)
      sign.csig_meths

                        (***********************************)
                        (*  Matching between type schemes  *)
                        (***********************************)

(*
   Update the level of [ty]. First check that the levels of generic
   variables from the subject are not lowered.
*)
let moregen_occur env level ty =
  with_type_mark begin fun mark ->
    let rec occur ty =
      let lv = get_level ty in
      if lv <= level then () else
      if is_Tvar ty && lv >= subject_level then raise Occur else
      if try_mark_node mark ty then iter_type_expr occur (Fun.const ()) ty
    in
    try
      occur ty
    with Occur ->
      raise_unexplained_for Moregen
  end;
  (* also check for free univars *)
  occur_univar_for Moregen env ty;
  update_level_for Moregen env level ty

let moregen_check_type_jkind_exn env subj pat jkind =
  let failed_because_of_rigid_instatiation = function
    | Jkind.Sub_failure_reason.Layout_disagreement (Level Rigid) -> true
    | _ -> false
  in
  match check_type_jkind env subj jkind with
  | Ok () -> ()
  (* We improve the error message for rigid variables, which occur in [subj].
     The check may fail if they are equated against something non-generic,
     like a weak variable or a concrete layout. *)
  | Error { violation = Not_a_subjkind (_, _, reasons) }
    when List.exists failed_because_of_rigid_instatiation reasons ->
    raise_for Moregen (Weaken_sort { pat; subj } )
  | Error err -> raise_for Moregen (Bad_jkind (subj, err))

type moregen_pairs =
  { invariant_pairs : TypePairs.t;
    covariant_pairs : TypePairs.t;
    contravariant_pairs : TypePairs.t;
    bivariant_pairs : TypePairs.t; }

let fresh_moregen_pairs () =
  { invariant_pairs = TypePairs.create 13;
    covariant_pairs = TypePairs.create 13;
    contravariant_pairs = TypePairs.create 13;
    bivariant_pairs = TypePairs.create 13; }

type moregen_variance =
  | Invariant
  | Covariant
  | Contravariant
  | Bivariant

let neg_variance = function
  | Invariant -> Invariant
  | Covariant -> Contravariant
  | Contravariant -> Covariant
  | Bivariant -> Bivariant

let compose_variance variance v =
  match variance with
  (* Only called on [Covariant] and [Contravariant]. *)
  | Invariant -> Invariant [@untested]
  | Bivariant -> Bivariant [@untested]
  | Covariant | Contravariant ->
    match Variance.get_upper v with
    | true, true -> Invariant
    | false, false -> Bivariant
    | false, true -> neg_variance variance
    | true, false -> variance

let relevant_pairs pairs v =
  match v with
  | Invariant -> pairs.invariant_pairs
  | Covariant -> pairs.covariant_pairs
  | Contravariant -> pairs.contravariant_pairs
  | Bivariant -> pairs.bivariant_pairs

let zap_modalities_to_floor_if_modes_enabled_at level =
  if Language_extension.(is_at_least Mode level)
    then Mode.Modality.zap_to_floor
    else Mode.Modality.zap_to_id


(** The mode crossing of the memory block of a structure. *)
let mode_crossing_structure_memaddr =
  Mode.Crossing.create
    ~uniqueness:false
    ~contention:true
    ~visibility:true
    ~regionality:false
    ~linearity:true
    ~portability:true
    ~forkable:true
    ~yielding:true
    ~statefulness:true
    ~staticity:false

(** The mode crossing of a functor. *)
let mode_crossing_functor =
  Mode.Crossing.create
    ~uniqueness:true
    ~contention:true
    ~visibility:true
    ~regionality:false
    ~linearity:false
    ~portability:false
    ~forkable:false
    ~yielding:false
    ~statefulness:false
    ~staticity:false

(** The mode crossing of any module. *)
let mode_crossing_module = Mode.Crossing.max

let zap_modalities_to_floor_if_at_least level =
  if Language_extension.(is_at_least Mode level)
    then Mode.Modality.zap_to_floor
    else Mode.Modality.zap_to_id

let crossing_of_jkind env jkind =
  let context = mk_jkind_context_check_principal env in
  Ikind.crossing_of_jkind ~context env jkind

let crossing_of_ty env ?modalities ty =
  let principal = is_principal ty in
  let crossing =
    if not principal
    then Crossing.max
    else
      let jkind_crossing () =
        let jkind = type_jkind_purely env ty in
        crossing_of_jkind env jkind
      in
      if !Clflags.ikinds
      then (
        let ikind_crossing = Ikind.crossing_of_type env ty in
        if debug_ikind_crossing_mismatch then begin[@untested]
          (* Debugging output only, with OXCAML_IKIND_CROSSING_MISMATCH set *)
          let old_jkind_crossing = jkind_crossing () in
          if not (Crossing.equal ikind_crossing old_jkind_crossing)
          then
            Format.eprintf
              "@[<v>[ikind-crossing-mismatch]@ \
               type=%a@ \
               ikind=%a@ \
               jkind=%a@]@."
              !Btype.print_raw ty
              (Format_doc.compat Crossing.print) ikind_crossing
              (Format_doc.compat Crossing.print) old_jkind_crossing
        end;
        ikind_crossing)
      else
        jkind_crossing ()
  in
  match modalities with
  | None -> crossing
  | Some m -> Crossing.modality m crossing

let cross_left env ?modalities ty mode =
  let crossing = crossing_of_ty env ?modalities ty in
  mode |> With_regionality.disallow_right |> Crossing.apply_left crossing

let cross_right env ?modalities ty mode =
  let crossing = crossing_of_ty env ?modalities ty in
  mode |> With_regionality.disallow_left |> Crossing.apply_right crossing

let cross_left_with_locality env ?modalities ty mode =
  let crossing = crossing_of_ty env ?modalities ty in
  mode
  |> With_locality.disallow_right
  |> Crossing.apply_left_with_locality crossing

let cross_right_with_locality env ?modalities ty mode =
  let crossing = crossing_of_ty env ?modalities ty in
  mode
  |> With_locality.disallow_left
  |> Crossing.apply_right_with_locality crossing

(* The locality axis of the return mode of an arrow cannot cross modes,
   because a local-returning function might allocate in the caller's region,
   and this info must be preserved. The [_ret] variants below cross modes on
   all axes except locality and are to be used on return modes. *)

let cross_left_with_locality_ret env ?modalities ty mode =
  let mode' = cross_left_with_locality env ?modalities ty mode in
  With_locality.join
    [mode';
     With_locality.min_with_comonadic
       Areality
       (With_locality.proj_comonadic Areality mode)]

let cross_right_with_locality_ret env ?modalities ty mode =
  let mode' = cross_right_with_locality env ?modalities ty mode in
  With_locality.meet
    [mode';
     With_locality.max_with_comonadic
       Areality
       (With_locality.proj_comonadic Areality mode)]

let submode_with_cross env ~is_ret ty l r =
  let r' =
    if is_ret then cross_right_with_locality_ret env ty r
    else cross_right_with_locality env ty r
  in
  With_locality.submode l r'

let moregen_mode_with_locality env ~is_ret ty v a1 a2 =
  let tighten () =
    match v with
    | Covariant ->
      With_locality.Guts.zap_towards_floor_of a1 ~towards:a2 |> ignore
    | Contravariant ->
      With_locality.Guts.zap_towards_ceil_of a1 ~towards:a2 |> ignore
    | Invariant | Bivariant -> ()
  in
  match
    match v with
    | Invariant ->
        Result.bind (submode_with_cross env ~is_ret ty a1 a2)
          (fun _ -> submode_with_cross env ~is_ret ty a2 a1)
    | Covariant -> submode_with_cross env ~is_ret ty a1 a2
    | Contravariant -> submode_with_cross env ~is_ret ty a2 a1
    | Bivariant -> Ok ()
  with
  | Ok () -> ()
  | Error e ->
    tighten ();
    let pos : Errortrace.arrow_position =
      if is_ret then Return else Argument
    in
    raise_for Moregen (Mode_mismatch (pos, e))

exception Complicated_moregen

let rec expand_path_fast env p =
  match Env.find_type_expansion p env with
  | exception Not_found -> Env.normalize_type_path None env p, None
  | (params, body, _scope) ->
    match get_desc body with
    | Tconstr (p', args, _)
        when args == params || List.equal eq_type args params ->
      expand_path_fast env p'
    | _ -> Env.normalize_type_path None env p, Some (params, body)

let expand_paths_fast env p1 p2 =
  if Path.scope p1 >= Path.scope p2 then begin
    let p1, exp1 = expand_path_fast env p1 in
    if Path.same p1 p2 then p1, exp1, p2, None
    else
      let p2, exp2 = expand_path_fast env p2 in
      p1, exp1, p2, exp2
  end else begin
    let p2, exp2 = expand_path_fast env p2 in
    if Path.same p1 p2 then p1, None, p2, exp2
    else
      let p1, exp1 = expand_path_fast env p1 in
      p1, exp1, p2, exp2
  end

let moregen_mode_fast v m1 m2 =
  let ok =
    match v with
    | Invariant -> With_locality.Guts.(sub_loose m1 m2 && sub_loose m2 m1)
    | Covariant -> With_locality.Guts.sub_loose m1 m2
    | Contravariant -> With_locality.Guts.sub_loose m2 m1
    | Bivariant -> true [@untested]
      (* Unreachable: the fast path starts covariant and negation never gives
         Bivariant *)
  in
  if not ok then raise_notrace Complicated_moregen

let mgen_fast_tuple_jkind : jkind_l = Jkind.for_non_float ~why:Tuple

let mgen_fast_package_jkind : jkind_l =
  Jkind.for_non_float ~why:First_class_module

(* An upper bound on the jkind of [ty], for the shapes of [ty] where computing
   one is cheap and needs no mutation; raises [Complicated_moregen] otherwise.
*)
let mgen_fast_estimate_jkind ty =
  match get_desc ty with
  | Tvar { jkind } -> Jkind.disallow_right jkind
  | Tarrow _ -> Jkind.for_arrow
  | Tobject _ -> Jkind.for_object
  (* These have with-bounds, so for simplicity we use an upper bound *)
  | Ttuple _ -> mgen_fast_tuple_jkind
  | Tpackage _ -> mgen_fast_package_jkind
  (* FIXME: maybe a better [Tconstr] check could be done? *)
  | _ -> raise_notrace Complicated_moregen

let rec mgen_fast env subst scope maxnodes variance t1 t2 =
  decr maxnodes;
  if !maxnodes = 0 then raise_notrace Complicated_moregen;
  if eq_type t1 t2 then () else
  match get_desc t1, get_desc t2 with
  | Tsubst (ty, _), _ when eq_type ty t2 -> ()
  | Tvar { jkind }, _ when get_level t1 = generic_level ->
    (* Properly computing the jkind of [t2] is expensive, so we avoid it.
       Instead, we compare against an upper bound that is cheap to compute
       based on [t2]'s shape; if that is not obviously a subjkind, bail. *)
    if not (Jkind.is_obviously_max jkind
            || Jkind.is_obviously_sub (mgen_fast_estimate_jkind t2) jkind)
    then raise_notrace Complicated_moregen;
    For_copy.redirect_desc scope t1 (Tsubst (t2, None))
  | Tarrow ((l1,a1,r1), t1, u1, _), Tarrow ((l2,a2,r2), t2, u2, _)
       when l1 = l2 ->
    moregen_mode_fast (neg_variance variance) a1 a2;
    moregen_mode_fast variance r1 r2;
    mgen_fast env subst scope maxnodes (neg_variance variance) t1 t2;
    mgen_fast env subst scope maxnodes variance u1 u2
  | Ttuple tl1, Ttuple tl2 ->
    mgen_fast_labeled env subst scope maxnodes variance tl1 tl2
  | Tunboxed_tuple tl1, Tunboxed_tuple tl2 ->
    mgen_fast_labeled env subst scope maxnodes variance tl1 tl2
  | Tconstr (p1, tl1, _), Tconstr (p2, tl2, _) ->
    let p2 =
      try Subst.type_path subst p2
      with Subst.Not_path -> raise_notrace Complicated_moregen [@untested]
        (* Not reached: needs a type function in the substitution of an
           inclusion check *)
    in
    if Path.same p1 p2 then mgen_fast_list env subst scope maxnodes tl1 tl2
    else begin
      let p1, exp1, p2, exp2 = expand_paths_fast env p1 p2 in
      if Path.same p1 p2 then mgen_fast_list env subst scope maxnodes tl1 tl2
      else
        match tl1, exp1, tl2, exp2 with
        | [], Some ([], exp1), [], Some ([], exp2) ->
          mgen_fast env Subst.identity scope maxnodes variance exp1 exp2
        | [], Some ([], exp1), _, _ ->
          mgen_fast env subst scope maxnodes variance exp1 t2
        | _, _, [], Some ([], exp2) ->
          mgen_fast env Subst.identity scope maxnodes variance t1 exp2
        | _, _, _, _ -> raise_notrace Complicated_moregen
    end
  | Tpoly (t1, []), Tpoly(t2, []) ->
    mgen_fast env subst scope maxnodes variance t1 t2
  (* FIXME: handling of [Tvariant]? Annoying but does come up... *)
  | _, _ ->
    raise_notrace Complicated_moregen

and mgen_fast_list env subst scope maxnodes tl1 tl2 =
  match tl1, tl2 with
  | [], [] -> ()
  | t1 :: tl1, t2 :: tl2 ->
    mgen_fast env subst scope maxnodes Invariant t1 t2;
    mgen_fast_list env subst scope maxnodes tl1 tl2
  | _, _ -> raise_notrace Complicated_moregen [@untested]
    (* Not reached: needs applications to different numbers of arguments *)

and mgen_fast_labeled env subst scope maxnodes variance tl1 tl2 =
  match tl1, tl2 with
  | [], [] -> ()
  | (l1, t1) :: tl1, (l2, t2) :: tl2 ->
    (* This is an actual failure, but we raise [Complicated_moregen] so that
       the slow path can give a nicer error. *)
    if not (Option.equal String.equal l1 l2) then
      raise_notrace Complicated_moregen;
    mgen_fast env subst scope maxnodes variance t1 t2;
    mgen_fast_labeled env subst scope maxnodes variance tl1 tl2
  | _, _ -> raise_notrace Complicated_moregen [@untested]
    (* Not reached: needs tuples of different lengths *)

let moregeneral_fast env patt subst subj =
  For_copy.with_scope (fun scope ->
    let snap = snapshot () in
    (* Fixed upper limit of the number of nodes,
       so that we don't diverge on equirecursive types *)
    let maxnodes = ref 200 in
    match mgen_fast env subst scope maxnodes Covariant patt subj with
    | () -> true
    | exception (Complicated_moregen | Moregen_trace _) ->
      backtrack snap; false)

let may_instantiate inst_nongen t1 =
  let level = get_level t1 in
  if inst_nongen then level <> subject_level
                 else level =  generic_level

let rec moregen inst_nongen variance type_pairs env t1 t2 =
  if eq_type t1 t2 then () else

  try
    match (get_desc t1, get_desc t2) with
      (Tvar { jkind }, _) when may_instantiate inst_nongen t1
                            && not (deep_occur t1 t2) ->
        moregen_occur env (get_level t1) t2;
        update_scope_for Moregen (get_scope t1) t2;
        (* use [check], not [constrain], here because [constrain] would be like
        instantiating [t2], which we do not wish to do *)
        moregen_check_type_jkind_exn env t2 t1
          (Jkind.disallow_left jkind);
        link_type t1 t2
    | (Tconstr (p1, [], _), Tconstr (p2, [], _)) when Path.same p1 p2 ->
        ()
    | _ ->
        let t1' = expand_head env t1 in
        let t2' = expand_head env t2 in
        (* Expansion may have changed the representative of the types... *)
        if eq_type t1' t2' then () else
        let pairs = relevant_pairs type_pairs variance in
        if not (TypePairs.mem pairs (t1', t2')) then begin
          TypePairs.add pairs (t1', t2');
          match (get_desc t1', get_desc t2') with
            (Tvar { jkind }, _) when may_instantiate inst_nongen t1' ->
              let t2 = reduce_head ~expand_reducible_abbrevs:false env t2 in
              moregen_occur env (get_level t1') t2;
              update_scope_for Moregen (get_scope t1') t2;
              (* use [check], not [constrain], here because [constrain] would be like
              instantiating [t2], which we do not wish to do *)
              moregen_check_type_jkind_exn env t2 t1
                (Jkind.disallow_left jkind);
              link_type t1' t2
          | (Tarrow ((l1,a1,r1), t1, u1, _),
             Tarrow ((l2,a2,r2), t2, u2, _)) ->
              eq_labels Moregen ~in_pattern_mode:false l1 l2;
              moregen inst_nongen (neg_variance variance) type_pairs env t1 t2;
              moregen inst_nongen variance type_pairs env u1 u2;
              (* [t2] and [u2] is the user-written interface, which we deem as
                 more "principal" and used for mode crossing. See
                 [typing-modes/crossing.ml]. *)
              (* CR zqian: should use the meet of [t1] and [t2] for mode
              crossing. Similar for [u1] and [u2]. *)
              moregen_mode_with_locality env t2 ~is_ret:false
                (neg_variance variance) a1 a2;
              moregen_mode_with_locality env u2 ~is_ret:true variance r1 r2
          | (Ttuple labeled_tl1, Ttuple labeled_tl2) ->
              moregen_labeled_list inst_nongen variance type_pairs env
                labeled_tl1 labeled_tl2
          | (Tunboxed_tuple labeled_tl1, Tunboxed_tuple labeled_tl2) ->
              moregen_labeled_list inst_nongen variance type_pairs env
                labeled_tl1 labeled_tl2
          | (Tconstr (p1, tl1, _), Tconstr (p2, tl2, _))
                when Path.same p1 p2 -> begin
              match variance with
              | Invariant | Bivariant ->
                  moregen_list inst_nongen variance type_pairs env tl1 tl2
              | _ ->
                match Env.find_type p1 env with
                | decl ->
                    moregen_param_list inst_nongen variance type_pairs env
                      decl.type_variance tl1 tl2
                | exception Not_found ->
                    moregen_list inst_nongen Invariant type_pairs env tl1 tl2
            end
          | (Tpackage pack1, Tpackage pack2) ->
              moregen_package inst_nongen variance type_pairs env
                (get_level t1') pack1 (get_level t2') pack2
          | (Tnil,  Tconstr _ ) -> raise_for Moregen (Obj (Abstract_row Second))
          | (Tconstr _,  Tnil ) -> raise_for Moregen (Obj (Abstract_row First))
          | (Tvariant row1, Tvariant row2) ->
              moregen_row inst_nongen variance type_pairs env row1 row2
          | (Tobject (fi1, _nm1), Tobject (fi2, _nm2)) ->
              moregen_fields inst_nongen variance type_pairs env fi1 fi2
          | (Tfield _, Tfield _) ->           (* Actually unused *)
              (moregen_fields inst_nongen variance type_pairs env
                t1' t2' [@untested]) (* actually unused *)
          | (Tnil, Tnil) ->
              ()
          | (Tpoly (t1, []), Tpoly (t2, [])) ->
              moregen inst_nongen variance type_pairs env t1 t2
          | (Tpoly (t1, tl1), Tpoly (t2, tl2)) ->
              enter_poly_for Moregen env t1 tl1 t2 tl2
                (moregen inst_nongen variance type_pairs env)
          | (Trepr (t1, sort_vars1), Trepr (t2, sort_vars2)) ->
              (* For layout-polymorphic types, establish correspondence
                 between sort variables positionally, then check moregen on
                 the bodies. *)
              (try
                let pairs = List.combine sort_vars1 sort_vars2 in
                Jkind_types.Sort.enter_repr pairs (fun () ->
                    moregen inst_nongen variance type_pairs env t1 t2)
              with Invalid_argument _ -> raise_unexplained_for Moregen)
          | (Tunivar {jkind=k1}, Tunivar {jkind=k2}) ->
              unify_univar_for Moregen env t1' t2' k1 k2 !univar_pairs
          | (Tquote t1, _) ->
              moregen inst_nongen variance type_pairs
                (incr_stage env) t1 (new_splice_ty t2)
          | (Tsplice t1, _) ->
              moregen inst_nongen variance type_pairs
                (decr_stage env) t1 (new_quote_ty t2)
          | (Tquote_eval t1, Tquote_eval t2) ->
              moregen inst_nongen variance type_pairs
                (incr_stage env) t1 t2
          | (Tquote_eval t1, _) when is_persistent_ty env t2' ->
              let t2' = copy_persistent env t2' in
              moregen inst_nongen variance type_pairs
                (incr_stage env) t1 t2'
          | (Tbox t1, Tbox t2) ->
              moregen inst_nongen variance type_pairs env t1 t2
          | (Tbox t, _) when is_unboxable_ty env t2' ->
              moregen inst_nongen variance type_pairs
                env t (unbox_ty_exn env t2')
          | (_, Tbox t) when is_unboxable_ty env t1' ->
              moregen inst_nongen variance type_pairs
                env (unbox_ty_exn env t1') t
          | (_, _) ->
              raise_unexplained_for Moregen
        end
  with Moregen_trace trace ->
    raise_trace_for Moregen (Diff {got = t1; expected = t2} :: trace)


and moregen_list inst_nongen variance type_pairs env tl1 tl2 =
  if List.length tl1 <> List.length tl2 then
    (* Unreachable: see [unify_list] *)
    (raise_unexplained_for Moregen [@untested]);
  List.iter2 (moregen inst_nongen variance type_pairs env) tl1 tl2

and moregen_labeled_list inst_nongen variance type_pairs env labeled_tl1
    labeled_tl2 =
  if 0 <> List.compare_lengths labeled_tl1 labeled_tl2 then
    raise_unexplained_for Moregen;
  List.iter2
    (fun (label1, ty1) (label2, ty2) ->
      if not (Option.equal String.equal label1 label2) then
        raise_unexplained_for Moregen;
      moregen inst_nongen variance type_pairs env ty1 ty2)
    labeled_tl1 labeled_tl2

and moregen_param_list inst_nongen variance type_pairs env vl tl1 tl2 =
  match vl, tl1, tl2 with
  | [], [], [] -> ()
  | v :: vl, t1 :: tl1, t2 :: tl2 ->
    let param_variance = compose_variance variance v in
    moregen inst_nongen param_variance type_pairs env t1 t2;
    moregen_param_list inst_nongen variance type_pairs env vl tl1 tl2
  | _, _, _ ->
      (* Unreachable: a type constructor has a variance for each of its
         arguments *)
      raise_unexplained_for Moregen [@untested]

and moregen_package inst_nongen variance type_pairs env lvl1 pack1 lvl2 pack2 =
  match
    compare_package env (moregen_list inst_nongen variance type_pairs env)
      lvl1 pack1 lvl2 pack2
  with
  | Ok () -> ()
  | Error fme -> raise_for Moregen (First_class_module fme)
  | exception Not_found -> raise_unexplained_for Moregen

and moregen_fields inst_nongen variance type_pairs env ty1 ty2 =
  let (fields1, rest1) = flatten_fields ty1
  and (fields2, rest2) = flatten_fields ty2 in
  let (pairs, miss1, miss2) = associate_fields fields1 fields2 in
  begin
    match miss1 with
    | (n, _, _) :: _ -> raise_for Moregen (Obj (Missing_field (Second, n)))
    | [] -> ()
  end;
  moregen inst_nongen variance type_pairs env rest1
    (build_fields (get_level ty2) miss2 rest2);
  List.iter
    (fun (name, k1, t1, k2, t2) ->
       (* The below call should never throw [Public_method_to_private_method] *)
       moregen_kind k1 k2;
       try moregen inst_nongen variance type_pairs env t1 t2 with Moregen_trace trace ->
         raise_trace_for Moregen
           (incompatible_fields ~name ~got:t1 ~expected:t2 :: trace)
    )
    pairs

and moregen_kind k1 k2 =
  match field_kind_repr k1, field_kind_repr k2 with
    (Fprivate, (Fprivate | Fpublic)) -> link_kind ~inside:k1 k2
  | (Fpublic, Fpublic)               -> ()
  | (Fpublic, Fprivate)              ->
      (* Unreachable: only the self types of classes and objects being typed
         have private fields, and a subject (a type written in a signature or
         a class type) can't refer to them. *)
      raise Public_method_to_private_method [@untested]
  | (Fabsent, _) | (_, Fabsent)      -> assert false

and moregen_row inst_nongen variance type_pairs env row1 row2 =
  let Row {fields = row1_fields; more = rm1; closed = row1_closed} =
    row_repr row1 in
  let Row {fields = row2_fields; more = rm2; closed = row2_closed;
           fixed = row2_fixed} = row_repr row2 in
  if eq_type rm1 rm2 then () else
  let may_inst =
    is_Tvar rm1 && may_instantiate inst_nongen rm1 || get_desc rm1 = Tnil in
  let r1, r2, pairs = merge_row_fields row1_fields row2_fields in
  let r1, r2 =
    if row2_closed then
      filter_row_fields may_inst r1, filter_row_fields false r2
    else r1, r2
  in
  begin
    if r1 <> [] then raise_for Moregen (Variant (No_tags (Second, r1)))
  end;
  if row1_closed then begin
    match row2_closed, r2 with
    | false, _ -> raise_for Moregen (Variant (Openness Second))
    | _, _ :: _ -> raise_for Moregen (Variant (No_tags (First, r2)))
    | _, [] -> ()
  end;
  let md1 = get_desc rm1 (* This lets us undo a following [link_type] *) in
  begin match md1, get_desc rm2 with
    Tunivar {jkind=k1}, Tunivar {jkind=k2} ->
      unify_univar_for Moregen env rm1 rm2 k1 k2 !univar_pairs
  | Tunivar _, _ | _, Tunivar _ ->
      raise_unexplained_for Moregen
  | _ when static_row row1 -> ()
  | _ when may_inst ->
      let ext =
        newgenty (Tvariant
                    (create_row ~fields:r2 ~more:rm2 ~name:None
                       ~fixed:row2_fixed ~closed:row2_closed))
      in
      moregen_occur env (get_level rm1) ext;
      update_scope_for Moregen (get_scope rm1) ext;
      (* This [link_type] has to be undone if the rest of the function fails *)
      link_type rm1 ext
  | Tconstr _, Tconstr _ ->
      moregen inst_nongen variance type_pairs env rm1 rm2
  | _ -> raise_unexplained_for Moregen
  end;
  try
    List.iter
      (fun (l,f1,f2) ->
         if f1 == f2 then () else
         match row_field_repr f1, row_field_repr f2 with
         (* Both matching [Rpresent]s *)
         | Rpresent(Some t1), Rpresent(Some t2) -> begin
             try
               moregen inst_nongen variance type_pairs env t1 t2
             with Moregen_trace trace ->
               raise_trace_for Moregen
                 (Variant (Incompatible_types_for l) :: trace)
           end
         | Rpresent None, Rpresent None -> ()
         (* Both [Reither] *)
         | Reither(c1, tl1, _), Reither(c2, tl2, m2) -> begin
             try
               if not (eq_row_field_ext f1 f2) then begin
                 if c1 && not c2 then raise_unexplained_for Moregen;
                 let f2' =
                   rf_either [] ~use_ext_of:f2 ~no_arg:c2 ~matched:m2 in
                 link_row_field_ext ~inside:f1 f2';
                 if List.length tl1 = List.length tl2 then
                   List.iter2 (moregen inst_nongen variance type_pairs env) tl1 tl2
                 else match tl2 with
                   | t2 :: _ ->
                     List.iter
                       (fun t1 -> moregen inst_nongen variance type_pairs env t1 t2)
                       tl1
                   | [] -> if tl1 <> [] then raise_unexplained_for Moregen
                     else () [@untested "unused"]
               end
             with Moregen_trace trace ->
               raise_trace_for Moregen
                 (Variant (Incompatible_types_for l) :: trace)
           end
         (* Generalizing [Reither] *)
         | Reither(false, tl1, _), Rpresent(Some t2) when may_inst -> begin
             try
               link_row_field_ext ~inside:f1 f2;
               List.iter
                 (fun t1 -> moregen inst_nongen variance type_pairs env t1 t2)
                 tl1
             with Moregen_trace trace ->
               raise_trace_for Moregen
                 (Variant (Incompatible_types_for l) :: trace)
           end
         | Reither(true, [], _), Rpresent None when may_inst ->
             link_row_field_ext ~inside:f1 f2
         | Reither(_, _, _), Rabsent when may_inst ->
             link_row_field_ext ~inside:f1 f2
         (* Both [Rabsent]s *)
         | Rabsent, Rabsent -> ()
         (* Mismatched constructor arguments *)
         | Rpresent (Some _), Rpresent None
         | Rpresent None, Rpresent (Some _) ->
             raise_for Moregen (Variant (Incompatible_types_for l))
         (* Mismatched presence *)
         | Reither _, Rpresent _ ->
             raise_for Moregen
               (Variant (Presence_not_guaranteed_for (First, l)))
         | Rpresent _, Reither _ ->
             raise_for Moregen
               (Variant (Presence_not_guaranteed_for (Second, l)))
         (* Missing tags *)
         | Rabsent, (Rpresent _ | Reither _) ->
             raise_for Moregen (Variant (No_tags (First, [l, f2])))
         | (Rpresent _ | Reither _), Rabsent ->
             raise_for Moregen (Variant (No_tags (Second, [l, f1]))))
      pairs
  with exn ->
    (* Undo [link_type] if we failed *)
    set_type_desc rm1 md1; raise exn

(*
   Non-generic variable can be instantiated only if [inst_nongen] is
   true. So, [inst_nongen] should be set to false if the subject might
   contain non-generic variables (and we do not want them to be
   instantiated).
   Usually, the subject is given by the user, and the pattern
   is unimportant.  So, no need to propagate abbreviations.
*)
let moregeneral_slow ~self_check env inst_nongen
    pat_sch_sorts subj_sch_sorts pat_sch subj_sch =
  let instantiate_modes = not self_check in
  (* Moregen splits the generic level into two finer levels:
     [generic_level] and [subject_level = generic_level - 1].
     In order to properly detect and print weak variables when
     printing errors, we need to merge those levels back together.
     We do that by starting at level [subject_level - 1], using
     [with_local_level_generalize] to first set the current level
     to [subject_level], and then generalize nodes at [subject_level]
     on exit.
     Strictly speaking, we could avoid generalizing when there is no error,
     as nodes at level [subject_level] are never unified with nodes of
     the original types, but that would be rather ad hoc.
 *)
  with_level ~level:(subject_level - 1) begin fun () ->
    match with_local_level_generalize begin fun () ->
      assert (!current_level = subject_level);
      (*
        Generic variables are first duplicated with [instance].  So,
        their levels are lowered to [subject_level].  The subject is
        then copied with [duplicate_type].  That way, its levels won't be
        changed.
       *)
      let (subj_inst_sorts, subj_inst) =
        Jkind.Sort.instance_with ~level:!current_level subj_sch_sorts
          (fun () -> instance_aux ~instantiate_modes subj_sch)
      in
      let subj_inst' = duplicate_type subj_inst in
      (* Duplicate generic variables *)
      let (pat_inst_sorts, pat_inst) =
        Jkind.Sort.instance_with ~level:generic_level pat_sch_sorts
          (fun () -> generic_instance_aux ~instantiate_modes pat_sch)
      in
      try
        with_univar_pairs [] begin fun () ->
          let type_pairs = fresh_moregen_pairs () in
          moregen inst_nongen Covariant type_pairs env pat_inst subj_inst';
        end;
        subj_inst, Ok (subj_inst_sorts, pat_inst_sorts)
      with Moregen_trace trace -> subj_inst, Error trace
    end
      ~before_generalize:(fun (subj_inst, _) ->
        ignore (Jkind.Sort.generalize_with (fun () -> generalize subj_inst)))
    with
    | _, Ok (subj_inst_sorts, pat_inst_sorts) ->
      (* After [moregen], [pat_inst_sorts] have been set to [subj_inst_sorts],
         which are ephemeral instances of [subj_sch_sorts].
         We replace [subj_inst_sorts] with [subj_sch_sorts], as the latter
         appear in the externally known layout-polymorphic scheme.
         By this point, we have left [subject_level] and we assert all variables
         are generic by using [Sort.Const]s to represent them. *)
      let subj_sch_sorts =
        List.map Jkind_types.Sort.Const.genvar subj_sch_sorts
      in
      let subst_map = List.combine subj_inst_sorts subj_sch_sorts in
      List.map
        (fun v ->
          (* We check whether the pattern variable [v] is unbound,
              which happens when it does not occur in the subject. *)
          match Jkind.Sort.Var.is_root v with
          | true -> None
          | false ->
            Jkind_types.Sort.(assert_const (of_var v))
            |> Jkind_types.Sort.Const.subst subst_map
            |> Option.some)
        pat_inst_sorts
    | _, Error trace -> raise (Moregen (expand_to_moregen_error env trace))
  end


let moregeneral ~self_check env inst_nongen
    pat_sch_sorts subj_sch_sorts pat_sch subst subj_sch subst_subj_sch =
  (* The fast path does not handle layout-polymorphic schemes, so only try it
     when there are no sort variables on either side. *)
  let fast =
    match pat_sch_sorts, subj_sch_sorts with
    | [], [] -> moregeneral_fast env pat_sch subst subj_sch
    | _, _ -> false
  in
  if fast then []
  else
    moregeneral_slow ~self_check env inst_nongen
      pat_sch_sorts subj_sch_sorts pat_sch (Lazy.force subst_subj_sch)

let is_moregeneral env inst_nongen pat_sch subj_sch =
  match
    moregeneral ~self_check:false env inst_nongen [] []
      pat_sch Subst.identity subj_sch (Lazy.from_val subj_sch)
  with
  | _ -> true
  | exception Moregen _ -> false

let all_distinct_vars env vars =
  let tys = ref TypeSet.empty in
  List.for_all
    (fun ty ->
      let ty = expand_head env ty in
      if TypeSet.mem ty !tys then false else begin
       tys := TypeSet.add ty !tys;
       is_Tvar ty
     end)
    vars

type matches_result =
  | Unification_failure of Errortrace.unification_error
  | Jkind_mismatch of { original_jkind : jkind_lr; inferred_jkind : jkind_lr
                       ; ty : type_expr }
  | All_good

(* See comments in .mli file. *)
module Rigidify = struct
(* no indentation to make merging with upstream easier *)

(* Alternative approach: "rigidify" a type scheme,
   and check validity after unification *)
(* Simpler, no? *)

let rec rigidify_rec mark vars ty =
  if try_mark_node mark ty then
    begin match get_desc ty with
    | Tvar { name; jkind } ->
        vars := TypeMap.add ty (name, jkind) !vars
    | Tvariant row ->
        let Row {more; name; closed} = row_repr row in
        if is_Tvar more && not (has_fixed_explanation row) then begin
          let more' = newty2 ~level:(get_level more) (get_desc more) in
          let row' =
            create_row ~fixed:(Some Rigid) ~fields:[] ~more:more'
              ~name ~closed
          in link_type more (newty2 ~level:(get_level ty) (Tvariant row'))
        end;
        iter_row (rigidify_rec mark vars) row;
        (* only consider the row variable if the variant is not static *)
        if not (static_row row) then
          rigidify_rec mark vars (row_more row)
    | _ ->
        iter_type_expr (rigidify_rec mark vars) (Fun.const ()) ty
    end

type var = { name : string option
           ; original_jkind : jkind_lr
           ; ty : type_expr }

type t = var list

(* remember free variables in a type so we can make sure they aren't unified;
   should be paired with a call to [all_distinct_vars_with_original_jkinds]
   later. *)
let rigidify_list tys =
  let vars = ref TypeMap.empty in
  with_type_mark (fun mark -> List.iter (rigidify_rec mark vars) tys);
  List.map (fun (trans_expr, (name, original_jkind)) ->
             { ty = Transient_expr.type_expr trans_expr; name; original_jkind })
    (TypeMap.bindings !vars)

let rigidify ty = rigidify_list [ty]

(* this version doesn't carry the unification error, which is computed after
   the error is detected *)
type matches_result =
  | Unification_failure of
      { name : string option; ty : type_expr }
  | Jkind_mismatch of { original_jkind : jkind_lr; inferred_jkind : jkind_lr
                      ; ty : type_expr }
  | All_good

let all_distinct_vars_with_original_jkinds env vars =
  let tys = ref TypeSet.empty in
  let folder acc { ty; name; original_jkind } =
    match acc with
    | Unification_failure _ | Jkind_mismatch _ -> acc
    | All_good ->
       let ty = expand_head env ty in
       if TypeSet.mem ty !tys then Unification_failure { name; ty } else begin
         tys := TypeSet.add ty !tys;
         match get_desc ty with
         | Tvar { jkind = inferred_jkind } -> (
           match Jkind.equate env inferred_jkind original_jkind with
           | Ok () -> All_good
           | Error _ -> Jkind_mismatch { original_jkind; inferred_jkind; ty })
         | _ -> Unification_failure { name; ty }
       end
  in
  List.fold_left folder All_good vars

end (* Rigidify *)

let matches ~expand_error_trace env ty ty' =
  let snap = snapshot () in
  let rigidify_info = Rigidify.rigidify ty in
  cleanup_abbrev ();
  match unify env ty ty' with
  | () ->
    let result =
      match Rigidify.all_distinct_vars_with_original_jkinds env rigidify_info
      with
      | Unification_failure _name ->
        let diff =
            if expand_error_trace
            then expanded_diff env ~got:ty ~expected:ty'
            else unexpanded_diff ~got:ty ~expected:ty'
        in
        Unification_failure (unification_error ~trace:[diff])
      | Jkind_mismatch { original_jkind; inferred_jkind; ty } ->
        Jkind_mismatch { original_jkind; inferred_jkind; ty }
      | All_good -> All_good
    in
    backtrack snap;
    result
  | exception Unify err ->
      backtrack snap;
      Unification_failure err

                 (*********************************************)
                 (*  Equivalence between parameterized types  *)
                 (*********************************************)

let expand_head_rigid env ty =
  let old = !rigid_variants in
  rigid_variants := true;
  let ty' = expand_head env ty in
  rigid_variants := old; ty'

let eqtype_subst env type_pairs subst t1 k1 t2 k2 ~do_jkind_check =
  if List.exists
      (fun (t,t') ->
        let found1 = eq_type t1 t in
        let found2 = eq_type t2 t' in
        if found1 && found2 then true else
        if found1 || found2 then raise_unexplained_for Equality else false)
      !subst
  then ()
  else begin
    if do_jkind_check && Result.is_error (Jkind.equal env k1 k2)
      then raise_for Equality (Unequal_var_jkinds (t1, k1, t2, k2));
    subst := (t1, t2) :: !subst;
    TypePairs.add type_pairs (t1, t2)
  end

(* Curious about [do_jkind_check]? See Note [Contravariance of type parameter
   jkinds] in Includecore. It applies only to the outermost types; the jkinds of
   types further down in the tree are unrelated to the jkinds further out, so we
   do not propagate this parameter through recursive calls. *)
let rec eqtype rename type_pairs subst env ~do_jkind_check t1 t2 =
  let check_phys_eq t1 t2 =
    not rename && eq_type t1 t2
  in
  (* Checking for physical equality of type representatives when [rename] is
     true would be incorrect: imagine comparing ['a * 'a] with ['b * 'a]. The
     first ['a] and ['b] would be identified in [eqtype_subst], and then the
     second ['a] and ['a] would be [eq_type]. So we do not call [eq_type] here.

     On the other hand, when [rename] is false we need to check for physical
     equality, as that's the only way variables can be identified.
  *)
  if check_phys_eq t1 t2 then () else
  try
    match (get_desc t1, get_desc t2) with
      (Tvar { jkind = k1 }, Tvar { jkind = k2 }) when rename ->
        eqtype_subst env type_pairs subst t1 k1 t2 k2 ~do_jkind_check
    | (Tconstr (p1, [], _), Tconstr (p2, [], _)) when Path.same p1 p2 ->
        ()
    | (Tof_kind k1, Tof_kind k2) ->
      if Result.is_error (Jkind.equal env k1 k2)
      then raise_for Equality (Unequal_tof_kind_jkinds (k1, k2))
    | _ ->
        let t1' = expand_head_rigid env t1 in
        let t2' = expand_head_rigid env t2 in
        (* Expansion may have changed the representative of the types... *)
        if check_phys_eq t1' t2' then () else
        if not (TypePairs.mem type_pairs (t1', t2')) then begin
          TypePairs.add type_pairs (t1', t2');
          match (get_desc t1', get_desc t2') with
            (Tvar { jkind = k1 }, Tvar { jkind = k2 }) when rename ->
              eqtype_subst env type_pairs subst t1' k1 t2' k2 ~do_jkind_check
          | (Tarrow ((l1,a1,r1), t1, u1, _),
             Tarrow ((l2,a2,r2), t2, u2, _)) ->
              eq_labels Equality ~in_pattern_mode:false l1 l2;
              eqtype rename type_pairs subst env t1 t2 ~do_jkind_check:true;
              eqtype rename type_pairs subst env u1 u2 ~do_jkind_check:true;
              eqtype_mode_with_locality a1 a2;
              eqtype_mode_with_locality r1 r2
          | (Ttuple labeled_tl1, Ttuple labeled_tl2) ->
              eqtype_labeled_list rename type_pairs subst env labeled_tl1
                labeled_tl2
          | (Tunboxed_tuple labeled_tl1, Tunboxed_tuple labeled_tl2) ->
              eqtype_labeled_list rename type_pairs subst env labeled_tl1
                labeled_tl2
          | (Tconstr (p1, tl1, _), Tconstr (p2, tl2, _))
                when Path.same p1 p2 ->
              eqtype_list_same_length rename type_pairs subst env tl1 tl2
                ~do_jkind_check:true
          | (Tpackage pack1, Tpackage pack2) ->
              eqtype_package rename type_pairs subst env
                (get_level t1') pack1 (get_level t2') pack2
          | (Tnil,  Tconstr _ ) ->
              raise_for Equality (Obj (Abstract_row Second))
          | (Tconstr _,  Tnil ) ->
              raise_for Equality (Obj (Abstract_row First))
          | (Tvariant row1, Tvariant row2) ->
              eqtype_row rename type_pairs subst env row1 row2
          | (Tobject (fi1, _nm1), Tobject (fi2, _nm2)) ->
              eqtype_fields rename type_pairs subst env fi1 fi2
          | (Tfield _, Tfield _) ->       (* Actually unused *)
              eqtype_fields rename type_pairs subst env
                t1' t2'
          | (Tnil, Tnil) ->
              ()
          | (Tpoly (t1, []), Tpoly (t2, [])) ->
              eqtype rename type_pairs subst env t1 t2 ~do_jkind_check
          | (Tpoly (t1, tl1), Tpoly (t2, tl2)) ->
              enter_poly_for Equality env t1 tl1 t2 tl2
                (eqtype rename type_pairs subst env ~do_jkind_check)
          | (Trepr (t1, sort_vars1), Trepr (t2, sort_vars2)) ->
              (* For layout-polymorphic types, establish correspondence
                 between sort variables positionally, then check equality on
                 the bodies. *)
              (try
                let pairs = List.combine sort_vars1 sort_vars2 in
                Jkind_types.Sort.enter_repr pairs (fun () ->
                    eqtype rename type_pairs subst env t1 t2 ~do_jkind_check)
              with Invalid_argument _ -> raise_unexplained_for Equality)
          | (Tunivar {jkind=k1}, Tunivar {jkind=k2}) ->
              unify_univar_for Equality env t1' t2' k1 k2 !univar_pairs
          | (Tquote t1, Tquote t2) ->
              eqtype rename type_pairs subst
                (incr_stage env) ~do_jkind_check t1 t2
          | (Tsplice t1, Tsplice t2) ->
              eqtype rename type_pairs subst
                (decr_stage env) ~do_jkind_check t1 t2
          | (Tquote_eval t1, Tquote_eval t2) ->
              eqtype rename type_pairs subst
                (incr_stage env) ~do_jkind_check t1 t2
          | (Tbox t1, Tbox t2) ->
              eqtype rename type_pairs subst env ~do_jkind_check t1 t2
          | (_, _) ->
              raise_unexplained_for Equality
        end
  with Equality_trace trace ->
    raise_trace_for Equality (Diff {got = t1; expected = t2} :: trace)

and eqtype_list_same_length
      rename type_pairs subst env tl1 tl2 ~do_jkind_check =
  List.iter2 (eqtype rename type_pairs subst env ~do_jkind_check) tl1 tl2

and eqtype_list rename type_pairs subst env tl1 tl2 ~do_jkind_check =
  if List.length tl1 <> List.length tl2 then
    (* Unreachable: see [unify_list] *)
    (raise_unexplained_for Equality [@untested]);
  eqtype_list_same_length rename type_pairs subst env tl1 tl2 ~do_jkind_check

and eqtype_labeled_list rename type_pairs subst env labeled_tl1 labeled_tl2 =
  if 0 <> List.compare_lengths labeled_tl1 labeled_tl2 then
    raise_unexplained_for Equality;
  List.iter2
    (fun (label1, ty1) (label2, ty2) ->
      if not (Option.equal String.equal label1 label2) then
        raise_unexplained_for Equality;
      eqtype rename type_pairs subst env ty1 ty2 ~do_jkind_check:true)
    labeled_tl1 labeled_tl2

and eqtype_package rename type_pairs subst env lvl1 pack1 lvl2 pack2 =
  match
    compare_package env
      (eqtype_list rename type_pairs subst env ~do_jkind_check:true)
      lvl1 pack1 lvl2 pack2
  with
  | Ok () -> ()
  | Error fme -> raise_for Equality (First_class_module fme)
  | exception Not_found -> raise_unexplained_for Equality

and eqtype_fields rename type_pairs subst env ty1 ty2 =
  let (fields1, rest1) = flatten_fields ty1 in
  let (fields2, rest2) = flatten_fields ty2 in
  (* First check if same row => already equal *)
  let same_row =
    (* [not rename]: see comment at top of [eqtype] *)
    (not rename && eq_type rest1 rest2) ||
    TypePairs.mem type_pairs (rest1,rest2)
  in
  if same_row then () else
  (* Try expansion, needed when called from Includecore.type_manifest *)
  match get_desc (expand_head_rigid env rest2) with
    Tobject(ty2,_) -> eqtype_fields rename type_pairs subst env ty1 ty2
  | _ ->
  let (pairs, miss1, miss2) = associate_fields fields1 fields2 in
  eqtype rename type_pairs subst env rest1 rest2 ~do_jkind_check:true;
  match miss1, miss2 with
  | ((n, _, _)::_, _) -> raise_for Equality (Obj (Missing_field (Second, n)))
  | (_, (n, _, _)::_) -> raise_for Equality (Obj (Missing_field (First, n)))
  | [], [] ->
      List.iter
        (function (name, k1, t1, k2, t2) ->
           eqtype_kind k1 k2;
           try
             eqtype rename type_pairs subst env t1 t2 ~do_jkind_check:true;
           with Equality_trace trace ->
             raise_trace_for Equality
               (incompatible_fields ~name ~got:t1 ~expected:t2 :: trace))
        pairs

and eqtype_kind k1 k2 =
  let k1 = field_kind_repr k1 in
  let k2 = field_kind_repr k2 in
  match k1, k2 with
  | (Fprivate, Fprivate)
  | (Fpublic, Fpublic)   -> ()
  | _                    -> raise_unexplained_for Unify [@untested]
                            (* It's probably not possible to hit this case with
                               real OCaml code *)

and eqtype_row rename type_pairs subst env row1 row2 =
  (* Try expansion, needed when called from Includecore.type_manifest *)
  let eqtype = eqtype ~do_jkind_check:true in
  match get_desc (expand_head_rigid env (row_more row2)) with
    Tvariant row2 -> eqtype_row rename type_pairs subst env row1 row2
  | _ ->
  let r1, r2, pairs = merge_row_fields (row_fields row1) (row_fields row2) in
  if row_closed row1 <> row_closed row2 then begin
    raise_for Equality
      (Variant (Openness (if row_closed row2 then First else Second)))
  end;
  if not (row_closed row1) then begin
    match r1, r2 with
    | _::_, _ -> raise_for Equality (Variant (No_tags (Second, r1)))
    | _, _::_ -> raise_for Equality (Variant (No_tags (First,  r2)))
    | _, _ -> ()
  end;
  begin
    match filter_row_fields false r1 with
    | [] -> ();
    | _ :: _ as r1 -> raise_for Equality (Variant (No_tags (Second, r1)))
  end;
  begin
    match filter_row_fields false r2 with
    | [] -> ()
    | _ :: _ as r2 -> raise_for Equality (Variant (No_tags (First, r2)))
  end;
  if not (static_row row1) then
    eqtype rename type_pairs subst env (row_more row1) (row_more row2);
  List.iter
    (fun (l,f1,f2) ->
       if f1 == f2 then () else
       match row_field_repr f1, row_field_repr f2 with
       (* Both matching [Rpresent]s *)
       | Rpresent(Some t1), Rpresent(Some t2) -> begin
           try
             eqtype rename type_pairs subst env t1 t2
           with Equality_trace trace ->
             raise_trace_for Equality
               (Variant (Incompatible_types_for l) :: trace)
         end
       | Rpresent None, Rpresent None -> ()
       (* Both matching [Reither]s *)
       | Reither(c1, [], _), Reither(c2, [], _) when c1 = c2 -> ()
       | Reither(c1, t1::tl1, _), Reither(c2, t2::tl2, _)
         when c1 = c2 -> begin
           try
             eqtype rename type_pairs subst env t1 t2;
             if List.length tl1 = List.length tl2 then
               (* if same length allow different types (meaning?) *)
               List.iter2 (eqtype rename type_pairs subst env) tl1 tl2
             else begin
               (* otherwise everything must be equal *)
               List.iter (eqtype rename type_pairs subst env t1) tl2;
               List.iter
                 (fun t1 -> eqtype rename type_pairs subst env t1 t2) tl1
             end
           with Equality_trace trace ->
             raise_trace_for Equality
               (Variant (Incompatible_types_for l) :: trace)
         end
       (* Both [Rabsent]s *)
       | Rabsent, Rabsent -> ()
       (* Mismatched constructor arguments *)
       | Rpresent (Some _), Rpresent None
       | Rpresent None, Rpresent (Some _)
       | Reither _, Reither _ ->
           raise_for Equality (Variant (Incompatible_types_for l))
       (* Mismatched presence *)
       | Reither _, Rpresent _ ->
           raise_for Equality
             (Variant (Presence_not_guaranteed_for (First, l)))
       | Rpresent _, Reither _ ->
           raise_for Equality
             (Variant (Presence_not_guaranteed_for (Second, l)))
       (* Missing tags *)
       | Rabsent, (Rpresent _ | Reither _) ->
           raise_for Equality (Variant (No_tags (First, [l, f2])))
       | (Rpresent _ | Reither _), Rabsent ->
           raise_for Equality (Variant (No_tags (Second, [l, f1]))))
    pairs

and eqtype_mode_with_locality m1 m2 =
  (* FIXME implement properly *)
  unify_mode_with_locality_for Equality m1 m2

(* Must empty univar_pairs first *)
let eqtype_list_same_length
      rename type_pairs subst env tl1 tl2 ~do_jkind_check =
  with_univar_pairs [] (fun () ->
    let snap = Btype.snapshot () in
    Misc.try_finally
      ~always:(fun () -> backtrack snap)
      (fun () -> eqtype_list_same_length rename type_pairs subst env
                   tl1 tl2 ~do_jkind_check))

let eqtype rename type_pairs subst env t1 t2 =
  eqtype_list_same_length ~do_jkind_check:true rename type_pairs subst env [t1]
    [t2]

(* Two modes: with or without renaming of variables *)
let equal ?(do_jkind_check = true) env rename tyl1 tyl2 =
  if List.length tyl1 <> List.length tyl2 then
    raise_unexplained_for Equality;
  if List.for_all2 eq_type tyl1 tyl2 then () else
  let subst = ref [] in
  try eqtype_list_same_length ~do_jkind_check rename (TypePairs.create 11)
        subst env tyl1 tyl2
  with Equality_trace trace ->
    raise (Equality (expand_to_equality_error env trace !subst))

let is_equal env rename tyl1 tyl2 =
  match equal env rename tyl1 tyl2 with
  | () -> true
  | exception Equality _ -> false

let rec equal_private env ty1 ty2 =
  try
    equal env false [ty1] [ty2]
  with
  | Equality _ as err ->
      match try_expand_safe_opt env (expand_head env ty1) with
      | ty1' -> equal_private env ty1' ty2
      | exception Cannot_expand -> raise err

                          (*************************)
                          (*  Class type matching  *)
                          (*************************)

type class_match_failure =
    CM_Virtual_class
  | CM_Parameter_arity_mismatch of int * int
  | CM_Type_parameter_mismatch of int * Env.t * equality_error
  | CM_Class_type_mismatch of Env.t * class_type * class_type
  | CM_Parameter_mismatch of int * Env.t * moregen_error
  | CM_Val_type_mismatch of string * Env.t * comparison_error
  | CM_Meth_type_mismatch of string * Env.t * comparison_error
  | CM_Non_mutable_value of string
  | CM_Non_concrete_value of string
  | CM_Missing_value of string
  | CM_Missing_method of string
  | CM_Hide_public of string
  | CM_Hide_virtual of string * string
  | CM_Public_method of string
  | CM_Private_method of string
  | CM_Virtual_method of string

exception Failure of class_match_failure list

let match_class_sig_shape ~strict sign1 sign2 =
  let errors =
    Meths.fold
      (fun lab (priv, vr, _) err ->
         match Meths.find lab sign1.csig_meths with
         | exception Not_found -> CM_Missing_method lab::err
         | (priv', vr', _) ->
             match priv', priv with
             | Mpublic, Mprivate _ -> CM_Public_method lab::err
             | Mprivate _, Mpublic when strict -> CM_Private_method lab::err
             | _, _ ->
               match vr', vr with
               | Virtual, Concrete -> CM_Virtual_method lab::err
               | _, _ -> err)
      sign2.csig_meths []
  in
  let errors =
    Meths.fold
      (fun lab (priv, vr, _) err ->
         if Meths.mem lab sign2.csig_meths then err
         else begin
           let err =
             match priv with
             | Mpublic -> CM_Hide_public lab :: err
             | Mprivate _ -> err
           in
           match vr with
           | Virtual -> CM_Hide_virtual ("method", lab) :: err
           | Concrete -> err
         end)
      sign1.csig_meths errors
  in
  let errors =
    Vars.fold
      (fun lab ((mut:Asttypes.mutable_flag), vr, _) err ->
         match Vars.find lab sign1.csig_vars with
         | exception Not_found -> CM_Missing_value lab::err
         | ((mut':Asttypes.mutable_flag), vr', _) ->
             match mut', mut with
             | Immutable, Mutable -> CM_Non_mutable_value lab::err
             | _, _ ->
               match vr', vr with
               | Virtual, Concrete -> CM_Non_concrete_value lab::err
               | _, _ -> err)
      sign2.csig_vars errors
  in
  Vars.fold
    (fun lab (_,vr,_) err ->
      if vr = Virtual && not (Vars.mem lab sign2.csig_vars) then
        CM_Hide_virtual ("instance variable", lab) :: err
      else err)
    sign1.csig_vars errors

(* [arrow_index] is the number of [Cty_arrow]
           constructors we've seen so far. *)
let rec moregen_clty ~arrow_index trace type_pairs env cty1 cty2 =
  try
    match cty1, cty2 with
    | Cty_constr (_, _, cty1), _ ->
        moregen_clty ~arrow_index true type_pairs env cty1 cty2
    | _, Cty_constr (_, _, cty2) ->
        moregen_clty ~arrow_index true type_pairs env cty1 cty2
    | Cty_arrow (l1, ty1, cty1'), Cty_arrow (l2, ty2, cty2') when l1 = l2 ->
        let arrow_index = arrow_index + 1 in
        begin
          try moregen true Covariant type_pairs env ty1 ty2 with Moregen_trace trace ->
            raise (Failure [
                CM_Parameter_mismatch
                  (arrow_index, env, expand_to_moregen_error env trace)])
        end;
        moregen_clty ~arrow_index false type_pairs env cty1' cty2'
    | Cty_signature sign1, Cty_signature sign2 ->
        Meths.iter
          (fun lab (_, _, ty) ->
             match Meths.find lab sign1.csig_meths with
             | exception Not_found ->
               (* This function is only called after checking that
                  all methods in sign2 are present in sign1. *)
               assert false
             | (_, _, ty') ->
                 match moregen true Covariant type_pairs env ty' ty with
                 | () -> ()
                 | exception Moregen_trace trace ->
                     raise (Failure [
                       CM_Meth_type_mismatch
                         (lab,
                          env,
                          Moregen_error
                            (expand_to_moregen_error env trace))]))
          sign2.csig_meths;
        Vars.iter
          (fun lab (_, _, ty) ->
             match Vars.find lab sign1.csig_vars with
             | exception Not_found ->
               (* This function is only called after checking that
                  all instance variables in sign2 are present in sign1. *)
               assert false
             | (_, _, ty') ->
                 match moregen true Covariant type_pairs env ty' ty with
                 | () -> ()
                 | exception Moregen_trace trace ->
                     raise (Failure [
                       CM_Val_type_mismatch
                         (lab,
                          env,
                          Moregen_error
                            (expand_to_moregen_error env trace))]))
          sign2.csig_vars
    | _ ->
        raise (Failure [])
  with
    Failure error when trace || error = [] ->
      raise (Failure (CM_Class_type_mismatch (env, cty1, cty2)::error))

let moregen_clty trace type_pairs env cty1 cty2 =
  moregen_clty ~arrow_index:0 trace type_pairs env cty1 cty2

let match_class_types ?(trace=true) env pat_sch subj_sch =
  let sign1 = signature_of_class_type pat_sch in
  let sign2 = signature_of_class_type subj_sch in
  let errors = match_class_sig_shape ~strict:false sign1 sign2 in
  match errors with
  | [] ->
      (* Moregen splits the generic level into two finer levels:
         [generic_level] and [subject_level = generic_level - 1].
         In order to properly detect and print weak variables when
         printing errors, we need to merge those levels back together.
         We do that by starting at level [subject_level - 1], using
         [with_local_level_generalize] to first set the current level
         to [subject_level], and then generalize nodes at [subject_level]
         on exit.
         Strictly speaking, we could avoid generalizing when there is no error,
         as nodes at level [subject_level] are never unified with nodes of
         the original types, but that would be rather ad hoc.
       *)
      with_level ~level:(subject_level - 1) begin fun () ->
        with_local_level_generalize ~before_generalize:ignore begin fun () ->
          assert (!current_level = subject_level);
          (*
            Generic variables are first duplicated with [instance].  So,
            their levels are lowered to [subject_level].  The subject is
            then copied with [duplicate_type].  That way, its levels won't be
            changed.
           *)
          let (_, subj_inst) = instance_class [] subj_sch in
          let subj = duplicate_class_type subj_inst in
          (* Duplicate generic variables *)
          let (_, patt) =
            with_level ~level:generic_level
              (fun () -> instance_class [] pat_sch) in
          let type_pairs = fresh_moregen_pairs () in
          let sign1 = signature_of_class_type patt in
          let sign2 = signature_of_class_type subj in
          let self1 = sign1.csig_self in
          let self2 = sign2.csig_self in
          let row1 = sign1.csig_self_row in
          let row2 = sign2.csig_self_row in
          TypePairs.add type_pairs.invariant_pairs (self1, self2);
          (* Always succeeds *)
          moregen true Covariant type_pairs env row1 row2;
          (* May fail *)
          try moregen_clty trace type_pairs env patt subj; []
          with Failure res -> res
        end
      end
  | errors ->
      CM_Class_type_mismatch (env, pat_sch, subj_sch) :: errors

let equal_clsig trace type_pairs subst env sign1 sign2 =
  try
    Meths.iter
      (fun lab (_, _, ty) ->
         match Meths.find lab sign1.csig_meths with
         | exception Not_found ->
             (* This function is only called after checking that
                all methods in sign2 are present in sign1. *)
             assert false
         | (_, _, ty') ->
             match eqtype true type_pairs subst env ty' ty with
             | () -> ()
             | exception Equality_trace trace ->
                 raise (Failure [
                   CM_Meth_type_mismatch
                     (lab,
                      env,
                      Equality_error
                        (expand_to_equality_error env trace !subst))]))
      sign2.csig_meths;
    Vars.iter
      (fun lab (_, _, ty) ->
         match Vars.find lab sign1.csig_vars with
         | exception Not_found ->
             (* This function is only called after checking that
                all instance variables in sign2 are present in sign1. *)
             assert false
         | (_, _, ty') ->
             match eqtype true type_pairs subst env ty' ty with
             | () -> ()
             | exception Equality_trace trace ->
                 raise (Failure [
                   CM_Val_type_mismatch
                     (lab,
                      env,
                      Equality_error
                        (expand_to_equality_error env trace !subst))]))
      sign2.csig_vars
  with
    Failure error when trace ->
      (* Unreachable: [equal_clsig] is only called with [trace = false] *)
      raise (Failure (CM_Class_type_mismatch
                        (env, Cty_signature sign1, Cty_signature sign2)::error))
      [@untested]

let match_class_declarations env patt_params patt_type subj_params subj_type =
  let sign1 = signature_of_class_type patt_type in
  let sign2 = signature_of_class_type subj_type in
  let errors = match_class_sig_shape ~strict:true sign1 sign2 in
  match errors with
  | [] -> begin
      try
        let subst = ref [] in
        let type_pairs = TypePairs.create 53 in
        let self1 = sign1.csig_self in
        let self2 = sign2.csig_self in
        let row1 = sign1.csig_self_row in
        let row2 = sign2.csig_self_row in
        TypePairs.add type_pairs (self1, self2);
        (* Always succeeds *)
        eqtype true type_pairs subst env row1 row2;
        let lp = List.length patt_params in
        let ls = List.length subj_params in
        if lp  <> ls then
          raise (Failure [CM_Parameter_arity_mismatch (lp, ls)]);
        Std.List.iteri2 ~f:(fun n p s ->
          try eqtype true type_pairs subst env p s with Equality_trace trace ->
            raise (Failure
                     [CM_Type_parameter_mismatch
                        (n+1, env, expand_to_equality_error env trace !subst)]))
          patt_params subj_params;
     (* old code: equal_clty false type_pairs subst env patt_type subj_type; *)
        equal_clsig false type_pairs subst env sign1 sign2;
        (* Use moregeneral for class parameters, need to recheck everything to
           keeps relationships (PR#4824) *)
        let clty_params =
          List.fold_right (fun ty cty -> Cty_arrow (Labelled "*",ty,cty)) in
        match_class_types ~trace:false env
          (clty_params patt_params patt_type)
          (clty_params subj_params subj_type)
      with Failure r -> r
    end
  | error ->
      error


                              (***************)
                              (*  Subtyping  *)
                              (***************)


(**** Build a subtype of a given type. ****)

(* build_subtype:
   [visited] traces traversed object and variant types
   [loops] is a mapping from variables to variables, to reproduce
     positive loops in a class type
   [posi] true if the current variance is positive
   [level] number of expansions/enlargement allowed on this branch *)

let warn = ref false  (* whether double coercion might do better *)
let pred_expand n = if n mod 2 = 0 && n > 0 then pred n else n
let pred_enlarge n = if n mod 2 = 1 then pred n else n

type change = Unchanged | Equiv | Changed
let max_change c1 c2 =
  match c1, c2 with
  | _, Changed | Changed, _ -> Changed
  | Equiv, _ | _, Equiv -> Equiv
  | _ -> Unchanged

let collect l = List.fold_left (fun c1 (_, c2) -> max_change c1 c2) Unchanged l

let rec filter_visited = function
    [] -> []
  | {desc=Tobject _|Tvariant _} :: _ as l -> l
  | _ :: l -> filter_visited l

let memq_warn t visited =
  if List.memq t visited then (warn := true; true) else false

let find_cltype_for_path env p =
  let cl_abbr = Env.find_hash_type p env in
  match cl_abbr.type_manifest with
    Some ty ->
      begin match get_desc ty with
        Tobject(_,{contents=Some(p',_)}) when Path.same p p' -> cl_abbr, ty
      | _ -> raise Not_found
      end
  | None -> assert false

let has_constr_row' env t =
  has_constr_row (expand_abbrev env t)

let build_submode_pos level m =
  let m', changed = With_locality.newvar_below level m in
  let c = if changed then Changed else Unchanged in
  m', c

let build_submode_neg level m =
  let m', changed = With_locality.newvar_above level m in
  let c = if changed then Changed else Unchanged in
  m', c

let rec build_subtype env (visited : transient_expr list)
    (loops : (int * type_expr) list) posi level t =
  match get_desc t with
    Tvar _ ->
      if posi then
        try
          let t' = List.assq (get_id t) loops in
          warn := true;
          (t', Equiv)
        with Not_found ->
          (t, Unchanged)
      else
        (t, Unchanged)
  | Tarrow((l,a,r), t1, t2, _) ->
      let tt = Transient_expr.repr t in
      if memq_warn tt visited then (t, Unchanged) else
      let visited = tt :: visited in
      let (t1', c1) = build_subtype env visited loops (not posi) level t1 in
      let (t2', c2) = build_subtype env visited loops posi level t2 in
      let (a', c3) =
        if level > 2 then begin
          (* If posi, then t1' >= t1, and we pick t1; otherwise we pick t1'. In
            either case we pick the smaller type which is the "real" type of
            runtime values, and easier to cross modes (and thus making the
            mode-crossing more complete). *)
          let t1 = if posi then t1 else t1' in
          let posi_arg = not posi in
          if posi_arg then begin
            let a = cross_right_with_locality env t1 a in
            build_submode_pos level a
          end else begin
            let a = cross_left_with_locality env t1 a in
            build_submode_neg level a
          end
        end else a, Unchanged
      in
      let (r', c4) =
        if level > 2 then begin
          (* As for the argument mode above, pick the smaller type. *)
          if posi then begin
            let r = cross_right_with_locality_ret env t2' r in
            build_submode_pos level r
          end else begin
            let r = cross_left_with_locality_ret env t2 r in
            build_submode_neg level r
          end
        end else r, Unchanged
      in
      let c = max_change c1 (max_change c2 (max_change c3 c4)) in
      if c > Unchanged
      then (newty (Tarrow((l,a',r'), t1', t2', commu_ok)), c)
      else (t, Unchanged)
  | Ttuple labeled_tlist ->
      build_subtype_tuple env visited loops posi level t labeled_tlist
        (fun x -> Ttuple x)
  | Tunboxed_tuple labeled_tlist ->
      build_subtype_tuple env visited loops posi level t labeled_tlist
        (fun x -> Tunboxed_tuple x)
  | Tmod (ty, mod_bounds) -> begin[@untested]
      (* Unreachable: [Tmod] only occurs in with-bounds, not in the types of
         values *)
      let ty', c = build_subtype env visited loops posi level ty in
      if c > Unchanged then (newty (Tmod (ty', mod_bounds)), c)
      else (t, Unchanged)
    end
  | Tconstr(p, tl, abbrev)
    when level > 0 && generic_abbrev env p && safe_abbrev env t
    && not (has_constr_row' env t) ->
      let t' = expand_abbrev env t in
      let level' = pred_expand level in
      begin try match get_desc t' with
        Tobject _ when posi && not (opened_object t') ->
          let cl_abbr, body = find_cltype_for_path env p in
          let ty =
            try
              subst env !current_level Public abbrev None
                cl_abbr.type_params tl body
            with Cannot_subst -> assert false in
          let ty1, tl1 =
            match get_desc ty with
              Tobject(ty1,{contents=Some(p',tl1)}) when Path.same p p' ->
                ty1, tl1
            | _ -> raise Not_found
          in
          (* Fix PR#4505: do not set ty to Tvar when it appears in tl1,
             as this occurrence might break the occur check.
             XXX not clear whether this correct anyway... *)
          (* Unreachable: [ty] is an object type named [p] here, and it only
             occurs in [tl1] if the parameters of the class type mention its
             self type. [subst] then unifies that occurrence with the
             corresponding part of [tl], which satisfies the constraints of
             [p]: these put an instance of [p] (a [Tconstr]) there, so [ty]
             would have been linked to it, and not matched above. *)
          if deep_occur_list ty tl1 then (raise Not_found [@untested]);
          set_type_desc ty
            (Tvar { name = None;
                    jkind = Jkind.Builtin.value
                               ~why:(Unknown "build subtype 1")});
          let t'' = newvar (Jkind.Builtin.value ~why:(Unknown "build subtype 2"))
          in
          let loops = (get_id ty, t'') :: loops in
          (* May discard [visited] as level is going down *)
          let (ty1', c) =
            build_subtype env [Transient_expr.repr t']
              loops posi (pred_enlarge level') ty1 in
          assert (is_Tvar t'');
          let nm =
            if c > Equiv || deep_occur ty ty1' then None else Some(p,tl1) in
          set_type_desc t'' (Tobject (ty1', ref nm));
          (try unify_var env ty t with Unify _ -> assert false);
          ( t'', Changed)
      | _ -> raise Not_found
      with Not_found ->
        let (t'',c) =
          build_subtype env visited loops posi level' t' in
        if c > Unchanged then (t'',c)
        else (t, Unchanged)
      end
  | Tconstr(p, tl, _abbrev) ->
      (* Must check recursion on constructors, since we do not always
         expand them *)
      let tt = Transient_expr.repr t in
      if memq_warn tt visited then (t, Unchanged) else
      let visited = tt :: visited in
      begin try
        let decl = Env.find_type p env in
        if level = 0 && generic_abbrev env p && safe_abbrev env t
        && not (has_constr_row' env t)
        then warn := true;
        let tl' =
          List.map2
            (fun v t ->
              let (co,cn) = Variance.get_upper v in
              if cn then
                if co then (t, Unchanged)
                else build_subtype env visited loops (not posi) level t
              else
                if co then build_subtype env visited loops posi level t
                else (newvar (Jkind.Builtin.value
                                ~why:(Unknown "build_subtype 3")),
                      Changed))
            decl.type_variance tl
        in
        let c = collect tl' in
        if c > Unchanged then (newconstr p (List.map fst tl'), c)
        else (t, Unchanged)
      with Not_found ->
        (t, Unchanged)
      end
  | Tvariant row ->
      let tt = Transient_expr.repr t in
      if memq_warn tt visited || not (static_row row) then (t, Unchanged) else
      let level' = pred_enlarge level in
      let visited =
        tt :: if level' < level then [] else filter_visited visited in
      let fields = filter_row_fields false (row_fields row) in
      let fields =
        List.map
          (fun (l,f as orig) -> match row_field_repr f with
            Rpresent None ->
              if posi then
                (l, rf_either_of None), Unchanged
              else
                orig, Unchanged
          | Rpresent(Some t) ->
              let (t', c) = build_subtype env visited loops posi level' t in
              let f =
                if posi && level > 0
                then rf_either_of (Some t')
                else rf_present (Some t')
              in (l, f), c
          | _ -> assert false)
          fields
      in
      let c = collect fields in
      let row =
        create_row ~fields:(List.map fst fields)
          ~more:(newvar (Jkind.Builtin.value ~why:Row_variable))
          ~closed:posi ~fixed:None
          ~name:(if c > Unchanged then None else row_name row)
      in
      (newty (Tvariant row), Changed)
  | Tobject (t1, _) ->
      let tt = Transient_expr.repr t in
      if memq_warn tt visited || opened_object t1 then (t, Unchanged) else
      let level' = pred_enlarge level in
      let visited =
        tt :: if level' < level then [] else filter_visited visited in
      let (t1', c) = build_subtype env visited loops posi level' t1 in
      if c > Unchanged then (newty (Tobject (t1', ref None)), c)
      else (t, Unchanged)
  | Tfield(s, _, t1, t2) (* Always present *) ->
      let (t1', c1) = build_subtype env visited loops posi level t1 in
      let (t2', c2) = build_subtype env visited loops posi level t2 in
      let c = max_change c1 c2 in
      if c > Unchanged then (newty (Tfield(s, field_public, t1', t2')), c)
      else (t, Unchanged)
  | Tquote t1 ->
      let (t1', c) =
        build_subtype (incr_stage env) visited loops posi level t1
      in
      if c > Unchanged then (newty (Tquote t1'), c)
      else (t, Unchanged)
  | Tsplice t1 ->
      let (t1', c) =
        build_subtype (decr_stage env) visited loops posi level t1
      in
      if c > Unchanged then (newty (Tsplice t1'), c)
      else (t, Unchanged)
  | Tquote_eval t1 ->
      let (t1', c) =
        build_subtype (incr_stage env) visited loops posi level t1
      in
      if c > Unchanged then (newty (Tquote_eval t1'), c)
      else (t, Unchanged)
  | Tbox t1 ->
      let (t1', c) = build_subtype env visited loops posi level t1 in
      if c > Unchanged then (newty (Tbox t1'), c)
      else (t, Unchanged)
  | Tnil ->
      if posi then
        let v = newvar (Jkind.Builtin.value ~why:Tnil) in
        (v, Changed)
      else begin
        warn := true;
        (t, Unchanged)
      end
  | Tsubst _ | Tlink _ ->
      assert false
  | Tpoly(t1, tl) ->
      let (t1', c) = build_subtype env visited loops posi level t1 in
      if c > Unchanged then (newty (Tpoly(t1', tl)), c)
      else (t, Unchanged)
  | Trepr(t1, tl) ->
      let (t1', c) = build_subtype env visited loops posi level t1 in
      if c > Unchanged then (newty (Trepr(t1', tl)), c)
      else (t, Unchanged)
  | Tunivar _ | Tpackage _ | Tof_kind _ -> (t, Unchanged)

and build_subtype_tuple env visited loops posi level t labeled_tlist
      constructor =
  let tt = Transient_expr.repr t in
  if memq_warn tt visited then (t, Unchanged) else
  let visited = tt :: visited in
  let labels, tlist = List.split labeled_tlist in
  let tlist' =
    List.map (build_subtype env visited loops posi level) tlist
  in
  let c = collect tlist' in
  if c > Unchanged then
    (newty (constructor (List.combine labels (List.map fst tlist'))), c)
  else (t, Unchanged)


let enlarge_type env ty =
  warn := false;
  (* [level = 4] allows 2 expansions involving objects/variants *)
  let (ty', _) = build_subtype env [] [] true 4 ty in
  (ty', !warn)

(**** Check whether a type is a subtype of another type. ****)

(*
    During the traversal, a trace of visited types is maintained. It
    is printed in case of error.
    Constraints (pairs of types that must be equals) are accumulated
    rather than being enforced straight. Indeed, the result would
    otherwise depend on the order in which these constraints are
    enforced.
    A function enforcing these constraints is returned. That way, type
    variables can be bound to their actual values before this function
    is called (see Typecore).
    Only well-defined abbreviations are expanded (hence the tests
    [generic_abbrev ...]).
*)

let subtypes = TypePairs.create 17

let subtype_error ~env ~trace ~unification_trace =
  raise (Subtype (Subtype.error
                    ~trace:(expand_subtype_trace env (List.rev trace))
                    ~unification_trace))

let subtype_mode_with_locality env trace a1 a2 =
  match With_locality.submode a1 a2 with
  | Ok () -> ()
  | Error _ -> subtype_error ~env ~trace ~unification_trace:[]

let rec subtype_rec env trace t1 t2 cstrs =
  if eq_type t1 t2 then cstrs else

  if TypePairs.mem subtypes (t1, t2) then
    cstrs
  else begin
    TypePairs.add subtypes (t1, t2);
    match (get_desc t1, get_desc t2) with
      (Tvar _, _) | (_, Tvar _) ->
        (trace, t1, t2, !univar_pairs)::cstrs
    | (Tarrow((l1,a1,r1), t1, u1, _),
       Tarrow((l2,a2,r2), t2, u2, _))
      when compatible_labels ~in_pattern_mode:false l1 l2 ->
        let cstrs =
          subtype_rec
            env
            (Subtype.Diff {got = t2; expected = t1} :: trace)
            t2 t1
            cstrs
        in
        let a2 = cross_left_with_locality env t2 a2 in
        subtype_mode_with_locality env trace a2 a1;
        let r2 = cross_right_with_locality_ret env u2 r2 in
        subtype_mode_with_locality env trace r1 r2;
        subtype_rec
          env
          (Subtype.Diff {got = u1; expected = u2} :: trace)
          u1 u2
          cstrs
    | (Ttuple tl1, Ttuple tl2) ->
        subtype_labeled_list env trace tl1 tl2 cstrs
    | (Tunboxed_tuple tl1, Tunboxed_tuple tl2) ->
        subtype_labeled_list env trace tl1 tl2 cstrs
    | (Tconstr(p1, [], _), Tconstr(p2, [], _)) when Path.same p1 p2 ->
        cstrs
    | (Tconstr(p1, _tl1, _abbrev1), _)
      when generic_abbrev env p1 && safe_abbrev env t1 ->
        subtype_rec env trace (expand_abbrev env t1) t2 cstrs
    | (_, Tconstr(p2, _tl2, _abbrev2))
      when generic_abbrev env p2 && safe_abbrev env t2 ->
        subtype_rec env trace t1 (expand_abbrev env t2) cstrs
    | (Tconstr(p1, tl1, _), Tconstr(p2, tl2, _)) when Path.same p1 p2 ->
        begin try
          let decl = Env.find_type p1 env in
          List.fold_left2
            (fun cstrs v (t1, t2) ->
              let (co, cn) = Variance.get_upper v in
              if co then
                if cn then
                  (trace, newty2 ~level:(get_level t1) (Ttuple[None, t1]),
                   newty2 ~level:(get_level t2) (Ttuple[None, t2]),
                   !univar_pairs)
                  :: cstrs
                else
                  subtype_rec
                    env
                    (Subtype.Diff {got = t1; expected = t2} :: trace)
                    t1 t2
                    cstrs
              else
                if cn
                then
                  subtype_rec
                    env
                    (Subtype.Diff {got = t2; expected = t1} :: trace)
                    t2 t1
                    cstrs
                else cstrs)
            cstrs decl.type_variance (List.combine tl1 tl2)
        with Not_found ->
          (trace, t1, t2, !univar_pairs)::cstrs
        end
    | (Tconstr(p1, _, _), _)
      when generic_private_abbrev env p1 && safe_abbrev_opt env t1 ->
        subtype_rec env trace (expand_abbrev_opt env t1) t2 cstrs
(*  | (_, Tconstr(p2, _, _)) when generic_private_abbrev false env p2 ->
        subtype_rec env trace t1 (expand_abbrev_opt env t2) cstrs *)
    | (Tobject (f1, _), Tobject (f2, _))
      when is_Tvar (object_row f1) && is_Tvar (object_row f2) ->
        (* Same row variable implies same object. *)
        (trace, t1, t2, !univar_pairs)::cstrs
    | (Tobject (f1, _), Tobject (f2, _)) ->
        subtype_fields env trace f1 f2 cstrs
    | (Tvariant row1, Tvariant row2) ->
        begin try
          subtype_row env trace row1 row2 cstrs
        with Exit ->
          (trace, t1, t2, !univar_pairs)::cstrs
        end
    | (Tpoly (u1, []), Tpoly (u2, [])) ->
        subtype_rec env trace u1 u2 cstrs
    | (Tpoly (u1, tl1), Tpoly (u2, [])) ->
        let u1' = instance_poly tl1 u1 in
        subtype_rec env trace u1' u2 cstrs
    | (Tpoly (u1, tl1), Tpoly (u2,tl2)) ->
        begin try
          enter_poly env u1 tl1 u2 tl2
            (fun t1 t2 -> subtype_rec env trace t1 t2 cstrs)
        with Escape _ ->
          (trace, t1, t2, !univar_pairs)::cstrs
        end
    | (Trepr (u1, sort_vars1), Trepr (u2, sort_vars2)) ->
        (* For layout-polymorphic types, establish correspondence between
           sort variables positionally, then check subtype on the bodies. *)
        (try
          let pairs = List.combine sort_vars1 sort_vars2 in
          Jkind_types.Sort.enter_repr pairs
            (fun () -> subtype_rec env trace u1 u2 cstrs)
        with Invalid_argument _ -> (trace, t1, t2, !univar_pairs)::cstrs)
    | (Tpackage pack1, Tpackage pack2) ->
        subtype_package env trace (get_level t1) pack1
          (get_level t2) pack2 cstrs
    | (Tquote t1, Tquote t2) ->
         subtype_rec (incr_stage env) trace t1 t2 cstrs
    | (Tsplice t1, Tsplice t2) ->
         subtype_rec (decr_stage env) trace t1 t2 cstrs
    | (Tquote_eval t1, Tquote_eval t2) ->
         subtype_rec (incr_stage env) trace t1 t2 cstrs
    | (Tbox t1, Tbox t2) ->
         subtype_rec
           env
           (Subtype.Diff {got = t1; expected = t2} :: trace)
           t1 t2
           cstrs
    | (_, _) ->
        (trace, t1, t2, !univar_pairs)::cstrs
  end

and subtype_labeled_list env trace labeled_tl1 labeled_tl2 cstrs =
  if 0 <> List.compare_lengths labeled_tl1 labeled_tl2 then
    subtype_error ~env ~trace ~unification_trace:[];
  List.fold_left2
    (fun cstrs (label1, ty1) (label2, ty2) ->
      if not (Option.equal String.equal label1 label2) then
        subtype_error ~env ~trace ~unification_trace:[];
      subtype_rec
        env
        (Subtype.Diff { got = ty1; expected = ty2 } :: trace)
        ty1 ty2
        cstrs)
    cstrs labeled_tl1 labeled_tl2

and subtype_package env trace lvl1 pack1 lvl2 pack2 cstrs =
  try
    let ntl1 = complete_type_list env pack2.pack_cstrs lvl1 pack1
    and ntl2 =
      complete_type_list env pack1.pack_cstrs lvl2 pack2
        ~allow_absent:true in
    let cstrs' =
      List.map
        (fun (n2,t2) -> (trace, List.assoc n2 ntl1, t2, !univar_pairs))
        ntl2
    in
    if eq_package_path env pack1.pack_path pack2.pack_path then cstrs' @ cstrs
    else begin
      (* need to check module subtyping *)
      let snap = Btype.snapshot () in
      match List.iter (fun (_, t1, t2, _) -> unify env t1 t2) cstrs' with
      | () when Result.is_ok (!package_subtype env pack1 pack2) ->
        Btype.backtrack snap; cstrs' @ cstrs
      | () | exception Unify _ ->
        Btype.backtrack snap; raise Not_found
    end
  with Not_found ->
    (trace, newty (Tpackage pack1), newty (Tpackage pack2), !univar_pairs)
      ::cstrs

and subtype_fields env trace ty1 ty2 cstrs =
  (* Assume that either rest1 or rest2 is not Tvar *)
  let (fields1, rest1) = flatten_fields ty1 in
  let (fields2, rest2) = flatten_fields ty2 in
  let (pairs, miss1, miss2) = associate_fields fields1 fields2 in
  let cstrs =
    if get_desc rest2 = Tnil then cstrs else
    if miss1 = [] then
      subtype_rec
        env
        (Subtype.Diff {got = rest1; expected = rest2} :: trace)
        rest1 rest2
        cstrs
    else
      (trace, build_fields (get_level ty1) miss1 rest1, rest2,
       !univar_pairs) :: cstrs
  in
  let cstrs =
    if miss2 = [] then cstrs else
    (trace, rest1, build_fields (get_level ty2) miss2
                     (newvar (Jkind.Builtin.value ~why:Object_field)),
     !univar_pairs) :: cstrs
  in
  List.fold_left
    (fun cstrs (_, _k1, t1, _k2, t2) ->
       (* These fields are always present *)
       subtype_rec
         env
         (Subtype.Diff {got = t1; expected = t2} :: trace)
         t1 t2
         cstrs)
    cstrs pairs

and subtype_row env trace row1 row2 cstrs =
  let Row {fields = row1_fields; more = more1; closed = row1_closed} =
    row_repr row1 in
  let Row {fields = row2_fields; more = more2; closed = row2_closed} =
    row_repr row2 in
  let r1, r2, pairs =
    merge_row_fields row1_fields row2_fields in
  let r1 = if row2_closed then filter_row_fields false r1 else r1 in
  let r2 = if row1_closed then filter_row_fields false r2 else r2 in
  match get_desc more1, get_desc more2 with
    Tconstr(p1,_,_), Tconstr(p2,_,_) when Path.same p1 p2 ->
      subtype_rec
        env
        (Subtype.Diff {got = more1; expected = more2} :: trace)
        more1 more2
        cstrs
  | (Tvar _|Tconstr _|Tnil), (Tvar _|Tconstr _|Tnil)
    when row1_closed && r1 = [] ->
      List.fold_left
        (fun cstrs (l,f1,f2) ->
          match row_field_repr f1, row_field_repr f2 with
            (Rpresent None|Reither(true,_,_)), Rpresent None ->
              cstrs
          | Rpresent(Some t1), Rpresent(Some t2) ->
              subtype_rec
                env
                (Subtype.Diff {got = t1; expected = t2} :: trace)
                t1 t2
                cstrs
          | Reither(false, t1::_, _), Rpresent(Some t2) ->
              subtype_rec
                env
                (Subtype.Diff {got = t1; expected = t2} :: trace)
                t1 t2
                cstrs
          | Rabsent, _ -> cstrs
          | Rpresent None, Rpresent (Some _)
          | Rpresent (Some _), Rpresent None ->
              subtype_error ~env ~trace
                ~unification_trace:[Variant (Incompatible_types_for l)]
          | _ ->
              raise Exit)
        cstrs pairs
  | Tunivar _, Tunivar _
    when row1_closed = row2_closed && r1 = [] && r2 = [] ->
      let cstrs =
        subtype_rec
          env
          (Subtype.Diff {got = more1; expected = more2} :: trace)
          more1 more2
          cstrs
      in
      List.fold_left
        (fun cstrs (_,f1,f2) ->
          match row_field_repr f1, row_field_repr f2 with
            Rpresent None, Rpresent None
          | Reither(true,[],_), Reither(true,[],_)
          | Rabsent, Rabsent ->
              cstrs
          | Rpresent(Some t1), Rpresent(Some t2)
          | Reither(false,[t1],_), Reither(false,[t2],_) ->
              subtype_rec
                env
                (Subtype.Diff {got = t1; expected = t2} :: trace)
                t1 t2
                cstrs
          | _ -> raise Exit)
        cstrs pairs
  | _ ->
      raise Exit

let subtype env ty1 ty2 =
  TypePairs.clear subtypes;
  with_univar_pairs [] (fun () ->
    (* Build constraint set. *)
    let cstrs =
      subtype_rec env [Subtype.Diff {got = ty1; expected = ty2}] ty1 ty2 []
    in
    TypePairs.clear subtypes;
    (* Enforce constraints. *)
    function () ->
      List.iter
        (function (trace0, t1, t2, pairs) ->
           try unify_pairs env t1 t2 pairs with Unify {trace} ->
           subtype_error
             ~env
             ~trace:trace0
             ~unification_trace:(List.tl trace))
        (List.rev cstrs))

                              (*******************)
                              (*  Miscellaneous  *)
                              (*******************)

(* Utility for printing. The resulting type is not used in computation. *)
let rec unalias_object ty =
  let level = get_level ty in
  match get_desc ty with
    Tfield (s, k, t1, t2) ->
      newty2 ~level (Tfield (s, k, t1, unalias_object t2))
  | Tvar _ | Tnil as desc ->
      newty2 ~level desc
  | Tunivar _ ->
      ty
  | Tconstr _ ->
      newvar2 level (Jkind.Builtin.any ~why:Dummy_jkind)
  | _ ->
      assert false

let unalias ty =
  let level = get_level ty in
  match get_desc ty with
    Tvar _ | Tunivar _ ->
      ty
  | Tvariant row ->
      let Row {fields; more; name; fixed; closed} = row_repr row in
      newty2 ~level
        (Tvariant
           (create_row ~fields ~name ~fixed ~closed ~more:
              (newty2 ~level:(get_level more) (get_desc more))))
  | Tobject (ty, nm) ->
      newty2 ~level (Tobject (unalias_object ty, nm))
  | desc ->
      newty2 ~level desc

(* Return the arity (as for curried functions) of the given type. *)
let rec arity ty =
  match get_desc ty with
    Tarrow(_, _t1, t2, _) -> 1 + arity t2
  | _ -> 0

(* Check for non-generalizable type variables *)
let add_nongen_vars_in_schema =
  let rec loop env ((visited, weak_set) as acc) ty =
    if TypeSet.mem ty visited
    then acc
    else begin
      let visited = TypeSet.add ty visited in
      match get_desc ty with
      | Tvar _ when get_level ty <> generic_level ->
          visited, TypeSet.add ty weak_set
      | Tconstr _ ->
          let (_, unexpanded_candidate) as unexpanded_candidate' =
            fold_type_expr
              (loop env)
              ((fun a _ -> a) [@untested]) (* modes of arrows only *)
              (visited, weak_set)
              ty
          in
          (* Using `==` is okay because `loop` will return the original set
             when it does not change it. Similarly, `TypeSet.add` will return
             the original set if the element is already present. *)
          if unexpanded_candidate == weak_set
          then (visited, weak_set)
          else begin
            match
              loop env (visited, weak_set)
                (try_expand_head try_expand_safe env ty)
            with
            | exception Cannot_expand -> unexpanded_candidate'
            | expanded_result -> expanded_result
          end
      | Tfield(_, kind, t1, t2) ->
          let visited, weak_set =
            match field_kind_repr kind with
            | Fpublic -> loop env (visited, weak_set) t1
            | _ -> visited, weak_set
          in
          loop env (visited, weak_set) t2
      | Tvariant row ->
          let visited, weak_set =
            fold_row (loop env) (visited, weak_set) row
          in
          if not (static_row row)
          then loop env (visited, weak_set) (row_more row)
          else (visited, weak_set)
      | _ ->
          fold_type_expr (loop env) (fun a _ -> a) (visited, weak_set) ty
    end
  in
  fun zap_scope env acc ty ->
    remove_mode_and_jkind_variables ~zap_scope ty;
    let _, result = loop env (TypeSet.empty, acc) ty in
    result

(* Return all non-generic variables of [ty]. *)
let nongen_vars_in_schema ~zap_scope env ty =
  let result = add_nongen_vars_in_schema zap_scope env TypeSet.empty ty in
  if TypeSet.is_empty result
  then None
  else Some result

(* Check that all type variables are generalizable *)
(* Use Env.empty to prevent expansion of recursively defined object types;
   cf. typing-poly/poly.ml *)
let nongen_class_type zap_scope =
  let add_nongen_vars_in_schema' zap_scope ty weak_set =
    add_nongen_vars_in_schema zap_scope Env.empty weak_set ty
  in
  let add_nongen_vars_in_schema_fold fold zap_scope m weak_set =
    let f _key (_,_,ty) weak_set =
      add_nongen_vars_in_schema zap_scope Env.empty weak_set ty
    in
    fold f m weak_set
  in
  let rec nongen_class_type zap_scope cty weak_set =
    match cty with
    | Cty_constr (_, params, _) ->
        List.fold_left
          (add_nongen_vars_in_schema zap_scope Env.empty)
          weak_set
          params
    | Cty_signature sign ->
        weak_set
        |> add_nongen_vars_in_schema' zap_scope sign.csig_self
        |> add_nongen_vars_in_schema' zap_scope sign.csig_self_row
        |> add_nongen_vars_in_schema_fold Meths.fold zap_scope sign.csig_meths
        |> add_nongen_vars_in_schema_fold Vars.fold zap_scope sign.csig_vars
    | Cty_arrow (_, ty, cty) ->
        add_nongen_vars_in_schema' zap_scope ty weak_set
        |> nongen_class_type zap_scope cty
  in
  nongen_class_type zap_scope

let nongen_class_declaration zap_scope cty =
  List.fold_left
    (add_nongen_vars_in_schema zap_scope Env.empty)
    TypeSet.empty
    cty.cty_params
  |> nongen_class_type zap_scope cty.cty_type

let nongen_vars_in_class_declaration cty =
  let result = Mode.With_locality.with_zap_scope (fun ~zap_scope ->
    nongen_class_declaration zap_scope cty) in
  if TypeSet.is_empty result
  then None
  else Some result

(* Normalize a type before printing, saving... *)
(* Cannot use mark_type because deep_occur uses it too *)
let rec normalize_type_rec mark ty =
  if try_mark_node mark ty then begin
    let tm = row_of_type ty in
    begin if not (is_Tconstr ty) && is_constr_row ~allow_ident:false tm then
      match get_desc tm with (* PR#7348 *)
        Tconstr (Path.Pdot(m,i), tl, _abbrev) ->
          let i' = String.sub i 0 (String.length i - 4) in
          set_type_desc ty (Tconstr(Path.Pdot(m,i'), tl, ref Mnil))
      | _ -> assert false
    else match get_desc ty with
    | Tvariant row ->
      let Row {fields = orig_fields; more; name; fixed; closed} =
        row_repr row in
      let fields = List.map
          (fun (l,f) ->
            l,
            match row_field_repr f with Reither(b, ty::(_::_ as tyl), m) ->
              let tyl' =
                List.fold_left
                  (fun tyl ty ->
                     let eq ty' =
                       is_equal (Env.enter_future Env.empty) false [ty] [ty']
                     in
                     if List.exists eq tyl
                     then tyl
                     else ty::tyl)
                  [ty] tyl
              in
              if List.length tyl' <= List.length tyl then
                rf_either (List.rev tyl') ~use_ext_of:f ~no_arg:b ~matched:m
              else f
            | _ -> f)
          orig_fields in
      let fields =
        List.sort (fun (p,_) (q,_) -> compare p q)
          (List.filter (fun (_,fi) -> row_field_repr fi <> Rabsent) fields) in
      set_type_desc ty (Tvariant
                          (create_row ~fields ~more ~name ~fixed ~closed))
    | Tobject (fi, nm) ->
        begin match !nm with
        | None -> ()
        | Some (n, v :: l) ->
            if deep_occur_list ty l
            then
              (* The abbreviation may be hiding something, so remove it *)
              set_name nm None
            else
            begin match get_desc v with
            | Tvar _ | Tunivar _ -> ()
            | Tnil -> set_type_desc ty (Tconstr (n, l, ref Mnil))
            | _    -> set_name nm None
            end
        | _ ->
            fatal_error "Ctype.normalize_type_rec" [@untested]
        end;
        let level = get_level fi in
        if level < lowest_level then () [@untested] (* levels never are *)
        else
        let fields, row = flatten_fields fi in
        let fi' = build_fields level fields row in
        set_type_desc fi (get_desc fi')
    | _ -> ()
    end;
    iter_type_expr (normalize_type_rec mark) (Fun.const ()) ty;
  end

let normalize_type ty =
  with_type_mark (fun mark -> normalize_type_rec mark ty)


                              (*************************)
                              (*  Remove dependencies  *)
                              (*************************)


(*
   Variables are left unchanged. Other type nodes are duplicated, with
   levels set to generic level.
   We cannot use Tsubst here, because unification may be called by
   expand_abbrev.
*)

let nondep_hash     = TypeHash.create 47
let nondep_variants = TypeHash.create 17
let clear_hash ()   =
  TypeHash.clear nondep_hash; TypeHash.clear nondep_variants

(* The [desc_of_const] parameter lets this work on both [jkind_desc]s and
   [jkind_const_desc]s. *)
let rec nondep_jkind_desc_base env ids ~desc_of_const jkind_desc =
  match jkind_desc.base with
  | Kconstr (p, _sa, _op) -> begin
      match Path.find_free_opt ids p with
      | None -> jkind_desc
      | Some id ->
        match Jkind.Const.expand_once env jkind_desc with
        | None -> raise (Nondep_cannot_erase id)
        | Some jkind ->
          nondep_jkind_desc_base env ids ~desc_of_const (desc_of_const jkind)
      end
  | Layout _ ->
    (* Nothing to do here because there are no paths in layouts (yet?). *)
    jkind_desc

let nondep_jkind_const_desc_base env ids jkind_desc =
  nondep_jkind_desc_base env ids ~desc_of_const:(fun x -> x) jkind_desc

let nondep_jkind_desc_base env ids jkind_desc =
  nondep_jkind_desc_base env ids
      ~desc_of_const:Jkind.Base_and_axes.jkind_desc_of_const jkind_desc

let nondep_jkind_base env ids jkind =
  let jkind_desc = nondep_jkind_desc_base env ids jkind.jkind in
  if jkind_desc == jkind.jkind then jkind else { jkind with jkind = jkind_desc }

let rec nondep_type_rec ?(expand_private=false) env ids ty =
  let try_expand env t =
    if expand_private then try_expand_safe_opt env t
    else try_expand_safe env t
  in
  try TypeHash.find nondep_hash ty
  with Not_found ->
  match get_desc ty with
  | Tvar {name; jkind} ->
    let jkind' = nondep_jkind_base env ids jkind in
    if jkind' == jkind then ty
    else if get_level ty = generic_level then
      let ty' =
        newty3 ~level:(get_level ty) ~scope:(get_scope ty)
          (Tvar {name; jkind = jkind'})
      in
      TypeHash.add nondep_hash ty ty';
      ty'
    else Misc.fatal_error "Ctype.nondep_type_rec: weak variable copy"
  | Tunivar {name; jkind} ->
    let jkind' = nondep_jkind_base env ids jkind in
    if jkind' == jkind then ty else
    let ty' =
      newty3 ~level:(get_level ty) ~scope:(get_scope ty)
        (Tunivar {name; jkind = jkind'})
    in
    TypeHash.add nondep_hash ty ty';
    ty'
  | _ ->
    let ty' = newgenstub ~scope:(get_scope ty)
                (Jkind.Builtin.any ~why:Dummy_jkind) in
    TypeHash.add nondep_hash ty ty';
    match
      match get_desc ty with
      | Tconstr(p, tl, _abbrev) as desc ->
          begin try
            (* First, try keeping the same type constructor p *)
            match Path.find_free_opt ids p with
            | Some id ->
               raise (Nondep_cannot_erase id)
            | None ->
               Tconstr(p, List.map (nondep_type_rec env ids) tl, ref Mnil)
          with (Nondep_cannot_erase _) as exn ->
            (* If that doesn't work, try expanding abbrevs *)
            try Tlink (nondep_type_rec ~expand_private env ids
                         (try_expand env (newty2 ~level:(get_level ty) desc)))
              (*
                 The [Tlink] is important. The expanded type may be a
                 variable, or may not be completely copied yet
                 (recursive type), so one cannot just take its
                 description.
               *)
            with Cannot_expand -> raise exn
          end
      | Tpackage pack when Path.exists_free ids pack.pack_path ->
          let p' = normalize_package_path env pack.pack_path in
          begin match Path.find_free_opt ids p' with
          | Some id -> raise (Nondep_cannot_erase id)
          | None ->
            let nondep_field_rec (n, ty) = (n, nondep_type_rec env ids ty) in
            Tpackage {
              pack_path = p';
              pack_cstrs = List.map nondep_field_rec pack.pack_cstrs
            }
          end
      | Tobject (t1, name) ->
          Tobject (nondep_type_rec env ids t1,
                 ref (match !name with
                        None -> None
                      | Some (p, tl) ->
                          if Path.exists_free ids p then None
                          else Some (p, List.map (nondep_type_rec env ids) tl)))
      | Tvariant row ->
          let more = row_more row in
          (* We must keep sharing according to the row variable *)
          begin try
            let ty2 = TypeHash.find nondep_variants more in
            (* This variant type has been already copied *)
            TypeHash.add nondep_hash ty ty2;
            Tlink ty2
          with Not_found ->
            (* Register new type first for recursion *)
            TypeHash.add nondep_variants more ty';
            let static = static_row row in
            let more' =
              if static then newgenty Tnil else nondep_type_rec env ids more
            in
            (* Return a new copy *)
            let row =
              copy_row (nondep_type_rec env ids) true row true more' in
            match row_name row with
              Some (p, _tl) when Path.exists_free ids p ->
                Tvariant (set_row_name row None)
            | _ -> Tvariant row
          end
      | Tof_kind jk ->
          let jk = nondep_jkind_base env ids jk in
          (* CR layouts v2.8: This should be done with a proper nondep_jkind.
             Internal ticket 5113. *)
          Tof_kind (Jkind.map_type_expr (nondep_type_rec env ids) jk)
      | desc -> copy_type_desc (nondep_type_rec env ids) Fun.id desc
    with
    | desc ->
      Transient_expr.set_stub_desc ty' desc;
      ty'
    | exception e ->
      TypeHash.remove nondep_hash ty;
      raise e

let nondep_type env id ty =
  try
    let ty' = nondep_type_rec env id ty in
    clear_hash ();
    ty'
  with Nondep_cannot_erase _ as exn ->
    clear_hash ();
    raise exn

let () = nondep_type' := nondep_type

(* Preserve sharing inside type declarations. *)
let rec nondep_type_decl env mid is_covariant decl =
  try
    let params = List.map (nondep_type_rec env mid) decl.type_params in
    let tk =
      try map_kind (nondep_type_rec env mid) decl.type_kind
      with Nondep_cannot_erase _ when is_covariant -> Type_abstract Definition
    and tm, priv =
      match decl.type_manifest with
      | None -> None, decl.type_private
      | Some ty ->
          try Some (nondep_type_rec env mid ty), decl.type_private
          with Nondep_cannot_erase _ when is_covariant ->
            clear_hash ();
            try Some (nondep_type_rec ~expand_private:true env mid ty),
                Private
            with Nondep_cannot_erase _ ->
              None, decl.type_private
    and jkind =
      let jkind = nondep_jkind_base env mid decl.type_jkind in
      try Jkind.map_type_expr (nondep_type_rec env mid) jkind
      (* CR layouts v2.8: This should be done with a proper nondep_jkind.
         Internal ticket 5113. *)
      with Nondep_cannot_erase _ as err when is_covariant ->
        let context = mk_jkind_context_check_principal env in
        match Jkind.round_up ~context env jkind with
        | None -> raise err
        | Some jkind -> jkind |> Jkind.disallow_right
    in
    clear_hash ();
    let priv =
      match tm with
      | Some ty when Btype.has_constr_row ty -> Private
      | _ -> priv
    in
    let type_unboxed_version =
      Option.map
        (nondep_type_decl env mid is_covariant) decl.type_unboxed_version
    in
    { type_params = params;
      type_arity = decl.type_arity;
      type_kind = tk;
      type_jkind = jkind;
      type_ikind = Types.ikinds_todo "nondep_type_decl";
      type_manifest = tm;
      type_private = priv;
      type_variance = decl.type_variance;
      type_separability = decl.type_separability;
      type_is_newtype = false;
      type_expansion_scope = Btype.lowest_level;
      type_loc = decl.type_loc;
      type_attributes = decl.type_attributes;
      type_unboxed_default = decl.type_unboxed_default;
      type_uid = decl.type_uid;
      type_unboxed_version;
    }
  with Nondep_cannot_erase _ as exn ->
    clear_hash ();
    raise exn

(* Preserve sharing inside extension constructors. *)
let nondep_extension_constructor env ids ext =
  try
    let type_path, type_params =
      match Path.find_free_opt ids ext.ext_type_path with
      | Some id ->
        begin
          let ty =
            newgenty (Tconstr(ext.ext_type_path, ext.ext_type_params, ref Mnil))
          in
          let ty' = nondep_type_rec env ids ty in
            match get_desc ty' with
                Tconstr(p, tl, _) -> p, tl
              | _ ->
                (* Unreachable: the type of an extension constructor is an
                   extensible variant, which only expands to type
                   constructors *)
                raise (Nondep_cannot_erase id) [@untested]
        end
      | None ->
        let type_params =
          List.map (nondep_type_rec env ids) ext.ext_type_params
        in
          ext.ext_type_path, type_params
    in
    let args = map_type_expr_cstr_args (nondep_type_rec env ids) ext.ext_args in
    let ret_type = Option.map (nondep_type_rec env ids) ext.ext_ret_type in
      clear_hash ();
      { ext_type_path = type_path;
        ext_type_params = type_params;
        ext_args = args;
        ext_shape = ext.ext_shape;
        ext_constant = ext.ext_constant;
        ext_ret_type = ret_type;
        ext_private = ext.ext_private;
        ext_attributes = ext.ext_attributes;
        ext_loc = ext.ext_loc;
        ext_uid = ext.ext_uid;
      }
  with Nondep_cannot_erase _ as exn ->
    clear_hash ();
    raise exn


(* Preserve sharing inside class types. *)
let nondep_class_signature env id sign =
  { csig_self = nondep_type_rec env id sign.csig_self;
    csig_self_row = nondep_type_rec env id sign.csig_self_row;
    csig_vars =
      Vars.map (function (m, v, t) -> (m, v, nondep_type_rec env id t))
        sign.csig_vars;
    csig_meths =
      Meths.map (function (p, v, t) -> (p, v, nondep_type_rec env id t))
        sign.csig_meths }

let rec nondep_class_type env ids =
  function
    Cty_constr (p, _, cty) when Path.exists_free ids p ->
      nondep_class_type env ids cty
  | Cty_constr (p, tyl, cty) ->
      Cty_constr (p, List.map (nondep_type_rec env ids) tyl,
                   nondep_class_type env ids cty)
  | Cty_signature sign ->
      Cty_signature (nondep_class_signature env ids sign)
  | Cty_arrow (l, ty, cty) ->
      Cty_arrow (l, nondep_type_rec env ids ty, nondep_class_type env ids cty)

let nondep_class_declaration env ids decl =
  assert (not (Path.exists_free ids decl.cty_path));
  let decl =
    { cty_params = List.map (nondep_type_rec env ids) decl.cty_params;
      cty_variance = decl.cty_variance;
      cty_type = nondep_class_type env ids decl.cty_type;
      cty_path = decl.cty_path;
      cty_new =
        begin match decl.cty_new with
          None    -> None
        | Some ty -> Some (nondep_type_rec env ids ty)
        end;
      cty_loc = decl.cty_loc;
      cty_attributes = decl.cty_attributes;
      cty_uid = decl.cty_uid;
    }
  in
  clear_hash ();
  decl

let nondep_cltype_declaration env ids decl =
  assert (not (Path.exists_free ids decl.clty_path));
  let decl =
    { clty_params = List.map (nondep_type_rec env ids) decl.clty_params;
      clty_variance = decl.clty_variance;
      clty_type = nondep_class_type env ids decl.clty_type;
      clty_path = decl.clty_path;
      clty_hash_type = nondep_type_decl env ids false decl.clty_hash_type ;
      clty_loc = decl.clty_loc;
      clty_attributes = decl.clty_attributes;
      clty_uid = decl.clty_uid;
    }
  in
  clear_hash ();
  decl

let nondep_jkind_declaration env ids decl =
  match decl.jkind_manifest with
  | None -> decl
  | Some jkind ->
    (* As the manifest of a jkind decl is lr, we need not worry about with
       bounds here. *)
    let jkind_manifest = nondep_jkind_const_desc_base env ids jkind in
    if jkind_manifest == jkind
    then decl
    else { decl with jkind_manifest = Some jkind_manifest }

(* collapse conjunctive types in class parameters *)
let rec collapse_conj env visited ty =
  let id = get_id ty in
  if List.memq id visited then () else
  let visited = id :: visited in
  match get_desc ty with
    Tvariant row ->
      List.iter
        (fun (_l,fi) ->
          match row_field_repr fi with
            Reither (_c, t1::(_::_ as tl), _m) ->
              List.iter (unify env t1) tl
          | _ ->
              ())
        (row_fields row);
      iter_row (collapse_conj env visited) row
  | _ ->
      iter_type_expr_with_stages
        (fun env -> collapse_conj env visited) env (Fun.const ()) ty

let collapse_conj_params env params =
  List.iter (collapse_conj env []) params

let same_constr env t1 t2 =
  let t1 = expand_head env t1 in
  let t2 = expand_head env t2 in
  match get_desc t1, get_desc t2 with
  | Tconstr (p1, _, _), Tconstr (p2, _, _) -> Path.same p1 p2
  | _ -> false

let () =
  Env.same_constr := same_constr

(* For use with ocamldebug *)
type global_state =
  { current_level : int ref;
    nongen_level : int ref;
    global_level : int ref;
  }

let global_state : global_state =
  { current_level;
    nongen_level;
    global_level;
  }

let[@untested] print_global_state fmt global_state = (* Debugging only. *)
  let print_field fmt s r = Format.fprintf fmt "%s = %d;@;" s !r in
  let print_fields fmt { current_level; nongen_level; global_level; } =
    print_field fmt "current_level" current_level;
    print_field fmt "nongen_level" nongen_level;
    print_field fmt "global_level" global_level;
  in
  Format.fprintf fmt "@[<1>{@;%a}@]" print_fields global_state

              (*******************************)
              (* checking declaration jkinds *)
              (* this is down here so it can use [is_equal] *)

(* CR layouts v2.8: Passing this function everywhere is annoying. Instead,
   it would be good just to use mutation to make this accessible in jkind.ml.
   The problem is that Env depends on Jkind, and so the type of [type_equal]
   can't be written in Jkind. It's possible that, after jkind.ml is broken up,
   this problem goes away, because the dependency from Env to Jkind is pretty
   minimal. Internal ticket 3339. *)
let type_equal env ty1 ty2 = is_equal env false [ty1] [ty2]
let () = type_equal' := type_equal

let check_decl_jkind env decl jkind =
  (* CR layouts v2.8: This could use an algorithm like [constrain_type_jkind]
     to expand only as much as needed, but the l/l subtype algorithm is tricky,
     and so we leave this optimization for later. Internal ticket 5114. *)
  let type_equal = type_equal env in
  let type_jkind_purely = type_jkind_purely env in
  let context = mk_jkind_context_always_principal env in
  (* CR layouts v2.8: When we have [layout_of], this logic should move to the
     place where [type_jkind] is set. But for now, it has to be here, because we
     want this in module inclusion but not other places (because substitutions
     won't improve the layout). Internal ticket 2912. *)
  (* CR layouts v2.8: This improvement ignores types with both [@@unboxed]
     and [@@unsafe_allow_any_mode_crossing], because the stdlib didn't build
     otherwise. But we really shouldn't allow mixing those two features, and
     so instead of trying to get to the bottom of it, I'm just punting.
     Internal ticket 4349. *)
  let decl_jkind = match decl.type_kind, decl.type_manifest with
    | Type_abstract _, Some inner_ty ->
      Jkind.for_abbreviation ~type_jkind_purely
        Jkind.Unboxed_field_transformation.id inner_ty
    (* These next cases are more properly rule TK_UNBOXED from kind-inference.md
       (not rule FIND_ABBREV, as documented with [Jkind.for_abbreviation]), but
       they should be fine here. This will all get fixed up later with the
       above CRs. *)
    | Type_record (
        [{ ld_type = inner_ty; ld_modalities = modality }],
        Record_unboxed, None), _
    | Type_variant (
        [{ cd_args =
             (Cstr_tuple [{ ca_type = inner_ty;
                            ca_modalities = modality }] |
              Cstr_record [{ ld_type = inner_ty;
                             ld_modalities = modality }]) }],
        Variant_unboxed, None), _ ->
      Jkind.for_abbreviation ~type_jkind_purely
        (Jkind.Unboxed_field_transformation.of_modality modality)
        inner_ty
    (* Unboxed records may additionally have [mutable] labels *)
    | Type_record_unboxed_product ([lbl], _, None), _ ->
      Jkind.for_abbreviation ~type_jkind_purely
        (Jkind.Unboxed_field_transformation.of_label lbl) lbl.ld_type
    | _ -> decl.type_jkind
  in
  match
    Ikind.sub_jkind_l
      ~origin:
        (Format.asprintf "ctype:decl %a" Location.print_loc decl.type_loc)
      ~type_equal ~context env decl_jkind jkind
  with
  | Ok () -> Ok ()
  | Error _ as err ->
    match decl.type_manifest with
    | None -> err
    | Some ty ->
      let ty_jkind = type_jkind env ty in
      match
        Ikind.sub_jkind_l
          ~origin:
            (Format.asprintf "ctype:manifest %a"
               Location.print_loc decl.type_loc)
          ~type_equal ~context env ty_jkind jkind
      with
      | Ok () -> Ok ()
      | Error _ as err -> err

let constrain_decl_jkind env decl jkind =
  (* CR layouts v2.8: This will need to be deeply reimplemented. Internal
     ticket 5115. *)
  match Jkind.try_allow_r jkind with
  (* This case is sad, because it can't refine type variables. Hence
     the need for reimplementation. Hopefully no one hits this for
     a while. *)
  | None ->
    check_decl_jkind env decl jkind
  | Some jkind ->
    let type_equal = type_equal env in
    let context = mk_jkind_context_always_principal env in
    match
      (* Use Ikind when enabled so axis constraints are checked; it falls
         back to [Jkind.sub_or_error] when ikinds are disabled. *)
      Ikind.sub_or_error ~type_equal ~context env
        decl.type_jkind jkind
    with
    | Ok () -> Ok ()
    | Error err ->
        match decl.type_manifest with
        | None -> Error (Ikind.Jkind_error err)
        | Some ty ->
          constrain_type_jkind env ty jkind
          |> Result.map_error (fun err -> Ikind.Jkind_error err)

let exn_constructor_crossing env lid ~args locks =
  let vmode =
    Env.walk_locks ~env ~loc:lid.loc lid.txt ~item:Constructor
      None ((Mode.With_regionality.(disallow_right min)), locks)
  in
  (* Exceptions cross contention and visibility on the monadic side, and
     portability and statefulness on the comonadic side, so we project those
     axes. *)
  let monadic_mode = vmode.monadic in
  let monadic =
    [ monadic_mode
      |> Mode.With_regionality.Monadic.proj Contention
      |> Mode.With_regionality.Monadic.min_with Contention;
      monadic_mode
      |> Mode.With_regionality.Monadic.proj Visibility
      |> Mode.With_regionality.Monadic.min_with Visibility
    ]
    |> Mode.With_regionality.Monadic.join
  in
  let comonadic_source =
    Mode.With_regionality.monadic_to_comonadic_max monadic_mode
  in
  let comonadic =
    [ comonadic_source
      |> Mode.With_regionality.Comonadic.proj Portability
      |> Mode.With_regionality.Comonadic.max_with Portability;
      comonadic_source
      |> Mode.With_regionality.Comonadic.proj Statefulness
      |> Mode.With_regionality.Comonadic.max_with Statefulness
    ]
    |> Mode.With_regionality.Comonadic.meet
  in
  let mode_crossing =
    List.map (
      fun ({ca_type; ca_modalities; _} : Types.constructor_argument) ->
        crossing_of_ty env ~modalities:ca_modalities ca_type
    ) args
    |> List.fold_left Mode.Crossing.join Mode.Crossing.min
  in
  let min_bound =
    { monadic;
      comonadic = Mode.With_regionality.Comonadic.(disallow_right min) }
  in
  let max_bound =
    { comonadic;
      monadic = Mode.With_regionality.Monadic.(disallow_left max)}
  in
  (mode_crossing, min_bound, max_bound)

let check_constructor_crossing ~default_mode ~for_extensible_variant
    env lid tag ~res ~args held_locks =
  match tag with
  | Ordinary _ | Null -> Ok default_mode
  | Extension _ ->
      match get_desc (expand_head env res) with
      | Tconstr (p, _, _) when Path.same Predef.path_exn p ->
          (* Currently, only [exn] is treated specially. *)
          let (mode_crossing, min_bound, max_bound) =
            exn_constructor_crossing env lid ~args held_locks
          in
          for_extensible_variant mode_crossing min_bound max_bound
      | _ -> Ok default_mode

let check_constructor_crossing_creation
    env lid tag ~res ~args held_locks =
  check_constructor_crossing
    ~default_mode:Mode.With_regionality.(disallow_left max)
    ~for_extensible_variant:(fun mode_crossing min_bound max_bound ->
      (* Creating a constructor under a lock is safe if the arguments
         submode on the comonadic axis and cross the monadic axis. *)
      Result.bind
        (Mode.With_regionality.submode
          (Mode.Crossing.apply_left mode_crossing min_bound)
          Mode.With_regionality.(disallow_left min))
        (fun () -> Ok max_bound))
    env lid tag ~res ~args held_locks

let check_constructor_crossing_destruction
    env lid tag ~res ~args held_locks =
  check_constructor_crossing
    ~default_mode:Mode.With_regionality.(disallow_right min)
    ~for_extensible_variant:(fun mode_crossing min_bound max_bound ->
      (* Destroying a constructor under a lock is safe if the arguments
         submode on the monadic axis and cross the comonadic axis. *)
      Result.bind
        (Mode.With_regionality.submode
          Mode.With_regionality.(disallow_right max)
          (Mode.Crossing.apply_right mode_crossing max_bound))
        (fun () -> Ok min_bound))
    env lid tag ~res ~args held_locks

let apply_left_is_contained_by is_contained_by ?(modalities = Modality.Const.id)
  mode = Modality.Const.apply_left ~is_contained_by modalities mode

let apply_right_is_contained_by is_contained_by
  ?(modalities = Modality.Const.id) mode =
  Modality.Const.apply_right ~is_contained_by modalities mode
