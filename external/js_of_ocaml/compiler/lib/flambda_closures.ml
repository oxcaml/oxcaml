(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open! Stdlib
open Code

let debug = Debug.find "flambda-closures"

let times = Debug.find "times"

let stats = Debug.find "stats"

module SCC = Strongly_connected_components.Make (Addr)
module Var_SCC = Strongly_connected_components.Make (Var)

let blocks_in_loop blocks pc =
  let g =
    Code.traverse
      { fold = Code.fold_children }
      (fun pc g ->
        Addr.Map.add pc (Code.fold_children blocks pc Addr.Set.add Addr.Set.empty) g)
      pc
      blocks
      Addr.Map.empty
  in
  Array.fold_left
    ~f:(fun s (c, _) ->
      match c with
      | SCC.No_loop _ -> s
      | Has_loop l -> List.fold_left ~f:(fun s x -> Addr.Set.add x s) l ~init:s)
    ~init:Addr.Set.empty
    (SCC.component_graph g)

let iter_function blocks pc f =
  Code.traverse
    { fold = Code.fold_children }
    (fun pc () -> f pc (Addr.Map.find pc blocks))
    pc
    blocks
    ()

let iter_function_instrs blocks pc f =
  iter_function blocks pc (fun pc block -> List.iter block.body ~f:(f pc))

let iter_scoped_instrs p f =
  Code.fold_closures
    p
    (fun name _ (pc, _) _ () -> iter_function_instrs p.blocks pc (f name))
    ()

let iter_instrs blocks f =
  Addr.Map.iter (fun _ block -> List.iter block.body ~f) blocks

let map_instrs p f =
  let rewrite block =
    let body = List.map_sharing ~f block.body in
    if phys_equal body block.body then block else { block with body }
  in
  { p with blocks = Addr.Map.map rewrite p.blocks }

(****)

(* Resolve projections from, and full applications of, closures whose
   [Set_of_closures] is known.

   Because the IR is in SSA form, a [Set_of_closures] binding is visible
   throughout its own function, and a toplevel binding outside any loop is
   also visible in every [Code] body (it executes at most once, and [Code]
   reads toplevel free variables directly). Resolving projections against
   such bindings removes reads of toplevel captures and cleans up
   projections exposed by inlining below. *)

type set_of_closures =
  { in_function : Var.t option
  ; def_pc : Addr.t
  ; function_slots : (function_slot * Var.t) list
  ; value_slots : (int * Var.t) list
  }

type projection =
  { proj_in_function : Var.t option
  ; proj_pc : Addr.t
  ; closure : Var.t
  ; move_from : function_slot
  ; move_to : function_slot
  }

type known_sets =
  { sets : set_of_closures Var.Hashtbl.t
  ; projections : projection Var.Hashtbl.t
  ; code_variables : unit Var.Hashtbl.t
  ; toplevel_loops : Addr.Set.t Lazy.t
  }

let known_sets p =
  let known =
    { sets = Var.Hashtbl.create 16
    ; projections = Var.Hashtbl.create 16
    ; code_variables = Var.Hashtbl.create 16
    ; toplevel_loops = lazy (blocks_in_loop p.blocks p.start)
    }
  in
  let record name pc = function
    | Let (c, Set_of_closures { function_slots; value_slots }) ->
        Var.Hashtbl.replace
          known.sets
          c
          { in_function = name; def_pc = pc; function_slots; value_slots }
    | Let (c, Project_function_slot { closure; move_from; move_to }) ->
        Var.Hashtbl.replace
          known.projections
          c
          { proj_in_function = name; proj_pc = pc; closure; move_from; move_to }
    | Let (c, Code _) -> Var.Hashtbl.replace known.code_variables c ()
    | _ -> ()
  in
  iter_scoped_instrs p record;
  known

(* Whether a variable bound at [pc] in the function [in_function] is known in
   the function [name] (see above). [None] is the toplevel code. *)
let visible known ~name ~in_function pc =
  match name, in_function with
  | None, None -> true
  | Some f, Some g -> Var.equal f g
  | Some f, None ->
      Var.Hashtbl.mem known.code_variables f
      && not (Addr.Set.mem pc (Lazy.force known.toplevel_loops))
  | None, Some _ -> false

(* If [closure] is visible in [name] as the result of a [Set_of_closures] or
   a chain of [Project_function_slot]s from one, return the defining set,
   its function slot, and its code variable. *)
let rec known_closure known ~name closure =
  let project proj =
    match known_closure known ~name:proj.proj_in_function proj.closure with
    | Some (def, slot, _) when slot.offset = proj.move_from.offset ->
        List.find_map def.function_slots ~f:(fun ((slot : function_slot), code) ->
            if slot.offset = proj.move_to.offset then Some (def, slot, code) else None)
    | _ -> None
  in
  match Var.Hashtbl.find_opt known.sets closure with
  | Some ({ function_slots = (slot, code) :: _; _ } as def)
    when visible known ~name ~in_function:def.in_function def.def_pc ->
      Some (def, slot, code)
  | Some _ -> None
  | None -> (
      match Var.Hashtbl.find_opt known.projections closure with
      | Some proj when visible known ~name ~in_function:proj.proj_in_function proj.proj_pc
        -> project proj
      | _ -> None)

(* An [Apply] of a known closure to as many arguments as its arity is turned
   into an [Apply_code]: inlining in this pass can expose direct calls that
   Flambda did not see. *)

let record_resolution known subst calls name _pc instr =
  let lookup = known_closure known ~name in
  match instr with
  | Let (x, Project_value_slot { closure; project_from; value_slot }) -> (
      match lookup closure with
      | Some ({ value_slots; _ }, slot, _) when slot.offset = project_from.offset ->
          let value =
            List.find_map value_slots ~f:(fun (offset, y) ->
                if offset = value_slot then Some y else None)
          in
          Option.iter value ~f:(Var.Hashtbl.replace subst x)
      | _ -> ())
  | Let (x, Project_function_slot { closure; move_from; move_to }) -> (
      match lookup closure with
      | Some (_, slot, _)
        when slot.offset = move_from.offset && slot.offset = move_to.offset ->
          Var.Hashtbl.replace subst x closure
      | _ -> ())
  | Let (x, Apply { f; args; _ }) -> (
      match lookup f with
      | Some (_, slot, code)
        when List.compare_length_with args ~len:slot.arity = 0 && slot.results = 1 ->
          if debug ()
          then Format.eprintf "Direct call %a (%a)@." Var.print code Var.print x;
          Var.Hashtbl.replace calls x code
      | _ -> ())
  | Let_multi (xs, Multi_apply { f; args; _ }) -> (
      (* The call is recorded under the first variable it binds. *)
      let x = List.hd xs in
      match lookup f with
      | Some (_, slot, code)
        when List.compare_length_with args ~len:slot.arity = 0
             && List.compare_length_with xs ~len:slot.results = 0 ->
          if debug ()
          then Format.eprintf "Direct call %a (%a)@." Var.print code Var.print x;
          Var.Hashtbl.replace calls x code
      | _ -> ())
  | _ -> ()

let make_direct_calls p calls =
  let rewrite i =
    match i with
    | Let (x, Apply { f; args; _ }) -> (
        match Var.Hashtbl.find_opt calls x with
        | Some code -> Let (x, Apply_code { code; closure = Some f; args })
        | None -> i)
    | Let_multi (xs, Multi_apply { f; args; _ }) -> (
        match Var.Hashtbl.find_opt calls (List.hd xs) with
        | Some code -> Let_multi (xs, Multi_apply_code { code; closure = Some f; args })
        | None -> i)
    | _ -> i
  in
  if Var.Hashtbl.length calls = 0 then p else map_instrs p rewrite

let substitute_projections p subst =
  let rec repr x =
    match Var.Hashtbl.find_opt subst x with
    | Some y -> repr y
    | None -> x
  in
  let resolved = function
    | Let (x, (Project_value_slot _ | Project_function_slot _)) -> Var.Hashtbl.mem subst x
    | _ -> false
  in
  let remove_resolved block =
    if List.exists ~f:resolved block.body
    then { block with body = List.filter ~f:(fun i -> not (resolved i)) block.body }
    else block
  in
  let p =
    if Var.Hashtbl.length subst = 0 then p else Subst.Excluding_Binders.program repr p
  in
  { p with blocks = Addr.Map.map remove_resolved p.blocks }

let resolve_projections p =
  let known = known_sets p in
  if Var.Hashtbl.length known.sets = 0
  then p, 0
  else
    let subst = Var.Hashtbl.create 16 in
    let calls = Var.Hashtbl.create 16 in
    iter_scoped_instrs p (record_resolution known subst calls);
    let count = Var.Hashtbl.length subst + Var.Hashtbl.length calls in
    if count = 0
    then p, 0
    else substitute_projections (make_direct_calls p calls) subst, count

(****)

(* Omit the closure argument in [Apply_code] when the target [Code] does
   not use its closure parameter, allowing dead-code elimination to drop
   the closure allocation if the function is only called directly. *)

let closure_is_used blocks (pc, args) closure =
  let used = ref (List.mem ~eq:Var.equal closure args) in
  let use x = if Var.equal x closure then used := true in
  let binds_closure = function
    | Let (_, Closure _) ->
        (* Conservative: we do not inspect nested [Closure] bodies. *)
        true
    | _ -> false
  in
  iter_function blocks pc (fun _ block ->
      if not !used
      then (
        Freevars.iter_block_free_vars use block;
        if List.exists block.body ~f:binds_closure then used := true));
  !used

let drop_unused_closures (p : program) =
  let unused = Var.Hashtbl.create 16 in
  let record = function
    | Let (c, Code { params; cont; _ }) -> (
        match List.last params with
        | Some closure when not (closure_is_used p.blocks cont closure) ->
            Var.Hashtbl.replace unused c ()
        | _ -> ())
    | _ -> ()
  in
  iter_instrs p.blocks record;
  if Var.Hashtbl.length unused = 0
  then p, 0
  else
    let count = ref 0 in
    let rewrite i =
      match i with
      | Let (x, Apply_code { code; closure = Some _; args })
        when Var.Hashtbl.mem unused code ->
          incr count;
          Let (x, Apply_code { code; closure = None; args })
      | Let_multi (xs, Multi_apply_code { code; closure = Some _; args })
        when Var.Hashtbl.mem unused code ->
          incr count;
          Let_multi (xs, Multi_apply_code { code; closure = None; args })
      | _ -> i
    in
    let rewritten = map_instrs p rewrite in
    if !count = 0 then p, 0 else rewritten, !count

(****)

(* Inlining of direct calls ([Apply_code]). Flambda decides what to inline,
   but [Inline] inlines some [Closure]s that Flambda does not, in particular
   when Flambda is not asked to optimize much, so its criteria are used here:
   single-use functions (including local loops whose self-tail-calls were
   turned into jumps after Flambda inlining), small block-allocating or
   trivial functions, and small higher-order functions applied to a known
   inlineable closure.

   Bodies are copied rather than moved, leaving the original [Code] and its
   closure allocation to dead-code elimination. Inlining only happens inside
   [Code] bodies, not toplevel code, because a [Code] may reference toplevel
   variables bound after an earlier toplevel call site. *)

type state =
  | Todo
  | In_progress
  | Done

type code =
  { params : Var.t list
  ; cont : cont
  ; hint : Optimization_hint.closure_hint option
  ; mutable sites : int  (** Count of [Apply_code] call sites. *)
  ; mutable host : Var.t option
        (** Enclosing function of the most recently recorded call site. *)
  ; mutable site_closure : Var.t option  (** Closure argument at that call site. *)
  ; mutable sets : Var.t list
        (** Singleton [Set_of_closures] variables containing only this code. *)
  ; mutable other_uses : bool
        (** Whether this code appears in a multi-function [Set_of_closures]. *)
  ; mutable callees : Var.t list
        (** Local [Code] variables called directly from this body. *)
  ; mutable recursive : bool
  ; mutable state : state
  ; mutable stats : stats option
  }

and stats =
  { size : int
  ; loops : bool
  ; copyable : bool
  ; returns_a_block : bool
  ; init_code : int
  ; open_recursion : bool
  ; applied_params : (Var.t * int) list
        (** Single-use parameters paired with the arity of their [Apply] call. *)
  }

type st =
  { mutable blocks : block Addr.Map.t
  ; mutable free_pc : Addr.t
  ; codes : code Var.Hashtbl.t
  ; set_uses : int Var.Hashtbl.t
        (** Free-variable occurrence count for each [Set_of_closures] variable. *)
  ; known : known_sets
  ; profile : Profile.t
  ; mutable inlined : int
  }

let fresh_pc st =
  let pc = st.free_pc in
  st.free_pc <- pc + 1;
  pc

let collect_codes blocks =
  let codes = Var.Hashtbl.create 16 in
  let order = ref [] in
  let record = function
    | Let (c, Code { params; cont; hint; _ }) ->
        order := c :: !order;
        Var.Hashtbl.replace
          codes
          c
          { params
          ; cont
          ; hint
          ; sites = 0
          ; host = None
          ; site_closure = None
          ; sets = []
          ; other_uses = false
          ; callees = []
          ; recursive = false
          ; state = Todo
          ; stats = None
          }
    | _ -> ()
  in
  iter_instrs blocks record;
  codes, List.rev !order

let record_call codes ~host code closure =
  match Var.Hashtbl.find_opt codes code with
  | None -> ()
  | Some info ->
      info.sites <- info.sites + 1;
      info.host <- host;
      info.site_closure <- closure;
      let caller = Option.bind host ~f:(Var.Hashtbl.find_opt codes) in
      Option.iter caller ~f:(fun caller -> caller.callees <- code :: caller.callees)

let record_set codes set function_slots =
  match function_slots with
  | [ (_, code) ] ->
      Option.iter (Var.Hashtbl.find_opt codes code) ~f:(fun info ->
          info.sets <- set :: info.sets)
  | _ ->
      List.iter function_slots ~f:(fun (_, code) ->
          Option.iter (Var.Hashtbl.find_opt codes code) ~f:(fun info ->
              info.other_uses <- true))

let count_use uses x =
  match Var.Hashtbl.find_opt uses x with
  | Some n -> Var.Hashtbl.replace uses x (n + 1)
  | None -> ()

let mark_recursive codes =
  let deps =
    Var.Hashtbl.fold
      (fun c info deps -> Var.Map.add c (Var.Set.of_list info.callees) deps)
      codes
      Var.Map.empty
  in
  Array.iter
    ~f:(function
      | Var_SCC.No_loop _ -> ()
      | Has_loop l ->
          List.iter l ~f:(fun c -> (Var.Hashtbl.find codes c).recursive <- true))
    (Var_SCC.connected_components_sorted_from_roots_to_leaf deps)

let collect (p : program) =
  let codes, order = collect_codes p.blocks in
  let set_uses = Var.Hashtbl.create 16 in
  if Var.Hashtbl.length codes > 0
  then (
    let record host _pc = function
      | Let (_, Apply_code { code; closure; _ })
      | Let_multi (_, Multi_apply_code { code; closure; _ }) ->
          record_call codes ~host code closure
      | Let (k, Set_of_closures { function_slots; _ }) ->
          Var.Hashtbl.replace set_uses k 0;
          record_set codes k function_slots
      | _ -> ()
    in
    iter_scoped_instrs p record;
    Addr.Map.iter (fun _ -> Freevars.iter_block_free_vars (count_use set_uses)) p.blocks;
    mark_recursive codes);
  codes, order, set_uses

(* True when [c] has a single [Apply_code] caller in another [Code] and no
   other uses. *)
let called_once st c info =
  info.sites = 1
  && (match info.host with
     | Some h -> Var.Hashtbl.mem st.codes h && not (Var.equal h c)
     | None -> false)
  && (not info.other_uses)
  &&
  match info.sets, info.site_closure with
  | [], _ -> true
  | [ k ], Some k' -> Var.equal k k' && Var.Hashtbl.find st.set_uses k = 1
  | [ k ], None -> Var.Hashtbl.find st.set_uses k = 0
  | _ :: _ :: _, _ -> false

(* [returns_a_block], [open_recursion], and [functor_like] mirror [Inline]. *)

let returns_a_block blocks pc =
  let res = ref true in
  iter_function blocks pc (fun _ block ->
      match block.branch with
      | Return x -> (
          match Code.last_instr block.body with
          | Some (Let (x', Block _)) when Var.equal x x' -> ()
          | _ -> res := false)
      | Return_multi _ -> res := false
      | Raise _ | Stop | Branch _ | Cond _ | Switch _ | Pushtrap _ | Poptrap _ -> ());
  !res

let open_recursion blocks pc params =
  let fields = ref Var.Map.empty in
  let record_field _pc = function
    | Let (x, Field (y, _, _)) when List.mem ~eq:Var.equal y params ->
        fields := Var.Map.add x y !fields
    | _ -> ()
  in
  iter_function_instrs blocks pc record_field;
  let res = ref false in
  let check_call _pc = function
    | Let (_, Apply { f; args; _ }) -> (
        match Var.Map.find_opt f !fields with
        | Some y when List.mem ~eq:Var.equal y args -> res := true
        | _ -> ())
    | _ -> ()
  in
  if not (Var.Map.is_empty !fields) then iter_function_instrs blocks pc check_call;
  !res

let applied_params blocks pc params =
  let uses = Var.Hashtbl.create 8 in
  List.iter params ~f:(fun x -> Var.Hashtbl.replace uses x 0);
  let applied = ref [] in
  iter_function blocks pc (fun _ block ->
      Freevars.iter_block_free_vars (count_use uses) block;
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (_, Apply { f; args; _ }) when Var.Hashtbl.mem uses f ->
              applied := (f, List.length args) :: !applied
          | _ -> ()));
  List.filter ~f:(fun (x, _) -> Var.Hashtbl.find uses x = 1) !applied

let measure_body blocks pc =
  let size = ref 0 in
  let init_code = ref 0 in
  let copyable = ref true in
  let measure_instr = function
    | Event _ -> ()
    | Let (_, (Code _ | External_code _ | Closure _)) ->
        (* [Code] and [External_code] belong at toplevel, and [Closure] is not
           mixed with [Code]; refuse to copy if any appear here. *)
        copyable := false
    | Let
        ( _
        , Prim
            ( Extern
                ( ( "caml_lessthan"
                  | "caml_lessequal"
                  | "caml_greaterthan"
                  | "caml_greaterequal"
                  | "caml_equal"
                  | "caml_notequal" )
                , _ )
            , _ ) ) -> decr size
    | Let
        ( _
        , ( Field _
          | Constant _
          | Block _
          | Set_of_closures _
          | Project_function_slot _
          | Project_value_slot _ ) ) ->
        incr size;
        incr init_code
    | _ -> incr size
  in
  iter_function blocks pc (fun _ block ->
      List.iter block.body ~f:measure_instr;
      match block.branch with
      | Cond _ | Raise _ -> size := !size + 2
      | Switch (_, a) -> size := !size + Array.length a
      | Return _ | Return_multi _ | Stop | Branch _ | Pushtrap _ | Poptrap _ -> ());
  !size, !init_code, !copyable

let body_stats st info =
  match info.stats with
  | Some stats -> stats
  | None ->
      let pc = fst info.cont in
      let size, init_code, copyable = measure_body st.blocks pc in
      let stats =
        { size
        ; loops = not (Addr.Set.is_empty (blocks_in_loop st.blocks pc))
        ; copyable
        ; returns_a_block = returns_a_block st.blocks pc
        ; init_code
        ; open_recursion = open_recursion st.blocks pc info.params
        ; applied_params = applied_params st.blocks pc info.params
        }
      in
      info.stats <- Some stats;
      stats

let functor_like st info stats =
  (match st.profile with
    | O2 | O3 -> true
    | O1 -> stats.size <= 15)
  && (not info.recursive)
  && (not stats.open_recursion)
  &&
  match info.hint with
  | Some { is_a_functor = true; _ } -> true
  | _ ->
      (not stats.loops)
      && stats.returns_a_block
      && stats.init_code * 2 > stats.size

let ready_to_inline info args =
  match info.state, args with
  | (Todo | In_progress), _ -> false
  | Done, None -> true
  | Done, Some args ->
      List.compare_length_with info.params ~len:(List.length args + 1) = 0

let inline_at_only_call st ~in_loop c info stats =
  called_once st c info
  &&
  (* Inline less in a loop: if the loop is not hot, the code might never get
     optimized. *)
  if in_loop
  then stats.size < 30 && not stats.loops
  else stats.size < Config.Param.inlining_limit ()

let rec should_inline st ~host ~in_loop c args =
  match Var.Hashtbl.find_opt st.codes c with
  | Some info when ready_to_inline info args -> (
      let stats = body_stats st info in
      stats.copyable
      &&
      match info.hint with
      | Some { inline = Never_inline; _ } -> false
      | Some { inline = Always_inline; _ } -> not info.recursive
      | _ ->
          inline_at_only_call st ~in_loop c info stats
          || functor_like st info stats
          || ((not info.recursive) && stats.size <= 1)
          || small_function st ~host ~in_loop info stats args)
  | _ -> false

(* A small non-recursive function passed a known closure that would itself be
   inlined once substituted. *)
and small_function st ~host ~in_loop info stats args =
  let relevant_param p a =
    let arity =
      List.find_map stats.applied_params ~f:(fun (p', n) ->
          if Var.equal p p' then Some n else None)
    in
    match arity, known_closure st.known ~name:(Some host) a with
    | Some n, Some (_, slot, code) ->
        slot.arity = n
        && should_inline st ~host ~in_loop:(in_loop || stats.loops) code None
    | _ -> false
  in
  let rec relevant params args =
    match params, args with
    | p :: params, a :: args -> relevant_param p a || relevant params args
    | _ -> false
  in
  (not info.recursive)
  && stats.size <= 15
  &&
  match args with
  | None -> false
  | Some args -> relevant info.params args

let redirect_returns blocks entry cont_pc =
  let rewrite pc blocks =
    let block = Addr.Map.find pc blocks in
    match block.branch with
    | Return y -> Addr.Map.add pc { block with branch = Branch (cont_pc, [ y ]) } blocks
    | Return_multi l -> Addr.Map.add pc { block with branch = Branch (cont_pc, l) } blocks
    | _ -> blocks
  in
  Code.traverse { fold = Code.fold_children_skip_try_body } rewrite entry blocks blocks

(* Clone [info]'s body with [args] substituted for its parameters and return the
   entry continuation. When [cont_pc] is [Some pc], [Return]s branch to [pc]. *)
let copy_body st info ~args ~cont_pc =
  let pc0, cont_args = info.cont in
  let map = ref Var.Map.empty in
  List.iter2 info.params args ~f:(fun p a -> map := Var.Map.add p a !map);
  let pcs = ref [] in
  iter_function st.blocks pc0 (fun pc block ->
      pcs := pc :: !pcs;
      Freevars.iter_block_bound_vars
        (fun x -> map := Var.Map.add x (Var.fork x) !map)
        block);
  let s x = try Var.Map.find x !map with Not_found -> x in
  let pcs = List.rev !pcs in
  let pc_map =
    List.fold_left pcs ~init:Addr.Map.empty ~f:(fun m pc ->
        Addr.Map.add pc (fresh_pc st) m)
  in
  List.iter pcs ~f:(fun pc ->
      let block = Addr.Map.find pc st.blocks in
      let block = Subst.Including_Binders.And_Continuations.block pc_map s block in
      st.blocks <- Addr.Map.add (Addr.Map.find pc pc_map) block st.blocks);
  let entry = Addr.Map.find pc0 pc_map in
  (match cont_pc with
  | None -> ()
  | Some cont_pc ->
      st.blocks <- redirect_returns st.blocks entry cont_pc);
  entry, List.map ~f:s cont_args

(* [xs] are the variables bound to the values that the code returns: a
   single one, except for code that returns several values. *)
let inline_site st xs c closure args rem branch =
  let info = Var.Hashtbl.find st.codes c in
  if debug () then Format.eprintf "Inlining %a (%a)@." Var.print c Var.print (List.hd xs);
  st.inlined <- st.inlined + 1;
  let cont_pc =
    match rem, branch, xs with
    | [], Return y, [ x ] when Var.equal x y ->
        (* Tail call: return directly without a continuation block. *)
        None
    | [], Return_multi l, _ when List.equal ~eq:Var.equal xs l -> None
    | _ ->
        let pc = fresh_pc st in
        st.blocks <- Addr.Map.add pc { params = xs; body = rem; branch } st.blocks;
        Some pc
  in
  let closure, body =
    match closure with
    | Some k -> k, []
    | None ->
        (* Callee ignores its closure parameter; bind a dummy value. *)
        let k = Var.fresh () in
        k, [ Let (k, Constant (Int Targetint.zero)) ]
  in
  let cont = copy_body st info ~args:(args @ [ closure ]) ~cont_pc in
  body, Branch cont

let inline_in_block st ~host ~in_loop pc =
  let block = Addr.Map.find pc st.blocks in
  let inline = function
    | Let (_, Apply_code { code; args; _ })
    | Let_multi (_, Multi_apply_code { code; args; _ }) ->
        should_inline
          st
          ~host
          ~in_loop:(Addr.Set.mem pc (Lazy.force in_loop))
          code
          (Some args)
    | _ -> false
  in
  let rewrite i (rem, branch) =
    match i with
    | Let (x, Apply_code { code; closure; args }) when inline i ->
        inline_site st [ x ] code closure args rem branch
    | Let_multi (xs, Multi_apply_code { code; closure; args }) when inline i ->
        inline_site st xs code closure args rem branch
    | _ -> i :: rem, branch
  in
  if List.exists ~f:inline block.body
  then
    let body, branch = List.fold_right block.body ~init:([], block.branch) ~f:rewrite in
    st.blocks <- Addr.Map.add pc { block with body; branch } st.blocks

let inline_in_function st host info =
  let pc0 = fst info.cont in
  let in_loop = lazy (blocks_in_loop st.blocks pc0) in
  let pcs = ref [] in
  iter_function st.blocks pc0 (fun pc _ -> pcs := pc :: !pcs);
  List.iter (List.rev !pcs) ~f:(inline_in_block st ~host ~in_loop)

(* Process callees bottom-up so their final bodies are inlined into callers. *)
let rec process st c =
  let info = Var.Hashtbl.find st.codes c in
  match info.state with
  | Done | In_progress -> ()
  | Todo ->
      info.state <- In_progress;
      List.iter (List.rev info.callees) ~f:(fun c' -> process st c');
      inline_in_function st c info;
      info.state <- Done

let inline ~profile (p : program) =
  let codes, order, set_uses = collect p in
  if Var.Hashtbl.length codes = 0
  then p, 0
  else
    let st =
      { blocks = p.blocks
      ; free_pc = p.free_pc
      ; codes
      ; set_uses
      ; known = known_sets p
      ; profile
      ; inlined = 0
      }
    in
    List.iter order ~f:(fun c -> process st c);
    if st.inlined = 0
    then p, 0
    else { p with blocks = st.blocks; free_pc = st.free_pc }, st.inlined

(****)

let f ~profile ~inline:inlining_enabled p =
  let t = Timer.make () in
  let p, resolved = resolve_projections p in
  let p, dropped = drop_unused_closures p in
  let p, inlined, resolved =
    if inlining_enabled
    then
      let p, inlined = inline ~profile p in
      if inlined > 0
      then
        let p, resolved' = resolve_projections p in
        p, inlined, resolved + resolved'
      else p, 0, resolved
    else p, 0, resolved
  in
  if times () then Format.eprintf "  flambda closures: %a@." Timer.print t;
  if stats ()
  then
    Format.eprintf
      "Stats - flambda closures: %d inlined functions, %d resolved projections, %d \
       unused closures@."
      inlined
      resolved
      dropped;
  if inlined + resolved + dropped > 0 then Code.invariant p;
  p
