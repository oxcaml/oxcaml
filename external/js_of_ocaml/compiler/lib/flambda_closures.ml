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

let times = Debug.find "times"

let stats = Debug.find "stats"

module SCC = Strongly_connected_components.Make (Addr)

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

(* Call [f] on each instruction, with the function that contains it ([None]
   for the toplevel code) and the address of its block. *)
let iter_scoped_instrs p f =
  Code.fold_closures
    p
    (fun name _ (pc, _) _ () ->
      Code.traverse
        { fold = Code.fold_children }
        (fun pc () -> List.iter (Addr.Map.find pc p.blocks).body ~f:(f name pc))
        pc
        p.blocks
        ())
    ()

(****)

(* Resolve projections of value slots from closures whose [Set_of_closures]
   is known.

   Because the IR is in SSA form, a [Set_of_closures] binding is visible
   throughout its own function, and a toplevel binding outside any loop is
   also visible in every [Code] body (it executes at most once, and [Code]
   reads toplevel free variables directly). Flambda code can only refer to
   symbols, so it reads a toplevel variable that a closure captures by
   projecting it from the symbol of the closure. *)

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
   a chain of [Project_function_slot]s from one, return the defining set and
   its function slot. *)
let rec known_closure known ~name closure =
  let project proj =
    match known_closure known ~name:proj.proj_in_function proj.closure with
    | Some (def, slot) when slot.offset = proj.move_from.offset ->
        List.find_map def.function_slots ~f:(fun ((slot : function_slot), _) ->
            if slot.offset = proj.move_to.offset then Some (def, slot) else None)
    | _ -> None
  in
  match Var.Hashtbl.find_opt known.sets closure with
  | Some ({ function_slots = (slot, _) :: _; _ } as def)
    when visible known ~name ~in_function:def.in_function def.def_pc -> Some (def, slot)
  | Some _ -> None
  | None -> (
      match Var.Hashtbl.find_opt known.projections closure with
      | Some proj when visible known ~name ~in_function:proj.proj_in_function proj.proj_pc
        -> project proj
      | _ -> None)

let record_resolution known subst name _pc instr =
  match instr with
  | Let (x, Project_value_slot { closure; project_from; value_slot }) -> (
      match known_closure known ~name closure with
      | Some ({ value_slots; _ }, slot) when slot.offset = project_from.offset ->
          let value =
            List.find_map value_slots ~f:(fun (offset, y) ->
                if offset = value_slot then Some y else None)
          in
          Option.iter value ~f:(Var.Hashtbl.replace subst x)
      | _ -> ())
  | _ -> ()

let substitute_projections p subst =
  let rec repr x =
    match Var.Hashtbl.find_opt subst x with
    | Some y -> repr y
    | None -> x
  in
  let resolved = function
    | Let (x, Project_value_slot _) -> Var.Hashtbl.mem subst x
    | _ -> false
  in
  let remove_resolved block =
    if List.exists ~f:resolved block.body
    then { block with body = List.filter ~f:(fun i -> not (resolved i)) block.body }
    else block
  in
  let p = Subst.Excluding_Binders.program repr p in
  { p with blocks = Addr.Map.map remove_resolved p.blocks }

let resolve_projections p =
  let known = known_sets p in
  if Var.Hashtbl.length known.sets = 0
  then p, 0
  else
    let subst = Var.Hashtbl.create 16 in
    iter_scoped_instrs p (record_resolution known subst);
    let count = Var.Hashtbl.length subst in
    if count = 0 then p, 0 else substitute_projections p subst, count

(****)

let f p =
  let t = Timer.make () in
  let p, resolved = resolve_projections p in
  if times () then Format.eprintf "  flambda closures: %a@." Timer.print t;
  if stats ()
  then Format.eprintf "Stats - flambda closures: %d resolved projections@." resolved;
  if resolved > 0 then Code.invariant p;
  p
