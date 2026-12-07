(* Wasm_of_ocaml compiler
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

type closure =
  { functions : (Var.t * int) list
  ; free_variables : Var.t list
  ; results : int
  ; mutable id : int option
  }

module SCC = Strongly_connected_components.Make (Var)

let iter_closures ~f instrs =
  let rec iter_closures_rec f instr_acc clos_acc instrs =
    let push_closures clos_acc instr_acc =
      if Var.Map.is_empty clos_acc
      then instr_acc
      else
        let l = f clos_acc in
        List.rev_map
          ~f:(fun g ->
            let params, cont, cloc = Var.Map.find g clos_acc in
            Let (g, Closure (params, cont, cloc)))
          l
        @ instr_acc
    in
    match instrs with
    | [] -> List.rev (push_closures clos_acc instr_acc)
    | Let (g, Closure (params, cont, cloc)) :: rem ->
        iter_closures_rec f instr_acc (Var.Map.add g (params, cont, cloc) clos_acc) rem
    | i :: rem ->
        iter_closures_rec f (i :: push_closures clos_acc instr_acc) Var.Map.empty rem
  in
  iter_closures_rec f [] Var.Map.empty instrs

(* Code variables are not runtime values and are excluded from free-variable
   sets. *)
let code_variables (p : Code.program) =
  Addr.Map.fold
    (fun _ block vars ->
      List.fold_left block.body ~init:vars ~f:(fun vars i ->
          match i with
          | Let (c, (Code _ | External_code _)) -> Var.Set.add c vars
          | _ -> vars))
    p.blocks
    Var.Set.empty

(* Inside a [Code] body ([in_code = true]), a referenced toplevel variable
   may have no remaining binding ([var_depth < 0]) if its defining block was
   eliminated as unreachable while the [Code] survived (for example because
   it is exported). Such variables are still collected as free variables. *)
let collect_free_vars ~code_vars ~in_code program var_depth depth pc closures =
  let vars = ref Var.Set.empty in
  let add_if_free_variable x =
    if not (Var.Set.mem x code_vars)
    then (
      let idx = Var.idx x in
      let d = var_depth.(idx) in
      assert (d >= 0 || in_code);
      if d < depth then vars := Var.Set.add x !vars)
  in
  Code.preorder_traverse
    { fold = Code.fold_children }
    (fun pc () ->
      let block = Code.Addr.Map.find pc program.blocks in
      Freevars.iter_block_free_vars add_if_free_variable block;
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (f, Closure _) -> (
              match Var.Map.find_opt f closures with
              | Some { functions = (g, _) :: _; free_variables; _ } when Var.equal f g ->
                  List.iter ~f:add_if_free_variable free_variables
              | Some _ | None -> ())
          | _ -> ()))
    pc
    program.blocks
    ();
  !vars

let mark_bound_variables var_depth block depth =
  Freevars.iter_block_bound_vars (fun x -> var_depth.(Var.idx x) <- depth) block;
  List.iter block.body ~f:(fun i ->
      match i with
      | Let (_, Closure (params, _, _)) ->
          List.iter params ~f:(fun x -> var_depth.(Var.idx x) <- depth + 1)
      | _ -> ())

let rec traverse ~code_vars ~code_bodies ~in_code var_depth closures program pc depth =
  Code.preorder_traverse
    { fold = Code.fold_children }
    (fun pc (program : Code.program) ->
      let block = Code.Addr.Map.find pc program.blocks in
      mark_bound_variables var_depth block depth;
      let program =
        List.fold_left
          ~f:(fun program i ->
            match i with
            | Let (_, Closure (_, (pc', _), _)) ->
                traverse
                  ~code_vars
                  ~code_bodies
                  ~in_code
                  var_depth
                  closures
                  program
                  pc'
                  (depth + 1)
            | Let (_, Code { params; cont = pc', _; _ }) ->
                (* Defer traversal until the toplevel traversal finishes (see
                   [f]), because a [Code] body may reference toplevel variables
                   bound after it. *)
                code_bodies := (params, pc') :: !code_bodies;
                program
            | _ -> program)
          ~init:program
          block.body
      in
      let body =
        iter_closures block.body ~f:(fun l ->
            let free_vars =
              Var.Map.fold
                (fun f (_, (pc', _), _) free_vars ->
                  Var.Map.add
                    f
                    (collect_free_vars
                       ~code_vars
                       ~in_code
                       program
                       var_depth
                       (depth + 1)
                       pc'
                       !closures)
                    free_vars)
                l
                Var.Map.empty
            in
            let domain = Var.Map.fold (fun f _ s -> Var.Set.add f s) l Var.Set.empty in
            let graph = Var.Map.map (fun s -> Var.Set.inter s domain) free_vars in
            let components = SCC.connected_components_sorted_from_roots_to_leaf graph in
            let l =
              Array.map
                ~f:(fun component ->
                  let fun_lst =
                    match component with
                    | SCC.No_loop x -> [ x ]
                    | SCC.Has_loop l -> l
                  in
                  let free_variables =
                    Var.Set.elements
                      (List.fold_left
                         ~f:(fun fv x -> Var.Set.remove x fv)
                         ~init:
                           (List.fold_left
                              ~f:(fun fv x -> Var.Set.union fv (Var.Map.find x free_vars))
                              ~init:Var.Set.empty
                              fun_lst)
                         fun_lst)
                  in
                  let functions =
                    let arities =
                      Var.Map.fold
                        (fun f (params, _, _) m -> Var.Map.add f (List.length params) m)
                        l
                        Var.Map.empty
                    in
                    List.map ~f:(fun f -> f, Var.Map.find f arities) fun_lst
                  in
                  List.iter
                    ~f:(fun (f, _) ->
                      let _, _, (_, _, results) = Var.Map.find f l in
                      closures :=
                        Var.Map.add
                          f
                          { functions; free_variables; results; id = None }
                          !closures)
                    functions;
                  fun_lst)
                components
            in
            List.concat (List.rev (Array.to_list l)))
      in
      { program with blocks = Code.Addr.Map.add pc { block with body } program.blocks })
    pc
    program.blocks
    program

(* A [Code] does not capture an enclosing lexical environment, so its body is
   traversed at depth 1 and its free variables are all toplevel variables
   (depth 0). *)
let traverse_code_body
    ~code_vars
    ~code_bodies
    var_depth
    closures
    (p, code_free_variables)
    (params, pc) =
  List.iter params ~f:(fun x -> var_depth.(Var.idx x) <- 1);
  let p = traverse ~code_vars ~code_bodies ~in_code:true var_depth closures p pc 1 in
  let free_variables =
    collect_free_vars ~code_vars ~in_code:true p var_depth 1 pc !closures
  in
  p, Var.Set.union code_free_variables free_variables

let rec traverse_code_bodies ~code_vars ~code_bodies var_depth closures acc =
  match !code_bodies with
  | [] -> acc
  | l ->
      code_bodies := [];
      let acc =
        List.fold_left
          (List.rev l)
          ~init:acc
          ~f:(traverse_code_body ~code_vars ~code_bodies var_depth closures)
      in
      traverse_code_bodies ~code_vars ~code_bodies var_depth closures acc

let f p =
  let t = Timer.make () in
  let nv = Var.count () in
  let var_depth = Array.make nv (-1) in
  let closures = ref Var.Map.empty in
  let code_vars = code_variables p in
  let code_bodies = ref [] in
  let p =
    traverse ~code_vars ~code_bodies ~in_code:false var_depth closures p p.start 0
  in
  let p, code_free_variables =
    traverse_code_bodies ~code_vars ~code_bodies var_depth closures (p, Var.Set.empty)
  in
  if Debug.find "times" () then Format.eprintf "  closure conversion: %a@." Timer.print t;
  p, !closures, code_free_variables
