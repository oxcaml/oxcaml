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

let supported ~(target : Code.jsir_target) =
  match target with
  | Js -> false
  | Wasm -> (
      match Config.effects () with
      | `Disabled | `Jspi | `Native -> Config.Flag.multi_return ()
      | `Cps -> false
      | `Double_translation -> assert false)

(* [fields_of tuple l body_rev] checks that the reversed list of instructions
   [body_rev] starts with the instructions that bind the variables [l], in
   order, to the fields of [tuple]. It returns the instructions before them. *)
let fields_of tuple l body_rev =
  let rec loop i l body_rev =
    match l, body_rev with
    | [], _ -> Some body_rev
    | x :: l, Let (y, Field (t, j, Non_float)) :: body_rev
      when Var.equal x y && Var.equal t tuple && i = j -> loop (i - 1) l body_rev
    | _ -> None
  in
  loop (List.length l - 1) (List.rev l) body_rev

let lower_slot (slot : function_slot) =
  if slot.results = 1 then slot else { slot with results = 1 }

(* Functions, code and function slots now return a single value. *)
let lower_expr e =
  match e with
  | Closure (params, cont, (hint, loc, _)) -> Closure (params, cont, (hint, loc, 1))
  | Code code -> Code { code with results = 1 }
  | External_code code -> External_code { code with results = 1 }
  | Set_of_closures { function_slots; value_slots } ->
      Set_of_closures
        { function_slots =
            List.map function_slots ~f:(fun (slot, code) -> lower_slot slot, code)
        ; value_slots
        }
  | Project_function_slot { closure; move_from; move_to } ->
      Project_function_slot
        { closure; move_from = lower_slot move_from; move_to = lower_slot move_to }
  | Project_value_slot { closure; project_from; value_slot } ->
      Project_value_slot { closure; project_from = lower_slot project_from; value_slot }
  | Apply _ | Block _ | Field _ | Constant _ | Prim _ | Special _ | Apply_code _ -> e

let lower_block block =
  let body_rev =
    List.fold_left block.body ~init:[] ~f:(fun acc i ->
        match i with
        | Let_multi (l, c) ->
            let tuple = Var.fresh () in
            List.rev_append
              (List.mapi l ~f:(fun i x -> Let (x, Field (tuple, i, Non_float))))
              (Let (tuple, Code.expr_of_multi_call c) :: acc)
        | Let (x, e) -> Let (x, lower_expr e) :: acc
        | Assign _ | Set_field _ | Offset_ref _ | Array_set _ | Event _ -> i :: acc)
  in
  match block.branch with
  | Return_multi l -> (
      let tail_call =
        (* Keep tail calls: return the block that the called function
           returns, instead of making a copy of it. *)
        let events, rem =
          match body_rev with
          | (Event _ as e) :: rem -> [ e ], rem
          | _ -> [], body_rev
        in
        match rem with
        | Let (_, Field (tuple, _, Non_float)) :: _ -> (
            match fields_of tuple l rem with
            | Some (Let (tuple', (Apply _ | Apply_code _)) :: _ as rem)
              when Var.equal tuple tuple' ->
                Some (tuple, events @ rem)
            | Some _ | None -> None)
        | _ -> None
      in
      match tail_call with
      | Some (tuple, body_rev) ->
          { block with body = List.rev body_rev; branch = Return tuple }
      | None ->
          let tuple = Var.fresh () in
          { block with
            body =
              List.rev
                (Let (tuple, Block (0, Array.of_list l, NotArray, Immutable)) :: body_rev)
          ; branch = Return tuple
          })
  | Return _ | Raise _ | Stop | Branch _ | Cond _ | Switch _ | Pushtrap _ | Poptrap _ ->
      { block with body = List.rev body_rev }

let lower p = { p with blocks = Addr.Map.map lower_block p.blocks }
