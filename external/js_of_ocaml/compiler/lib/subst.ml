(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 * Copyright (C) 2010 Jérôme Vouillon
 * Laboratoire PPS - CNRS Université Paris Diderot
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

let subst_cont s (pc, arg) = pc, List.map arg ~f:s

(* The substitution usually only affects a small part of the program.
   The functions below return their argument unchanged (physically
   equal) when it is not affected, rather than building a copy: this
   saves allocations and, above all, avoids having a whole copy of the
   program promoted to the major heap each time we substitute. *)

let subst_cont_sharing s ((pc, arg) as cont) =
  let arg' = List.map_sharing arg ~f:s in
  if phys_equal arg' arg then cont else pc, arg'

module Excluding_Binders = struct
  let prim_arg s x =
    match x with
    | Pv y ->
        let y' = s y in
        if phys_equal y' y then x else Pv y'
    | Pc _ -> x

  let apply s ({ f; args; exact; yielding } as a) =
    let f' = s f in
    let args' = List.map_sharing args ~f:s in
    if phys_equal f' f && phys_equal args' args
    then a
    else { f = f'; args = args'; exact; yielding }

  let apply_code s ({ code; closure; args } as a) =
    let code' = s code in
    let closure' = Option.map_sharing ~f:s closure in
    let args' = List.map_sharing args ~f:s in
    if phys_equal code' code && phys_equal closure' closure && phys_equal args' args
    then a
    else { code = code'; closure = closure'; args = args' }

  let multi_call s c =
    match c with
    | Multi_apply a ->
        let a' = apply s a in
        if phys_equal a' a then c else Multi_apply a'
    | Multi_apply_code a ->
        let a' = apply_code s a in
        if phys_equal a' a then c else Multi_apply_code a'

  let expr s e =
    match e with
    | Constant _ -> e
    | Apply a ->
        let a' = apply s a in
        if phys_equal a' a then e else Apply a'
    | Block (n, a, k, mut) ->
        let a' = Array.map_sharing a ~f:s in
        if phys_equal a' a then e else Block (n, a', k, mut)
    | Field (x, n, typ) ->
        let x' = s x in
        if phys_equal x' x then e else Field (x', n, typ)
    | Closure (l, pc, loc) ->
        let pc' = subst_cont_sharing s pc in
        if phys_equal pc' pc then e else Closure (l, pc', loc)
    | Special _ -> e
    | Prim (p, l) ->
        let l' = List.map_sharing l ~f:(fun x -> prim_arg s x) in
        if phys_equal l' l then e else Prim (p, l')
    | Code ({ cont; _ } as code) ->
        let cont' = subst_cont_sharing s cont in
        if phys_equal cont' cont then e else Code { code with cont = cont' }
    | External_code _ -> e
    | Set_of_closures { function_slots; value_slots } ->
        let slot ((key, x) as p) =
          let x' = s x in
          if phys_equal x' x then p else key, x'
        in
        let function_slots' = List.map_sharing function_slots ~f:slot in
        let value_slots' = List.map_sharing value_slots ~f:slot in
        if phys_equal function_slots' function_slots && phys_equal value_slots' value_slots
        then e
        else Set_of_closures { function_slots = function_slots'; value_slots = value_slots' }
    | Project_function_slot { closure; move_from; move_to } ->
        let closure' = s closure in
        if phys_equal closure' closure
        then e
        else Project_function_slot { closure = closure'; move_from; move_to }
    | Project_value_slot { closure; project_from; value_slot } ->
        let closure' = s closure in
        if phys_equal closure' closure
        then e
        else Project_value_slot { closure = closure'; project_from; value_slot }
    | Apply_code a ->
        let a' = apply_code s a in
        if phys_equal a' a then e else Apply_code a'

  let instr s i =
    match i with
    | Let (x, e) ->
        let e' = expr s e in
        if phys_equal e' e then i else Let (x, e')
    | Assign (x, y) ->
        (* x is handled like a parameter *)
        let y' = s y in
        if phys_equal y' y then i else Assign (x, y')
    | Set_field (x, n, typ, y) ->
        let x' = s x in
        let y' = s y in
        if phys_equal x' x && phys_equal y' y then i else Set_field (x', n, typ, y')
    | Offset_ref (x, n) ->
        let x' = s x in
        if phys_equal x' x then i else Offset_ref (x', n)
    | Array_set (x, y, z) ->
        let x' = s x in
        let y' = s y in
        let z' = s z in
        if phys_equal x' x && phys_equal y' y && phys_equal z' z
        then i
        else Array_set (x', y', z')
    | Event _ -> i
    | Let_multi (l, c) ->
        let c' = multi_call s c in
        if phys_equal c' c then i else Let_multi (l, c')

  let instrs s l = List.map_sharing l ~f:(fun i -> instr s i)

  let last s l =
    match l with
    | Stop -> l
    | Branch cont ->
        let cont' = subst_cont_sharing s cont in
        if phys_equal cont' cont then l else Branch cont'
    | Pushtrap (cont1, x, cont2) ->
        let cont1' = subst_cont_sharing s cont1 in
        let cont2' = subst_cont_sharing s cont2 in
        if phys_equal cont1' cont1 && phys_equal cont2' cont2
        then l
        else Pushtrap (cont1', x, cont2')
    | Return x ->
        let x' = s x in
        if phys_equal x' x then l else Return x'
    | Return_multi xs ->
        let xs' = List.map_sharing xs ~f:s in
        if phys_equal xs' xs then l else Return_multi xs'
    | Raise (x, k) ->
        let x' = s x in
        if phys_equal x' x then l else Raise (x', k)
    | Cond (x, cont1, cont2) ->
        let x' = s x in
        let cont1' = subst_cont_sharing s cont1 in
        let cont2' = subst_cont_sharing s cont2 in
        if phys_equal x' x && phys_equal cont1' cont1 && phys_equal cont2' cont2
        then l
        else Cond (x', cont1', cont2')
    | Switch (x, a1) ->
        let x' = s x in
        let a1' = Array.map_sharing a1 ~f:(fun cont -> subst_cont_sharing s cont) in
        if phys_equal x' x && phys_equal a1' a1 then l else Switch (x', a1')
    | Poptrap cont ->
        let cont' = subst_cont_sharing s cont in
        if phys_equal cont' cont then l else Poptrap cont'

  let block s block =
    let body = instrs s block.body in
    let branch = last s block.branch in
    if phys_equal body block.body && phys_equal branch block.branch
    then block
    else { params = block.params; body; branch }

  let program s p =
    let blocks = Addr.Map.map (fun b -> block s b) p.blocks in
    { p with blocks }

  let rec cont' s pc blocks visited =
    if Addr.Set.mem pc visited
    then blocks, visited
    else
      let visited = Addr.Set.add pc visited in
      let b = Addr.Map.find pc blocks in
      let b = block s b in
      let blocks = Addr.Map.add pc b blocks in
      let blocks, visited =
        List.fold_left b.body ~init:(blocks, visited) ~f:(fun (blocks, visited) instr ->
            match instr with
            | Let (_, e) -> (
                match Code.function_of_expr e with
                | Some (_, (pc, _), _) -> cont' s pc blocks visited
                | None -> blocks, visited)
            | _ -> blocks, visited)
      in
      Code.fold_children
        blocks
        pc
        (fun pc (blocks, visited) -> cont' s pc blocks visited)
        (blocks, visited)

  let cont s addr p =
    let blocks, _ = cont' s addr p.blocks Addr.Set.empty in
    { p with blocks }
end

(****)

let from_array s x = if Var.idx x < Array.length s then s.(Var.idx x) else x

(****)

let rec build_mapping params args =
  match params, args with
  | x :: params, y :: args -> Var.Map.add x y (build_mapping params args)
  | [], [] -> Var.Map.empty
  | _ -> assert false

let from_map m x = Var.Map.find_opt x m |> Option.value ~default:x

(****)

module Including_Binders = struct
  let apply s { f; args; exact; yielding } =
    { f = s f; args = List.map args ~f:s; exact; yielding }

  let apply_code s { code; closure; args } =
    { code = s code; closure = Option.map ~f:s closure; args = List.map args ~f:s }

  let multi_call s c =
    match c with
    | Multi_apply a -> Multi_apply (apply s a)
    | Multi_apply_code a -> Multi_apply_code (apply_code s a)

  let expr s e =
    match e with
    | Constant _ -> e
    | Apply a -> Apply (apply s a)
    | Block (n, a, k, mut) -> Block (n, Array.map a ~f:s, k, mut)
    | Field (x, n, typ) -> Field (s x, n, typ)
    | Closure (l, pc, loc) -> Closure (List.map l ~f:s, subst_cont s pc, loc)
    | Special _ -> e
    | Prim (p, l) ->
        Prim
          ( p
          , List.map l ~f:(fun x ->
                match x with
                | Pv x -> Pv (s x)
                | Pc _ -> x) )
    | Code ({ params; cont; _ } as code) ->
        Code { code with params = List.map params ~f:s; cont = subst_cont s cont }
    | External_code _ -> e
    | Set_of_closures { function_slots; value_slots } ->
        Set_of_closures
          { function_slots = List.map function_slots ~f:(fun (slot, code) -> slot, s code)
          ; value_slots = List.map value_slots ~f:(fun (offset, x) -> offset, s x)
          }
    | Project_function_slot { closure; move_from; move_to } ->
        Project_function_slot { closure = s closure; move_from; move_to }
    | Project_value_slot { closure; project_from; value_slot } ->
        Project_value_slot { closure = s closure; project_from; value_slot }
    | Apply_code a -> Apply_code (apply_code s a)

  let instr s i =
    match i with
    | Let (x, e) -> Let (s x, expr s e)
    | Assign (x, y) -> Assign (s x, s y)
    | Set_field (x, n, typ, y) -> Set_field (s x, n, typ, s y)
    | Offset_ref (x, n) -> Offset_ref (s x, n)
    | Array_set (x, y, z) -> Array_set (s x, s y, s z)
    | Event _ -> i
    | Let_multi (l, c) -> Let_multi (List.map l ~f:s, multi_call s c)

  let instrs s l = List.map l ~f:(fun i -> instr s i)

  let last s l =
    match l with
    | Stop -> l
    | Branch cont -> Branch (subst_cont s cont)
    | Pushtrap (cont1, x, cont2) -> Pushtrap (subst_cont s cont1, s x, subst_cont s cont2)
    | Return x -> Return (s x)
    | Return_multi xs -> Return_multi (List.map xs ~f:s)
    | Raise (x, k) -> Raise (s x, k)
    | Cond (x, cont1, cont2) -> Cond (s x, subst_cont s cont1, subst_cont s cont2)
    | Switch (x, conts) -> Switch (s x, Array.map conts ~f:(fun cont -> subst_cont s cont))
    | Poptrap cont -> Poptrap (subst_cont s cont)

  let block s block =
    { params = List.map block.params ~f:s
    ; body = instrs s block.body
    ; branch = last s block.branch
    }

  module And_Continuations = struct
    let subst_expr_variables = expr

    let subst_cont m s (pc, arg) = Addr.Map.find pc m, List.map arg ~f:s

    let expr m s e =
      match e with
      | Constant _ -> e
      | Apply a -> Apply (apply s a)
      | Block (n, a, k, mut) -> Block (n, Array.map a ~f:s, k, mut)
      | Field (x, n, typ) -> Field (s x, n, typ)
      | Closure (l, pc, loc) -> Closure (List.map l ~f:s, subst_cont m s pc, loc)
      | Special _ -> e
      | Prim (p, l) ->
          Prim
            ( p
            , List.map l ~f:(fun x ->
                  match x with
                  | Pv x -> Pv (s x)
                  | Pc _ -> x) )
      | Code ({ params; cont; _ } as code) ->
          Code { code with params = List.map params ~f:s; cont = subst_cont m s cont }
      | External_code _ | Set_of_closures _ | Project_function_slot _
      | Project_value_slot _ | Apply_code _ -> subst_expr_variables s e

    let instr m s i =
      match i with
      | Let (x, e) -> Let (s x, expr m s e)
      | Assign (x, y) -> Assign (s x, s y)
      | Set_field (x, n, typ, y) -> Set_field (s x, n, typ, s y)
      | Offset_ref (x, n) -> Offset_ref (s x, n)
      | Array_set (x, y, z) -> Array_set (s x, s y, s z)
      | Event _ -> i
      | Let_multi (l, c) -> Let_multi (List.map l ~f:s, multi_call s c)

    let instrs m s l = List.map l ~f:(fun i -> instr m s i)

    let last m s l =
      match l with
      | Stop -> l
      | Branch cont -> Branch (subst_cont m s cont)
      | Pushtrap (cont1, x, cont2) ->
          Pushtrap (subst_cont m s cont1, s x, subst_cont m s cont2)
      | Return x -> Return (s x)
      | Return_multi xs -> Return_multi (List.map xs ~f:s)
      | Raise (x, k) -> Raise (s x, k)
      | Cond (x, cont1, cont2) -> Cond (s x, subst_cont m s cont1, subst_cont m s cont2)
      | Switch (x, a1) -> Switch (s x, Array.map a1 ~f:(fun cont -> subst_cont m s cont))
      | Poptrap cont -> Poptrap (subst_cont m s cont)

    let block m s block =
      { params = List.map ~f:s block.params
      ; body = instrs m s block.body
      ; branch = last m s block.branch
      }
  end
end
