(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(* Every counter in the set is counted each time the point is reached, so the
   count of a point is not the sum of the counts of its counters. A point
   carries several counters when points are merged into one, e.g. identical
   switch arms that are shared. A point that is only passed through on the way
   to others, such as a node of a decision tree that dispatches to switch arms,
   carries none of their counters: they are counted below it. *)
type t = Fdo_counter.t list

let empty = []

let is_empty t = List.is_empty t

let singleton counter = [counter]

let of_list counters = Fdo_counter.add_all [] counters

let to_list t = t

let combine t1 t2 = Fdo_counter.add_all t1 t2

let union ts = Fdo_counter.add_all [] (List.concat ts)

let map f t = of_list (List.map f t)

let equal t1 t2 =
  List.equal Fdo_counter.equal
    (List.sort Fdo_counter.compare t1)
    (List.sort Fdo_counter.compare t2)

let print_raw ppf t =
  Format.pp_print_string ppf
    (String.concat " " (List.map Fdo_counter.to_string (to_list t)))

let print ppf t = Format.fprintf ppf "(%a)" print_raw t

let print_tagged ~keyword ppf t =
  if not (is_empty t) then Format.fprintf ppf " %s%a" keyword print t

module Keyword = struct
  let edge = "fdo_annotation"

  let callsite = "callsite_counter"

  let entry = "fdo_entry_annotation"
end

let print_edge = print_tagged ~keyword:Keyword.edge

let print_edge_before ppf t =
  if not (is_empty t) then Format.fprintf ppf "%s%a@ " Keyword.edge print t

let print_callsite_counter ppf = function
  | None -> ()
  | Some counter ->
    Format.fprintf ppf " %s(%s)" Keyword.callsite
      (Fdo_counter.to_string counter)

module With_body_hash = struct
  type annotation = t

  type t =
    { annotation : annotation;
      body_hash : Fdo_counter.Body_hash.t option
    }

  let create ~annotation ~body_hash = { annotation; body_hash }

  let annotation { annotation; _ } = annotation

  let body_hash { body_hash; _ } = body_hash

  let function_ { annotation; _ } =
    (* Look for an entry counter with no inlining stack. There can be at most
       one. *)
    List.find_map
      (fun counter ->
        let position = Fdo_counter.position counter in
        if
          Fdo_counter.Position.is_function_entry position
          && List.is_empty (Fdo_counter.inlining_stack counter)
        then Some (Fdo_counter.Position.function_ position)
        else None)
      (to_list annotation)

  let function_body t =
    match function_ t, t.body_hash with
    | Some function_, Some body_hash -> Some (function_, body_hash)
    | None, _ | _, None -> None

  let with_annotation t annotation = { t with annotation }

  let with_body_hash t body_hash = { t with body_hash = Some body_hash }

  let empty = { annotation = empty; body_hash = None }

  let is_empty { annotation; body_hash } =
    is_empty annotation && Option.is_none body_hash

  let equal t1 t2 =
    equal t1.annotation t2.annotation
    && Option.equal Fdo_counter.Body_hash.equal t1.body_hash t2.body_hash

  let print ppf { annotation; body_hash } =
    Format.fprintf ppf "(%a%a)" print_raw annotation
      (Format.pp_print_option
         ~none:(fun _ () -> ())
         (fun ppf body_hash ->
           Format.fprintf ppf " body_hash:%a" Fdo_counter.Body_hash.print
             body_hash))
      body_hash

  let print_entry ppf t =
    if not (is_empty t) then Format.fprintf ppf " %s%a" Keyword.entry print t
end
