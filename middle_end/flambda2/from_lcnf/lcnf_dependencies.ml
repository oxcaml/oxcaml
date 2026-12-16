(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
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

module L = Lcnf
module String_map = Misc.Stdlib.String.Map
module Int = Numbers.Int
module SCC = Strongly_connected_components.Make (Int)

let value_dependencies (value : L.value) acc =
  match value with
  | Fap (name, _) | Pap (name, _) -> name :: acc
  | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _ | Uproj _
  | Sproj _ | Box _ | Unbox _ | Ctor_index _ | Unsupported_value _ ->
    acc

let rec code_dependencies (c : L.code) acc =
  match c with
  | Let (_, value, k) -> code_dependencies k (value_dependencies value acc)
  | Jp (_, _, handler, k) -> code_dependencies k (code_dependencies handler acc)
  | Cases (_, _, alts) ->
    List.fold_left
      (fun acc (alt : L.alt) ->
        match alt with Alt (_, k) | Default k -> code_dependencies k acc)
      acc alts
  | Uset (_, _, _, k) | Sset (_, _, _, k) -> code_dependencies k acc
  | Jmp _ | Ret _ | Unreach | Unsupported _ -> acc

let dependencies (decl : L.decl) =
  match decl.body with
  | Code c | Once c -> code_dependencies c []
  | Init action -> [action]
  | Import _ | Extern _ | Extern_unsupported _ -> []

type component =
  { recursive : bool;
    decls : L.decl list
  }

let components (decls : L.decl list) ~init_order =
  let decls = Array.of_list decls in
  let indexed =
    List.mapi (fun index decl -> index, decl) (Array.to_list decls)
  in
  let index_of_name =
    List.fold_left
      (fun map (index, (decl : L.decl)) -> String_map.add decl.name index map)
      String_map.empty indexed
  in
  (* Initialisation with effects happens in the given order: each such
     declaration depends on the one before it. *)
  let rec predecessors names map =
    match names with
    | previous :: (name :: _ as names) ->
      predecessors names (String_map.add name previous map)
    | [] | [_] -> map
  in
  let predecessors =
    predecessors
      (List.filter (fun name -> String_map.mem name index_of_name) init_order)
      String_map.empty
  in
  let dependencies (decl : L.decl) =
    Option.to_list (String_map.find_opt decl.name predecessors)
    @ dependencies decl
  in
  let graph =
    List.fold_left
      (fun graph (index, decl) ->
        let dependencies =
          List.filter_map
            (fun name -> String_map.find_opt name index_of_name)
            (dependencies decl)
        in
        Int.Map.add index (Int.Set.of_list dependencies) graph)
      Int.Map.empty indexed
  in
  SCC.connected_components_sorted_from_roots_to_leaf graph
  |> Array.to_list |> List.rev
  |> List.map (fun (component : SCC.component) ->
      match component with
      | No_loop index ->
        { recursive = Int.Set.mem index (Int.Map.find index graph);
          decls = [decls.(index)]
        }
      | Has_loop indexes ->
        { recursive = true;
          decls = List.map (fun index -> decls.(index)) indexes
        })
