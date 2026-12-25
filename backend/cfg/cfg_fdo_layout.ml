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

[@@@ocaml.warning "+a-40-41-42"]

module DLL = Doubly_linked_list

let build_layout counts cfg_with_layout =
  let cfg = Cfg_with_layout.cfg cfg_with_layout in
  let layout = DLL.to_list (Cfg_with_layout.layout cfg_with_layout) in
  (* Block sizes are estimated at 4 bytes per instruction. *)
  let blocks =
    List.map
      (fun label ->
        let block = Cfg.get_block_exn cfg label in
        ( label,
          4 * (DLL.length block.body + 1),
          Cfg_fdo_counts.block_count counts label ))
      layout
    |> Array.of_list
  in
  let edges =
    List.concat_map
      (fun src ->
        List.map
          (fun (dst, weight) -> src, dst, weight)
          (Cfg_fdo_counts.successor_edge_weights counts src))
      layout
  in
  Cfg_fdo_ext_tsp.layout ~blocks ~edges

(* CR-someday yusumez: the counts could instead give the edges likelihoods (see
   [Branch_annotations]), for the static layout of [Cfg_block_layout] and the
   other users of likelihoods. *)
(* CR-soon yusumez: Test the quality of the layouts by comparing a static score
   of the layout with and without the profile. *)
let reorder_blocks counts cfg_with_layout =
  if Cfg_fdo_counts.is_profiled counts
  then
    Cfg_with_layout.set_layout cfg_with_layout
      (DLL.of_list (build_layout counts cfg_with_layout))

let dump ppf counts cfg_with_layout =
  if Cfg_fdo_counts.is_profiled counts
  then
    Format.fprintf ppf "  layout:%a@."
      (fun ppf layout ->
        DLL.iter layout ~f:(fun label ->
            Format.fprintf ppf " %a" (Cfg_fdo_counts.print_block counts) label))
      (Cfg_with_layout.layout cfg_with_layout)
