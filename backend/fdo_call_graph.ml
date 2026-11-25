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

module D = Asm_targets.Asm_directives
module S = Asm_targets.Asm_symbol
module Hash = Fdo_counter.Position_hash

let alias_symbol hash = S.create_global ("caml_fdo_" ^ Hash.to_string hash)

module Callee = struct
  type t =
    | Symbol of string
    | Entry of Hash.t

  let compare a b =
    match a, b with
    | Symbol a, Symbol b -> String.compare a b
    | Symbol _, Entry _ -> -1
    | Entry _, Symbol _ -> 1
    | Entry a, Entry b -> Hash.compare a b

  let symbol = function
    | Symbol name -> S.create_global name
    | Entry hash -> alias_symbol hash
end

module Edge = struct
  type t =
    { from : string;
      callee : Callee.t
    }

  let compare a b =
    match String.compare a.from b.from with
    | 0 -> Callee.compare a.callee b.callee
    | c -> c
end

module Edge_map = Map.Make (Edge)

(* The edges of the current compilation unit, with their weights. *)
let edges = ref Edge_map.empty

let add_edge ~from ~callee ~weight =
  edges
    := Edge_map.update { Edge.from; callee }
         (fun existing ->
           Some (Int64.add weight (Option.value existing ~default:0L)))
         !edges

let reset () = edges := Edge_map.empty

(* CR yusumez: lld places the sorted sections at the start of .text, before the
   code_begin symbols of all compilation units, so that the functions it moves
   are in no code fragment of the runtime, and marshaling their closures fails.
   A linker script that keeps the OCaml code between caml_hot__code_begin and
   caml_hot__code_end would fix this. *)

(* SHT_LLVM_CALL_GRAPH_PROFILE (0x6fff4c09) with SHF_EXCLUDE (not linked into
   the output) and SHF_MERGE with an entry size of 8, as lld requires. Each
   entry is the 8-byte weight, preceded at the same offset by two R_X86_64_NONE
   relocations: the caller, then the callee. *)
let section =
  Asm_targets.Asm_section.Custom
    { names = [".llvm.call_graph_profile"];
      flags = Some "eM";
      args = ["@0x6fff4c09"; "8"];
      is_delayed = false
    }

let emit_section () =
  if not (Edge_map.is_empty !edges)
  then (
    (* The callee's compilation unit defines an alias only when the profile
       knows the function: references are weak, so that the linker drops the
       edges to functions it never sees. *)
    Edge_map.fold
      (fun { Edge.callee; _ } _ hashes ->
        match callee with Entry hash -> hash :: hashes | Symbol _ -> hashes)
      !edges []
    |> List.sort_uniq Hash.compare
    |> List.iter (fun hash -> D.weak (alias_symbol hash));
    D.switch_to_section ~emit_label_on_first_occurrence:false section;
    Edge_map.iter
      (fun { Edge.from; callee } weight ->
        D.reloc_x86_64_none ~target_symbol:(S.create_global from);
        D.reloc_x86_64_none ~target_symbol:(Callee.symbol callee);
        D.int64 weight)
      !edges;
    reset ())
