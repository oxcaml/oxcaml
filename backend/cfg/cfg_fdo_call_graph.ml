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

open! Int_replace_polymorphic_compare

(* Record call graph edges for each call in a block with a positive count. When
   the profile has targets for the call site, split the block count across them
   in proportion to their profile counts. This resolves indirect calls and calls
   through runtime stubs (such as [caml_applyN]) to the actual callees. Direct
   calls without profile targets fall back to their static callee. *)

(* CR-someday yusumez: A count is that of every version of a position. The
   blocks of the out-of-line code of a function that is mostly inlined then have
   the counts of all its inlined copies, and its calls are weighted here again,
   on top of their weights in the callers that the function is inlined into. *)

let callee_of_terminator (terminator : Cfg.terminator) =
  match terminator with
  | Call { op; label_after = _ } | Tailcall_func op | Call_no_return op ->
    Some op
  | Never | Always _ | Parity_test _ | Truth_test _ | Float_test _ | Int_test _
  | Switch _ | Return | Raise _ | Tailcall_self _ | External_call_no_return _
  | Prim _ | Invalid _ ->
    None

let print_edge ppf counts ~label ~callsite ~(callee : Fdo_call_graph.Callee.t)
    weight =
  Format.fprintf ppf "  call from block %a%a to %s: %Ld@."
    (Cfg_fdo_counts.print_block counts)
    label
    (Format.pp_print_option (fun ppf callsite ->
         Format.fprintf ppf " [%a]" Fdo_counter.print callsite))
    callsite
    (Asm_targets.Asm_symbol.encode (Fdo_call_graph.Callee.symbol callee))
    weight

let profiled_callees profile callsite =
  List.filter_map
    (fun (callee, ({ lower = _; upper; estimate } : Fdo_profile.Bound.t)) ->
      let count = Option.value estimate ~default:upper in
      if Float.compare count 0. > 0 then Some (callee, count) else None)
    (Option.fold ~none:[] ~some:(Fdo_profile.call_targets profile) callsite)

let record ~dump profile counts (cfg : Cfg.t) =
  Cfg.iter_blocks cfg ~f:(fun label block ->
      let weight = Cfg_fdo_counts.block_count counts label in
      match callee_of_terminator block.terminator.desc with
      | None -> ()
      | Some _ when Int64.compare weight 0L <= 0 -> ()
      | Some op -> (
        let callsite = Cfg.callsite_counter op in
        let add callee weight =
          Option.iter
            (fun ppf -> print_edge ppf counts ~label ~callsite ~callee weight)
            dump;
          Fdo_call_graph.add_edge ~from:cfg.fun_name ~callee ~weight
        in
        match profiled_callees profile callsite, op with
        | [], Direct { sym; _ } -> add (Symbol sym.sym_name) weight
        | [], Indirect _ -> ()
        | callees, (Direct _ | Indirect _) ->
          let total =
            List.fold_left (fun acc (_, count) -> acc +. count) 0. callees
          in
          List.iter
            (fun (callee, count) ->
              let share =
                Int64.of_float (Int64.to_float weight *. count /. total)
              in
              if Int64.compare share 0L > 0 then add (Entry callee) share)
            callees))
