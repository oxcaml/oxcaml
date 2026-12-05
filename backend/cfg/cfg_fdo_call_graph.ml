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

(* The edges are the real call instructions of the blocks with a positive count,
   weighted by that count. The callees are the functions the profile saw the
   call site reach (its call-target index, each weighted by the count the trie
   has for the call site in as much of its inlining context as it recorded, the
   block count split in proportion), so that calls through the stubs of the
   runtime (caml_applyN and friends) and indirect calls resolve to the actual
   functions. A call the profile knows nothing about keeps its static callee if
   it has one. Self tail calls and external calls are not calls of the call
   graph. *)

let callee_of_terminator (terminator : Cfg.terminator) =
  match terminator with
  | Call { op; label_after = _ } | Tailcall_func op | Call_no_return op ->
    Some op
  | Never | Always _ | Parity_test _ | Truth_test _ | Float_test _ | Int_test _
  | Switch _ | Return | Raise _ | Tailcall_self _ | External_call_no_return _
  | Prim _ | Invalid _ ->
    None

(* The functions the profile saw the call site reach, with their counts. *)
let profiled_callees profile callsite =
  let context = Fdo_counter.hash callsite in
  List.filter_map
    (fun root ->
      let count =
        Fdo_profile.count_for_deepest_context profile ~root ~context
      in
      if Int64.compare count 0L > 0 then Some (root, count) else None)
    (Fdo_profile.call_targets profile (Fdo_counter.position callsite))

let print_edge ppf ~label ~callsite ~(callee : Fdo_call_graph.Callee.t) weight =
  Format.fprintf ppf "  call from block %a%a to %s: %Ld@." Label.format label
    (Format.pp_print_option (fun ppf callsite ->
         Format.fprintf ppf " [%a]" Fdo_counter.print callsite))
    callsite
    (Asm_targets.Asm_symbol.encode (Fdo_call_graph.Callee.symbol callee))
    weight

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
            (fun ppf -> print_edge ppf ~label ~callsite ~callee weight)
            dump;
          Fdo_call_graph.add_edge ~from:cfg.fun_name ~callee ~weight
        in
        let profiled =
          Option.fold ~none:[] ~some:(profiled_callees profile) callsite
        in
        match profiled, op with
        | [], Direct { sym; _ } -> add (Symbol sym.sym_name) weight
        | [], Indirect _ -> ()
        | callees, (Direct _ | Indirect _) ->
          (* In floating point, as the product of two counts can overflow. *)
          let total =
            List.fold_left
              (fun acc (_, n) -> acc +. Int64.to_float n)
              0. callees
          in
          List.iter
            (fun (root, n) ->
              let share =
                Int64.of_float
                  (Int64.to_float weight *. Int64.to_float n /. total)
              in
              if Int64.compare share 0L > 0 then add (Entry root) share)
            callees))
