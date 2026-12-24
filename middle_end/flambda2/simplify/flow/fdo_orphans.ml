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

module T = Flow_types

(* CR-someday yusumez: This ignores exceptional control flow:

   - an orphan after a call that raises is over-counted by the number of raises;

   - an orphan in an exception handler is dropped if the handler is only entered
   from calls that raise;

   - an orphan in a loop with no switch inside, which only an exception can
   leave, counts the entries into the loop instead of its iterations. *)

(* CR-someday yusumez: This is the only place in which we reattach orphaned
   counters. Later passes can still drop some counters (for instance, switches
   taht become a table lookup in [To_cmm]). The main reason we bother here is
   because inlined callsite/entry counters are important to preserve context.
   The rest of these counters don't seem to matter much. *)

(* CR-someday yusumez: We wouldn't need this if counters could additionally
   attach to continuation handlers themselves (and [Ccatch] in Cmm, and basic
   blocks in SSA/CFG, etc.). Metadata emission + profile generation still work
   with this since they can handle any counter event in any part of the
   executable. This is more robust and simpler than what we do now. The catch is
   that we would have to touch a lot of modules in simplify and to_cmm to make
   this work (plus a bunch of other subtleties later on). We will experiment
   with this as a follow-up. *)

let none : T.Fdo_orphans_result.t =
  { at_entry = Fdo_annotation.empty;
    after_use = Apply_cont_rewrite_id.Map.empty
  }

(* Pull orphaned counters back through chains (via
   [Continuation_info.unconditional_exit_use]). *)
let collect_orphans cont_map control_flow_graph =
  let next_continuations =
    Continuation.Map.filter_map
      (fun _ (info : T.Continuation_info.t) ->
        match info.unconditional_exit_use with
        | None -> None
        | Some use ->
          Continuation.Map.fold
            (fun cont uses next ->
              if Apply_cont_rewrite_id.Map.mem use uses then Some cont else next)
            info.apply_cont_args None)
      cont_map
  in
  Control_flow_graph.fixpoint control_flow_graph
    ~init:
      (Continuation.Map.map
         (fun (info : T.Continuation_info.t) -> info.fdo_orphans)
         cont_map)
    ~eq:Fdo_annotation.equal
    ~f:(fun ~caller ~caller_set ~callee ~callee_set ->
      match Continuation.Map.find_or_null caller next_continuations with
      | This next when Continuation.equal next callee ->
        Fdo_annotation.combine caller_set callee_set
      | This _ | Null -> caller_set)

let orphans_from orphans cont =
  match Continuation.Map.find_or_null cont orphans with
  | Null -> Fdo_annotation.empty
  | This orphans -> orphans

let switch_arm_targets (info : T.Continuation_info.t) =
  match info.unconditional_exit_use with
  | Some _ -> Apply_cont_rewrite_id.Map.empty
  | None ->
    (* We have a [Switch], [Invalid], or a never-returning [Apply] here.
       Including the latter two here is harmless for the purpose of FDO
       counts. *)
    Continuation.Map.fold
      (fun cont uses targets ->
        Apply_cont_rewrite_id.Map.disjoint_union targets
          (Apply_cont_rewrite_id.Map.map (fun _ -> cont) uses))
      info.apply_cont_args Apply_cont_rewrite_id.Map.empty

let compute ~(source_info : T.Acc.t) ~control_flow_graph :
    T.Fdo_orphans_result.t =
  let map = source_info.map in
  let no_orphans =
    Continuation.Map.for_all
      (fun _ (info : T.Continuation_info.t) ->
        Fdo_annotation.is_empty info.fdo_orphans)
      map
  in
  if no_orphans
  then none
  else
    let orphans = collect_orphans map control_flow_graph in
    let at_entry = orphans_from orphans source_info.dummy_toplevel_cont in
    let after_use =
      (* compute switch arm target [Continuation.t]s *)
      Continuation.Map.fold
        (fun _ info targets ->
          Apply_cont_rewrite_id.Map.disjoint_union targets
            (switch_arm_targets info))
        map Apply_cont_rewrite_id.Map.empty
      (* put the counters corresponding to said [Continuation.t] into the map *)
      |> Apply_cont_rewrite_id.Map.filter_map (fun _ cont ->
          let orphans = orphans_from orphans cont in
          if Fdo_annotation.is_empty orphans then None else Some orphans)
    in
    { at_entry; after_use }
