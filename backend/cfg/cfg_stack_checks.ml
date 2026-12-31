(******************************************************************************
 *                                  OxCaml                                    *
 *                  Xavier Clerc and Mark Shinwell, Jane Street               *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2024 Jane Street Group LLC                                   *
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
module DLL = Doubly_linked_list

let is_nontail_call : Cfg.terminator -> bool =
 fun term_desc ->
  (* CR-soon xclerc for xclerc: reconsider whether this predicate is generic and
     well-defined enough to be moved to `Cfg` once the transitive checks are
     implemented. *)
  match term_desc with
  | Call_no_return _ | External_call_no_return _ | Call _ -> true
  | Prim { op = Probe _; _ } ->
    (* The wrapper that the probe site calls runs on this stack. *)
    true
  | Never | Always _ | Parity_test _ | Truth_test _ | Float_test _ | Int_test _
  | Switch _ | Return | Raise _ | Tailcall_self _ | Tailcall_func _
  | Prim { op = External _; _ }
  | Invalid _ ->
    false

(* Returns the stack check info, and the max of seen instruction ids. *)
let block_preproc_stack_check_result :
    Cfg.basic_block -> frame_size:int -> Emitaux.preproc_stack_check_result =
 fun block ~frame_size ->
  let contains_nontail_calls =
    (* XCR mshinwell: move to a method in Cfg somewhere?

       xclerc: I have extracted the match to a dedicated function, but I don't
       think the predicate is generic enough to be moved to `Cfg`. *)
    is_nontail_call block.terminator.desc
  in
  let max_frame_size =
    DLL.fold_left block.body ~init:block.terminator.stack_offset
      ~f:(fun max_stack_frame (instr : _ Cfg.instruction) ->
        Int.max max_stack_frame instr.stack_offset)
  in
  let max_frame_size = max_frame_size + frame_size in
  { max_frame_size; contains_nontail_calls }

type cfg_info =
  { max_frame_size : int;
    blocks_needing_stack_checks : Label.Set.t
  }

let build_cfg_info : Cfg.t -> frame_size:int -> cfg_info =
 fun cfg ~frame_size ->
  let init =
    { max_frame_size = 0; blocks_needing_stack_checks = Label.Set.empty }
  in
  Cfg.fold_blocks cfg ~init
    ~f:(fun label block { max_frame_size; blocks_needing_stack_checks } ->
      let preproc_stack_check_result =
        block_preproc_stack_check_result block ~frame_size
      in
      let block_needs_stack_checks =
        if Config.no_stack_checks
        then
          (* Only frames big enough to step over the stack's guard page need
             probing; [stack_guard_stride = 0] means there is no guard page to
             defend, so nothing is inserted. *)
          Domainstate.stack_guard_stride > 0
          && preproc_stack_check_result.max_frame_size
             >= Domainstate.stack_guard_stride
        else
          preproc_stack_check_result.contains_nontail_calls
          || preproc_stack_check_result.max_frame_size
             >= Stack_check.min_checked_frame_size
      in
      let max_frame_size =
        Int.max max_frame_size preproc_stack_check_result.max_frame_size
      in
      let blocks_needing_stack_checks =
        if block_needs_stack_checks
        then Label.Set.add label blocks_needing_stack_checks
        else blocks_needing_stack_checks
      in
      { max_frame_size; blocks_needing_stack_checks })

(* Populates `num_checks` with the number of blocks needing a stack check in the
   subtree whose root is the associated label, and returns that value. *)
let rec num_checks_tree :
    Cfg_dominators.dominator_tree ->
    blocks_needing_stack_checks:Label.Set.t ->
    num_checks:int Label.Tbl.t ->
    int =
 fun tree ~blocks_needing_stack_checks ~num_checks ->
  let num_for_root : int =
    if Label.Set.mem tree.label blocks_needing_stack_checks then 1 else 0
  in
  let num_for_children : int =
    List.fold_left
      (fun acc child ->
        acc + num_checks_tree child ~blocks_needing_stack_checks ~num_checks)
      0 tree.children
  in
  let res = num_for_root + num_for_children in
  Label.Tbl.replace num_checks tree.label res;
  res

(* Determines which block should have the stack check. `num_checks` contains for
   each label the number of blocks needing the check in the subtree; `to_cover`
   is the number of blocks needing the check at the entry point. We recursively
   choose the child whose `num_checks` is equal to `to_cover`, if it exists. *)
let rec find_stack_check_block :
    Cfg_dominators.dominator_tree ->
    to_cover:int ->
    num_checks:int Label.Tbl.t ->
    loop_infos:Cfg_loop_infos.t Lazy.t ->
    Label.t =
 fun tree ~to_cover ~num_checks ~loop_infos ->
  assert (to_cover = Label.Tbl.find num_checks tree.label);
  (* Either:
   *   to_cover = num_checks_child0 + ... + num_checks_childN
   * or (in the case where the current root block needs a stack check):
   *   to_cover = 1 + num_checks_child0 + ... + num_checks_childN
   * This allows us to work out whether to put a stack check before the
   * current root block, or before exactly one of the children.
   *)
  let candidates =
    List.filter
      (fun (child : Cfg_dominators.dominator_tree) ->
        to_cover = Label.Tbl.find num_checks child.label)
      tree.children
  in
  match candidates with
  | [] -> tree.label
  | [candidate] ->
    (* Never push a stack check into a loop. *)
    let candidate_is_in_a_loop =
      Label.Map.find candidate.label (Lazy.force loop_infos).loop_depths > 0
    in
    if candidate_is_in_a_loop
    then tree.label
    else find_stack_check_block candidate ~to_cover ~num_checks ~loop_infos
  | _ :: _ :: _ ->
    Misc.fatal_errorf
      "More than one child has num_checks = %d (= to_cover), maybe a bug in \
       num_checks_tree"
      to_cover

let is_prologue (instr : Cfg.basic Cfg.instruction) =
  match instr.desc with
  | Prologue -> true
  | Op _ | Reloadretaddr | Pushtrap _ | Poptrap _ | Epilogue | Stack_check _ ->
    false

(* Whether a prologue has always run by the time control enters [label], which
   must be the block chosen for the stack check. The answer may be [false] when
   different prologues run on different paths to [label]; that only makes the
   check demand more space than necessary. Epilogues can be ignored, since the
   chosen block dominates code that needs the prologue. *)
let prologue_has_run_before_block (cfg : Cfg.t) doms label =
  Cfg.fold_blocks cfg ~init:false ~f:(fun other_label block acc ->
      acc
      || Cfg_dominators.is_strictly_dominating doms other_label label
         && DLL.exists block.body ~f:is_prologue)

(* Where in the chosen block to put the check. *)
type position =
  | Block_start of { prologue_has_run : bool }
  | After_prologue of Cfg.basic Cfg.instruction DLL.cell

let insert_instruction (cfg : Cfg.t) (label : Label.t) ~position ~frame_size
    ~max_frame_size =
  let block = Cfg.get_block_exn cfg label in
  let stack_offset = Cfg.first_instruction_stack_offset block in
  let prologue_has_run =
    match position with
    | Block_start { prologue_has_run } -> prologue_has_run
    | After_prologue _ -> true
  in
  let max_frame_size_bytes =
    if Config.no_stack_checks
    then max_frame_size
    else
      (* Only ask for the part of the frame that is still to be allocated. *)
      let allocated =
        stack_offset + if prologue_has_run then frame_size else 0
      in
      Int.max 0 (max_frame_size - allocated)
  in
  (* Registers live across the check are the block's live-in = the next
     instruction's live-in. As [instr.live] is the live-across set, recover the
     live-in by adding the next instruction's arguments. This is what the
     emitter's [save_simd] needs to preserve SIMD registers across the realloc
     handler (a C call that clobbers caller-save SIMD registers).

     [Prologue] and [Epilogue] are skipped: they are inserted by [Cfg_prologue]
     after liveness was last computed, so their [live] field is a copy of a
     neighbour's live-across set that does not account for registers dying at
     the next instruction (and their [arg] is empty). Since they neither use nor
     define registers, the block's live-in is the live-in of the first other
     instruction. *)
  let rec live_in_from (cell : Cfg.basic Cfg.instruction DLL.cell option) =
    match cell with
    | None -> Reg.add_set_array block.terminator.live block.terminator.arg
    | Some cell -> (
      let instr = DLL.value cell in
      match instr.desc with
      | Prologue | Epilogue -> live_in_from (DLL.next cell)
      | Op _ | Reloadretaddr | Pushtrap _ | Poptrap _ | Stack_check _ ->
        Reg.add_set_array instr.live instr.arg)
  in
  let live =
    live_in_from
      (match position with
      | Block_start _ -> DLL.hd_cell block.body
      | After_prologue prologue -> DLL.next prologue)
  in
  let check : Cfg.basic Cfg.instruction =
    (* CR xclerc for xclerc: double check `available_before` and
       `available_across`.

       mshinwell: having these as None should be fine, so long as this is run
       before the forthcoming Cfg_available_regs (which it probably should be)?

       xclerc: (keeping the comment, and the explicit values below until all of
       that is implemented.) *)
    let id = InstructionId.get_and_incr cfg.next_instruction_id in
    Cfg.make_instruction ()
      ~desc:(Cfg.Stack_check { max_frame_size_bytes })
      ~stack_offset ~id ~live ~available_before:Reg_availability_set.Unreachable
      ~available_across:Reg_availability_set.Unreachable
  in
  match position with
  | Block_start _ -> DLL.add_begin block.body check
  | After_prologue prologue -> DLL.insert_after prologue check

(* An upper bound on the stack space, in bytes, used between the overflow branch
   of a check and the switch to the C stack in [caml_call_realloc_stack]. *)
let realloc_call_size = 32

(* A small enough frame fits, together with the call to the reallocation
   function, in the space that the caller left below the stack pointer. The
   prologue can then safely run before the check, which has less to ask for. For
   a bigger frame the check must come first. *)
let choose_position (cfg : Cfg.t) doms label ~frame_size =
  let block = Cfg.get_block_exn cfg label in
  let prologue =
    if
      Config.no_stack_checks
      || frame_size + realloc_call_size > Stack_check.stack_threshold_size
    then None
    else DLL.find_cell_opt block.body ~f:is_prologue
  in
  match prologue with
  | Some prologue -> After_prologue prologue
  | None ->
    Block_start
      { prologue_has_run = prologue_has_run_before_block cfg doms label }

let insert_stack_checks (cfg : Cfg.t) ~frame_size ~max_frame_size
    ~blocks_needing_stack_checks =
  (* CR-soon xclerc for xclerc: use the dominators and loop infos from
     Cfg_with_infos (at least on some paths). *)
  let doms = Cfg_dominators.build cfg in
  let loop_infos = lazy (Cfg_loop_infos.build cfg) in
  let tree = Cfg_dominators.dominator_tree doms in
  let num_checks = Label.Tbl.create (Label.Tbl.length cfg.blocks) in
  let num_checks_root =
    num_checks_tree tree ~blocks_needing_stack_checks ~num_checks
  in
  match num_checks_root with
  | 0 -> ()
  | to_cover ->
    let label = find_stack_check_block tree ~to_cover ~num_checks ~loop_infos in
    let position = choose_position cfg doms label ~frame_size in
    insert_instruction cfg label ~position ~frame_size ~max_frame_size

(* CR-someday xclerc for xclerc: we may want to duplicate the check in some
   cases, rather than simply pushing it down. *)
let cfg (cfg_with_layout : Cfg_with_layout.t) =
  let cfg = Cfg_with_layout.cfg cfg_with_layout in
  (let frame_size =
     Proc.frame_size ~stack_offset:0 ~num_stack_slots:cfg.fun_num_stack_slots
       ~contains_calls:cfg.fun_contains_calls
   in
   let { max_frame_size; blocks_needing_stack_checks } =
     build_cfg_info cfg ~frame_size
   in
   if not (Label.Set.is_empty blocks_needing_stack_checks)
   then
     if Label.Tbl.length cfg.blocks < !Oxcaml_flags.cfg_stack_checks_threshold
     then
       insert_stack_checks cfg ~frame_size ~max_frame_size
         ~blocks_needing_stack_checks
     else
       insert_instruction cfg cfg.entry_label
         ~position:(Block_start { prologue_has_run = false })
         ~frame_size ~max_frame_size);
  cfg_with_layout
