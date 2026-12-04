[@@@ocaml.warning "+a-30-40-41-42"]

open! Int_replace_polymorphic_compare
open! Regalloc_utils
open! Regalloc_split_utils
module DLL = Doubly_linked_list

type destructions_at_end = (destruction_kind * Reg.Set.t) Label.Map.t

type unqualified_definitions_at_beginning = Reg.Set.t Label.Map.t

type definitions_at_beginning = definition_kind Reg.Map.t Label.Map.t

type phi_at_beginning = Reg.Set.t Label.Map.t

type additional_uses = Reg.Set.t Label.Map.t

let additional_uses_in_block additional_uses label =
  match Label.Map.find_opt label additional_uses with
  | None -> Reg.Set.empty
  | Some regs -> regs

let occurs_with_additional_uses ~additional_uses block reg =
  occurs_block block reg
  || Reg.Set.mem reg (additional_uses_in_block additional_uses block.Cfg.start)

type t =
  { destructions_at_end : destructions_at_end;
    definitions_at_beginning : definitions_at_beginning;
    phi_at_beginning : phi_at_beginning;
    stack_slots : Regalloc_stack_slots.t
  }

let log_renaming_info : t -> unit =
 fun state ->
  log "renaming_infos";
  indent ();
  log "destructions:";
  indent ();
  Label.Map.iter
    (fun label (kind, regset) ->
      log " - end of block %a %s (%a)" Label.format label
        (match kind with
        | Destruction_on_all_paths -> "[all-paths]"
        | Destruction_only_on_exceptional_path -> "[exn-only]")
        Printreg.regset regset)
    state.destructions_at_end;
  dedent ();
  log "definitions:";
  indent ();
  Label.Map.iter
    (fun label regs ->
      log " - beginning of block %a (reloads: %a)" Label.format label
        Printreg.regmap regs)
    state.definitions_at_beginning;
  dedent ();
  log "phi:";
  indent ();
  Label.Map.iter
    (fun label regset ->
      log " - beginning of block %a (%a)" Label.format label Printreg.regset
        regset)
    state.phi_at_beginning;
  dedent ();
  dedent ()

(* Optimizes `destructions_at_end` and `definitions_at_beginning` by moving
   spills and reloads outside of loops when possible.

   A destroyed register that is not written inside a loop has a loop-invariant
   stack slot, so its destruction (spill) can be moved before the loop. A
   destroyed register that is neither read nor written can have both its
   destruction and definition moved entirely outside the loop. *)
module ExtractSpillsAndReloadsFromLoops : sig
  val optimize :
    Cfg_with_infos.t ->
    additional_uses:additional_uses ->
    destructions_at_end:destructions_at_end ->
    definitions_at_beginning:unqualified_definitions_at_beginning ->
    destructions_at_end * unqualified_definitions_at_beginning
end = struct
  type loop_sets =
    { destroyed : Reg.Set.t;
      read : Reg.Set.t;
      written : Reg.Set.t
    }

  let compute_loop_sets cfg loop destructions_at_end ~additional_uses =
    Label.Set.fold
      (fun label { destroyed; read; written } ->
        let destroyed_here =
          match Label.Map.find_opt label destructions_at_end with
          | None -> Reg.Set.empty
          | Some (_kind, regs) -> regs
        in
        let destroyed = Reg.Set.union destroyed destroyed_here in
        let block = Cfg.get_block_exn cfg label in
        let read =
          Reg.Set.union read (additional_uses_in_block additional_uses label)
        in
        let[@inline] update : type a.
            Reg.Set.t * Reg.Set.t -> a Cfg.instruction -> Reg.Set.t * Reg.Set.t
            =
         fun (read, written) instr ->
          let read = Reg.add_set_array read instr.arg in
          let written = Reg.add_set_array written instr.res in
          read, written
        in
        let read, written =
          DLL.fold_left block.body
            ~init:(update (read, written) block.terminator)
            ~f:update
        in
        { destroyed; read; written })
      loop
      { destroyed = Reg.Set.empty;
        read = Reg.Set.empty;
        written = Reg.Set.empty
      }

  let optimize_loop cfg ~header ~additional_uses (loop : Label.Set.t)
      (destructions_at_end, definitions_at_beginning) =
    if debug
    then (
      log "ExtractSpillsAndReloadsFromLoops.optimize_loop";
      indent ());
    let { destroyed; read; written } =
      compute_loop_sets cfg loop destructions_at_end ~additional_uses
    in
    (* [to_move_destructions]: destroyed and not written — stack slot is
       loop-invariant, so the spill can be moved before the loop.
       [to_move_definitions]: destroyed and not read or written — the value is
       not needed in the loop, so the reload can be moved after the loop. *)
    let to_move_destructions = Reg.Set.diff destroyed written in
    let to_move_definitions = Reg.Set.diff to_move_destructions read in
    match Reg.Set.is_empty to_move_destructions with
    | true ->
      if debug
      then (
        log "no move available";
        dedent ());
      destructions_at_end, definitions_at_beginning
    | false ->
      if debug
      then (
        Reg.Set.iter
          (fun reg -> log "%a spill+unspill moved" Printreg.reg reg)
          to_move_definitions;
        Reg.Set.iter
          (fun reg -> log "%a spill moved" Printreg.reg reg)
          (Reg.Set.diff to_move_destructions to_move_definitions));
      (* Remove destructions for not-written and definitions for not-occurring
         registers from inside the loop. *)
      let (destructions_at_end, definitions_at_beginning) :
          destructions_at_end * unqualified_definitions_at_beginning =
        Label.Set.fold
          (fun label (destructions_at_end, definitions_at_beginning) ->
            let destructions_at_end =
              Label.Map.update label
                (function
                  | None -> None
                  | Some (kind, regs) ->
                    Some (kind, Reg.Set.diff regs to_move_destructions))
                destructions_at_end
            in
            let definitions_at_beginning =
              Label.Map.update label
                (function
                  | None -> None
                  | Some regs -> Some (Reg.Set.diff regs to_move_definitions))
                definitions_at_beginning
            in
            destructions_at_end, definitions_at_beginning)
          loop
          (destructions_at_end, definitions_at_beginning)
      in
      (* Add destructions before the loop. *)
      let all_loop_predecessors : Label.Set.t =
        Label.Set.diff (Cfg.get_block_exn cfg header).predecessors loop
      in
      let destructions_at_end : destructions_at_end =
        Label.Set.fold
          (fun label acc ->
            if debug then log "destructions now happen at %a" Label.print label;
            Label.Map.update label
              (function
                | None -> Some (Destruction_on_all_paths, to_move_destructions)
                | Some (_kind, regs) ->
                  (* CR xclerc for xclerc: double-check the kind is correct. *)
                  Some
                    ( Destruction_on_all_paths,
                      Reg.Set.union regs to_move_destructions ))
              acc)
          all_loop_predecessors destructions_at_end
      in
      (* Add definitions after the loop. *)
      let all_loop_successors : Label.Set.t =
        Label.Set.diff
          (Label.Set.fold
             (fun l acc ->
               Label.Set.union acc
                 (Cfg.successor_labels ~normal:true ~exn:true
                    (Cfg.get_block_exn cfg l)))
             loop Label.Set.empty)
          loop
      in
      let definitions_at_beginning : unqualified_definitions_at_beginning =
        Label.Set.fold
          (fun label acc ->
            if debug then log "definitions now happen at %a" Label.print label;
            Label.Map.update label
              (function
                | None -> Some to_move_definitions
                | Some regs -> Some (Reg.Set.union regs to_move_definitions))
              acc)
          all_loop_successors definitions_at_beginning
      in
      if debug then dedent ();
      destructions_at_end, definitions_at_beginning

  let optimize cfg_with_infos ~additional_uses ~destructions_at_end
      ~definitions_at_beginning =
    if debug
    then (
      log "ExtractSpillsAndReloadsFromLoops.optimize";
      indent ());
    let cfg = Cfg_with_infos.cfg cfg_with_infos in
    let loop_infos = Cfg_with_infos.loop_infos cfg_with_infos in
    let res =
      Label.Map.fold
        (fun loop_header loops acc ->
          let loops = Cfg_loop_infos.merge_loops loops in
          let loops =
            List.sort ~cmp:Cfg_loop_infos.compare_loop_by_cardinal loops
          in
          (* we use `fold_right` to start with the bigger loops *)
          List.fold_right loops ~init:acc ~f:(fun loop acc ->
              optimize_loop cfg ~header:loop_header ~additional_uses loop acc))
        loop_infos.header_map
        (destructions_at_end, definitions_at_beginning)
    in
    if debug then dedent ();
    res
end

(* Optimizes `destructions_at_end` and `definitions_at_beginning`, by moving
   definitions down and destructions up. Doing so create more opportunities for
   `RemoveReloadSpillInSameBlock`, and reduces the live ranges of temporaries,
   hence making things slightly easier for the register allocator. *)
module MoveSpillsAndReloads : sig
  val optimize :
    Cfg_with_infos.t ->
    additional_uses:additional_uses ->
    destructions_at_end:destructions_at_end ->
    definitions_at_beginning:unqualified_definitions_at_beginning ->
    destructions_at_end * unqualified_definitions_at_beginning
end = struct
  (** A definition at the begin of a block can be moved down if:

      - the block does neither raise nor end with a destruction point;
      - the block has only one normal successor and no exceptional successor;
      - the successor has only one predecessor;
      - the block and its successor are different;
      - the defined register has no occurrences in the block. *)
  let move_definitions_at_beginning_down :
      Cfg_with_infos.t ->
      additional_uses:additional_uses ->
      definitions_at_beginning:unqualified_definitions_at_beginning ->
      unqualified_definitions_at_beginning * Label.t Stack.t =
   fun cfg_with_infos ~additional_uses ~definitions_at_beginning ->
    if debug
    then (
      log "MoveSpillsAndReloads.move_definitions_at_beginning_down";
      indent ());
    let definitions_at_beginning = ref definitions_at_beginning in
    let doms = Cfg_with_infos.dominators cfg_with_infos in
    let stack = Stack.create () in
    Cfg_dominators.iter_breadth_dominator_forest doms
      ~f:(fun (label : Label.t) ->
        Stack.push label stack;
        let block = Cfg_with_infos.get_block_exn cfg_with_infos label in
        match Label.Map.find_opt label !definitions_at_beginning with
        | None -> ()
        | Some (definitions : Reg.Set.t) -> (
          if
            Option.is_none (destruction_point_at_end block)
            && Option.is_none block.exn
          then
            let successor_labels =
              Cfg.successor_labels ~normal:true ~exn:false block
            in
            match Label.Set.cardinal successor_labels with
            | 1 ->
              let successor_label = Label.Set.choose successor_labels in
              let successor_block =
                Cfg.get_block_exn
                  (Cfg_with_infos.cfg cfg_with_infos)
                  successor_label
              in
              if
                (not (Label.equal label successor_label))
                && Label.Set.cardinal successor_block.predecessors = 1
              then
                let to_move : Reg.Set.t =
                  (* CR-soon xclerc for xclerc: consider ignoring `res` to speed
                     up the check. *)
                  Reg.Set.filter
                    (fun (reg : Reg.t) ->
                      let occurs =
                        occurs_with_additional_uses ~additional_uses block reg
                      in
                      not occurs)
                    definitions
                in
                if not (Reg.Set.is_empty to_move)
                then (
                  if debug
                  then
                    log "moving %a from block %a to block %a" Printreg.regset
                      to_move Label.format label Label.format successor_label;
                  definitions_at_beginning
                    := Label.Map.update label
                         (function
                           | None -> assert false
                           | Some set -> Some (Reg.Set.diff set to_move))
                         !definitions_at_beginning;
                  definitions_at_beginning
                    := Label.Map.update successor_label
                         (function
                           | None -> Some to_move
                           | Some set -> Some (Reg.Set.union set to_move))
                         !definitions_at_beginning)
            | _ -> ()));
    if debug then dedent ();
    !definitions_at_beginning, stack

  (** A destruction at the end of a block can be move up if:

      - the block is not a trap handler;
      - the block has only one predecessor;
      - the predecessor has only one (normal) successor;
      - the predecessor does neither raise nor end with a destruction point;
      - the block and the predecessor are different;
      - the destroyed register has no occurrences in the block (including
        definitions). *)
  let move_destructions_at_end_up :
      Cfg_with_infos.t ->
      Label.t Stack.t ->
      additional_uses:additional_uses ->
      definitions_at_beginning:unqualified_definitions_at_beginning ->
      destructions_at_end:destructions_at_end ->
      destructions_at_end =
   fun cfg_with_infos stack ~additional_uses ~definitions_at_beginning
       ~destructions_at_end ->
    if debug
    then (
      log "MoveSpillsAndReloads.move_destructions_at_end_up";
      indent ());
    let destructions_at_end = ref destructions_at_end in
    while not (Stack.is_empty stack) do
      let label = Stack.pop stack in
      let block = Cfg_with_infos.get_block_exn cfg_with_infos label in
      match Label.Map.find_opt label !destructions_at_end with
      | None -> ()
      | Some (destruction_kind, destructions) ->
        if
          (not block.is_trap_handler)
          && Label.Set.cardinal block.predecessors = 1
        then
          let predecessor_label = Label.Set.choose block.predecessors in
          let predecessor_block =
            Cfg.get_block_exn
              (Cfg_with_infos.cfg cfg_with_infos)
              predecessor_label
          in
          if
            (not (Label.equal label predecessor_label))
            && Option.is_none predecessor_block.exn
            && Option.is_none (destruction_point_at_end predecessor_block)
            && Label.Set.cardinal
                 (Cfg.successor_labels ~normal:true ~exn:false predecessor_block)
               = 1
          then
            let to_move : Reg.Set.t =
              Reg.Set.filter
                (fun (reg : Reg.t) ->
                  (* CR-soon xclerc for xclerc: consider ignoring `arg` to speed
                     up the check. *)
                  let occurs_block =
                    occurs_with_additional_uses ~additional_uses block reg
                  in
                  let occurs_defs =
                    match Label.Map.find_opt label definitions_at_beginning with
                    | None -> false
                    | Some defs -> Reg.Set.mem reg defs
                  in
                  not (occurs_block || occurs_defs))
                destructions
            in
            if not (Reg.Set.is_empty to_move)
            then (
              if debug
              then
                log "moving %a from block %a to block %a" Printreg.regset
                  to_move Label.format label Label.format predecessor_label;
              destructions_at_end
                := Label.Map.update label
                     (function
                       | None -> assert false
                       | Some (destruction_kind, set) ->
                         Some (destruction_kind, Reg.Set.diff set to_move))
                     !destructions_at_end;
              destructions_at_end
                := Label.Map.update predecessor_label
                     (function
                       | None -> Some (destruction_kind, to_move)
                       | Some (destruction_kind, set) ->
                         Some (destruction_kind, Reg.Set.union set to_move))
                     !destructions_at_end)
    done;
    if debug then dedent ();
    !destructions_at_end

  let optimize cfg_with_infos ~additional_uses ~destructions_at_end
      ~definitions_at_beginning =
    if debug
    then (
      log "MoveSpillsAndReloads.optimize";
      indent ());
    let definitions_at_beginning, stack =
      move_definitions_at_beginning_down cfg_with_infos ~additional_uses
        ~definitions_at_beginning
    in
    let destructions_at_end =
      move_destructions_at_end_up cfg_with_infos stack ~additional_uses
        ~definitions_at_beginning ~destructions_at_end
    in
    if debug then dedent ();
    destructions_at_end, definitions_at_beginning
end

(* Optimizes `destructions_at_end` and `definitions_at_beginning`, by deleting
   registers that appear in both for a given block if the registers are not used
   in said block. *)
module RemoveReloadSpillInSameBlock : sig
  val optimize :
    Cfg_with_infos.t ->
    additional_uses:additional_uses ->
    destructions_at_end:destructions_at_end ->
    definitions_at_beginning:unqualified_definitions_at_beginning ->
    destructions_at_end * unqualified_definitions_at_beginning
end = struct
  let optimize cfg_with_infos ~additional_uses ~destructions_at_end
      ~definitions_at_beginning =
    if debug
    then (
      log "RemoveReloadSpillInSameBlock.optimize";
      indent ());
    let destructions_at_end = ref destructions_at_end in
    let definitions_at_beginning =
      Label.Map.mapi
        (fun (label : Label.t) (definitions : Reg.Set.t) ->
          if debug
          then (
            log "block %a" Label.format label;
            indent ());
          match Label.Map.find_opt label !destructions_at_end with
          | None -> definitions
          | Some (Destruction_only_on_exceptional_path, _) -> definitions
          | Some (Destruction_on_all_paths, destructions) -> (
            if debug
            then (
              log "definitions: %a" Printreg.regset definitions;
              log "destructions: %a" Printreg.regset destructions;
              indent ());
            let can_be_removed : Reg.Set.t =
              Reg.Set.filter
                (fun (reg : Reg.t) ->
                  if debug then log "register %a" Printreg.reg reg;
                  match Reg.Set.mem reg destructions with
                  | false ->
                    if debug then log "(not among destructions)";
                    false
                  | true ->
                    let block =
                      Cfg_with_infos.get_block_exn cfg_with_infos label
                    in
                    let occurs =
                      occurs_with_additional_uses ~additional_uses block reg
                    in
                    if debug then log "occurs? %B" occurs;
                    not occurs)
                definitions
            in
            if debug
            then (
              dedent ();
              log "can be removed: %a" Printreg.regset can_be_removed);
            match Reg.Set.is_empty can_be_removed with
            | true -> definitions
            | false ->
              destructions_at_end
                := Label.Map.update label
                     (function
                       | None -> assert false
                       | Some (kind, set) ->
                         Some (kind, Reg.Set.diff set can_be_removed))
                     !destructions_at_end;
              Reg.Set.diff definitions can_be_removed))
        definitions_at_beginning
    in
    if debug
    then (
      dedent ();
      dedent ());
    !destructions_at_end, definitions_at_beginning
end

(* Optimizes `destructions_at_end` by avoiding the repeated spill of a constant.
   If a register is set only once, then all spills of that register dominated by
   a spill of the same register can be deleted. *)
module RemoveDominatedSpillsForConstants : sig
  val optimize :
    Cfg_with_infos.t ->
    destructions_at_end:destructions_at_end ->
    uses:Uses.t ->
    destructions_at_end
end = struct
  let rec remove_dominated_spills :
      Cfg_dominators.t ->
      Cfg_dominators.dominator_tree ->
      uses:Uses.t ->
      already_spilled:Label.t Reg.Map.t ->
      destructions_at_end:destructions_at_end ->
      destructions_at_end =
   fun doms tree ~uses ~already_spilled ~destructions_at_end ->
    if debug
    then (
      log "remove_dominated_spills %a" Label.format tree.label;
      indent ());
    let already_spilled = ref already_spilled in
    let destructions_at_end : (destruction_kind * Reg.Set.t) Label.Map.t =
      Label.Map.update tree.label
        (function
          | Some (Destruction_on_all_paths, destroyed) ->
            let destroyed : Reg.Set.t =
              Reg.Set.filter
                (fun (reg : Reg.t) ->
                  if debug then log "register %a" Printreg.reg reg;
                  let keep =
                    match Reg.Tbl.find_opt uses reg with
                    | None | Some Maybe_more_than_once -> true
                    | Some (At_most_once _) -> (
                      match Reg.Map.find_opt reg !already_spilled with
                      | None ->
                        if debug
                        then (
                          indent ();
                          log "case/2";
                          dedent ());
                        true
                      | Some spilled_at ->
                        if debug && Param.get invariants
                        then
                          if
                            not
                              (Cfg_dominators.is_strictly_dominating doms
                                 spilled_at tree.label)
                          then fatal "inconsistent dominator tree";
                        if debug
                        then (
                          indent ();
                          log "case/3 (already spilled at %a)" Label.format
                            spilled_at;
                          dedent ());
                        false)
                  in
                  if keep
                  then
                    already_spilled
                      := Reg.Map.add reg tree.label !already_spilled;
                  if debug
                  then (
                    indent ();
                    log "keep? %B" keep;
                    dedent ());
                  keep)
                destroyed
            in
            if Reg.Set.is_empty destroyed
            then (
              if debug
              then (
                indent ();
                log "(the destroyed set is empty)";
                dedent ());
              None)
            else Some (Destruction_on_all_paths, destroyed)
          | Some (Destruction_only_on_exceptional_path, _) as existing ->
            if debug
            then (
              indent ();
              log "(ignored as a half-destruction point)";
              dedent ());
            existing
          | None ->
            if debug
            then (
              indent ();
              log "(not a destruction point)";
              dedent ());
            None)
        destructions_at_end
    in
    let res =
      List.fold_left tree.children ~init:destructions_at_end
        ~f:(fun destructions_at_end (child : Cfg_dominators.dominator_tree) ->
          if debug then log "child %a" Label.format child.label;
          remove_dominated_spills doms child ~uses
            ~already_spilled:!already_spilled ~destructions_at_end)
    in
    if debug then dedent ();
    res

  let optimize cfg_with_infos ~destructions_at_end ~uses =
    if debug
    then (
      log "RemoveDominatedSpillsForConstants.optimize";
      indent ());
    if debug
    then (
      log "uses:";
      indent ();
      log "%a" Uses.format uses;
      dedent ());
    let doms = Cfg_with_infos.dominators cfg_with_infos in
    let forest = Cfg_dominators.dominator_forest doms in
    let res =
      List.fold_left forest ~init:destructions_at_end
        ~f:(fun destructions_at_end dominator_tree ->
          remove_dominated_spills doms dominator_tree ~uses
            ~already_spilled:Reg.Map.empty ~destructions_at_end)
    in
    dedent ();
    res
end

(* Qualifies `definitions_at_beginning`, turning a definition into a
   `Rematerialize` when the register can be recomputed by a copy of its source
   (cf. [try_rematerialize]), and into a `Reload` otherwise. The source and its
   arguments have to be definitely defined at the beginning of the block, so
   that the copy is not speculative. *)
module RewriteAsRematerialize : sig
  val optimize :
    Cfg_with_infos.t ->
    uses:Uses.t ->
    definitely_defined:Definitely_defined.t Lazy.t ->
    additional_uses:additional_uses ->
    allow_new_uses:bool ->
    destructions_at_end:destructions_at_end ->
    definitions_at_beginning:unqualified_definitions_at_beginning ->
    definition_kind Reg.Map.t Label.Map.t
end = struct
  let block_cost cfg_with_infos (block : Cfg.basic_block) =
    let loop_depths = (Cfg_with_infos.loop_infos cfg_with_infos).loop_depths in
    let loop_depth =
      Option.value (Label.Map.find_opt block.start loop_depths) ~default:0
    in
    SpillCosts.block_cost block ~loop_depth

  (* The cost of the spills of each register. *)
  let spill_costs cfg_with_infos ~(destructions_at_end : destructions_at_end) =
    let costs = SpillCosts.empty () in
    Label.Map.iter
      (fun label ((_ : destruction_kind), regs) ->
        let block = Cfg_with_infos.get_block_exn cfg_with_infos label in
        let cost = block_cost cfg_with_infos block in
        Reg.Set.iter (fun reg -> SpillCosts.add_to_reg costs reg cost) regs)
      destructions_at_end;
    costs

  let optimize cfg_with_infos ~uses ~definitely_defined ~additional_uses
      ~allow_new_uses ~destructions_at_end ~definitions_at_beginning =
    if debug
    then (
      log "RewriteAsRematerialize.optimize";
      indent ());
    let enabled = Param.get split_rematerialize in
    let spill_costs = lazy (spill_costs cfg_with_infos ~destructions_at_end) in
    let result =
      Label.Map.mapi
        (fun (label : Label.t) (regs : Reg.Set.t) ->
          let candidates =
            if not enabled
            then Reg.Map.empty
            else
              let live_at_beginning =
                live_at_block_beginning cfg_with_infos label
              in
              let definitely_defined = Lazy.force definitely_defined in
              let is_available reg =
                Definitely_defined.mem definitely_defined label reg
              in
              (* An argument must be live at the beginning of the block (so that
                 split keeps its value available there), set at most once (so
                 that this value is the one the source read), and definitely
                 defined (so that it is not garbage on some path). Unless new
                 uses are allowed, it must also already be an additional use of
                 the block. *)
              let previous_uses =
                additional_uses_in_block additional_uses label
              in
              (* A new use makes the argument defined in the block. Unless the
                 block already needs the argument, this must not cost more than
                 the spills of the rematerialized register, which are all a
                 rematerialization can save. *)
              let block = Cfg_with_infos.get_block_exn cfg_with_infos label in
              let block_cost = block_cost cfg_with_infos block in
              let spill_costs = Lazy.force spill_costs in
              let is_needed reg =
                Reg.Set.mem reg regs || occurs_block block reg
              in
              let is_arg_ok ~rematerialized reg =
                at_most_once_in uses live_at_beginning reg
                && is_available reg
                && (Reg.Set.mem reg previous_uses
                   || allow_new_uses
                      && (is_needed reg
                         || block_cost
                            <= SpillCosts.for_reg spill_costs rematerialized))
              in
              (* A rematerialization is inserted at the beginning of the block,
                 where physical registers can be live (e.g. the results of the
                 call ending the predecessor): it must not destroy any of
                 them. *)
              let physical_live_at_beginning =
                lazy
                  (Reg.Set.filter Reg.is_reg
                     (live_before_block cfg_with_infos label))
              in
              let destroys_live_register (source : Instruction.t) =
                let destroyed = Proc.destroyed_at_basic source.desc in
                Array.length destroyed > 0
                && Reg.Set.exists
                     (fun live -> Array.exists destroyed ~f:(Reg.same_loc live))
                     (Lazy.force physical_live_at_beginning)
              in
              Reg.Set.fold
                (fun reg acc ->
                  let is_arg_ok = is_arg_ok ~rematerialized:reg in
                  match try_rematerialize uses ~is_arg_ok ~is_available reg with
                  | Some source when not (destroys_live_register source) ->
                    Reg.Map.add reg source acc
                  | Some _ | None -> acc)
                regs Reg.Map.empty
          in
          if debug
          then (
            log "block %a" Label.format label;
            indent ();
            Reg.Map.iter
              (fun reg (load : Instruction.t) ->
                log "remat %a from instruction %a" Printreg.reg reg
                  InstructionId.format load.id)
              candidates;
            dedent ());
          Reg.Set.fold
            (fun (reg : Reg.t) acc ->
              let kind : definition_kind =
                match Reg.Map.find_opt reg candidates with
                | Some load -> Rematerialize load
                | None -> Reload
              in
              Reg.Map.add reg kind acc)
            regs Reg.Map.empty)
        definitions_at_beginning
    in
    if debug then dedent ();
    result
end

let add_destruction_point_at_end :
    Cfg_with_infos.t ->
    Cfg.basic_block ->
    destruction_kind ->
    destructions_at_end ->
    destructions_at_end =
 fun cfg_with_infos block kind destructions_at_end ->
  let destroyed_regs : Reg.Set.t =
    match kind with
    | Destruction_on_all_paths -> (
      match
        Cfg_with_infos.liveness_find_opt cfg_with_infos block.terminator.id
      with
      | None ->
        fatal
          "Regalloc_split_state.add_destruction_point_at_end: no liveness \
           information for block %a"
          Label.format block.start
      | Some { Cfg_liveness.across; before = _ } -> across)
    | Destruction_only_on_exceptional_path -> (
      match block.exn with
      | None ->
        fatal
          "Regalloc_split_state.add_destruction_point_at_end: no exceptional \
           successor for block %a"
          Label.format block.start
      | Some exn_succ -> live_at_block_beginning cfg_with_infos exn_succ)
  in
  Label.Map.add block.start (kind, destroyed_regs) destructions_at_end

let compute_destructions : Cfg_with_infos.t -> destructions_at_end =
 fun cfg_with_infos ->
  Cfg_with_infos.fold_blocks cfg_with_infos ~init:Label.Map.empty
    ~f:(fun _label block destructions_at_end ->
      match destruction_point_at_end block with
      | None -> destructions_at_end
      | Some kind ->
        add_destruction_point_at_end cfg_with_infos block kind
          destructions_at_end)

(* Definitions are added at the beginning of exception handlers, and at the
   beginning of successors of destruction points. *)
let compute_definitions :
    Cfg_with_infos.t ->
    destructions_at_end:destructions_at_end ->
    unqualified_definitions_at_beginning =
 fun cfg_with_infos ~destructions_at_end ->
  let definitions_at_beginning = Label.Map.empty in
  let definitions_at_beginning =
    Cfg_with_infos.fold_blocks cfg_with_infos ~init:definitions_at_beginning
      ~f:(fun label block definitions_at_beginning ->
        if block.is_trap_handler
        then
          Label.Map.add label
            (live_at_block_beginning cfg_with_infos label)
            definitions_at_beginning
        else definitions_at_beginning)
  in
  let definitions_at_beginning =
    Label.Map.fold
      (fun destruction_label (kind, _) definitions_at_beginning ->
        match kind with
        | Destruction_only_on_exceptional_path -> definitions_at_beginning
        | Destruction_on_all_paths ->
          let destruction_block =
            Cfg_with_infos.get_block_exn cfg_with_infos destruction_label
          in
          let normal_successor_labels =
            Cfg.successor_labels destruction_block ~normal:true ~exn:false
          in
          let definitions_at_beginning =
            Label.Set.fold
              (fun successor_label definitions_at_beginning ->
                (if debug && Param.get invariants
                 then
                   let successor_block =
                     Cfg_with_infos.get_block_exn cfg_with_infos successor_label
                   in
                   let predecessor_labels = successor_block.predecessors in
                   let all_predecessors_end_with_destruction_point : bool =
                     Label.Set.for_all
                       (fun predecessor_label ->
                         let predecessor_block =
                           Cfg_with_infos.get_block_exn cfg_with_infos
                             predecessor_label
                         in
                         Option.equal equal_destruction_kind
                           (destruction_point_at_end predecessor_block)
                           (Some Destruction_on_all_paths))
                       predecessor_labels
                   in
                   (* Should not happen since destruction points currently only
                      have one normal successor. *)
                   if not all_predecessors_end_with_destruction_point
                   then
                     fatal "not all predecessors end with a destruction point");
                Label.Map.add successor_label
                  (live_at_block_beginning cfg_with_infos successor_label)
                  definitions_at_beginning)
              normal_successor_labels definitions_at_beginning
          in
          definitions_at_beginning)
      destructions_at_end definitions_at_beginning
  in
  definitions_at_beginning

let add_phis :
    Cfg_with_infos.t ->
    Label.t ->
    Reg.Set.t ->
    phi_at_beginning ->
    phi_at_beginning =
 fun cfg_with_infos destruction_label destroyed_regs phi_at_beginning ->
  let doms = Cfg_with_infos.dominators cfg_with_infos in
  let destruction_frontier =
    Cfg_dominators.find_dominance_frontier doms destruction_label
  in
  Label.Set.fold
    (fun destruction_frontier_label phi_at_beginning ->
      let is_trap_handler =
        (Cfg_with_infos.get_block_exn cfg_with_infos destruction_frontier_label)
          .is_trap_handler
      in
      (* If the block is a trap handler, it has definitions at beginning since
         we are introducing new names - hence no phi. *)
      if is_trap_handler
      then phi_at_beginning
      else
        Label.Map.update destruction_frontier_label
          (function
            | None -> Some destroyed_regs
            | Some set -> Some (Reg.Set.union set destroyed_regs))
          phi_at_beginning)
    destruction_frontier phi_at_beginning

let rec fix_point_phi : Cfg_with_infos.t -> phi_at_beginning -> phi_at_beginning
    =
 fun cfg_with_infos phi_at_beginning ->
  let doms = Cfg_with_infos.dominators cfg_with_infos in
  let changed = ref false in
  let res = ref phi_at_beginning in
  Label.Map.iter
    (fun label regset ->
      let frontier : Label.Set.t =
        Cfg_dominators.find_dominance_frontier doms label
      in
      Label.Set.iter
        (fun flab ->
          let is_trap_handler =
            (Cfg_with_infos.get_block_exn cfg_with_infos flab).is_trap_handler
          in
          if not is_trap_handler
          then
            res
              := Label.Map.update flab
                   (function
                     | None ->
                       changed := true;
                       Some regset
                     | Some old_set ->
                       let new_set = Reg.Set.union old_set regset in
                       if Reg.Set.cardinal old_set <> Reg.Set.cardinal new_set
                       then changed := true;
                       Some new_set)
                   !res)
        frontier)
    phi_at_beginning;
  if !changed then fix_point_phi cfg_with_infos !res else phi_at_beginning

(* Phis are first added at the dominance frontier of blocks appearing in either
   `destructions_at_end` or `definitions_at_beginning`. And then also at the
   dominance frontier of blocks having phis, until a fix point is reached. *)
let compute_phis :
    Cfg_with_infos.t ->
    destructions_at_end:destructions_at_end ->
    definitions_at_beginning:unqualified_definitions_at_beginning ->
    phi_at_beginning =
 fun cfg_with_infos ~destructions_at_end ~definitions_at_beginning ->
  let phi_at_beginning = Label.Map.empty in
  let phi_at_beginning =
    Label.Map.fold
      (fun destruction_label (kind, destroyed_regs) phi_at_beginning ->
        match kind with
        | Destruction_only_on_exceptional_path -> phi_at_beginning
        | Destruction_on_all_paths ->
          add_phis cfg_with_infos destruction_label destroyed_regs
            phi_at_beginning)
      destructions_at_end phi_at_beginning
  in
  let phi_at_beginning =
    Label.Map.fold
      (fun destruction_label destroyed_regs phi_at_beginning ->
        add_phis cfg_with_infos destruction_label destroyed_regs
          phi_at_beginning)
      definitions_at_beginning phi_at_beginning
  in
  let phi_at_beginning = fix_point_phi cfg_with_infos phi_at_beginning in
  phi_at_beginning

let[@inline] remove_empty_sets (map : 'a Label.Map.t) ~(f : 'a -> Reg.Set.t) :
    'a Label.Map.t =
  Label.Map.filter (fun _ data -> not (Reg.Set.is_empty (f data))) map

let make cfg_with_infos =
  let initial_destructions = compute_destructions cfg_with_infos in
  let initial_definitions =
    compute_definitions cfg_with_infos ~destructions_at_end:initial_destructions
  in
  let uses = Uses.compute cfg_with_infos in
  let definitely_defined = lazy (Definitely_defined.compute cfg_with_infos) in
  let max_depth = Param.get split_rematerialize_depth in
  (* A rematerialization introduces argument uses at block entry. Replan with
     these uses so that their reloads are not moved past the copies or removed.
     Those reloads can themselves become rematerializations. The accumulated
     uses only grow, and each is already live at that block in the original CFG,
     so this reaches a fixpoint without changing liveness or register names.
     After [split_rematerialize_depth] rounds, rematerializations can no longer
     introduce uses: the next round is then the last one. *)
  let rec plan ~depth additional_uses =
    let destructions_at_end, definitions_at_beginning =
      if Param.get split_around_loops
      then
        ExtractSpillsAndReloadsFromLoops.optimize cfg_with_infos
          ~additional_uses ~destructions_at_end:initial_destructions
          ~definitions_at_beginning:initial_definitions
      else initial_destructions, initial_definitions
    in
    let destructions_at_end, definitions_at_beginning =
      MoveSpillsAndReloads.optimize cfg_with_infos ~additional_uses
        ~destructions_at_end ~definitions_at_beginning
    in
    let destructions_at_end, definitions_at_beginning =
      RemoveReloadSpillInSameBlock.optimize cfg_with_infos ~additional_uses
        ~destructions_at_end ~definitions_at_beginning
    in
    let destructions_at_end =
      RemoveDominatedSpillsForConstants.optimize cfg_with_infos
        ~destructions_at_end ~uses
      |> fun map -> remove_empty_sets map ~f:snd
    in
    let definitions_at_beginning =
      remove_empty_sets definitions_at_beginning ~f:Fun.id
    in
    let definitions =
      RewriteAsRematerialize.optimize cfg_with_infos ~uses ~definitely_defined
        ~additional_uses ~allow_new_uses:(depth < max_depth)
        ~destructions_at_end ~definitions_at_beginning
    in
    let changed = ref false in
    let additional_uses =
      Label.Map.fold
        (fun label regs additional_uses ->
          let previous = additional_uses_in_block additional_uses label in
          let needed =
            Reg.Map.fold
              (fun _ kind needed ->
                match kind with
                | Reload -> needed
                | Rematerialize source -> Reg.add_set_array needed source.arg)
              regs previous
          in
          if Reg.Set.equal previous needed
          then additional_uses
          else (
            changed := true;
            Label.Map.add label needed additional_uses))
        definitions additional_uses
    in
    if !changed
    then plan ~depth:(depth + 1) additional_uses
    else
      let phi_at_beginning =
        compute_phis cfg_with_infos ~destructions_at_end
          ~definitions_at_beginning
      in
      { destructions_at_end;
        definitions_at_beginning = definitions;
        phi_at_beginning;
        stack_slots = Regalloc_stack_slots.make ()
      }
  in
  plan ~depth:0 Label.Map.empty

let destructions_at_end state = state.destructions_at_end

let definitions_at_beginning state = state.definitions_at_beginning

let phi_at_beginning state = state.phi_at_beginning

let stack_slots state = state.stack_slots
