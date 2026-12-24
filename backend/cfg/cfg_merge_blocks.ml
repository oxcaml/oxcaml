[@@@ocaml.warning "+a-40-41-42"]

open! Int_replace_polymorphic_compare
module DLL = Doubly_linked_list
module Int = Numbers.Int
module List = ListLabels

module Equivalent : sig
  val basic_block :
    equal_reg:(Reg.t -> Reg.t -> bool) ->
    Cfg.basic_block ->
    Cfg.basic_block ->
    bool
end = struct
  (* The two functions below tell whether the emitters record the debug info of
     an instruction in a frame descriptor, from which the runtime builds
     backtraces. *)

  let basic_dbg_in_frame_descr : Cfg.basic -> bool = function
    | Op (Alloc _ | Poll) ->
      (* The frame descriptors of allocations use the [dbginfo] of the
         operation, which is compared by [Cfg.equal_basic], and the ones of
         polls carry no debug info. *)
      false
    | Op (Specific op) -> Arch.operation_dbg_in_frame_descr op
    | Op
        ( Move | Spill | Reload | Const_int _ | Const_float32 _ | Const_float _
        | Const_symbol _ | Const_vec128 _ | Const_vec256 _ | Const_vec512 _
        | Const_mask _ | Stackoffset _ | Load _ | Store _ | Intop _ | Int128op _
        | Intop_imm _ | Intop_atomic _ | Floatop _ | Csel _ | Reinterpret_cast _
        | Static_cast _ | Probe_is_enabled _ | Opaque | Begin_region
        | End_region | Name_for_debugger _ | Dls_get | Tls_get | Domain_index
        | Thread_self_id | Pause | Trace_pc_guard_gate | Trace_pc_guard _ )
    | Reloadretaddr | Prologue | Epilogue | Pushtrap _ | Poptrap _
    | Stack_check _ ->
      false

  let terminator_dbg_in_frame_descr : Cfg.terminator -> bool = function
    | Call _ | Call_no_return _ | Prim { op = Probe _; label_after = _ } -> true
    | External_call_no_return { alloc; stack_ofs; _ }
    | Prim { op = External { alloc; stack_ofs; _ }; label_after = _ } ->
      alloc || stack_ofs > 0
    | Invalid { stack_ofs; _ } -> stack_ofs > 0
    | Raise (Raise_regular | Raise_reraise) -> true
    | Raise Raise_notrace -> false
    | Never | Always _ | Parity_test _ | Truth_test _ | Float_test _
    | Int_test _ | Switch _ | Return | Tailcall_self _ | Tailcall_func _ ->
      false

  let instruction : type a.
      equal_desc:(a -> a -> bool) ->
      dbg_in_frame_descr:(a -> bool) ->
      equal_reg:(Reg.t -> Reg.t -> bool) ->
      a Cfg.instruction ->
      a Cfg.instruction ->
      bool =
   fun ~equal_desc ~dbg_in_frame_descr ~equal_reg left right ->
    (* CR xclerc for xclerc: consider using other fields *)
    (* CR mshinwell: [available_before], [available_across] and
       [phantom_available_before] are ignored here, meaning that blocks that
       disagree on availability may be merged, with only the representative
       block's availability information being kept.  Consider reconciling the
       availability sets (presumably by intersection) when merging blocks that
       disagree. *)
    match left, right with
    | ( { desc = left_desc;
          id = _;
          arg = left_arg;
          res = left_res;
          dbg = left_dbg;
          fdo = _;
          live = _;
          stack_offset = left_stack_offset;
          available_before = _;
          available_across = _;
          phantom_available_before = _
        },
        { desc = right_desc;
          id = _;
          arg = right_arg;
          res = right_res;
          dbg = right_dbg;
          fdo = _;
          live = _;
          stack_offset = right_stack_offset;
          available_before = _;
          available_across = _;
          phantom_available_before = _
        } ) ->
      Int.equal left_stack_offset right_stack_offset
      && Misc.Stdlib.Array.equal equal_reg left_arg right_arg
      && Misc.Stdlib.Array.equal equal_reg left_res right_res
      && equal_desc left_desc right_desc
      (* CR-someday xclerc for xclerc: consider definin equal in `Debuginfo` *)
      (* Debug info is allowed to differ (the merged-away paths inherit the
         representative block's locations), unless it is recorded in a frame
         descriptor (backtraces would otherwise report the locations of the
         representative block, or miss frames), or the user has asked for
         debugging to take precedence over code generation. The descriptions
         are equal at this point, so looking at the left one is enough. *)
      && ((not
             (dbg_in_frame_descr left_desc
             || !Dwarf_flags.gdwarf_may_alter_codegen))
         || Debuginfo.compare left_dbg right_dbg = 0)

  let basic_block :
      equal_reg:(Reg.t -> Reg.t -> bool) ->
      Cfg.basic_block ->
      Cfg.basic_block ->
      bool =
   fun ~equal_reg left right ->
    (* CR xclerc for xclerc: consider using other fields; we currently only
       compare fields that can affect the semantics (that excludes coldness,
       which may have a perforamnce impact though). *)
    match left, right with
    | ( { start = _;
          body = left_body;
          terminator = left_terminator;
          predecessors = _;
          stack_offset = left_stack_offset;
          exn = left_exn;
          can_raise = _;
          is_trap_handler = left_is_trap_handler;
          cold = _
        },
        { start = _;
          body = right_body;
          terminator = right_terminator;
          predecessors = _;
          stack_offset = right_stack_offset;
          exn = right_exn;
          can_raise = _;
          is_trap_handler = right_is_trap_handler;
          cold = _
        } ) ->
      Int.equal left_stack_offset right_stack_offset
      && Bool.equal left_is_trap_handler right_is_trap_handler
      && Option.equal Label.equal left_exn right_exn
      && instruction ~equal_desc:Cfg.equal_terminator
           ~dbg_in_frame_descr:terminator_dbg_in_frame_descr ~equal_reg
           left_terminator right_terminator
      && DLL.equal
           (fun (left : Cfg.basic Cfg.instruction)
                (right : Cfg.basic Cfg.instruction) ->
             instruction ~equal_desc:Cfg.equal_basic
               ~dbg_in_frame_descr:basic_dbg_in_frame_descr ~equal_reg left
               right)
           left_body right_body
end

let run :
    equal_reg:(Reg.t -> Reg.t -> bool) -> Cfg_with_layout.t -> Cfg_with_layout.t
    =
 fun ~equal_reg cfg_with_layout ->
  (* CR-someday polytypic for xclerc: we could merge steps 1 and 2. *)
  let cfg = Cfg_with_layout.cfg cfg_with_layout in
  (* step 1: put blocks in buckets according to their hash values *)
  let buckets : Cfg.basic_block list Int.Tbl.t =
    Int.Tbl.create (Label.Tbl.length cfg.blocks)
  in
  (* Use the layout order here to be robust against label numbering in tests. *)
  Cfg_with_layout.iter_blocks cfg_with_layout ~f:(fun block ->
      (* CR-soon xclerc for xclerc: can the trap handler restriction be
         lifted? *)
      if
        (not block.is_trap_handler)
        && not (Label.equal block.start cfg.entry_label)
      then begin
        let block_hash = Cfg_quick_hash.basic_block block in
        let curr =
          match Int.Tbl.find_opt buckets block_hash with
          | Some l -> l
          | None -> []
        in
        Int.Tbl.replace buckets block_hash (block :: curr)
      end);
  (* step 2: compute rewrites, as a substition over labels *)
  let rewrites : Label.t Label.Tbl.t = Label.Tbl.create 17 in
  Int.Tbl.iter
    (fun _hash_value blocks ->
      let (_ : Cfg.basic_block list) =
        (* since the identification of rewrites is quadratic, we just skip
           buckets with too many blocks *)
        (* CR-someday xclerc for xclerc: double check the threshold value is good in practice *)
        if List.length blocks > 128
        then []
        else
          List.fold_left blocks ~init:[]
            ~f:(fun seen (block : Cfg.basic_block) ->
              match
                List.find_opt seen ~f:(fun b ->
                    Equivalent.basic_block ~equal_reg block b)
              with
              | None -> block :: seen
              | Some (repr : Cfg.basic_block) ->
                (* CR-someday xclerc for xclerc: double check whether it is
                   actually a good idea to merge blocks that disagree on
                   coldness, and if so what the resulting coldness should be. *)
                repr.cold <- repr.cold && block.cold;
                Label.Tbl.replace rewrites block.start repr.Cfg.start;
                seen)
      in
      ())
    buckets;
  (* step 3: apply the rewrites, if any *)
  match Label.Tbl.length rewrites with
  | 0 -> cfg_with_layout
  | _ ->
    Cfg.iter_blocks cfg ~f:(fun _label block ->
        Cfg.replace_successor_labels cfg ~normal:true ~exn:false block
          ~f:(fun successor_label ->
            match Label.Tbl.find_opt rewrites successor_label with
            | None -> successor_label
            | Some new_successor_label -> new_successor_label));
    (* note: `register_predecessors_for_all_blocks` only adds predecessors, so
       we must first clear all predecessor sets to avoid stale entries. *)
    Cfg.iter_blocks cfg ~f:(fun _label block ->
        block.predecessors <- Label.Set.empty);
    Cfg.register_predecessors_for_all_blocks cfg;
    (* CR-someday xclerc for xclerc: calling `Cfg_simplify.run` is probably
       overkill (we just want to remove unreachable blocks), and also
       unnecessary if the next step in the pipeline does the simplification. For
       now, we simplify to be on the safe side. *)
    Cfg_simplify.run cfg_with_layout

let run_before_register_allocation cfg_with_layout =
  let equal_reg x y = Reg.same x y in
  run ~equal_reg cfg_with_layout

let run_after_register_allocation cfg_with_layout =
  (* [same_loc] alone is not enough: it compares locations only up to register
     or stack class, which conflates machtype components that share a class
     (e.g. [Val], [Int], and [Addr] all map to the integer stack class). That
     distinction matters because [Val] denotes a GC root recorded in the frame
     descriptor at call sites, whereas [Int] does not. Two blocks that are
     instruction-identical at the location level but disagree on whether a live
     value is a pointer have different frame tables; merging them and keeping
     only one would drop a GC root on the paths reaching the other, so we
     additionally require the machtype components to be equal. *)
  let equal_reg x y =
    Reg.same_loc_fatal_on_unknown
      ~fatal_message:
        "Cfg_merge_blocks.run_after_register_allocation should only be run \
         after register allocation"
      x y
    && Cmm.equal_machtype_component x.Reg.typ y.Reg.typ
  in
  run ~equal_reg cfg_with_layout
