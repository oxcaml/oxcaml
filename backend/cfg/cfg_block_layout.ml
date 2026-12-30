[@@@ocaml.warning "+a-40-41-42"]

open! Int_replace_polymorphic_compare
module DLL = Doubly_linked_list

(* Static block layout: permute the layout (and only the layout) to (1) sink
   cold blocks to the end of the function and (2) place a likely successor of
   each block immediately after it, so that [Cfg_to_linear] can turn the edge
   into a fallthrough instead of a branch. The CFG itself is not modified;
   [Cfg_to_linear] repairs stack offsets at layout boundaries with
   [Ladjust_stack_offset], making the permutation transparent to the emitted
   code.

   The only constraint is that the entry block remains first (the first block of
   the layout is emitted without a label). Any other permutation is legal:
   [Cfg_to_linear] emits a starting label whenever the previous block cannot
   fall through.

   With shrink-wrapping, the DWARF CFI of blocks executed before the prologue
   but laid out after post-prologue blocks is imprecise for asynchronous
   unwinding; this is a pre-existing property of the emitter (which resets the
   CFA at [Lprologue]) that the permutation performed here does not change. *)

(* A block is considered hot if it is reachable from the entry block through
   non-cold blocks only. In particular, blocks reachable only through cold
   blocks are effectively cold themselves. *)
let compute_hot_labels (cfg : Cfg.t) =
  let hot = ref Label.Set.empty in
  let queue = Queue.create () in
  let entry = Cfg.entry_label cfg in
  hot := Label.Set.add entry !hot;
  Queue.add entry queue;
  while not (Queue.is_empty queue) do
    let block = Cfg.get_block_exn cfg (Queue.pop queue) in
    Label.Set.iter
      (fun succ ->
        if
          (not (Label.Set.mem succ !hot))
          && not (Cfg.get_block_exn cfg succ).cold
        then (
          hot := Label.Set.add succ !hot;
          Queue.add succ queue))
      (* CR-soon xclerc: revisit the [~exn:true] part. This is tricky because
         exceptions could be used for "legitimate" control flow and thus not be
         a trustworthy indicator that the code following an exceptional edge is
         cold. *)
      (Cfg.successor_labels ~normal:true ~exn:true block)
  done;
  !hot

(* [compute_loop_depths] traverses the loop of each header separately, so its
   cost is the sum of the sizes of the loops. That sum is quadratic in the
   number of blocks for deeply nested loops, and for irreducible flow, where the
   traversal from one header can reach most of the function. The computation is
   therefore abandoned once it has taken this number of steps for each block of
   the function. *)
let max_loop_steps_per_block = 50

exception Too_many_loop_steps

(* The number of loops containing each block. Loop information from
   [Cfg_loop_infos] is not available here, since the CFG may be irreducible by
   this point. The result only guides a heuristic, so any answer is acceptable
   for irreducible flow. A back edge is an edge to a block on the stack of a
   depth-first traversal. The loop of a header consists of the header and the
   blocks from which the source of one of its back edges can be reached without
   passing through the header. If the computation is abandoned (see
   [max_loop_steps_per_block]), the result is [None], and the successors are
   then ordered by the original layout alone. *)
let compute_loop_depths (cfg : Cfg.t) =
  let successors label =
    Cfg.successor_labels ~normal:true ~exn:true (Cfg.get_block_exn cfg label)
  in
  let predecessors = Label.Tbl.create (Label.Tbl.length cfg.blocks) in
  let on_stack = Label.Tbl.create (Label.Tbl.length cfg.blocks) in
  let back_edges = ref Label.Map.empty in
  let visit label =
    Label.Tbl.replace on_stack label true;
    Label.Set.elements (successors label)
  in
  let rec traverse = function
    | [] -> ()
    | (label, []) :: stack ->
      Label.Tbl.replace on_stack label false;
      traverse stack
    | (label, succ :: rest) :: stack -> (
      let stack = (label, rest) :: stack in
      Label.Tbl.replace predecessors succ
        (label
        :: Option.value (Label.Tbl.find_opt predecessors succ) ~default:[]);
      match Label.Tbl.find_opt on_stack succ with
      | None -> traverse ((succ, visit succ) :: stack)
      | Some true ->
        back_edges
          := Label.Map.update succ
               (fun sources -> Some (label :: Option.value sources ~default:[]))
               !back_edges;
        traverse stack
      | Some false -> traverse stack)
  in
  let entry = Cfg.entry_label cfg in
  traverse [entry, visit entry];
  let depths = Label.Tbl.create (Label.Tbl.length cfg.blocks) in
  let remaining_steps =
    ref (max_loop_steps_per_block * Label.Tbl.length cfg.blocks)
  in
  match
    Label.Map.iter
      (fun header sources ->
        let rec grow loop = function
          | [] -> loop
          | label :: rest ->
            decr remaining_steps;
            if !remaining_steps < 0 then raise Too_many_loop_steps;
            if Label.Set.mem label loop
            then grow loop rest
            else
              grow (Label.Set.add label loop)
                (Option.value
                   (Label.Tbl.find_opt predecessors label)
                   ~default:[]
                @ rest)
        in
        Label.Set.iter
          (fun label ->
            Label.Tbl.replace depths label
              (1 + Option.value (Label.Tbl.find_opt depths label) ~default:0))
          (grow (Label.Set.singleton header) sources))
      !back_edges
  with
  | () -> Some depths
  | exception Too_many_loop_steps -> None

let loop_depth loop_depths label =
  match loop_depths with
  | None -> 0
  | Some depths -> Option.value (Label.Tbl.find_opt depths label) ~default:0

(* Successors of [block] that are candidates to be placed immediately after it,
   in decreasing order of preference. A successor contained in more loops is
   preferred to one contained in fewer. A branch out of a loop is taken once,
   whereas the path that stays in the loop is taken on every iteration, so the
   latter should be the fallthrough. Remaining ties between the outcomes of a
   test are broken using the original layout order, thereby preserving the
   branch structure chosen at selection. *)
(* CR-someday xclerc: the position-based tie-break sorts back-edge targets
   first, and only the [placed] filter in [grow_chain] prevents chaining them.
   That such targets are always placed by then relies on the target dominating
   the source (natural loops) and on dominators preceding the blocks they
   dominate in the original layout; neither is enforced, and the former does
   not apply to irreducible flow. If the assumption ever broke, the layout
   would remain legal, merely rotating the loop (back edge as fallthrough). *)
let preferred_successors (block : Cfg.basic_block) ~position ~loop_depths =
  let[@inline] find_position label =
    match Label.Tbl.find_opt position label with
    | Some index -> index
    | None ->
      Misc.fatal_errorf
        "Cfg_block_layout.preferred_successors: block %a is not in the layout"
        Label.print label
  in
  let[@inline] depth label = loop_depth loop_depths label in
  let sorted_distinct labels =
    List.sort_uniq
      (fun left right ->
        let c = compare (depth right) (depth left) in
        if c <> 0 then c else compare (find_position left) (find_position right))
      labels
  in
  match block.terminator.desc with
  | Always label -> [label]
  | Call { op = _; label_after } | Prim { op = _; label_after } -> [label_after]
  | Parity_test { ifso; ifnot } | Truth_test { ifso; ifnot } ->
    sorted_distinct [ifso.target; ifnot.target]
  | Int_test { lt; eq; gt; is_signed = _; imm = _ } ->
    sorted_distinct [lt.target; eq.target; gt.target]
  | Float_test { width = _; lt; eq; gt; uo } ->
    (* The unordered outcome is assumed unlikely, and is used as a fallthrough
       only if no other successor is available. *)
    sorted_distinct [lt.target; eq.target; gt.target] @ [uo.target]
  | Never | Switch _ | Return | Raise _ | Tailcall_self _ | Tailcall_func _
  | Call_no_return _ | External_call_no_return _ | Invalid _ ->
    (* Either no successor, or no fallthrough at linearization ([Switch],
       [Tailcall_self]), so adjacency brings no benefit. *)
    []

(* Computes the new layout: chains of hot blocks, followed by the cold blocks in
   their original relative order. [layout] is not modified. *)
let compute_new_layout (cfg : Cfg.t) (layout : Label.t DLL.t) =
  let position = Label.Tbl.create (Label.Tbl.length cfg.blocks) in
  DLL.iteri layout ~f:(fun i label -> Label.Tbl.replace position label i);
  let hot_labels = compute_hot_labels cfg in
  let loop_depths = compute_loop_depths cfg in
  let placed = ref Label.Set.empty in
  let hot_layout = DLL.make_empty () in
  let is_candidate label =
    Label.Set.mem label hot_labels && not (Label.Set.mem label !placed)
  in
  let rec grow_chain label =
    placed := Label.Set.add label !placed;
    DLL.add_end hot_layout label;
    let block = Cfg.get_block_exn cfg label in
    match
      List.find_opt is_candidate
        (preferred_successors block ~position ~loop_depths)
    with
    | Some next -> grow_chain next
    | None -> ()
  in
  (* Grow a chain from each not-yet-placed hot block, in original layout order.
     The first chain necessarily starts at the entry block, which therefore
     remains first. Cold blocks are appended afterwards, keeping their original
     relative order. *)
  DLL.iter layout ~f:(fun seed -> if is_candidate seed then grow_chain seed);
  let cold_layout = DLL.make_empty () in
  DLL.iter layout ~f:(fun label ->
      if not (Label.Set.mem label hot_labels) then DLL.add_end cold_layout label);
  DLL.transfer ~to_:hot_layout ~from:cold_layout ();
  hot_layout

let run (cfg_with_layout : Cfg_with_layout.t) =
  let cfg = Cfg_with_layout.cfg cfg_with_layout in
  let layout = Cfg_with_layout.layout cfg_with_layout in
  if DLL.compare_length_with layout 2 > 0
  then (
    let new_layout = compute_new_layout cfg layout in
    (match DLL.hd new_layout with
    | Some first when Label.equal first (Cfg.entry_label cfg) -> ()
    | Some _ | None ->
      Misc.fatal_errorf "Cfg_block_layout: entry block is not first (%s)"
        (Cfg.fun_name cfg));
    if DLL.compare_lengths new_layout layout <> 0
    then
      Misc.fatal_errorf "Cfg_block_layout: layout size changed (%s)"
        (Cfg.fun_name cfg);
    Cfg_with_layout.set_layout cfg_with_layout new_layout)

module For_testing = struct
  let loop_depth cfg =
    match compute_loop_depths cfg with
    | None -> None
    | Some _ as loop_depths -> Some (loop_depth loop_depths)
end
