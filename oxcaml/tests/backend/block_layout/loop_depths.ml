(* The loop depths that [Cfg_block_layout] computes, on nested loops and on a
   function with irreducible control flow. *)

module DLL = Doubly_linked_list

let label i = Label.of_int_unsafe (Label.to_int Label.entry_label + i)

(* A function whose blocks are numbered from 0, the entry block. [successors]
   gives the targets of the three-way branch that ends a block, or [None] for a
   block that returns. *)
let make_cfg ~num_blocks ~successors =
  let instruction_ids = InstructionId.make_sequence () in
  let cfg =
    Cfg.create ~fun_name:"loops" ~fun_args:[||] ~fun_codegen_options:[]
      ~fun_dbg:Debuginfo.none ~fun_fdo_entry_annotation:None
      ~fun_contains_calls:false ~fun_num_stack_slots:(Stack_class.Tbl.make 0)
      ~fun_poll:Lambda.Default_poll ~next_instruction_id:instruction_ids
      ~fun_ret_type:[| Cmm.Int |] ~fun_phantom_lets:Backend_var.Map.empty
      ~allowed_to_be_irreducible:true
  in
  let layout = DLL.make_empty () in
  for i = 0 to num_blocks - 1 do
    let desc : Cfg.terminator =
      match successors i with
      | None -> Return
      | Some (lt, eq, gt) ->
        Int_test
          { lt = Cfg.successor (label lt);
            eq = Cfg.successor (label eq);
            gt = Cfg.successor (label gt);
            is_signed = Signed;
            imm = None
          }
    in
    let terminator =
      Cfg.make_instruction ~desc ~stack_offset:0
        ~id:(InstructionId.get_and_incr instruction_ids)
        ()
    in
    Cfg.add_block_exn cfg (Cfg.make_empty_block ~label:(label i) terminator);
    DLL.add_end layout (label i)
  done;
  Cfg.register_predecessors_for_all_blocks cfg;
  cfg, layout

let failed = ref false

let check name condition =
  if not condition
  then (
    Printf.eprintf "FAIL: %s\n" name;
    failed := true)

(* Block 1 is the header of a loop that contains the loop of blocks 2 and 3. *)
let nested_loops () =
  let cfg, _layout =
    make_cfg ~num_blocks:6 ~successors:(function
      | 0 -> Some (1, 1, 1)
      | 1 -> Some (2, 2, 5)
      | 2 -> Some (3, 3, 4)
      | 3 -> Some (2, 2, 2)
      | 4 -> Some (1, 1, 1)
      | _ -> None)
  in
  match Cfg_block_layout.For_testing.loop_depth cfg with
  | None -> check "the depths of nested loops are computed" false
  | Some depth ->
    List.iteri
      (fun i expected ->
        check
          (Printf.sprintf "nested loops: block %d has depth %d, expected %d" i
             (depth (label i))
             expected)
          (Int.equal (depth (label i)) expected))
      [0; 1; 2; 2; 1; 0]

(* Every block of a ring also branches to a block seven places ahead and to a
   block half the ring ahead, so about half of the blocks are loop headers, and
   the loop of each header is most of the function. The time to compute the
   depths would be proportional to the product of the number of headers and the
   number of blocks, so the computation must be abandoned. [run] must still
   work. It fails unless the new layout has every block once, with the entry
   block first. *)
let irreducible_ring () =
  let num_blocks = 2_000 in
  let cfg, layout =
    make_cfg ~num_blocks ~successors:(fun i ->
        let ahead n = (i + n) mod num_blocks in
        Some (ahead 1, ahead 7, ahead ((num_blocks / 2) + 1)))
  in
  check "the depths of the ring are abandoned"
    (Option.is_none (Cfg_block_layout.For_testing.loop_depth cfg));
  Cfg_block_layout.run (Cfg_with_layout.create cfg ~layout)

let () =
  nested_loops ();
  irreducible_ring ();
  if !failed then exit 1
