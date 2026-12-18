(* [Cfg_block_layout.run] on a function with irreducible control flow. Every
   block of a ring also branches to a block seven places ahead and to a block
   half the ring ahead, so about half of the blocks are loop headers, and the
   loop of each header is most of the function. Computing the loop depths
   without a bound takes time proportional to the product of the number of
   headers and the number of blocks, which is more than a minute here. *)

module DLL = Doubly_linked_list

let num_blocks = 20_000

let max_seconds = 10.

let label i =
  Label.of_int_unsafe (Label.to_int Label.entry_label + (i mod num_blocks))

let () =
  let instruction_ids = InstructionId.make_sequence () in
  let cfg =
    Cfg.create ~fun_name:"ring" ~fun_args:[||] ~fun_codegen_options:[]
      ~fun_dbg:Debuginfo.none ~fun_contains_calls:false
      ~fun_num_stack_slots:(Stack_class.Tbl.make 0)
      ~fun_poll:Lambda.Default_poll ~next_instruction_id:instruction_ids
      ~fun_ret_type:[| Cmm.Int |] ~fun_phantom_lets:Backend_var.Map.empty
      ~allowed_to_be_irreducible:true
  in
  let layout = DLL.make_empty () in
  for i = 0 to num_blocks - 1 do
    let terminator =
      Cfg.make_instruction
        ~desc:
          (Cfg.Int_test
             { lt = label (i + 1);
               eq = label (i + 7);
               gt = label (i + (num_blocks / 2) + 1);
               is_signed = Signed;
               imm = None
             })
        ~stack_offset:0
        ~id:(InstructionId.get_and_incr instruction_ids)
        ()
    in
    Cfg.add_block_exn cfg (Cfg.make_empty_block ~label:(label i) terminator);
    DLL.add_end layout (label i)
  done;
  Cfg.register_predecessors_for_all_blocks cfg;
  let cfg_with_layout = Cfg_with_layout.create cfg ~layout in
  let start = Sys.time () in
  (* [run] fails unless the new layout has every block once, with the entry
     block first. *)
  Cfg_block_layout.run cfg_with_layout;
  let seconds = Sys.time () -. start in
  if seconds > max_seconds
  then (
    Printf.eprintf
      "FAIL: the layout of %d blocks took %.1f s of processor time, more than \
       %.0f s\n"
      num_blocks seconds max_seconds;
    exit 1)
