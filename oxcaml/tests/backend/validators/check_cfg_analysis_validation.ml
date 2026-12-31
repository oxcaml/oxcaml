open Cfg_intf.S
open Utils

let sequence = ref (InstructionId.make_sequence ())

let make_id () = InstructionId.get_and_incr !sequence

let terminator ?(arg = [||]) desc : Terminator.t =
  { id = make_id (); desc; arg; res = [||] }

let block ?(body = []) ?exn start terminator : Block.t =
  { start; body; terminator; exn }

let make_cfg blocks =
  sequence := InstructionId.make_sequence ();
  Cfg_desc.make_pre_regalloc
    { fun_args = [| int.(0); int.(1) |];
      blocks;
      fun_contains_calls = false;
      fun_ret_type = Cmm.typ_int
    }

let validate cfg_with_infos =
  Misc.protect_refs
    [ R (Oxcaml_flags.cfg_liveness_validate, true);
      R (Oxcaml_flags.cfg_dominators_validate, true) ]
    (fun () ->
      let cfg = Cfg_with_infos.cfg cfg_with_infos in
      ignore (Cfg_with_infos.liveness cfg_with_infos : Cfg_with_infos.liveness);
      let doms = Cfg_dominators.build cfg in
      let tree = Cfg_dominators.dominator_tree doms in
      assert (Label.equal tree.label cfg.entry_label);
      let visited = ref Label.Set.empty in
      Cfg_dominators.iter_breadth_dominator_tree tree ~f:(fun label ->
          assert (not (Label.Set.mem label !visited));
          visited := Label.Set.add label !visited);
      let all_blocks =
        Cfg.fold_blocks cfg ~init:Label.Set.empty ~f:(fun label _block labels ->
            Label.Set.add label labels)
      in
      assert (Label.Set.equal !visited all_blocks);
      (* Check frontiers against their definition, using the independently
         validated dominators rather than the frontier-building algorithm. *)
      Cfg.iter_blocks cfg ~f:(fun label _block ->
          let expected =
            Cfg.fold_blocks cfg ~init:Label.Set.empty
              ~f:(fun target block frontier ->
                if
                  (not
                     (Cfg_dominators.is_strictly_dominating doms label target))
                  && Label.Set.exists
                       (Cfg_dominators.is_dominating doms label)
                       block.predecessors
                then Label.Set.add target frontier
                else frontier)
          in
          let actual = Cfg_dominators.find_dominance_frontier doms label in
          if not (Label.Set.equal actual expected)
          then
            failwith
              (Format.asprintf "Frontier of %a: expected %a, got %a" Label.print
                 label Label.Set.print expected Label.Set.print actual));
      Cfg_reachability_validate.validate_reachability cfg)

let test_diamond () =
  let left = new_label 1 in
  let right = new_label 2 in
  let join = new_label 3 in
  let cfg_with_infos =
    make_cfg
      [ block entry_label
          (terminator
             ~arg:[| int.(0) |]
             (Truth_test { ifso = left; ifnot = right }));
        block left (terminator (Always join));
        block right (terminator (Always join));
        block join (terminator ~arg:[| int.(0) |] Return) ]
  in
  let cfg = Cfg_with_infos.cfg cfg_with_infos in
  let check_order iter expected =
    let actual = ref [] in
    iter cfg ~f:(fun label _block -> actual := label :: !actual);
    assert (List.equal Label.equal (List.rev !actual) expected)
  in
  check_order Cfg.iter_blocks_dfs [entry_label; left; join; right];
  check_order Cfg.iter_blocks_dfs_postorder [join; left; right; entry_label];
  validate cfg_with_infos

let test_deep_dfs () =
  (* Exercise the iterators directly: other analyses need not be stack-safe. *)
  let num_blocks = 100_000 in
  let label i = if i = 0 then entry_label else new_label i in
  let blocks =
    List.init num_blocks (fun i ->
        let desc =
          if i + 1 = num_blocks
          then Tailcall_self { destination = entry_label }
          else Always (label (i + 1))
        in
        block (label i) (terminator desc))
  in
  let cfg = make_cfg blocks |> Cfg_with_infos.cfg in
  (* Bound growable stacks too, rather than relying on the runtime's default.

     note: [stack_limit] is only enforced by runtimes whose stacks grow on
     demand (e.g. when configured with [--enable-stack-checks]). *)
  let gc_control = Gc.get () in
  Gc.set { gc_control with stack_limit = 16_384 };
  Fun.protect
    ~finally:(fun () -> Gc.set gc_control)
    (fun () ->
      let next = ref 0 in
      Cfg.iter_blocks_dfs cfg ~f:(fun actual _block ->
          assert (Label.equal actual (label !next));
          incr next);
      assert (!next = num_blocks);
      Cfg.iter_blocks_dfs_postorder cfg ~f:(fun actual _block ->
          decr next;
          assert (Label.equal actual (label !next)));
      assert (!next = 0))

let test_nested_loops () =
  let outer_header = new_label 4 in
  let inner_header = new_label 5 in
  let inner_body = new_label 6 in
  let outer_latch = new_label 7 in
  let exit = new_label 8 in
  make_cfg
    [ block entry_label (terminator (Always outer_header));
      block outer_header
        (terminator
           ~arg:[| int.(0) |]
           (Truth_test { ifso = inner_header; ifnot = exit }));
      block inner_header
        (terminator
           ~arg:[| int.(1) |]
           (Truth_test { ifso = inner_body; ifnot = outer_latch }));
      block inner_body (terminator (Always inner_header));
      block outer_latch (terminator (Always outer_header));
      block exit (terminator ~arg:[| int.(0) |] Return) ]
  |> validate

let test_irreducible () =
  let left = new_label 9 in
  let right = new_label 10 in
  let join = new_label 11 in
  make_cfg
    [ block entry_label
        (terminator
           ~arg:[| int.(0) |]
           (Truth_test { ifso = left; ifnot = right }));
      block left (terminator (Always join));
      block right (terminator (Always join));
      block join
        (terminator
           ~arg:[| int.(1) |]
           (Truth_test { ifso = left; ifnot = right })) ]
  |> validate

let test_reachable () =
  let successor = new_label 12 in
  make_cfg
    [ block entry_label (terminator (Always successor));
      block successor (terminator ~arg:[| int.(0) |] Return) ]
  |> Cfg_with_infos.cfg |> Cfg_reachability_validate.validate_reachability

let test_dead_pure_and_impure () =
  let body : Basic.t list =
    [ { id = make_id ();
        desc = Op (Intop Iadd);
        arg = [| int.(0); int.(1) |];
        res = [| int.(2) |]
      };
      { id = make_id (); desc = Op Opaque; arg = [| int.(3) |]; res = [||] } ]
  in
  make_cfg [block ~body entry_label (terminator ~arg:[| int.(0) |] Return)]
  |> validate

let test_exception_handler () =
  let handler = new_label 12 in
  make_cfg
    [ block ~exn:handler entry_label
        (terminator ~arg:[| int.(0) |] (Raise Raise_regular));
      block handler (terminator ~arg:[| Proc.loc_exn_bucket |] Return) ]
  |> validate

let expect_fatal f =
  let fmt = Format.err_formatter in
  Format.pp_print_flush fmt ();
  let previous = Format.pp_get_formatter_out_functions fmt () in
  let sink = Format.formatter_of_buffer (Buffer.create 0) in
  Format.pp_set_formatter_out_functions fmt
    (Format.pp_get_formatter_out_functions sink ());
  let raised =
    Fun.protect
      ~finally:(fun () -> Format.pp_set_formatter_out_functions fmt previous)
      (fun () ->
        match f () with () -> false | exception Misc.Fatal_error -> true)
  in
  if not raised then failwith "expected a fatal error"

let test_incorrect_dominators () =
  let successor = new_label 14 in
  let cfg =
    make_cfg
      [ block entry_label (terminator (Always successor));
        block successor (terminator ~arg:[| int.(0) |] Return) ]
    |> Cfg_with_infos.cfg
  in
  let incorrect_idoms = Label.Tbl.create 2 in
  Label.Tbl.add incorrect_idoms entry_label entry_label;
  Label.Tbl.add incorrect_idoms successor successor;
  expect_fatal (fun () ->
      Cfg_dominators_validate.validate_idom cfg incorrect_idoms)

let test_unreachable () =
  let dead = new_label 13 in
  let cfg =
    make_cfg
      [ block entry_label (terminator ~arg:[| int.(0) |] Return);
        block dead (terminator ~arg:[| int.(1) |] Return) ]
    |> Cfg_with_infos.cfg
  in
  expect_fatal (fun () -> Cfg_reachability_validate.validate_reachability cfg);
  expect_fatal (fun () -> ignore (Cfg_dominators.build cfg : Cfg_dominators.t))

let make_cfg_for_invariants blocks =
  let cfg = make_cfg blocks |> Cfg_with_infos.cfg in
  (* [make_cfg] produces an empty layout and a [next_instruction_id] that does
     not account for the ids used by [blocks]; [Cfg_invariants] rejects both, so
     fix them up here. *)
  let layout =
    List.map (fun (block : Block.t) -> block.start) blocks |> DLL.of_list
  in
  (* Advance [next_instruction_id] until it is greater than every id in use. *)
  Cfg.iter_all_instructions cfg
    { f =
        (fun instruction ->
          while
            InstructionId.compare
              (InstructionId.get cfg.next_instruction_id)
              instruction.id
            <= 0
          do
            ignore
              (InstructionId.get_and_incr cfg.next_instruction_id
                : InstructionId.t)
          done)
    };
  Cfg_with_layout.create cfg ~layout

let check_invariants cfg_with_layout ~expected =
  let buffer = Buffer.create 128 in
  let ppf = Format.formatter_of_buffer buffer in
  let failed = Cfg_invariants.run ppf cfg_with_layout in
  Format.pp_print_flush ppf ();
  let actual = Buffer.contents buffer |> String.trim in
  let expected_failure = not (String.equal expected "") in
  if not (Bool.equal failed expected_failure && String.equal actual expected)
  then
    failwith
      (Format.asprintf "Expected invariant errors %S, got %S (failed=%b)"
         expected actual failed)

let check_invariant_reachability cfg_with_layout ~unreachable =
  let expected =
    match unreachable with
    | [] -> ""
    | labels ->
      Format.asprintf
        "Cfg invariant failed in foo: blocks %a are not reachable from the \
         entry block"
        Label.Set.print (Label.Set.of_list labels)
  in
  check_invariants cfg_with_layout ~expected

let test_invariant_reachable_handler () =
  let handler = new_label 15 in
  make_cfg_for_invariants
    [ block ~exn:handler entry_label
        (terminator ~arg:[| Proc.loc_exn_bucket |] (Raise Raise_regular));
      block handler (terminator ~arg:[| Proc.loc_exn_bucket |] Return) ]
  |> check_invariant_reachability ~unreachable:[]

let test_invariant_dead_handler () =
  let handler = new_label 16 in
  let cfg_with_layout =
    make_cfg_for_invariants
      [ block entry_label (terminator ~arg:[| Proc.loc_exn_bucket |] Return);
        block handler (terminator ~arg:[| Proc.loc_exn_bucket |] Return) ]
  in
  let cfg = Cfg_with_layout.cfg cfg_with_layout in
  (Cfg.get_block_exn cfg handler).is_trap_handler <- true;
  check_invariant_reachability cfg_with_layout ~unreachable:[handler];
  Cfg_simplify.run cfg_with_layout
  |> check_invariant_reachability ~unreachable:[]

let test_invariant_dead_cycle () =
  let left = new_label 17 in
  let right = new_label 18 in
  make_cfg_for_invariants
    [ block entry_label (terminator ~arg:[| Proc.loc_exn_bucket |] Return);
      block left (terminator (Always right));
      block right (terminator (Always left)) ]
  |> check_invariant_reachability ~unreachable:[left; right]

(* [address] is derived before the GC point of each case, and is live across it
   only if it is read afterwards. *)
let test_invariant_addr_across_gc_point () =
  let basic ?(arg = [||]) ?(res = [||]) desc : Basic.t =
    { id = make_id (); desc; arg; res }
  in
  let address = Reg.create Addr in
  let derive () =
    [ basic (Op (Const_int 0n)) ~res:[| int.(0) |];
      basic (Op (Intop_imm (Iadd, 8))) ~arg:[| int.(0) |] ~res:[| address |] ]
  in
  let read () =
    basic
      (Op
         (Load
            { memory_chunk = Word_int;
              addressing_mode = Arch.identity_addressing;
              mutability = Mutable;
              is_atomic = false
            }))
      ~arg:[| address |]
      ~res:[| int.(1) |]
  in
  let return () = terminator ~arg:[| int.(1) |] Return in
  let live_across ~id print_desc desc =
    Format.asprintf
      "Cfg invariant failed in foo: %a (instr %a): derived pointer %a is live \
       across GC point %a"
      Label.print entry_label InstructionId.print id Printreg.reg address
      print_desc desc
  in
  let poll = basic (Op Poll) in
  make_cfg_for_invariants
    [block entry_label ~body:(derive () @ [poll; read ()]) (return ())]
  |> check_invariants
       ~expected:(live_across ~id:poll.id Printcfg.basic_desc poll.desc);
  make_cfg_for_invariants
    [ block entry_label
        ~body:(derive () @ [read (); basic (Op Poll)])
        (return ()) ]
  |> check_invariants ~expected:"";
  List.iter
    (fun alloc ->
      let after_call = new_label 20 in
      let call =
        terminator
          (Prim
             { op =
                 External
                   { func_symbol = "external_function";
                     alloc;
                     effects = No_effects;
                     ty_res = Cmm.typ_void;
                     ty_args = [];
                     stack_ofs = 0;
                     stack_align = Align_16
                   };
               label_after = after_call
             })
      in
      let expected =
        if alloc
        then
          live_across ~id:call.id (Printcfg.terminator_desc ~sep:"; ") call.desc
        else ""
      in
      make_cfg_for_invariants
        [ block entry_label ~body:(derive ()) call;
          block after_call ~body:[read ()] (return ()) ]
      |> check_invariants ~expected)
    [true; false]

let test_tailcall_self () =
  make_cfg
    [ block entry_label
        (terminator
           ~arg:[| int.(0); int.(1) |]
           (Tailcall_self { destination = entry_label })) ]
  |> validate

let test_tailcall_to_entry () =
  let tailcall = new_label 19 in
  make_cfg
    [ block entry_label (terminator (Always tailcall));
      block tailcall
        (terminator
           ~arg:[| int.(0); int.(1) |]
           (Tailcall_self { destination = entry_label })) ]
  |> validate

let () =
  test_diamond ();
  test_deep_dfs ();
  test_nested_loops ();
  test_irreducible ();
  test_reachable ();
  test_incorrect_dominators ();
  test_dead_pure_and_impure ();
  test_exception_handler ();
  test_unreachable ();
  test_invariant_reachable_handler ();
  test_invariant_dead_handler ();
  test_invariant_dead_cycle ();
  test_invariant_addr_across_gc_point ();
  test_tailcall_self ();
  test_tailcall_to_entry ()
