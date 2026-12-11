(* Checks the types of the registers that instruction selection gives to the
   results of [Cword_cast] and [Cadda]. A register that the GC scans must not
   hold a word that is not a value, such as a naked integer or a pointer outside
   the heap, and a register that the GC ignores must not hold a heap pointer
   across an allocation. *)

open Cmm

let dbg = Debuginfo.none

let heap_val = typ_of_scannable_class heap_block_class

type var =
  { param : Backend_var.With_provenance.t * typ;
    use : expression
  }

let var name ty =
  let var = Backend_var.create_local name in
  { param = Backend_var.With_provenance.create var, ty; use = Cvar var }

let if_ cond ifso ifnot =
  Cifthenelse
    ( cond,
      dbg,
      Branch_annotations.default,
      ifso,
      dbg,
      Branch_annotations.default,
      ifnot,
      dbg )

let cast ty arg = Cop (Cword_cast ty, [arg], dbg)

(* A function that binds [expr] to a variable and returns it. *)
let returning ~args ~returns expr =
  let result = var "result" returns in
  { fun_name = global_symbol ~ty:typ_code_pointer "f";
    fun_args = List.map (fun var -> var.param) args;
    fun_body = Clet (fst result.param, expr, result.use);
    fun_codegen_options = [];
    fun_poll = Default_poll;
    fun_dbg = dbg;
    fun_ret_type = returns
  }

(* The type of the register that holds the result of the function, before it is
   moved to the location in which the function returns it. *)
let result_type (cfg_with_layout : Cfg_with_layout.t) =
  let result_types =
    Cfg.fold_blocks (Cfg_with_layout.cfg cfg_with_layout) ~init:[]
      ~f:(fun _label (block : Cfg.basic_block) result_types ->
        match[@warning "-fragile-match"]
          block.terminator.desc, block.terminator.arg
        with
        | Return, [| return_location |] ->
          Doubly_linked_list.fold_left block.body ~init:result_types
            ~f:(fun result_types (instr : Cfg.basic Cfg.instruction) ->
              match[@warning "-fragile-match"]
                instr.desc, instr.arg, instr.res
              with
              | Op Move, [| (result : Reg.t) |], [| location |]
                when Reg.same location return_location ->
                result.typ :: result_types
              | _ -> result_types)
        | _ -> result_types)
  in
  match result_types with
  | [result_type] -> result_type
  | [] | _ :: _ :: _ -> Misc.fatal_error "expected one return of one register"

module Selection = Cfg_selectgen.Make (Cfg_selection)

let future_funcnames = Misc.Stdlib.String.Set.empty

let select fundecl = Selection.emit_fundecl ~future_funcnames fundecl

let select_via_ssa fundecl =
  let ppf_dump = Format.std_formatter in
  Ssa_of_cmm.convert ~ppf_dump ~keep_unused_ops:true fundecl
  |> Cfg_of_ssa.convert ~future_funcnames

let selectors = ["Cfg_selectgen", select; "Ssa_of_cmm", select_via_ssa]

let check what fundecl ~(expected : Reg_type.t) =
  List.iter
    (fun (selector, select) ->
      let actual = result_type (select fundecl) in
      if not (Reg_type.equal actual expected)
      then
        Printf.printf "%s (%s): the result is in a %s register, not a %s one\n"
          what selector
          (Reg_type.to_string actual)
          (Reg_type.to_string expected))
    selectors

let cond = var "cond" typ_naked_int

let heap = var "heap" heap_val

let static = var "static" typ_static_block

let data = var "data" typ_out_of_heap_data_pointer

let naked = var "naked" typ_naked_int

let () =
  check
    "a heap value joined with a naked integer cast to a pointer outside the \
     heap"
    (returning ~args:[cond; heap; naked] ~returns:typ_addr
       (if_ cond.use heap.use (cast Out_of_heap_data_pointer naked.use)))
    ~expected:Derived_heap_pointer;
  check "a heap value cast to a naked integer, joined with a naked integer"
    (returning ~args:[cond; heap; naked] ~returns:typ_naked_int
       (if_ cond.use (cast Naked_int heap.use) naked.use))
    ~expected:Bits64;
  check "a heap value cast to a naked integer"
    (returning ~args:[heap] ~returns:typ_naked_int (cast Naked_int heap.use))
    ~expected:Bits64;
  check "a naked integer cast to a heap value"
    (returning ~args:[naked] ~returns:heap_val
       (cast (Val heap_block_class) naked.use))
    ~expected:Gc_root;
  check "a naked integer cast to a tagged integer"
    (returning ~args:[naked] ~returns:typ_tagged_int
       (cast (Val tagged_int_class) naked.use))
    ~expected:Bits64;
  check "a naked integer cast to a pointer outside the heap"
    (returning ~args:[naked] ~returns:typ_out_of_heap_data_pointer
       (cast Out_of_heap_data_pointer naked.use))
    ~expected:Out_of_heap_data_pointer

(* Pointer sums *)

let () =
  let sum base = Cop (Cadda, [base; naked.use], dbg) in
  check "an offset added to a pointer outside the heap"
    (returning ~args:[data; naked] ~returns:typ_out_of_heap_data_pointer
       (sum data.use))
    ~expected:Out_of_heap_data_pointer;
  check "an offset added to a static block"
    (returning ~args:[static; naked] ~returns:typ_out_of_heap_data_pointer
       (sum static.use))
    ~expected:Out_of_heap_data_pointer;
  check "an offset added to a naked integer cast to a pointer outside the heap"
    (returning ~args:[naked] ~returns:typ_out_of_heap_data_pointer
       (sum (cast Out_of_heap_data_pointer naked.use)))
    ~expected:Out_of_heap_data_pointer;
  check "an offset added to a heap value"
    (returning ~args:[heap; naked] ~returns:typ_addr (sum heap.use))
    ~expected:Derived_heap_pointer;
  check "an offset added to a naked integer cast to a heap value"
    (returning ~args:[naked] ~returns:typ_addr
       (sum (cast (Val heap_block_class) naked.use)))
    ~expected:Derived_heap_pointer;
  check "an offset added to the sum of a heap value and an offset"
    (returning ~args:[heap; naked] ~returns:typ_addr (sum (sum heap.use)))
    ~expected:Derived_heap_pointer;
  let code = Cconst_symbol (global_symbol ~ty:typ_code_pointer "g", dbg) in
  check
    "an offset added to a code pointer cast to a naked integer and then to a \
     pointer outside the heap"
    (returning ~args:[naked] ~returns:typ_out_of_heap_data_pointer
       (sum (cast Out_of_heap_data_pointer (cast Naked_int code))))
    ~expected:Out_of_heap_data_pointer;
  (* The registers of a handler must not hold a pointer into a heap block. The
     cast moves the sum into a register that the GC ignores. *)
  let label = Lambda.next_raise_count () in
  let param = var "param" typ_naked_int in
  check
    "the sum of a heap value and an offset, cast to a naked integer and passed \
     to a handler"
    (returning ~args:[heap; naked] ~returns:typ_naked_int
       (Ccatch
          ( Normal,
            [ { label;
                params = [param.param];
                body = param.use;
                dbg;
                is_cold = false
              } ],
            Cexit (Lbl label, [cast Naked_int (sum heap.use)], []) )))
    ~expected:Bits64

(* A naked integer that is cast to a value and stored in a new block must be in
   a register that the GC scans before the allocation, which may move the block
   that it points to. *)

(* For each allocation, whether a word is moved from a register that the GC
   ignores into one that it scans earlier in the same block. *)
let allocations_after_rooting (cfg_with_layout : Cfg_with_layout.t) =
  Cfg.fold_blocks (Cfg_with_layout.cfg cfg_with_layout) ~init:[]
    ~f:(fun _label (block : Cfg.basic_block) allocations ->
      let _rooted, allocations =
        Doubly_linked_list.fold_left block.body ~init:(false, allocations)
          ~f:(fun (rooted, allocations) (instr : Cfg.basic Cfg.instruction) ->
            match[@warning "-fragile-match"]
              instr.desc, instr.arg, instr.res
            with
            | Op Move, [| { typ = Bits64; _ } |], [| { typ = Gc_root; _ } |] ->
              true, allocations
            | Op (Alloc _), _, _ -> rooted, rooted :: allocations
            | _ -> rooted, allocations)
      in
      allocations)

let () =
  let block =
    Cop
      ( Calloc (Alloc_mode.Heap, Alloc_block_kind_other),
        [ Cconst_natint (Cmm_helpers.block_header 0 1, dbg);
          cast (Val any_value_class) naked.use ],
        dbg )
  in
  let fundecl = returning ~args:[naked] ~returns:typ_val block in
  List.iter
    (fun (selector, select) ->
      match allocations_after_rooting (select fundecl) with
      | [true] -> ()
      | [false] ->
        Printf.printf
          "a naked integer cast to a value in a new block (%s): the cast is \
           after the allocation\n"
          selector
      | [] | _ :: _ :: _ -> Misc.fatal_error "expected one allocation")
    selectors

(* An operation that only reads its arguments reads the argument of a cast to a
   type that the GC ignores, so that the cast takes no register and no move. So
   does the address of a load or of a store, even of a cast to a value, if no
   safepoint can be reached between the cast and the access. *)

(* The number of moves between pseudo-registers of these types. *)
let moves ~(from : Reg_type.t) ~(to_ : Reg_type.t)
    (cfg_with_layout : Cfg_with_layout.t) =
  let count = ref 0 in
  Cfg_with_layout.iter_instructions cfg_with_layout
    ~instruction:(fun (instr : Cfg.basic Cfg.instruction) ->
      match[@warning "-fragile-match"] instr.desc, instr.arg, instr.res with
      | Op Move, [| src |], [| dst |]
        when Reg.is_unknown src && Reg.is_unknown dst
             && Reg_type.equal src.typ from
             && Reg_type.equal dst.typ to_ ->
        incr count
      | _ -> ())
    ~terminator:(fun _ -> ());
  !count

let check_moves what fundecl ~from ~to_ ~expected =
  List.iter
    (fun (selector, select) ->
      let actual = moves ~from ~to_ (select fundecl) in
      if actual <> expected
      then
        Printf.printf "%s (%s): %d moves from %s to %s, not %d\n" what selector
          actual (Reg_type.to_string from) (Reg_type.to_string to_) expected)
    selectors

let () =
  let load address =
    Cop
      ( Cload
          { memory_chunk = Word_int; mutability = Mutable; is_atomic = false },
        [address],
        dbg )
  in
  let store address value =
    Cop (Cstore (Word_int, Assignment), [address; value], dbg)
  in
  let field base = Cop (Cadda, [base; Cconst_int (8, dbg)], dbg) in
  let as_value = cast (Val any_value_class) in
  check_moves "a heap value cast to a naked integer and added to another"
    (returning ~args:[heap; naked] ~returns:typ_naked_int
       (Cop (Caddi, [cast Naked_int heap.use; naked.use], dbg)))
    ~from:Gc_root ~to_:Bits64 ~expected:0;
  check_moves "a heap value cast to a naked integer and bound"
    (returning ~args:[heap] ~returns:typ_naked_int (cast Naked_int heap.use))
    ~from:Gc_root ~to_:Bits64 ~expected:1;
  check_moves "a load from a naked integer cast to a pointer outside the heap"
    (returning ~args:[naked] ~returns:typ_naked_int
       (load (cast Out_of_heap_data_pointer naked.use)))
    ~from:Bits64 ~to_:Out_of_heap_data_pointer ~expected:0;
  check_moves "a load from a field of a naked integer cast to a value"
    (returning ~args:[naked] ~returns:typ_naked_int
       (load (field (as_value naked.use))))
    ~from:Bits64 ~to_:Gc_root ~expected:0;
  check_moves "a store of a variable to a naked integer cast to a value"
    (returning ~args:[naked; cond] ~returns:typ_void
       (store (as_value naked.use) cond.use))
    ~from:Bits64 ~to_:Gc_root ~expected:0;
  (* The call can reach a safepoint, so the cast stays: whichever of the two is
     evaluated first, the word is in a register that the GC scans from the cast
     onwards. *)
  let call =
    Cop
      ( Cextcall
          { func = "f";
            ty = typ_naked_int;
            ty_args = [];
            alloc = true;
            builtin = false;
            returns = true;
            effects = Arbitrary_effects;
            coeffects = Has_coeffects
          },
        [],
        dbg )
  in
  check_moves
    "a store of the result of a call to a naked integer cast to a value"
    (returning ~args:[naked] ~returns:typ_void
       (store (as_value naked.use) call))
    ~from:Bits64 ~to_:Gc_root ~expected:1;
  check_moves "a field of a naked integer cast to a value, bound"
    (returning ~args:[naked] ~returns:typ_addr (field (as_value naked.use)))
    ~from:Bits64 ~to_:Gc_root ~expected:1

(* A cast in one of these positions takes no instruction: instruction selection
   emits as many instructions as for the same function without the cast. A cast
   of the result of an operation gives the result the type of the cast. The
   arguments of a call, of an allocation, of an exit and of [Copaque], and the
   result that a function returns, are read as the arguments of an operation
   are. So is a variable that is bound to a join. *)

let instructions (cfg_with_layout : Cfg_with_layout.t) =
  let count = ref 0 in
  Cfg_with_layout.iter_instructions cfg_with_layout
    ~instruction:(fun _ -> incr count)
    ~terminator:(fun _ -> incr count);
  !count

let function_ ~args ~returns body =
  { fun_name = global_symbol ~ty:typ_code_pointer "f";
    fun_args = List.map (fun var -> var.param) args;
    fun_body = body;
    fun_codegen_options = [];
    fun_poll = Default_poll;
    fun_dbg = dbg;
    fun_ret_type = returns
  }

let bound name ty defining_expr body =
  let var = var name ty in
  Clet (fst var.param, defining_expr, body var.use)

(* [body] is given [cast], and then a function that returns its argument in
   place of it. *)
let check_no_instruction what ~args ~returns body =
  List.iter
    (fun (selector, select) ->
      let count cast =
        instructions (select (function_ ~args ~returns (body ~cast)))
      in
      let with_cast = count cast in
      let without_cast = count (fun _ty arg -> arg) in
      if with_cast <> without_cast
      then
        Printf.printf "%s (%s): %d instructions with the cast, %d without\n"
          what selector with_cast without_cast)
    selectors

let () =
  let returned ty expr = bound "result" ty expr (fun result -> result) in
  let other_heap = var "other_heap" heap_val in
  let sum = Cop (Caddi, [naked.use; Cconst_int (1, dbg)], dbg) in
  let load address =
    Cop
      ( Cload
          { memory_chunk = Word_int; mutability = Mutable; is_atomic = false },
        [address],
        dbg )
  in
  let code = Cconst_symbol (global_symbol ~ty:typ_code_pointer "g", dbg) in
  let call ~returns args =
    Cop
      ( Capply
          { result_type = returns;
            region = Rc_normal;
            callees = None;
            returns = true
          },
        code :: args,
        dbg )
  in
  let block fields =
    Cop
      ( Calloc (Alloc_mode.Heap, Alloc_block_kind_other),
        Cconst_natint (Cmm_helpers.block_header 0 (List.length fields), dbg)
        :: fields,
        dbg )
  in
  check "the sum of two naked integers cast to a value"
    (returning ~args:[naked] ~returns:typ_val (cast (Val any_value_class) sum))
    ~expected:Gc_root;
  check_no_instruction "the sum of two naked integers cast to a value, bound"
    ~args:[naked] ~returns:typ_val (fun ~cast ->
      returned typ_val (cast (Val any_value_class) sum));
  check_no_instruction
    "the sum of two naked integers cast to a pointer outside the heap, bound"
    ~args:[naked] ~returns:typ_out_of_heap_data_pointer (fun ~cast ->
      returned typ_out_of_heap_data_pointer (cast Out_of_heap_data_pointer sum));
  check_no_instruction "a loaded naked integer cast to a value, bound"
    ~args:[data] ~returns:typ_val (fun ~cast ->
      returned typ_val (cast (Val any_value_class) (load data.use)));
  check_no_instruction
    "the naked integer that a function returns cast to a value, bound"
    ~args:[naked] ~returns:typ_val (fun ~cast ->
      returned typ_val
        (cast (Val any_value_class) (call ~returns:typ_naked_int [naked.use])));
  check_no_instruction "a heap value cast to a naked integer in a call"
    ~args:[heap] ~returns:typ_naked_int (fun ~cast ->
      returned typ_naked_int
        (call ~returns:typ_naked_int [cast Naked_int heap.use]));
  check_no_instruction "a heap value cast to a tagged integer in a new block"
    ~args:[heap] ~returns:typ_val (fun ~cast ->
      returned typ_val (block [cast (Val tagged_int_class) heap.use]));
  check_no_instruction "a heap value cast to a naked integer in an exit"
    ~args:[heap] ~returns:typ_naked_int (fun ~cast ->
      let label = Lambda.next_raise_count () in
      let param = var "param" typ_naked_int in
      returned typ_naked_int
        (Ccatch
           ( Normal,
             [ { label;
                 params = [param.param];
                 body = param.use;
                 dbg;
                 is_cold = false
               } ],
             Cexit (Lbl label, [cast Naked_int heap.use], []) )));
  check_no_instruction "a heap value cast to a naked integer in [Copaque]"
    ~args:[heap] ~returns:typ_naked_int (fun ~cast ->
      returned typ_naked_int
        (Cop (Copaque typ_naked_int, [cast Naked_int heap.use], dbg)));
  check_no_instruction
    "a join of heap values cast to a naked integer and added to another"
    ~args:[cond; heap; other_heap; naked] ~returns:typ_naked_int (fun ~cast ->
      bound "joined" heap_val (if_ cond.use heap.use other_heap.use)
        (fun joined ->
          returned typ_naked_int
            (Cop (Caddi, [cast Naked_int joined; naked.use], dbg))));
  check_no_instruction "a heap value cast to a naked integer and returned"
    ~args:[heap] ~returns:typ_naked_int (fun ~cast -> cast Naked_int heap.use);
  check_no_instruction
    "a heap value cast to a naked integer and returned from a conditional"
    ~args:[cond; heap; naked] ~returns:typ_naked_int (fun ~cast ->
      if_ cond.use (cast Naked_int heap.use) naked.use)

(* The move of a cast gives its result the value number of its argument. CSE
   must not replace a second load of a value by a move from the naked integer
   that the first load was cast to: that register is not a root, and the
   allocation in between may move the value. *)

(* Whether a word is moved from a register that the GC ignores into one that it
   scans. The location in which the function takes its argument does not
   count. *)
let roots_naked_integer (cfg_with_layout : Cfg_with_layout.t) =
  let found = ref false in
  Cfg_with_layout.iter_instructions cfg_with_layout
    ~instruction:(fun (instr : Cfg.basic Cfg.instruction) ->
      match[@warning "-fragile-match"] instr.desc, instr.arg, instr.res with
      | Op Move, [| { typ = Bits64; _ } as src |], [| { typ = Gc_root; _ } |]
        when Reg.is_unknown src ->
        found := true
      | _ -> ())
    ~terminator:(fun _ -> ());
  !found

let () =
  let module CSE = Cfg_cse.Cse_generic (CSE) in
  let load_field =
    Cop
      ( Cload
          { memory_chunk = Word_val; mutability = Immutable; is_atomic = false },
        [heap.use],
        dbg )
  in
  let block fields =
    Cop
      ( Calloc (Alloc_mode.Heap, Alloc_block_kind_other),
        Cconst_natint (Cmm_helpers.block_header 0 (List.length fields), dbg)
        :: fields,
        dbg )
  in
  let fundecl =
    returning ~args:[heap] ~returns:typ_val
      (bound "field" typ_val load_field (fun field ->
           (* The cast is bound, so that it is a move. *)
           bound "naked_field" typ_naked_int (cast Naked_int field)
             (fun naked_field ->
               bound "block" typ_val
                 (block [cast (Val tagged_int_class) naked_field])
                 (fun block' -> block [block'; load_field]))))
  in
  check_moves "a value loaded twice around an allocation" fundecl ~from:Gc_root
    ~to_:Bits64 ~expected:1;
  List.iter
    (fun (selector, select) ->
      if roots_naked_integer (CSE.cfg_with_layout (select fundecl))
      then
        Printf.printf
          "a value loaded twice around an allocation (%s): CSE replaces the \
           second load by a move from a naked integer\n"
          selector)
    selectors

(* Under [-dcheck-cast-moves], instruction selection fails on a cast that takes
   a move, and only on such a cast. *)

let () =
  let contains message ~sub =
    let length = String.length sub in
    let rec from i =
      i + length <= String.length message
      && (String.equal (String.sub message i length) sub || from (i + 1))
    in
    from 0
  in
  (* Whether instruction selection succeeds, or else fails with the error of the
     check. *)
  let selects select fundecl =
    match select fundecl with
    | (_ : Cfg_with_layout.t) -> true
    | exception Location.Error report ->
      let message = Format.asprintf "%a" Location.print_report report in
      if contains message ~sub:"-dcheck-cast-moves"
      then false
      else raise (Location.Error report)
  in
  let cast_with_move =
    returning ~args:[heap] ~returns:typ_naked_int (cast Naked_int heap.use)
  in
  let cast_without_move =
    returning ~args:[heap; naked] ~returns:typ_naked_int
      (Cop (Caddi, [cast Naked_int heap.use; naked.use], dbg))
  in
  Oxcaml_flags.check_cast_moves := true;
  List.iter
    (fun (selector, select) ->
      if selects select cast_with_move
      then
        Printf.printf
          "a heap value cast to a naked integer and bound (%s): accepted under \
           -dcheck-cast-moves\n"
          selector;
      if not (selects select cast_without_move)
      then
        Printf.printf
          "a heap value cast to a naked integer and added to another (%s): \
           rejected under -dcheck-cast-moves\n"
          selector)
    selectors;
  Oxcaml_flags.check_cast_moves := false

let () = print_endline "OK"
