[@@@ocaml.warning "+a-40-41-42"]

open! Regalloc_utils
open! Int_replace_polymorphic_compare

let debug = false

let may_use_stack_operand_for_second_argument : type a.
    num_args:int ->
    res_is_fst:bool ->
    spilled_map ->
    a Cfg.instruction ->
    stack_operands_rewrite =
 fun ~num_args ~res_is_fst map instr ->
  if debug
  then (
    check_lengths instr ~of_arg:num_args ~of_res:1;
    if res_is_fst then check_same "res(0)" instr.res.(0) "arg(0)" instr.arg.(0));
  (match is_spilled map instr.arg.(1) with
  | false -> ()
  | true -> use_stack_operand map instr.arg 1);
  May_still_have_spilled_registers

let may_use_stack_operand_for_only_argument : type a.
    has_result:bool ->
    spilled_map ->
    a Cfg.instruction ->
    stack_operands_rewrite =
 fun ~has_result map instr ->
  if debug
  then check_lengths instr ~of_arg:1 ~of_res:(if has_result then 1 else 0);
  (match is_spilled map instr.arg.(0) with
  | false -> ()
  | true -> use_stack_operand map instr.arg 0);
  if has_result
  then May_still_have_spilled_registers
  else All_spilled_registers_rewritten

let may_use_stack_operand_for_only_result : type a.
    spilled_map -> a Cfg.instruction -> stack_operands_rewrite =
 fun map instr ->
  if debug then check_lengths instr ~of_arg:0 ~of_res:1;
  match is_spilled map instr.res.(0) with
  | false -> All_spilled_registers_rewritten
  | true ->
    use_stack_operand map instr.res 0;
    All_spilled_registers_rewritten

let may_use_stack_operand_for_result : type a.
    num_args:int -> spilled_map -> a Cfg.instruction -> stack_operands_rewrite =
 fun ~num_args map instr ->
  if debug then check_lengths instr ~of_arg:num_args ~of_res:1;
  (match is_spilled map instr.res.(0) with
  | false -> ()
  | true ->
    if Reg.same instr.arg.(0) instr.res.(0)
    then use_stack_operand map instr.arg 0;
    use_stack_operand map instr.res 0);
  May_still_have_spilled_registers

type result =
  | Result_can_be_on_stack
  | Result_cannot_be_on_stack

let is_stack_operand : Reg.t -> bool =
 fun reg -> match reg.loc with Stack _ -> true | Unknown | Reg _ -> false

let binary_operation : type a.
    spilled_map -> a Cfg.instruction -> result -> stack_operands_rewrite =
 fun map instr result ->
  (if debug
   then
     match result with
     | Result_can_be_on_stack ->
       check_lengths instr ~of_arg:2 ~of_res:1;
       check_same "res(0)" instr.res.(0) "arg(0)" instr.arg.(0)
     | Result_cannot_be_on_stack -> check_lengths instr ~of_arg:2 ~of_res:1);
  let already_has_memory_operand =
    is_stack_operand instr.arg.(0)
    || is_stack_operand instr.arg.(1)
    ||
    match result with
    | Result_cannot_be_on_stack ->
      assert (not (is_stack_operand instr.res.(0)));
      false
    | Result_can_be_on_stack ->
      (* note: actually unreachable since instr.res.(0) and instr.arg.(0) are
         the same. *)
      is_stack_operand instr.res.(0)
  in
  if already_has_memory_operand
  then May_still_have_spilled_registers
  else
    match is_spilled map instr.arg.(0), is_spilled map instr.arg.(1) with
    | false, false -> (
      match result with
      | Result_can_be_on_stack -> All_spilled_registers_rewritten
      | Result_cannot_be_on_stack -> May_still_have_spilled_registers)
    | false, true -> (
      use_stack_operand map instr.arg 1;
      match result with
      | Result_can_be_on_stack | Result_cannot_be_on_stack ->
        May_still_have_spilled_registers)
    | true, false -> (
      (* note: slightly different from the case above, because arg.(0) and
         res.(0) are the same. *)
      match result with
      | Result_can_be_on_stack ->
        use_stack_operand map instr.res 0;
        use_stack_operand map instr.arg 0;
        All_spilled_registers_rewritten
      | Result_cannot_be_on_stack ->
        use_stack_operand map instr.arg 0;
        May_still_have_spilled_registers)
    | true, true -> (
      if Reg.same instr.arg.(0) instr.arg.(1)
      then May_still_have_spilled_registers
      else
        match result with
        | Result_can_be_on_stack ->
          use_stack_operand map instr.arg 0;
          use_stack_operand map instr.res 0;
          May_still_have_spilled_registers
        | Result_cannot_be_on_stack ->
          use_stack_operand map instr.arg 0;
          May_still_have_spilled_registers)

let unary_operation_argument_or_result_on_stack : type a.
    spilled_map -> a Cfg.instruction -> stack_operands_rewrite =
 fun map instr ->
  if debug then check_lengths instr ~of_arg:1 ~of_res:1;
  if is_stack_operand instr.arg.(0) || is_stack_operand instr.res.(0)
  then May_still_have_spilled_registers
  else
    match is_spilled map instr.arg.(0), is_spilled map instr.res.(0) with
    | false, false -> All_spilled_registers_rewritten
    | false, true ->
      use_stack_operand map instr.res 0;
      All_spilled_registers_rewritten
    | true, false ->
      use_stack_operand map instr.arg 0;
      All_spilled_registers_rewritten
    | true, true ->
      if Reg.same instr.arg.(0) instr.res.(0)
      then May_still_have_spilled_registers
      else (
        use_stack_operand map instr.arg 0;
        May_still_have_spilled_registers)

let basic (map : spilled_map) (instr : Cfg.basic Cfg.instruction) =
  match instr.desc with
  | Op (Floatop (_, (Iaddf | Isubf | Imulf | Idivf))) ->
    may_use_stack_operand_for_second_argument map instr ~num_args:2
      ~res_is_fst:(not (Proc.has_three_operand_float_ops ()))
  | Op (Specific Ipackf32) -> May_still_have_spilled_registers
  | Op (Specific (Isimd op)) -> (
    let simd =
      match op.instr with
      | Instruction instr -> instr
      | Sequence
          { id =
              ( Sqrtss | Sqrtsd | Roundss | Roundsd | Pcompare_string _
              | Vpcompare_string _ | Ptestz | Ptestc | Ptestnzc | Vptestz_X
              | Vptestc_X | Vptestnzc_X | Vptestz_Y | Vptestc_Y | Vptestnzc_Y
              | Kflag _ );
            instr
          } ->
        instr
    in
    match Iarray.length simd.args, simd.res with
    | _, Res_none ->
      (* Res_none implies one argument is already an address. *)
      May_still_have_spilled_registers
    | 1, Arg _ -> May_still_have_spilled_registers
    | 1, Res rr when Iarray.length rr = 1 ->
      let res_loc = (Iarray.get rr 0).loc in
      let arg_mem = Simd.loc_allows_mem (Iarray.get simd.args 0).loc in
      let res_mem = Simd.loc_allows_mem res_loc in
      assert (not (arg_mem && res_mem));
      if arg_mem
      then may_use_stack_operand_for_only_argument map instr ~has_result:true
      else if res_mem
      then may_use_stack_operand_for_result map instr ~num_args:1
      else May_still_have_spilled_registers
    | num_args, Arg rr ->
      if Simd.loc_allows_mem (Iarray.get simd.args 1).loc
      then
        may_use_stack_operand_for_second_argument map instr ~num_args
          ~res_is_fst:(Iarray.get rr 0 = 0)
      else May_still_have_spilled_registers
    | num_args, Res rr ->
      (* We don't attempt to allow spilling additional result regs. *)
      let res_loc = (Iarray.get rr 0).loc in
      let arg_mem = Simd.loc_allows_mem (Iarray.get simd.args 1).loc in
      let res_mem = Simd.loc_allows_mem res_loc in
      assert (not (arg_mem && res_mem));
      if arg_mem
      then
        may_use_stack_operand_for_second_argument map instr ~num_args
          ~res_is_fst:false
      else if res_mem
      then may_use_stack_operand_for_result map instr ~num_args
      else May_still_have_spilled_registers)
  | Op (Specific (Isimd_mem ((Load _ | Store _), _))) ->
    May_still_have_spilled_registers
  | Op
      (Reinterpret_cast
         ( Float_of_float32 | Float32_of_float | V128_of_vec _ | V256_of_vec _
         | V512_of_vec _ ))
  | Op (Static_cast (V128_of_scalar Float64x2 | Scalar_of_v128 Float64x2))
  | Op (Static_cast (V128_of_scalar Float32x4 | Scalar_of_v128 Float32x4))
  | Op (Static_cast (V256_of_scalar Float64x4 | Scalar_of_v256 Float64x4))
  | Op (Static_cast (V256_of_scalar Float32x8 | Scalar_of_v256 Float32x8))
  | Op (Static_cast (V512_of_scalar Float64x8 | Scalar_of_v512 Float64x8))
  | Op (Static_cast (V512_of_scalar Float32x16 | Scalar_of_v512 Float32x16)) ->
    unary_operation_argument_or_result_on_stack map instr
  | Op (Static_cast (V128_of_scalar Float16x8 | Scalar_of_v128 Float16x8))
  | Op (Static_cast (V256_of_scalar Float16x16 | Scalar_of_v256 Float16x16))
  | Op (Static_cast (V512_of_scalar Float16x32 | Scalar_of_v512 Float16x32)) ->
    Misc.fatal_error "float16 scalar type not supported"
  | Op (Reinterpret_cast (Float_of_int64 | Float32_of_int32))
  | Op (Static_cast (V128_of_scalar (Int64x2 | Int32x4 | Int16x8 | Int8x16)))
  | Op (Static_cast (V256_of_scalar (Int64x4 | Int32x8 | Int16x16 | Int8x32)))
  | Op (Static_cast (V512_of_scalar (Int64x8 | Int32x16 | Int16x32 | Int8x64)))
    ->
    may_use_stack_operand_for_only_argument map instr ~has_result:true
  | Op (Reinterpret_cast (Int64_of_float | Int32_of_float32))
  | Op (Static_cast (Scalar_of_v128 (Int64x2 | Int32x4 | Int16x8 | Int8x16)))
  | Op (Static_cast (Scalar_of_v256 (Int64x4 | Int32x8 | Int16x16 | Int8x32)))
  | Op (Static_cast (Scalar_of_v512 (Int64x8 | Int32x16 | Int16x32 | Int8x64)))
    ->
    may_use_stack_operand_for_result map instr ~num_args:1
  | Op
      (Static_cast
         ( Int_conv _ | Int63_of_tagged_int
         | Float_of_int64 (Float32 | Float64)
         | Int64_of_float (Float32 | Float64)
         | Float_of_float32 | Float32_of_float )) ->
    may_use_stack_operand_for_only_argument map instr ~has_result:true
  | Op (Const_symbol _) ->
    if !Clflags.pic_code || !Clflags.dlcode || Arch.win64
    then May_still_have_spilled_registers
    else may_use_stack_operand_for_only_result map instr
  | Op (Const_int n) ->
    if
      Nativeint.compare n 0x7FFFFFFFn <= 0
      && Nativeint.compare n (-0x80000000n) >= 0
    then may_use_stack_operand_for_only_result map instr
    else May_still_have_spilled_registers
  | Op (Intop (Isub | Iand | Ior | Ixor)) ->
    binary_operation map instr Result_can_be_on_stack
  | Op (Intop (Icomp _)) -> binary_operation map instr Result_cannot_be_on_stack
  | Op (Intop_imm (Icomp _, _)) ->
    may_use_stack_operand_for_only_argument map instr ~has_result:true
  | Op (Intop Iadd) | Op (Intop_imm ((Iadd | Isub), _)) ->
    (* Conservatively assume it will be turned into a `lea` instruction, and ask
       for everything to be in registers. *)
    May_still_have_spilled_registers
  | Op (Intop (Ilsl | Ilsr | Iasr)) ->
    may_use_stack_operand_for_result map instr ~num_args:2
  | Op (Intop Inot)
  | Op (Intop_imm ((Iand | Ior | Ixor | Ilsl | Ilsr | Iasr), _)) ->
    may_use_stack_operand_for_result map instr ~num_args:1
  | Op (Csel _) (* CR gyorsh: optimize *)
  | Op (Specific (Ilfence | Isfence | Imfence))
  | Op (Intop (Imulh _ | Imul | Idiv _ | Imod _))
  | Op (Int128op (Iadd128 | Isub128 | Imul64 _))
  | Op (Intop_imm ((Imulh _ | Imul | Idiv _ | Imod _), _))
  | Op (Specific (Irdtsc | Irdpmc))
  | Op (Intop (Ipopcnt | Iclz | Ictz))
  | Op (Intop_atomic _)
  | Op
      ( Move | Spill | Reload
      | Floatop (_, (Inegf | Iabsf | Icompf _))
      | Const_float _ | Const_float32 _ | Const_vec128 _ | Const_vec256 _
      | Const_vec512 _ | Const_mask _ | Stackoffset _ | Load _ | Store _
      | Name_for_debugger _ | Probe_is_enabled _ | Opaque | Begin_region
      | End_region | Dls_get | Tls_get | Domain_index | Thread_self_id | Poll
      | Pause | Trace_pc_guard_gate | Trace_pc_guard _ | Alloc _ )
  | Op
      (Reinterpret_cast
         ( Int64_of_value | Int64_of_pointer | Value_of_int64 | Pointer_of_int64
         | Int64_of_tagged_int | Tagged_int_of_int64 | Mask_of_int64
         | Int64_of_mask ))
  | Op (Static_cast Tagged_int_of_int64)
  | Op
      (Specific
         ( Isextend32 | Izextend32 | Ineg | Ilea _
         | Istore_int (_, _, _)
         | Ioffset_loc (_, _)
         | Ifloatarithmem (_, _, _)
         | Icldemote _ | Iprefetch _ | Ibswap _ ))
  | Reloadretaddr | Pushtrap _ | Poptrap _ | Prologue | Epilogue ->
    (* no rewrite *)
    May_still_have_spilled_registers
  | Op (Intop_imm ((Ipopcnt | Inot | Iclz | Ictz), _))
  | Stack_check _
  | Op (Specific (Illvm_intrinsic _)) ->
    (* should not happen *)
    fatal "unexpected instruction"

let terminator (map : spilled_map) (term : Cfg.terminator Cfg.instruction) =
  ignore map;
  match (term : Cfg.terminator Cfg.instruction).desc with
  | Never -> fatal "unexpected terminator"
  | Int_test { lt = _; eq = _; gt = _; is_signed = _; imm = None }
  | Int_test { lt = _; eq = _; gt = _; is_signed = _; imm = Some _ }
  | Parity_test { ifso = _; ifnot = _ }
  | Truth_test { ifso = _; ifnot = _ }
  | Float_test _ ->
    (* CR-someday xclerc for xclerc: this could be optimized, but the
       representation makes it more difficult than the cases above, because (i)
       multiple branching instructions may be emitted and (ii) the operand
       constraints depend on the exact kind of branch (because we sometimes swap
       the operands). *)
    May_still_have_spilled_registers
  | Always _ | Return | Raise _ | Switch _ | Tailcall_self _ | Tailcall_func _
  | Call_no_return _ | External_call_no_return _ | Invalid _
  | Prim { op = External _; _ }
  | Call { op = Indirect _ | Direct _; _ } ->
    (* no rewrite *)
    May_still_have_spilled_registers
  | Prim { op = Probe _; _ } -> may_use_stack_operands_everywhere map term
