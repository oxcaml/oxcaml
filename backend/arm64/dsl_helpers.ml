(******************************************************************************
 *                                  OxCaml                                    *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2024--2025 Jane Street Group LLC                              *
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

(** Helper functions that convert compiler [Reg.t] values to ARM64 operands. *)

open Misc
open Arch
open Reg
open! Int_replace_polymorphic_compare
module Ast = Arm64_ast.Ast
module Element_to_GP = Ast.Element_to_GP
module Smov_element_to_GP = Ast.Smov_element_to_GP
module L = Asm_targets.Asm_label
module S = Asm_targets.Asm_symbol

type gp_w = [`Reg of [`GP of [`W]]] Ast.Operand.t

type gp_x = [`Reg of [`GP of [`X]]] Ast.Operand.t

type scalar_s = [`Reg of [`Neon of [`Scalar of [`S]]]] Ast.Operand.t

type scalar_d = [`Reg of [`Neon of [`Scalar of [`D]]]] Ast.Operand.t

type scalar_q = [`Reg of [`Neon of [`Scalar of [`Q]]]] Ast.Operand.t

type v2s = [`Reg of [`Neon of [`Vector of [`V2S] * [`S]]]] Ast.Operand.t

type v4s = [`Reg of [`Neon of [`Vector of [`V4S] * [`S]]]] Ast.Operand.t

type v2d = [`Reg of [`Neon of [`Vector of [`V2D] * [`D]]]] Ast.Operand.t

type v8b = [`Reg of [`Neon of [`Vector of [`V8B] * [`B]]]] Ast.Operand.t

type v16b = [`Reg of [`Neon of [`Vector of [`V16B] * [`B]]]] Ast.Operand.t

type v4h = [`Reg of [`Neon of [`Vector of [`V4H] * [`H]]]] Ast.Operand.t

type v8h = [`Reg of [`Neon of [`Vector of [`V8H] * [`H]]]] Ast.Operand.t

(* See [Proc.int_reg_name]. *)
let[@ocamlformat "disable"] phys_reg_to_arch_index : Regs.Phys_reg.t -> int =
  function
  | X0  -> 0  | X1  -> 1  | X2  -> 2  | X3  -> 3
  | X4  -> 4  | X5  -> 5  | X6  -> 6  | X7  -> 7
  | X8  -> 8  | X9  -> 9  | X10 -> 10 | X11 -> 11
  | X12 -> 12 | X13 -> 13 | X14 -> 14 | X15 -> 15
  | X16 -> 16 | X17 -> 17             | X19 -> 19
  | X20 -> 20 | X21 -> 21 | X22 -> 22 | X23 -> 23
  | X24 -> 24 | X25 -> 25 | X26 -> 26 | X27 -> 27
  | X28 -> 28

  | D0  -> 0  | D1  -> 1  | D2  -> 2  | D3  -> 3
  | D4  -> 4  | D5  -> 5  | D6  -> 6  | D7  -> 7
  | D8  -> 8  | D9  -> 9  | D10 -> 10 | D11 -> 11
  | D12 -> 12 | D13 -> 13 | D14 -> 14 | D15 -> 15
  | D16 -> 16 | D17 -> 17 | D18 -> 18 | D19 -> 19
  | D20 -> 20 | D21 -> 21 | D22 -> 22 | D23 -> 23
  | D24 -> 24 | D25 -> 25 | D26 -> 26 | D27 -> 27
  | D28 -> 28 | D29 -> 29 | D30 -> 30 | D31 -> 31

let reg_index reg =
  match reg with
  | { loc = Reg phys_reg; _ } -> phys_reg_to_arch_index phys_reg
  | { loc = Stack _ | Unknown; _ } -> fatal_error "Dsl_helpers.reg_index"

(* 128-bit vector types require the Vec128 register type *)
let assert_vec128 ~fname reg =
  match reg.typ with
  | Vec128 -> ()
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float | Float32 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "%s: expected Vec128 register, got %a" fname Printreg.reg
      reg

(* 64-bit vector register types. These are used for narrowing operations that
   produce 64-bit results from 128-bit inputs (e.g., XTN, SQXTN) or widening
   operations that take 64-bit inputs (e.g., SXTL, FCVTL). The registers have
   the Vec128 register type because they're allocated from the 128-bit register
   class. *)
let reg_v2s reg =
  assert_vec128 ~fname:"reg_v2s" reg;
  Ast.DSL.reg_v2s (reg_index reg)

let reg_v8b reg =
  assert_vec128 ~fname:"reg_v8b" reg;
  Ast.DSL.reg_v8b (reg_index reg)

let reg_v4h reg =
  assert_vec128 ~fname:"reg_v4h" reg;
  Ast.DSL.reg_v4h (reg_index reg)

(* 64-bit vector register types for operations where the register type is Float.
   Used for 64-bit vector operations like Zip1_f32 where both inputs and output
   are 64-bit vectors represented as the Float register type. *)
let reg_v2s_of_float reg =
  let index = reg_index reg in
  match reg.typ with
  | Float -> Ast.DSL.reg_v2s index
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float32 | Vec128 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_v2s_of_float: expected Float register, got %a"
      Printreg.reg reg

(* 128-bit vector register types *)
let reg_v4s reg =
  assert_vec128 ~fname:"reg_v4s" reg;
  Ast.DSL.reg_v4s (reg_index reg)

let reg_v2d reg =
  assert_vec128 ~fname:"reg_v2d" reg;
  Ast.DSL.reg_v2d (reg_index reg)

let reg_v16b reg =
  assert_vec128 ~fname:"reg_v16b" reg;
  Ast.DSL.reg_v16b (reg_index reg)

let reg_v8h reg =
  assert_vec128 ~fname:"reg_v8h" reg;
  Ast.DSL.reg_v8h (reg_index reg)

(* Operand tuple helpers for SIMD instructions *)
let v4s_v4s_v4s i =
  reg_v4s i.Linear.res.(0), reg_v4s i.Linear.arg.(0), reg_v4s i.Linear.arg.(1)

let v2d_v2d_v2d i =
  reg_v2d i.Linear.res.(0), reg_v2d i.Linear.arg.(0), reg_v2d i.Linear.arg.(1)

let v8h_v8h_v8h i =
  reg_v8h i.Linear.res.(0), reg_v8h i.Linear.arg.(0), reg_v8h i.Linear.arg.(1)

let v16b_v16b_v16b i =
  ( reg_v16b i.Linear.res.(0),
    reg_v16b i.Linear.arg.(0),
    reg_v16b i.Linear.arg.(1) )

let v4s_v4s i = reg_v4s i.Linear.res.(0), reg_v4s i.Linear.arg.(0)

let v2d_v2d i = reg_v2d i.Linear.res.(0), reg_v2d i.Linear.arg.(0)

let v8h_v8h i = reg_v8h i.Linear.res.(0), reg_v8h i.Linear.arg.(0)

let v16b_v16b i = reg_v16b i.Linear.res.(0), reg_v16b i.Linear.arg.(0)

let mem_symbol_reg base ~(reloc : [`Twelve] Ast.Symbol.same_unit_or_reloc)
    ?offset sym =
  let symbol = Ast.Symbol.create_symbol reloc ?offset sym in
  Ast.DSL.mem_symbol ~base ~symbol

let mem_label base ~(reloc : [`Twelve] Ast.Symbol.same_unit_or_reloc) ?offset
    lbl =
  let symbol = Ast.Symbol.create_label reloc ?offset lbl in
  Ast.DSL.mem_symbol ~base ~symbol

let mem base = Ast.DSL.mem ~base

(* See .mli for why this returns [`X] and not [`X | `SP]. *)
let gp_reg_of_reg r : [`GP of [`X]] Ast.Reg.t =
  let index = reg_index r in
  match r.typ with
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer ->
    Ast.Reg.reg_x index
  | Float | Float32 | Vec128 | Gc_rootx2 | Vec256 | Vec512 | Mask ->
    Misc.fatal_errorf "gp_reg_of_reg: expected integer register, got %a"
      Printreg.reg r

let addressing addr r =
  match addr with
  | Iindexed validated ->
    (* The offset is already validated; just convert to operand *)
    let base = gp_reg_of_reg r in
    Ast.DSL.Validated_mem_offset.to_operand ~base validated
  | Ibased (s, ofs) ->
    assert (not !Clflags.dlcode);
    (* see cfg_selection.ml *)
    let base = gp_reg_of_reg r in
    if S.is_local s
    then
      (* Local symbols are defined as labels (not linker symbols) to avoid ELF
         visibility issues, so references must also use labels. *)
      let lbl =
        L.create_label_for_local_symbol Asm_targets.Asm_section.Data s
      in
      mem_label base ~reloc:(Needs_reloc LOWER_TWELVE) ~offset:ofs lbl
    else mem_symbol_reg base ~reloc:(Needs_reloc LOWER_TWELVE) ~offset:ofs s

(* x28 is the domain state pointer *)
let domainstate_base = Ast.Reg.reg_x 28

let domainstate_field field =
  let offset = Domainstate.idx_of_field field * 8 in
  match Ast.DSL.Validated_mem_offset.create ~scale:8 ~offset with
  | Some validated ->
    Ast.DSL.Validated_mem_offset.to_operand ~base:domainstate_base validated
  | None -> Misc.fatal_errorf "domainstate_field: offset %d out of range" offset

type 'a stack_result =
  | Stack_operand of 'a
  | Stack_large_offset_sp of { bytes : int }
  | Stack_large_offset_domainstate of { bytes : int }

let stack ~stack_offset ~contains_calls ~num_stack_slots (r : Reg.t) =
  let slot_offset loc stack_class =
    let offset =
      Proc.slot_offset loc ~stack_class ~stack_offset
        ~fun_contains_calls:contains_calls ~fun_num_stack_slots:num_stack_slots
    in
    match offset with
    | Bytes_relative_to_stack_pointer n -> n
    | Bytes_relative_to_domainstate_pointer _ ->
      Misc.fatal_errorf "Not a stack slot"
  in
  (* Scale is the access size in bytes, determined by the register type *)
  let scale =
    match r.typ with
    | Gc_root | Bits64 | Derived_heap_pointer | Float | Out_of_heap_val
    | Code_pointer | Out_of_heap_data_pointer ->
      8
    | Float32 -> 4
    | Vec128 -> 16
    | Gc_rootx2 | Vec256 | Vec512 | Mask ->
      Misc.fatal_errorf "Dsl_helpers.stack: unsupported register type %a"
        Printreg.reg r
  in
  match r.loc with
  | Stack (Domainstate n) -> (
    let offset = n + (Domainstate.(idx_of_field Domain_extra_params) * 8) in
    match Ast.DSL.Validated_mem_offset.create ~scale ~offset with
    | Some validated ->
      Stack_operand
        (Ast.DSL.Validated_mem_offset.to_operand ~base:domainstate_base
           validated)
    | None -> Stack_large_offset_domainstate { bytes = offset })
  | Stack ((Local _ | Incoming _ | Outgoing _) as s) -> (
    let ofs = slot_offset s (Stack_class.of_reg_type r.typ) in
    match Ast.DSL.Validated_mem_offset.create ~scale ~offset:ofs with
    | Some validated ->
      Stack_operand
        (Ast.DSL.Validated_mem_offset.to_operand ~base:Ast.Reg.sp validated)
    | None -> Stack_large_offset_sp { bytes = ofs })
  | Reg _ | Unknown ->
    Misc.fatal_errorf "Dsl_helpers.stack: register %a not on stack" Printreg.reg
      r

let reg_x reg =
  let index = reg_index reg in
  match reg.typ with
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer ->
    if index = 31
    then Misc.fatal_error "reg_x: register SP not valid here"
    else Ast.DSL.reg_op (Ast.Reg.reg_x index)
  | Float | Float32 | Vec128 | Gc_rootx2 | Vec256 | Vec512 | Mask ->
    Misc.fatal_errorf "reg_x: expected integer register, got %a" Printreg.reg
      reg

let gp_x_dwarf_encoding (op : gp_x) : int =
  match op with Ast.Operand.Reg r -> Ast.Reg.gp_encoding r

let reg_w reg =
  let index = reg_index reg in
  match reg.typ with
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer ->
    if index = 31
    then Misc.fatal_error "reg_w: register SP not valid here"
    else Ast.DSL.reg_op (Ast.Reg.reg_w index)
  | Float | Float32 | Vec128 | Gc_rootx2 | Vec256 | Vec512 | Mask ->
    Misc.fatal_errorf "reg_w: expected integer register, got %a" Printreg.reg
      reg

let reg_d reg =
  let index = reg_index reg in
  match reg.typ with
  | Float -> Ast.DSL.reg_op (Ast.Reg.reg_d index)
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float32 | Vec128 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_d: expected Float register, got %a" Printreg.reg reg

let reg_s reg =
  let index = reg_index reg in
  match reg.typ with
  | Float32 -> Ast.DSL.reg_op (Ast.Reg.reg_s index)
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float | Vec128 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_s: expected Float32 register, got %a" Printreg.reg
      reg

(* Address a Float register as S to access its lower 32 bits. Used for
   reinterpret casts between Float and Float32. *)
let reg_s_of_float reg =
  let index = reg_index reg in
  match reg.typ with
  | Float -> Ast.DSL.reg_op (Ast.Reg.reg_s index)
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float32 | Vec128 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_s_of_float: expected Float register, got %a"
      Printreg.reg reg

(* Address a Vec128 register as D to access its lower 64 bits. Used for scalar
   extraction/insertion operations (Scalar_of_v128, V128_of_scalar). *)
let reg_d_of_vec128 reg =
  let index = reg_index reg in
  match reg.typ with
  | Vec128 -> Ast.DSL.reg_op (Ast.Reg.reg_d index)
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float | Float32 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_d_of_vec128: expected Vec128 register, got %a"
      Printreg.reg reg

(* Address a Vec128 register as S to access its lower 32 bits. Used for scalar
   extraction/insertion operations (Scalar_of_v128, V128_of_scalar). *)
let reg_s_of_vec128 reg =
  let index = reg_index reg in
  match reg.typ with
  | Vec128 -> Ast.DSL.reg_op (Ast.Reg.reg_s index)
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float | Float32 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_s_of_vec128: expected Vec128 register, got %a"
      Printreg.reg reg

let reg_q reg =
  let index = reg_index reg in
  match reg.typ with
  | Vec128 -> Ast.DSL.reg_op (Ast.Reg.reg_q index)
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float | Float32 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_q: expected Vec128 register, got %a" Printreg.reg reg

let reg_v2d_operand reg =
  let index = reg_index reg in
  match reg.typ with
  | Vec128 -> Ast.DSL.reg_op (Ast.Reg.reg_v2d index)
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float | Float32 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_v2d_operand: expected Vec128 register, got %a"
      Printreg.reg reg

let reg_v16b_operand reg =
  let index = reg_index reg in
  match reg.typ with
  | Vec128 -> Ast.DSL.reg_op (Ast.Reg.reg_v16b index)
  | Gc_root | Bits64 | Derived_heap_pointer | Out_of_heap_val | Code_pointer
  | Out_of_heap_data_pointer | Float | Float32 | Gc_rootx2 | Vec256 | Vec512
  | Mask ->
    Misc.fatal_errorf "reg_v16b_operand: expected Vec128 register, got %a"
      Printreg.reg reg

type scalar_fp_regs_3 =
  | S_regs :
      ([`Reg of [`Neon of [`Scalar of [`S]]]] Ast.Operand.t as 'op) * 'op * 'op
      -> scalar_fp_regs_3
  | D_regs :
      ([`Reg of [`Neon of [`Scalar of [`D]]]] Ast.Operand.t as 'op) * 'op * 'op
      -> scalar_fp_regs_3

let reg_fp_operand_3 r1 r2 r3 =
  let index1 = reg_index r1 in
  let index2 = reg_index r2 in
  let index3 = reg_index r3 in
  match r1.typ, r2.typ, r3.typ with
  | Float32, Float32, Float32 ->
    S_regs
      ( Ast.DSL.reg_op (Ast.Reg.reg_s index1),
        Ast.DSL.reg_op (Ast.Reg.reg_s index2),
        Ast.DSL.reg_op (Ast.Reg.reg_s index3) )
  | Float, Float, Float ->
    D_regs
      ( Ast.DSL.reg_op (Ast.Reg.reg_d index1),
        Ast.DSL.reg_op (Ast.Reg.reg_d index2),
        Ast.DSL.reg_op (Ast.Reg.reg_d index3) )
  | ( ( Float32 | Float | Gc_root | Bits64 | Derived_heap_pointer
      | Out_of_heap_val | Code_pointer | Out_of_heap_data_pointer | Vec128
      | Gc_rootx2 | Vec256 | Vec512 | Mask ),
      _,
      _ ) ->
    Misc.fatal_errorf
      "reg_fp_operand_3: expected all Float or all Float32 registers, got: %a, \
       %a, %a"
      Printreg.reg r1 Printreg.reg r2 Printreg.reg r3 ()

type scalar_fp_regs_4 =
  | S_regs :
      ([`Reg of [`Neon of [`Scalar of [`S]]]] Ast.Operand.t as 'op)
      * 'op
      * 'op
      * 'op
      -> scalar_fp_regs_4
  | D_regs :
      ([`Reg of [`Neon of [`Scalar of [`D]]]] Ast.Operand.t as 'op)
      * 'op
      * 'op
      * 'op
      -> scalar_fp_regs_4

let reg_fp_operand_4 r1 r2 r3 r4 : scalar_fp_regs_4 =
  let index1 = reg_index r1 in
  let index2 = reg_index r2 in
  let index3 = reg_index r3 in
  let index4 = reg_index r4 in
  match r1.typ, r2.typ, r3.typ, r4.typ with
  | Float32, Float32, Float32, Float32 ->
    S_regs
      ( Ast.DSL.reg_op (Ast.Reg.reg_s index1),
        Ast.DSL.reg_op (Ast.Reg.reg_s index2),
        Ast.DSL.reg_op (Ast.Reg.reg_s index3),
        Ast.DSL.reg_op (Ast.Reg.reg_s index4) )
  | Float, Float, Float, Float ->
    D_regs
      ( Ast.DSL.reg_op (Ast.Reg.reg_d index1),
        Ast.DSL.reg_op (Ast.Reg.reg_d index2),
        Ast.DSL.reg_op (Ast.Reg.reg_d index3),
        Ast.DSL.reg_op (Ast.Reg.reg_d index4) )
  | ( ( Float32 | Float | Gc_root | Bits64 | Derived_heap_pointer
      | Out_of_heap_val | Code_pointer | Out_of_heap_data_pointer | Vec128
      | Gc_rootx2 | Vec256 | Vec512 | Mask ),
      _,
      _,
      _ ) ->
    Misc.fatal_errorf
      "reg_fp_operand_4: expected all Float or all Float32 registers, got: %a, \
       %a, %a, %a"
      Printreg.reg r1 Printreg.reg r2 Printreg.reg r3 Printreg.reg r4 ()
