(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Emission of Intel x86_64 assembly code *)

(* Correctness: carefully consider any use of [Config], [Clflags],
   [Oxcaml_flags] and shared variables. For details, see [asmgen.mli]. *)

[@@@ocaml.warning "+a-40-41-42"]

open! Int_replace_polymorphic_compare
open Arch
open Proc
open Reg
open Operation
open Linear
open Emitaux
open X86_ast_utils
open X86_proc
open X86_dsl
module String = Misc.Stdlib.String
module Simd_instrs = Amd64_simd_instrs

(* [Branch_relaxation] is not used in this file, but is required by emit.ml
   files for certain other targets; the reference here ensures that when
   releases are being prepared the .depend files are correct for all targets. *)
[@@@ocaml.warning "-66"]

open! Branch_relaxation
module D = Asm_targets.Asm_directives
module S = Asm_targets.Asm_symbol
module L = Asm_targets.Asm_label

(* Name of current function *)
let function_name = ref ""

(* These callbacks are just instrumentation for expect_asm tests. *)
let expect_asm_callbacks = ref []

let asm_collected_for_expect_asm = ref []

(* When set, [record_for_expect_asm] extends the captured body past the hot body
   to the end of the function's emission, including the trailing out-of-line
   code (GC jump pads, safety-error calls, the stack-realloc handler). Used by
   the [%%expect_asm_full] variant. *)
let expect_asm_whole_function = ref false

let register_expect_asm_callback f =
  expect_asm_callbacks := f :: !expect_asm_callbacks

let invoke_expect_asm_callbacks () =
  let output =
    "\n" ^ String.concat "\n" (List.rev !asm_collected_for_expect_asm)
  in
  let callbacks = !expect_asm_callbacks in
  expect_asm_callbacks := [];
  asm_collected_for_expect_asm := [];
  List.iter (fun f -> f output) callbacks

let record_for_expect_asm ~name ~debug_info ~fun_body_start ~fun_body_end
    ~gc_jump_pads_start ~gc_jump_pads_end =
  if
    (not (List.is_empty !expect_asm_callbacks))
    && (not (String.ends_with ~suffix:"__entry" name))
    && not (String.starts_with ~prefix:"caml_curry" name)
  then
    let name =
      match Debuginfo.to_items debug_info with
      | item :: _ ->
        (* CR-someday ttebbi: We could assign disambiguating names for multiple
           anonymous functions *)
        Debuginfo.Scoped_location.string_of_scopes ~include_zero_alloc:false
          item.dinfo_scopes
        (* Remove the module name introduced by the toplevel eval loop. *)
        |> String.split_first_exn ~split_on:'.'
        |> snd
      | _ -> name
    in
    let output =
      X86_gas.format_asm_for_expect_asm ~name
        ~body:
          (X86_proc.output_range ~from_pos:fun_body_start ~to_pos:fun_body_end)
        ~hidden_gc_jump_pads:
          (X86_proc.output_range ~from_pos:gc_jump_pads_start
             ~to_pos:gc_jump_pads_end)
    in
    asm_collected_for_expect_asm := output :: !asm_collected_for_expect_asm

module I = struct
  include I

  exception Extension_disabled = Arch.Extension.Disabled

  let require_vec256 () =
    if not (Arch.Extension.enabled_vec256 ())
    then
      raise
        (Extension_disabled
           (Printf.sprintf
              "found 256-bit register whilst emitting %s, but AVX is not \
               enabled."
              !function_name))

  let require_vec512 () =
    if not (Arch.Extension.enabled_vec512 ())
    then
      raise
        (Extension_disabled
           (Printf.sprintf
              "found 512-bit register whilst emitting %s, but AVX512F is not \
               enabled."
              !function_name))

  let simd (simd : Simd_instrs.instr) args =
    if not (Arch.Extension.enabled_instruction simd)
    then
      raise
        (Extension_disabled
           (Printf.sprintf
              "found '%s' whilst emitting %s, but %s is not enabled."
              simd.mnemonic !function_name
              (Amd64_simd_defs.exts_to_string simd.ext)));
    I.simd simd args
end

(** Turn a Linear label into an assembly label. The section is checked against
    the section tracked by [D] when emitting label definitions. *)
let label_to_asm_label (l : label) ~(section : Asm_targets.Asm_section.t) : L.t
    =
  L.create_int section (Label.to_int l)

(* X86 operands for jumping to the respective label. [emit_asm_label_arg] can be
   used with [L.t] labels and [emit_label_arg] with Linear [label] arguments. *)
let emit_asm_label_arg lbl = sym (L.encode lbl)

let emit_label_arg ~section lbl_str =
  sym (L.encode (label_to_asm_label ~section lbl_str))

(* Override proc.ml *)

let int_reg_name =
  Regs.phys_gpr_regs_classed
  |> Array.map (fun (phys_reg : [`GPR] Regs.phys_reg_classed) : X86_ast.reg64 ->
      match phys_reg with
      | RAX -> RAX
      | RBX -> RBX
      | RDI -> RDI
      | RSI -> RSI
      | RDX -> RDX
      | RCX -> RCX
      | R8 -> R8
      | R9 -> R9
      | R12 -> R12
      | R13 -> R13
      | R10 -> R10
      | R11 -> R11
      | RBP -> RBP)

let phys_reg_to_regf (width : [`XMM | `YMM | `ZMM])
    (phys_reg : [`SIMD] Regs.phys_reg_classed) : X86_ast.regf =
  match phys_reg with
  | ( MM0 | MM1 | MM2 | MM3 | MM4 | MM5 | MM6 | MM7 | MM8 | MM9 | MM10 | MM11
    | MM12 | MM13 | MM14 | MM15 ) as mm -> (
    let i = Regs.index_in_class (P mm) in
    match width with `XMM -> XMM i | `YMM -> YMM i | `ZMM -> ZMM i)

let xmm_reg_name =
  Regs.phys_simd_regs_classed |> Array.map (phys_reg_to_regf `XMM)

let ymm_reg_name =
  Regs.phys_simd_regs_classed |> Array.map (phys_reg_to_regf `YMM)

let zmm_reg_name =
  Regs.phys_simd_regs_classed |> Array.map (phys_reg_to_regf `ZMM)

let register_name typ phys_reg : X86_ast.arg =
  let reg_index = Regs.index_in_class phys_reg in
  match (typ : Cmm.machtype_component) with
  | Int | Static_block | Code_pointer | Out_of_heap_data_pointer | Val | Addr ->
    Reg64 int_reg_name.(reg_index)
  | Float | Float32 | Vec128 | Valx2 -> Regf xmm_reg_name.(reg_index)
  | Vec256 ->
    I.require_vec256 ();
    Regf ymm_reg_name.(reg_index)
  | Vec512 ->
    I.require_vec512 ();
    Regf zmm_reg_name.(reg_index)
  | Mask ->
    (* Indices [0..6] correspond to [k1..7]. *)
    Regmask (reg_index + 1)

let phys_rax = phys_reg Int (P RAX)

let phys_rdi = phys_reg Int (P RDI)

let phys_rdx = phys_reg Int (P RDX)

let phys_rcx = phys_reg Int (P RCX)

let phys_xmm0v () = phys_reg Vec128 (P MM0)

let file_emitter ~file_num ~file_name =
  D.file ~file_num:(Some file_num) ~file_name

let emit_debug_info ?discriminator dbg =
  emit_debug_info_gen ?discriminator dbg file_emitter D.loc

let emit_debug_info_linear i =
  match i.fdo with
  | None -> emit_debug_info i.dbg
  | Some { discriminator; dbg } -> emit_debug_info ~discriminator dbg

let fp = Config.with_frame_pointers

(* The frame-pointer prologue saves the caller's [%rbp] just below the return
   address. The rule is left in place after the epilogue has popped it, as C
   compilers do: the slot below the stack pointer still holds the value. *)
let cfi_rbp_saved () =
  D.cfi_offset ~reg:(Regs.dwarf_reg_number Int (P RBP)) ~offset:(-16)

(* Tradeoff between code size and code speed *)

let fastcode_flag = ref true

(* Layout of the stack frame *)
let stack_offset = ref 0

let num_stack_slots = Stack_class.Tbl.make 0

let prologue_required = ref false

let frame_required = ref false

let contains_calls = ref false

(* Whether the frame of the function is allocated when control reaches a label:
   see [compute_frame_at_labels]. *)
let frame_at_labels : bool Label.Tbl.t = Label.Tbl.create 16

(* Whether the CFA that the CFI directives emitted so far give is the one of the
   allocated frame. *)
let cfi_frame = ref false

(* Whether the last instruction emitted is a call whose return address an
   unwinder may look up as it is, and not the address before it. It does so for
   a return address that it finds with the rules of a function marked as a
   signal frame, such as [caml_raise_exn] and [caml_c_call]. An OCaml function
   can end with a tail call to a function so marked ([caml_runstack]), which
   then has the return address of its caller, so calls to OCaml functions count
   too. When the CFA changes right after such a call, which then normally does
   not return, its return address must keep the CFA of the call. *)
let call_precedes = ref false

let frame_size () =
  Proc.frame_size ~stack_offset:!stack_offset ~num_stack_slots
    ~contains_calls:!contains_calls

(* The offset of the CFA from rsp, with or without the frame of the function. *)
let cfa_offset ~frame = if frame then frame_size () else !stack_offset + 8

let slot_offset loc stack_class =
  let offset =
    Proc.slot_offset loc ~stack_class ~stack_offset:!stack_offset
      ~fun_contains_calls:!contains_calls ~fun_num_stack_slots:num_stack_slots
  in
  match offset with
  | Bytes_relative_to_stack_pointer n -> n
  | Bytes_relative_to_domainstate_pointer _ ->
    Misc.fatal_errorf "Not a stack slot"

(* To be called before the CFA changes: see [call_precedes]. *)
let keep_cfa_of_return_address () =
  if !call_precedes && Config.asm_cfi_supported
  then (
    I.nop ();
    call_precedes := false)

let emit_stack_offset n =
  if n < 0 then I.add (int (-n)) rsp else if n > 0 then I.sub (int n) rsp;
  if n <> 0 then D.cfi_adjust_cfa_offset ~bytes:n;
  stack_offset := !stack_offset + n

let push r =
  I.push r;
  D.cfi_adjust_cfa_offset ~bytes:8;
  stack_offset := !stack_offset + 8

let pop r =
  I.pop r;
  D.cfi_adjust_cfa_offset ~bytes:(-8);
  stack_offset := !stack_offset - 8

(* Symbols *)

(* Convert Cmm.is_global to Asm_symbol.visibility *)
let visibility_of_cmm_global : Cmm.is_global -> S.visibility = function
  | Cmm.Global -> S.Global
  | Cmm.Local -> S.Local

let emit_symbol s = S.encode (S.create_global s)

(* Record symbols used and defined - at the end generate extern for those used
   but not defined *)

let symbols_defined = ref String.Set.empty

let symbols_used = ref String.Set.empty

let add_def_symbol s = symbols_defined := String.Set.add s !symbols_defined

let add_used_symbol s = symbols_used := String.Set.add s !symbols_used

let imp_table = Hashtbl.create 16

let reset_imp_table () = Hashtbl.clear imp_table

let get_imp_symbol s =
  match Hashtbl.find imp_table s with
  | exception Not_found ->
    let imps = "__caml_imp_" ^ s in
    Hashtbl.add imp_table s imps;
    imps
  | imps -> imps

let emit_imp_table ~section () =
  let f s imps =
    D.define_symbol_label ~section (S.create_global imps);
    D.symbol (S.create_global s)
  in
  D.data ();
  D.comment "relocation table start";
  D.align ~fill:Zero ~bytes:8;
  Hashtbl.iter f imp_table;
  D.comment "relocation table end"

let mem__imp s =
  let imp_s = get_imp_symbol s in
  mem64_rip QWORD (emit_symbol imp_s)

(* Output a label *)

let label_name lbl =
  if is_macosx system || is_win64 system then "L" ^ lbl else ".L" ^ lbl

let rel_plt (s : Cmm.symbol) =
  match (s.sym_global : Cmm.is_global) with
  | Local -> sym (label_name (emit_symbol s.sym_name))
  | Global ->
    if windows && !Clflags.dlcode
    then mem__imp s.sym_name
    else
      let s = emit_symbol s.sym_name in
      sym (if use_plt then s ^ "@PLT" else s)

let emit_call s = I.call (rel_plt s)

let emit_jump s = I.jmp (rel_plt s)

let domain_field f = mem64 QWORD (Domainstate.idx_of_field f * 8) (Scalar R14)

let emit_cmm_symbol (sym_global : Cmm.is_global) sym_name =
  let sym =
    S.create ~visibility:(visibility_of_cmm_global sym_global) sym_name
  in
  match sym_global with
  | Global -> `Symbol sym
  (* This label is special in that it is not of the form "Lnumber". Instead, we
     take the symbol, encode it, and turn the resulting string into a label. The
     label will still be prefixed by ".L"/"L" when emitting. *)
  (* CR sspies: Improve the handling of these local symbols in the rest of the
     emission code. *)
  | Local -> `Label (L.create_label_for_local_symbol Text sym)

let load_symbol_addr (s : Cmm.symbol) arg =
  match (s.sym_global : Cmm.is_global) with
  | Local -> I.lea (mem64_rip NONE (label_name (emit_symbol s.sym_name))) arg
  | Global ->
    if !Clflags.dlcode
    then
      if windows
      then
        (* I.mov (mem__imp s) arg (\* mov __caml_imp_foo(%rip), ... *\) *)
        I.mov (sym (emit_symbol s.sym_name)) arg (* movabsq $foo, ... *)
      else I.mov (mem64_rip QWORD (emit_symbol s.sym_name ^ "@GOTPCREL")) arg
    else if !Clflags.pic_code
    then I.lea (mem64_rip NONE (emit_symbol s.sym_name)) arg
    else I.mov (sym (emit_symbol s.sym_name)) arg

(* Output .text section directive, or named .text.caml.<name> if enabled and
   supported on the target system. *)

let emit_named_text_section func_name =
  (* CR-someday ksvetlitski: In the future we should consider extending this to
     also place other known-cold functions in a separate section (specifically
     [.text.unlikely.caml]). This would necessitate adding a new constructor to
     [Cfg.codegen_option], and at that point we could add a constructor for
     module-entry-functions too so that we don't have to inspect [func_name]
     like we do now. *)
  if
    !Oxcaml_flags.module_entry_functions_section
    && String.ends_with func_name ~suffix:"__entry"
  then (
    match[@ocaml.warning "-4"] system with
    | S_macosx
    (* Names of section segments in macosx are restricted to 16 characters, but
       function names are often longer, especially anonymous functions. *)
    | S_win64 | S_mingw64
    | S_cygwin
      (* Win systems provide named text sections, but configure on these systems
         does not support function sections. *) ->
      assert false
    | _ ->
      D.switch_to_section_raw ~names:[".text.startup.caml"] ~flags:(Some "ax")
        ~args:["@progbits"] ~is_delayed:false;
      Emitaux.enter_code_section ".text.startup.caml";
      (* Warning: We set the internal section ref to Text here, because it
         currently does not supported named text sections. In the rest of this
         file, we pretend the section is called Text rather than the function
         specific text section. *)
      (* CR sspies: Add proper support for named text sections. *)
      D.unsafe_set_internal_section_ref Text)
  else if !Clflags.function_sections
  then (
    match[@ocaml.warning "-4"] system with
    | S_macosx
    (* Names of section segments in macosx are restricted to 16 characters, but
       function names are often longer, especially anonymous functions. *)
    | S_win64 | S_mingw64
    | S_cygwin
      (* Win systems provide named text sections, but configure on these systems
         does not support function sections. *) ->
      assert false
    | _ ->
      let name = Printf.sprintf ".text.caml.%s" (emit_symbol func_name) in
      D.switch_to_section_raw ~names:[name] ~flags:(Some "ax")
        ~args:["@progbits"] ~is_delayed:false;
      Emitaux.enter_code_section name;
      (* Warning: We set the internal section ref to Text here, because it
         currently does not supported named text sections. In the rest of this
         file, we pretend the section is called Text rather than the function
         specific text section. *)
      (* CR sspies: Add proper support for named text sections. *)
      D.unsafe_set_internal_section_ref Text)
  else (
    D.text ();
    (* On Mach-O, [Delta_uleb128] evaluates cross-atom deltas via .set, so
       function boundaries need not break delta chains. *)
    Emitaux.enter_code_section ".text")

(* Output a pseudo-register *)

let x86_data_type_for_stack_slot : Cmm.machtype_component -> X86_ast.data_type =
  function
  | Float -> REAL8
  | Vec128 -> VEC128
  | Vec256 ->
    I.require_vec256 ();
    VEC256
  | Vec512 ->
    I.require_vec512 ();
    VEC512
  | Valx2 -> VEC128
  | Int | Static_block | Code_pointer | Out_of_heap_data_pointer | Addr | Val
  | Mask ->
    QWORD
  | Float32 -> REAL4

let reg : Reg.t -> X86_ast.arg =
 fun reg ->
  match reg with
  | { loc = Reg.Reg phys_reg; typ = ty; _ } -> register_name ty phys_reg
  | { loc = Stack (Domainstate n); typ = ty; _ } ->
    let ofs = n + (Domainstate.(idx_of_field Domain_extra_params) * 8) in
    mem64 (x86_data_type_for_stack_slot ty) ofs (Scalar R14)
  | { loc = Stack ((Reg.Local _ | Incoming _ | Outgoing _) as s); typ = ty; _ }
    as r ->
    let ofs = slot_offset s (Stack_class.of_machtype r.typ) in
    mem64 (x86_data_type_for_stack_slot ty) ofs (Scalar RSP)
  | { loc = Unknown; _ } -> assert false

let reg64 = function
  | { loc = Reg.Reg r; _ } -> int_reg_name.(Regs.index_in_class r)
  | { loc = Stack _ | Unknown; _ } -> assert false

let res i n = reg i.res.(n)

let arg i n = reg i.arg.(n)

(* Output a reference to the lower 8, 16 or 32 bits of a register *)

let reg_low_8_name = Array.map (fun r -> X86_ast.Reg8L r) int_reg_name

let reg_low_16_name = Array.map (fun r -> X86_ast.Reg16 r) int_reg_name

let reg_low_32_name = Array.map (fun r -> X86_ast.Reg32 r) int_reg_name

let emit_subreg tbl typ r =
  match r.loc with
  | Reg.Reg phys_reg
    when Regs.Reg_class.equal GPR (Regs.Phys_reg.reg_class phys_reg) ->
    tbl.(Regs.index_in_class phys_reg)
  | Stack s ->
    mem64 typ (slot_offset s (Stack_class.of_machtype r.Reg.typ)) (Scalar RSP)
  | Reg _ | Unknown -> assert false

let arg8 i n = emit_subreg reg_low_8_name BYTE i.arg.(n)

let arg16 i n = emit_subreg reg_low_16_name WORD i.arg.(n)

let arg32 i n = emit_subreg reg_low_32_name DWORD i.arg.(n)

let arg64 i n = reg64 i.arg.(n)

let res8 i n = emit_subreg reg_low_8_name BYTE i.res.(n)

let res16 i n = emit_subreg reg_low_16_name WORD i.res.(n)

let res32 i n = emit_subreg reg_low_32_name DWORD i.res.(n)

let arg_as_xmm : X86_ast.arg -> X86_ast.arg = function
  | Regf (YMM r | ZMM r) -> Regf (XMM r)
  | ( Imm _ | Sym _ | Reg8L _ | Reg8H _ | Reg16 _ | Reg32 _ | Reg64 _
    | Regf (XMM _)
    | Regmask _ | Mem _ | Mem64_RIP _ ) as res ->
    res

let arg_as_ymm : X86_ast.arg -> X86_ast.arg = function
  | Regf (XMM r | ZMM r) -> Regf (YMM r)
  | ( Imm _ | Sym _ | Reg8L _ | Reg8H _ | Reg16 _ | Reg32 _ | Reg64 _
    | Regf (YMM _)
    | Regmask _ | Mem _ | Mem64_RIP _ ) as res ->
    res

let arg_as_zmm : X86_ast.arg -> X86_ast.arg = function
  | Regf (XMM r | YMM r) -> Regf (ZMM r)
  | ( Imm _ | Sym _ | Reg8L _ | Reg8H _ | Reg16 _ | Reg32 _ | Reg64 _
    | Regf (ZMM _)
    | Regmask _ | Mem _ | Mem64_RIP _ ) as res ->
    res

let arg_idx i n : X86_ast.reg_idx =
  match arg i n with
  | Reg64 reg -> Scalar reg
  | Regf reg -> Vector reg
  | Imm _ | Sym _ | Reg8L _ | Reg8H _ | Reg16 _ | Reg32 _ | Regmask _ | Mem _
  | Mem64_RIP _ ->
    assert false

let argX i n = arg_as_xmm (reg i.arg.(n))

let resX i n = arg_as_xmm (reg i.res.(n))

let argY i n = arg_as_ymm (reg i.arg.(n))

let argZ i n = arg_as_zmm (reg i.arg.(n))

(* Output an addressing mode *)

let addressing addr typ i n =
  match addr with
  | Ibased (sym_name, sym_global, ofs) ->
    add_used_symbol sym_name;
    let sym_global : Cmm.is_global =
      match sym_global with Global -> Global | Local -> Local
    in
    let sym =
      match emit_cmm_symbol sym_global sym_name with
      | `Symbol s -> S.encode s
      | `Label l -> L.encode l
    in
    mem64_rip typ sym ~ofs
  | Iindexed d -> mem64 typ d (arg_idx i n)
  | Iindexed2 d -> mem64 typ ~base:(arg64 i n) d (arg_idx i (n + 1))
  | Iscaled (2, d) -> mem64 typ ~base:(arg64 i n) d (arg_idx i n)
  | Iscaled (scale, d) -> mem64 typ ~scale d (arg_idx i n)
  | Iindexed2scaled (scale, d) ->
    mem64 typ ~scale ~base:(arg64 i n) d (arg_idx i (n + 1))

(* Record live pointers at call points -- see Emitaux *)

(* A global symbol that maybe calls the GC, suffixed by the class of simd
   register which should be saved *)
let global_gc_sym ~simd name =
  Cmm.global_symbol ~ty:Cmm.typ_code_pointer
    (name ^ Regs.Save_simd_regs.symbol_suffix simd)

let must_save_simd_regs live : Regs.Save_simd_regs.t =
  let v128, v256, v512 = ref false, ref false, ref false in
  Reg.Set.iter
    (fun r ->
      if not (Reg.is_reg r)
      then ()
      else
        match r.typ with
        | Vec256 -> v256 := true
        | Vec512 | Mask ->
          (* Masks may be used with smaller vectors, but imply zmm support *)
          v512 := true
        | Float | Vec128 | Float32 | Valx2 -> v128 := true
        | Val | Addr | Int | Static_block | Code_pointer
        | Out_of_heap_data_pointer ->
          ())
    live;
  if !v512
  then (
    I.require_vec512 ();
    Save_zmm)
  else if !v256
  then (
    I.require_vec256 ();
    Save_ymm)
  else if !v128
  then Save_xmm
  else Save_none

(* CR sspies: Consider whether more of [record_frame_label] can be shared with
   the Arm backend. *)

let compute_live_offset live =
  let encode_reg_offset n = (n lsl 1) + 1 in
  let live_offset = ref [] in
  let simd = must_save_simd_regs live in
  Reg.Set.iter
    (fun (r : Reg.t) ->
      match r with
      | { typ = Val; loc = Reg phys_reg; _ } ->
        let reg_offset = Regs.gc_regs_offset ~simd Val phys_reg in
        live_offset := encode_reg_offset reg_offset :: !live_offset
      | { typ = Val; loc = Stack s; _ } as reg ->
        live_offset
          := slot_offset s (Stack_class.of_machtype reg.typ) :: !live_offset
      | { typ = Valx2; loc = Reg phys_reg; _ } ->
        let reg_offset = Regs.gc_regs_offset ~simd Valx2 phys_reg in
        live_offset
          := encode_reg_offset reg_offset
             :: encode_reg_offset (reg_offset + 1)
             :: !live_offset
      | { typ = Valx2; loc = Stack s; _ } as reg ->
        let n = slot_offset s (Stack_class.of_machtype reg.typ) in
        live_offset := n :: (n + Arch.size_addr) :: !live_offset
      | { typ = Addr; _ } as r ->
        Misc.fatal_errorf "bad GC root %a" Printreg.reg r
      | { typ = Val | Valx2; loc = Unknown; _ } as r ->
        Misc.fatal_errorf "Unknown location %a" Printreg.reg r
      | { typ =
            ( Int | Static_block | Code_pointer | Out_of_heap_data_pointer
            | Float | Float32 | Vec128 | Vec256 | Vec512 | Mask );
          _
        } ->
        ())
    live;
  !live_offset

let record_frame_label live dbg =
  let lbl = Cmm.new_label () in
  (* CR sspies: Consider changing [record_frame_descr] to [Asm_label.t] instead
     of Linear labels. *)
  record_frame_descr ~label:lbl ~frame_size:(frame_size ())
    ~live_offset:(compute_live_offset live) dbg;
  label_to_asm_label ~section:Text lbl

(* The instructions whose [dbg] is passed to this function (as [Dbg_other] or
   [Dbg_raise]) must be the ones for which the [*_dbg_in_frame_descr] functions
   of [Cfg_merge_blocks] return [true] (they defer to
   [Arch.operation_dbg_in_frame_descr] for specific operations): blocks
   differing only in debug info would otherwise be merged, making backtraces
   wrong. *)
let record_frame live dbg =
  let lbl = record_frame_label live dbg in
  D.define_label lbl

(* Out-of-line code is emitted after the body of the function, with the CFA of
   the frame at the end of the body, but runs with the stack of the instruction
   that branches to it: inside a [try], say, that frame is larger. [f] emits
   such code at [label], for a site where the frame had size [site_frame_size];
   the code ends with a jump. *)
let emit_out_of_line ~label ~site_frame_size f =
  let end_of_body_frame_size = frame_size () in
  if site_frame_size = end_of_body_frame_size || not Config.asm_cfi_supported
  then (
    D.define_label label;
    f ())
  else (
    keep_cfa_of_return_address ();
    D.define_label label;
    D.cfi_def_cfa_offset ~bytes:site_frame_size;
    f ();
    D.cfi_def_cfa_offset ~bytes:end_of_body_frame_size);
  call_precedes := false

(* Record calls to the GC -- we've moved them out of the way *)

type gc_call =
  { gc_lbl : L.t; (* Entry label *)
    gc_return_lbl : L.t; (* Where to branch after GC *)
    (* The frame descriptor is recorded (and its return-address label defined)
       when the out-of-line GC stub is emitted, rather than at the allocation
       site, so that frame descriptors are emitted in increasing return-address
       order. *)
    gc_frame_lbl : Label.t; (* Linear label of the frame descriptor *)
    gc_frame_size : int;
    gc_live_offset : int list;
    gc_frame_dbg : frame_debuginfo; (* debuginfo for the frame descriptor *)
    gc_dbg : Debuginfo.t; (* Location of the original instruction *)
    gc_save_simd : Regs.Save_simd_regs.t
        (* What SIMD regs, if any, we need to save *)
  }

let call_gc_sites = ref ([] : gc_call list)

let call_gc_local_sym ~simd : Cmm.symbol =
  Cmm.local_symbol ~ty:Cmm.typ_code_pointer
    (Format.sprintf "caml_call_gc%s_" (Regs.Save_simd_regs.symbol_suffix simd))

let emit_call_gc gc =
  emit_out_of_line ~label:gc.gc_lbl ~site_frame_size:gc.gc_frame_size (fun () ->
      emit_debug_info gc.gc_dbg;
      emit_call (call_gc_local_sym ~simd:gc.gc_save_simd);
      (* Record the frame descriptor here, where its return-address label is
         about to be defined, so that frame descriptors are recorded (and hence
         emitted) in increasing return-address order. *)
      record_frame_descr ~label:gc.gc_frame_lbl ~frame_size:gc.gc_frame_size
        ~live_offset:gc.gc_live_offset gc.gc_frame_dbg;
      D.define_label (label_to_asm_label ~section:Text gc.gc_frame_lbl);
      I.jmp (emit_asm_label_arg gc.gc_return_lbl))

(* Record calls to local stack reallocation *)

type local_realloc_call =
  { lr_lbl : L.t;
    lr_return_lbl : L.t;
    lr_frame_size : int;
    lr_dbg : Debuginfo.t;
    lr_save_simd : Regs.Save_simd_regs.t
  }

let local_realloc_sites = ref ([] : local_realloc_call list)

let emit_local_realloc lr =
  emit_out_of_line ~label:lr.lr_lbl ~site_frame_size:lr.lr_frame_size (fun () ->
      emit_debug_info lr.lr_dbg;
      emit_call (global_gc_sym "caml_call_local_realloc" ~simd:lr.lr_save_simd);
      I.jmp (emit_asm_label_arg lr.lr_return_lbl))

(* Record calls to caml_ml_array_bound_error and caml_ml_array_align_error. In
   -g mode we maintain one call per bound check site. Without -g, we can share a
   single call. *)

type safety_check =
  | Bound_check
  | Align_check

type safety_check_failure =
  { sc_lbl : L.t; (* Entry label *)
    sc_frame : L.t; (* Label of frame descriptor *)
    sc_dbg : Debuginfo.t (* As for [gc_call]. *)
  }

type safety_check_sites =
  { mutable sc_sites : safety_check_failure list;
    mutable sc_call : L.t option
  }

let bound_checks = { sc_sites = []; sc_call = None }

let align_checks = { sc_sites = []; sc_call = None }

let emit_call_safety_error kind sc =
  D.define_label sc.sc_lbl;
  emit_debug_info sc.sc_dbg;
  (match kind with
  | Bound_check ->
    emit_call
      (Cmm.global_symbol ~ty:Cmm.typ_code_pointer "caml_ml_array_bound_error")
  | Align_check ->
    emit_call
      (Cmm.global_symbol ~ty:Cmm.typ_code_pointer "caml_ml_array_align_error"));
  D.define_label sc.sc_frame

let clear_safety_checks () =
  bound_checks.sc_sites <- [];
  bound_checks.sc_call <- None;
  align_checks.sc_sites <- [];
  align_checks.sc_call <- None

let emit_call_safety_errors () =
  List.iter (emit_call_safety_error Bound_check) bound_checks.sc_sites;
  (match bound_checks.sc_call with
  | None -> ()
  | Some sc_call ->
    D.define_label sc_call;
    emit_call
      (Cmm.global_symbol ~ty:Cmm.typ_code_pointer "caml_ml_array_bound_error"));
  List.iter (emit_call_safety_error Align_check) align_checks.sc_sites;
  match align_checks.sc_call with
  | None -> ()
  | Some sc_call ->
    D.define_label sc_call;
    emit_call
      (Cmm.global_symbol ~ty:Cmm.typ_code_pointer "caml_ml_array_align_error")

(* Stack reallocation *)
type stack_realloc =
  { sc_label : L.t; (* Label of the reallocation code. *)
    sc_return : L.t; (* Label to return to after reallocation. *)
    sc_size_in_bytes : int; (* Size for reallocation. *)
    sc_save_simd : Regs.Save_simd_regs.t;
        (* What SIMD regs, if any, we need to save. *)
    sc_cfa_offset : int; (* Offset of the CFA from rsp at the stack check. *)
    sc_rbp_saved : bool
        (* Whether the frame-pointer prologue has saved rbp at the stack
           check. *)
  }

let stack_realloc = ref ([] : stack_realloc list)

let clear_stack_realloc () = stack_realloc := []

let emit_stack_realloc () =
  (* With frame pointers, the rule that the prologue gives for rbp is in force
     after the body. *)
  let rbp_saved = ref fp in
  List.iter
    (fun { sc_label;
           sc_return;
           sc_size_in_bytes;
           sc_save_simd;
           sc_cfa_offset;
           sc_rbp_saved
         } ->
      keep_cfa_of_return_address ();
      D.define_label sc_label;
      (* This code is reached from its stack check only, which may come before
         the prologue, and not from the code laid out before it. *)
      D.cfi_def_cfa_offset ~bytes:sc_cfa_offset;
      if not (Bool.equal sc_rbp_saved !rbp_saved)
      then (
        if sc_rbp_saved
        then cfi_rbp_saved ()
        else D.cfi_restore ~reg:(Regs.dwarf_reg_number Int (P RBP));
        rbp_saved := sc_rbp_saved);
      (* Pass the desired frame size on the stack, since all of the
         argument-passing registers may be in use. Also serves to align the
         stack properly before the call *)
      I.push (int (Config.stack_threshold + (sc_size_in_bytes / 8)));
      D.cfi_adjust_cfa_offset ~bytes:8;
      (* measured in words *)
      emit_call (global_gc_sym "caml_call_realloc_stack" ~simd:sc_save_simd);
      I.add (int 8) rsp;
      D.cfi_adjust_cfa_offset ~bytes:(-8);
      I.jmp (emit_asm_label_arg sc_return))
    !stack_realloc

(* [cfa_offset] is the offset of the CFA from rsp at the check, and [rbp_saved]
   tells whether the frame-pointer prologue has saved rbp there. *)
let emit_stack_check ~size_in_bytes ~save_registers ~save_simd ~cfa_offset
    ~rbp_saved =
  let overflow = L.create Text and ret = L.create Text in
  let threshold_offset =
    (Domainstate.stack_ctx_words * 8) + Stack_check.stack_threshold_size
  in
  if save_registers then push r10;
  I.lea (mem64 NONE (-(size_in_bytes + threshold_offset)) (Scalar RSP)) r10;
  I.cmp (domain_field Domainstate.Domain_current_stack) r10;
  if save_registers then pop r10;
  I.jb (emit_asm_label_arg overflow);
  D.define_label ret;
  stack_realloc
    := { sc_label = overflow;
         sc_return = ret;
         sc_size_in_bytes = size_in_bytes;
         sc_save_simd = save_simd;
         sc_cfa_offset = cfa_offset;
         sc_rbp_saved = rbp_saved
       }
       :: !stack_realloc

(* Probe the prospective stack frame at [Domainstate.stack_guard_stride]-byte
   strides, descending, so that a frame big enough to step over the stack's
   guard page faults in it instead; the SEGV handler raises [Stack_overflow].
   Used instead of [emit_stack_check] when stack checks are disabled. The probes
   touch but do not change memory. Since a shrink-wrapped prologue may already
   have moved %rsp by up to a page, we start probing at offset zero. We unroll
   up to four strides; beyond that we generate a loop. *)
let emit_stack_probes ~size_in_bytes ~save_registers =
  let stride = Domainstate.stack_guard_stride in
  assert (stride > 0 && size_in_bytes >= stride);
  let full_strides = size_in_bytes / stride in
  let probe ofs = I.or_ (int 0) (mem64 QWORD (-ofs) (Scalar RSP)) in
  let max_unrolled_strides = 4 in
  if full_strides <= max_unrolled_strides
  then (
    probe 0;
    for i = 1 to full_strides do
      probe (i * stride)
    done)
  else (
    (* [r10] may be live here unless this is the function's first instruction
       (cf. [Proc.destroyed_at_basic]); the push doubles as the anchoring probe,
       and [bias] keeps the probed addresses the same either way. *)
    if save_registers then push r10 else probe 0;
    let bias = if save_registers then 8 else 0 in
    let lbl = L.create Text in
    I.mov (int (-(stride - bias))) r10;
    D.define_label lbl;
    I.or_ (int 0) (mem64 QWORD ~base:RSP 0 (Scalar R10));
    I.sub (int stride) r10;
    I.cmp (int (-(full_strides * stride) + bias)) r10;
    I.j GE (emit_asm_label_arg lbl);
    if save_registers then pop r10);
  if size_in_bytes mod stride <> 0 then probe size_in_bytes

(* Record jump tables *)
type jump_table =
  { table_lbl : L.t;
    elems : Linear.label array
  }

let jump_tables = ref ([] : jump_table list)

let emit_jump_table t =
  D.define_label t.table_lbl;
  for i = 0 to Array.length t.elems - 1 do
    let upper = label_to_asm_label ~section:Text t.elems.(i) in
    D.between_labels_32_bit ~upper ~lower:t.table_lbl ()
  done

let emit_jump_tables () =
  I.ud2 ();
  (* data in text below *)
  D.align ~fill:Nop ~bytes:4;
  List.iter emit_jump_table !jump_tables;
  jump_tables := []

(* Names for instructions *)

let sse_or_avx sse vex src dst =
  if Arch.Extension.enabled AVX
  then I.simd vex [| src; dst |]
  else I.simd sse [| src; dst |]

let sse_or_avx3 sse vex src1 src2 dst =
  if Arch.Extension.enabled AVX
  then I.simd vex [| src2; src1; dst |]
  else (
    assert (equal_arg src1 dst);
    I.simd sse [| src2; dst |])

let sse_or_avx_dst sse vex src dst =
  if Arch.Extension.enabled AVX
  then I.simd vex [| src; dst; dst |]
  else I.simd sse [| src; dst |]

let cmp_sse_or_avx sse vex cond src1 src2 dst =
  if Arch.Extension.enabled AVX
  then I.simd vex [| imm_of_float_condition cond; src1; src2; dst |]
  else I.simd sse [| imm_of_float_condition cond; src1; src2 |]

let instr_for_intop = function
  | Iadd -> I.add
  | Isub -> I.sub
  | Imul -> fun arg1 arg2 -> I.imul arg1 (Some arg2)
  | Iand -> I.and_
  | Ior -> I.or_
  | Ixor -> I.xor
  | Ilsl -> I.sal
  | Ilsr -> I.shr
  | Iasr -> I.sar
  | Idiv _ | Imod _ | Ipopcnt | Imulh _ | Inot | Iclz | Ictz | Icomp _ ->
    assert false

let instr_for_floatop (width : Cmm.float_width) op =
  let open Simd_instrs in
  match width, op with
  | Float64, Iaddf -> sse_or_avx3 addsd vaddsd_X_X_Xm64
  | Float64, Isubf -> sse_or_avx3 subsd vsubsd_X_X_Xm64
  | Float64, Imulf -> sse_or_avx3 mulsd vmulsd_X_X_Xm64
  | Float64, Idivf -> sse_or_avx3 divsd vdivsd_X_X_Xm64
  | Float32, Iaddf -> sse_or_avx3 addss vaddss_X_X_Xm32
  | Float32, Isubf -> sse_or_avx3 subss vsubss_X_X_Xm32
  | Float32, Imulf -> sse_or_avx3 mulss vmulss_X_X_Xm32
  | Float32, Idivf -> sse_or_avx3 divss vdivss_X_X_Xm32
  | (Float32 | Float64), (Inegf | Iabsf | Icompf _) -> assert false

let instr_for_floatarithmem (width : Cmm.float_width) op =
  let open Simd_instrs in
  match width, op with
  | Float64, Ifloatadd -> sse_or_avx3 addsd vaddsd_X_X_Xm64
  | Float64, Ifloatsub -> sse_or_avx3 subsd vsubsd_X_X_Xm64
  | Float64, Ifloatmul -> sse_or_avx3 mulsd vmulsd_X_X_Xm64
  | Float64, Ifloatdiv -> sse_or_avx3 divsd vdivsd_X_X_Xm64
  | Float32, Ifloatadd -> sse_or_avx3 addss vaddss_X_X_Xm32
  | Float32, Ifloatsub -> sse_or_avx3 subss vsubss_X_X_Xm32
  | Float32, Ifloatmul -> sse_or_avx3 mulss vmulss_X_X_Xm32
  | Float32, Ifloatdiv -> sse_or_avx3 divss vdivss_X_X_Xm32

let cond : Operation.integer_comparison -> X86_ast.condition = function
  | Ceq -> E
  | Cne -> NE
  | Cle -> LE
  | Cgt -> G
  | Clt -> L
  | Cge -> GE
  | Cult -> B (* unsigned less than *)
  | Cule -> BE (* unsigned less or equal *)
  | Cugt -> A (* unsigned greater than *)
  | Cuge -> AE (* unsigned greater or equal *)

(* Output an = 0 or <> 0 test. *)

let output_test_zero arg =
  match arg.loc with
  | Reg.Reg _ -> I.test (reg arg) (reg arg)
  | Stack _ -> I.cmp (int 0) (reg arg)
  | Unknown ->
    Misc.fatal_errorf "Emit.output_test_zero: arg location unknown: %a"
      Printreg.reg arg

(* Output a floating-point compare and branch *)

let emit_float_test (width : Cmm.float_width) (cmp : Cmm.float_comparison) i
    ~(taken : X86_ast.condition -> unit) =
  (*= Effect of comisd on flags and conditional branches:
                     ZF PF CF  cond. branches taken
        unordered     1  1  1  je, jb, jbe, jp
        >             0  0  0  jne, jae, ja
        <             0  0  1  jne, jbe, jb
        =             1  0  0  je, jae, jbe.
     If FP traps are on (they are off by default),
     comisd traps on QNaN and SNaN but ucomisd traps on SNaN only.
  *)
  let open Simd_instrs in
  let ucomi, comi =
    match width with
    | Float64 ->
      sse_or_avx ucomisd vucomisd_X_Xm64, sse_or_avx comisd vcomisd_X_Xm64
    | Float32 ->
      sse_or_avx ucomiss vucomiss_X_Xm32, sse_or_avx comiss vcomiss_X_Xm32
  in
  match cmp with
  | CFeq when equal_arg (arg i 1) (arg i 0) ->
    ucomi (arg i 1) (arg i 0);
    taken NP
  | CFeq ->
    let next = L.create Text in
    ucomi (arg i 1) (arg i 0);
    I.jp (emit_asm_label_arg next);
    (* skip if unordered *)
    taken E;
    (* branch taken if x=y *)
    D.define_label next
  | CFneq when equal_arg (arg i 1) (arg i 0) ->
    ucomi (arg i 1) (arg i 0);
    taken P
  | CFneq ->
    ucomi (arg i 1) (arg i 0);
    taken P;
    (* branch taken if unordered *)
    taken NE (* branch taken if x<y or x>y *)
  | CFlt ->
    comi (arg i 0) (arg i 1);
    taken A (* branch taken if y>x i.e. x<y *)
  | CFnlt ->
    comi (arg i 0) (arg i 1);
    taken BE (* taken if unordered or y<=x i.e. !(x<y) *)
  | CFle ->
    comi (arg i 0) (arg i 1);
    (* swap compare *)
    taken AE (* branch taken if y>=x i.e. x<=y *)
  | CFnle ->
    comi (arg i 0) (arg i 1);
    (* swap compare *)
    taken B (* taken if unordered or y<x i.e. !(x<=y) *)
  | CFgt ->
    comi (arg i 1) (arg i 0);
    taken A (* branch taken if x>y *)
  | CFngt ->
    comi (arg i 1) (arg i 0);
    taken BE (* taken if unordered or x<=y i.e. !(x>y) *)
  | CFge ->
    comi (arg i 1) (arg i 0);
    (* swap compare *)
    taken AE (* branch taken if x>=y *)
  | CFnge ->
    comi (arg i 1) (arg i 0);
    (* swap compare *)
    taken B (* taken if unordered or x<y i.e. !(x>=y) *)

let emit_test i ~(taken : X86_ast.condition -> unit) = function
  | Itruetest ->
    output_test_zero i.arg.(0);
    taken NE
  | Ifalsetest ->
    output_test_zero i.arg.(0);
    taken E
  | Iinttest cmp ->
    I.cmp (arg i 1) (arg i 0);
    taken (cond cmp)
  | Iinttest_imm (((Ceq | Cne) as cmp), 0) ->
    output_test_zero i.arg.(0);
    taken (cond cmp)
  | Iinttest_imm
      ( ((Ceq | Cne | Clt | Cgt | Cle | Cge | Cult | Cugt | Cule | Cuge) as cmp),
        n ) ->
    I.cmp (int n) (arg i 0);
    taken (cond cmp)
  | Ifloattest (width, cmp) -> emit_float_test width cmp i ~taken
  | Ioddtest ->
    I.test (int 1) (arg8 i 0);
    taken NE
  | Ieventest ->
    I.test (int 1) (arg8 i 0);
    taken E

(* The guards of the coverage probes of the unit *)

(* CR mshinwell: remove this global state. [begin_assembly] should return the
   state of the emission of the unit, for [fundecl] and [end_assembly] to take
   as an argument, which requires passing it through [Asmgen]. *)
let sancov = ref (Emit_sancov.create ())

(* Floating-point constants *)

let float_constants = ref ([] : (int64 * L.t) list)

let add_float_constant cst =
  try List.assoc cst !float_constants
  with Not_found ->
    let lbl = L.create Eight_byte_literals in
    float_constants := (cst, lbl) :: !float_constants;
    lbl

let emit_float_constant f lbl =
  D.define_label lbl;
  D.float64_from_bits f

(* Vector constants *)

let vec128_constants = ref ([] : (Cmm.vec128_bits * L.t) list)

let vec256_constants = ref ([] : (Cmm.vec256_bits * L.t) list)

let vec512_constants = ref ([] : (Cmm.vec512_bits * L.t) list)

let add_vec128_constant bits =
  try List.assoc bits !vec128_constants
  with Not_found ->
    let lbl = L.create Sixteen_byte_literals in
    vec128_constants := (bits, lbl) :: !vec128_constants;
    lbl

let add_vec256_constant bits =
  try List.assoc bits !vec256_constants
  with Not_found ->
    let lbl = L.create Thirtytwo_byte_literals in
    vec256_constants := (bits, lbl) :: !vec256_constants;
    lbl

let add_vec512_constant bits =
  try List.assoc bits !vec512_constants
  with Not_found ->
    let lbl = L.create Sixtyfour_byte_literals in
    vec512_constants := (bits, lbl) :: !vec512_constants;
    lbl

let emit_vec128_constant ({ word0; word1 } : Cmm.vec128_bits) lbl =
  (* SIMD vectors respect little-endian byte order *)
  D.define_label lbl;
  D.float64_from_bits word0;
  D.float64_from_bits word1

let emit_vec256_constant ({ word0; word1; word2; word3 } : Cmm.vec256_bits) lbl
    =
  (* SIMD vectors respect little-endian byte order *)
  D.define_label lbl;
  D.float64_from_bits word0;
  D.float64_from_bits word1;
  D.float64_from_bits word2;
  D.float64_from_bits word3

let emit_vec512_constant
    ({ word0; word1; word2; word3; word4; word5; word6; word7 } :
      Cmm.vec512_bits) lbl =
  (* SIMD vectors respect little-endian byte order *)
  D.define_label lbl;
  D.float64_from_bits word0;
  D.float64_from_bits word1;
  D.float64_from_bits word2;
  D.float64_from_bits word3;
  D.float64_from_bits word4;
  D.float64_from_bits word5;
  D.float64_from_bits word6;
  D.float64_from_bits word7

let global_maybe_protected (sym : S.t) =
  D.global sym;
  if !Oxcaml_flags.symbol_visibility_protected
  then
    (* CR sspies: This match should probably moved into asm directives. Check
       what Arm does. *)
    match system with
    | S_macosx | S_win32 | S_win64 | S_mingw64 | S_cygwin | S_mingw | S_unknown
      ->
      ()
    | S_gnu | S_solaris | S_linux_elf | S_bsd_elf | S_beos | S_linux | S_freebsd
    | S_netbsd | S_openbsd ->
      (* Global symbols can be marked as being protected. Unlike in C we don't
         want them to be preempted as we're doing a lot of cross module
         inlining. *)
      D.protected sym

(* CR sspies: The naming of these functions is confusing. *)
let emit_global_label_for_symbol ~section lbl =
  add_def_symbol lbl;
  let lbl = S.create_global lbl in
  global_maybe_protected lbl;
  D.define_symbol_label ~section lbl

let emit_global_label ~section s =
  let lbl = Cmm_helpers.make_symbol s in
  emit_global_label_for_symbol ~section lbl

let movd src dst =
  let open Simd_instrs in
  match Arch.Extension.enabled AVX, is_regf src with
  | false, false -> I.simd movd_X_r32m32 [| src; dst |]
  | false, true -> I.simd movd_r32m32_X [| src; dst |]
  | true, false -> I.simd vmovd_X_r32m32 [| src; dst |]
  | true, true -> I.simd vmovd_r32m32_X [| src; dst |]

let movq src dst =
  let open Simd_instrs in
  match Arch.Extension.enabled AVX, is_regf src with
  | false, false -> I.simd movq_X_r64m64 [| src; dst |]
  | false, true -> I.simd movq_r64m64_X [| src; dst |]
  | true, false ->
    (* Prefer the shorter XMM/m64 form when the source is memory: it allows the
       2-byte VEX prefix (VEX.W=0, F3.0F.7E) instead of forcing the 3-byte form
       (VEX.W=1, 66.0F.6E). *)
    if is_mem src
    then I.simd vmovq_X_Xm64 [| src; dst |]
    else I.simd vmovq_X_r64m64 [| src; dst |]
  | true, true ->
    (* Symmetric shortening for stores to memory. *)
    if is_mem dst
    then I.simd vmovq_Xm64_X [| src; dst |]
    else I.simd vmovq_r64m64_X [| src; dst |]

let kmov src dst =
  let open Simd_instrs in
  match is_regmask src, is_regmask dst with
  | true, true -> I.simd kmovq_K_Km64 [| src; dst |]
  | false, true ->
    if is_mem src
    then I.simd kmovq_K_Km64 [| src; dst |]
    else I.simd kmovq_K_r64 [| src; dst |]
  | true, false ->
    if is_mem dst
    then I.simd kmovq_m64_K [| src; dst |]
    else I.simd kmovq_r64_K [| src; dst |]
  | false, false -> Misc.fatal_error "Illegal kmov operands"

let movss src dst =
  let open Simd_instrs in
  match Arch.Extension.enabled AVX, is_mem src, is_mem dst with
  | _, true, true -> assert false
  | false, false, _ -> I.simd movss_Xm32_X [| src; dst |]
  | false, true, _ -> I.simd movss_X_m32 [| src; dst |]
  | true, false, false -> I.simd vmovss_X_X_X [| src; dst; dst |]
  | true, false, true -> I.simd vmovss_m32_X [| src; dst |]
  | true, true, false -> I.simd vmovss_X_m32 [| src; dst |]

let movsd src dst =
  let open Simd_instrs in
  match Arch.Extension.enabled AVX, is_mem src, is_mem dst with
  | _, true, true -> assert false
  | false, false, _ -> I.simd movsd_Xm64_X [| src; dst |]
  | false, true, _ -> I.simd movsd_X_m64 [| src; dst |]
  | true, false, false -> I.simd vmovsd_X_X_X [| src; dst; dst |]
  | true, false, true -> I.simd vmovsd_m64_X [| src; dst |]
  | true, true, false -> I.simd vmovsd_X_m64 [| src; dst |]

(* For an XMM-to-XMM register move, prefer the "load" form (reg operand is the
   destination) when only the destination is a high vector register
   (XMM8-XMM15). The load form encodes the high register in the VEX-compatible
   REX.R bit, allowing a 2-byte VEX prefix; the store form would need REX.B and
   force a 3-byte VEX. Both forms are semantically identical for reg-reg
   moves. *)
let regf_index = function X86_ast.XMM n | X86_ast.YMM n | X86_ast.ZMM n -> n

let prefer_load_form (src : X86_ast.arg) (dst : X86_ast.arg) =
  match src, dst with
  | Regf s, Regf d ->
    (* otherwise store form is already 2-byte *)
    regf_index d > 7
    (* otherwise EVEX is needed regardless *)
    && regf_index d <= 15
    (* otherwise load form needs 3-byte VEX *)
    && regf_index s <= 7
  | ( ( Imm _ | Sym _ | Reg8L _ | Reg8H _ | Reg16 _ | Reg32 _ | Reg64 _ | Regf _
      | Regmask _ | Mem _ | Mem64_RIP _ ),
      _ ) ->
    false

let movpd ~unaligned src dst =
  let open Simd_instrs in
  match Arch.Extension.enabled AVX, is_mem src, unaligned with
  | false, true, false -> I.simd movapd_X_Xm128 [| src; dst |]
  | false, true, true -> I.simd movupd_X_Xm128 [| src; dst |]
  | false, false, false -> I.simd movapd_Xm128_X [| src; dst |]
  | false, false, true -> I.simd movupd_Xm128_X [| src; dst |]
  | true, false, false ->
    if prefer_load_form src dst
    then I.simd vmovapd_X_Xm128 [| src; dst |]
    else I.simd vmovapd_Xm128_X [| src; dst |]
  | true, false, true ->
    if prefer_load_form src dst
    then I.simd vmovupd_X_Xm128 [| src; dst |]
    else I.simd vmovupd_Xm128_X [| src; dst |]
  | true, true, false -> I.simd vmovapd_X_Xm128 [| src; dst |]
  | true, true, true -> I.simd vmovupd_X_Xm128 [| src; dst |]

let move (src : Reg.t) (dst : Reg.t) =
  let open Simd_instrs in
  let distinct = not (Reg.same_loc src dst) in
  match src.typ, src.loc, dst.typ, dst.loc with
  | _, Stack _, _, Stack _ ->
    Misc.fatal_errorf "Illegal move between registers (%a to %a)\n" Printreg.reg
      src Printreg.reg dst
  | Float, Reg _, Float, Reg _
  | Float32, Reg _, Float32, Reg _
  | (Vec128 | Valx2), (Reg _ | Stack _), (Vec128 | Valx2), (Reg _ | Stack _) ->
    (* Vec128 stack slots are aligned, domainstate slots are not. *)
    let unaligned = Reg.is_domainstate src || Reg.is_domainstate dst in
    if distinct then movpd ~unaligned (reg src) (reg dst)
  | Vec256, Reg _, Vec256, Reg _ ->
    (* CR-soon mslater: align vec256/512 stack slots *)
    if distinct
    then
      if prefer_load_form (reg src) (reg dst)
      then I.simd vmovupd_Y_Ym256 [| reg src; reg dst |]
      else I.simd vmovupd_Ym256_Y [| reg src; reg dst |]
  | Vec256, Reg _, Vec256, Stack _ ->
    (* CR-soon mslater: align vec256/512 stack slots *)
    if distinct then I.simd vmovupd_Ym256_Y [| reg src; reg dst |]
  | Vec256, Stack _, Vec256, Reg _ ->
    (* CR-soon mslater: align vec256/512 stack slots *)
    if distinct then I.simd vmovupd_Y_Ym256 [| reg src; reg dst |]
  | Vec512, Reg _, Vec512, Reg _ ->
    (* CR-soon mslater: align vec256/512 stack slots *)
    if distinct
    then
      if prefer_load_form (reg src) (reg dst)
      then I.simd vmovupd_Z_Zm512 [| reg src; reg dst |]
      else I.simd vmovupd_Zm512_Z [| reg src; reg dst |]
  | Vec512, Reg _, Vec512, Stack _ ->
    (* CR-soon mslater: align vec256/512 stack slots *)
    if distinct then I.simd vmovupd_Zm512_Z [| reg src; reg dst |]
  | Vec512, Stack _, Vec512, Reg _ ->
    (* CR-soon mslater: align vec256/512 stack slots *)
    if distinct then I.simd vmovupd_Z_Zm512 [| reg src; reg dst |]
  | Mask, Reg _, Mask, Reg _ | Mask, Stack _, Mask, Reg _ ->
    if distinct then I.simd kmovq_K_Km64 [| reg src; reg dst |]
  | Mask, Reg _, Mask, Stack _ ->
    if distinct then I.simd kmovq_m64_K [| reg src; reg dst |]
  | Float, (Reg _ | Stack _), Float, (Reg _ | Stack _) ->
    if distinct then movsd (reg src) (reg dst)
  | Float32, (Reg _ | Stack _), Float32, (Reg _ | Stack _) ->
    if distinct then movss (reg src) (reg dst)
  | ( (Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer),
      (Reg _ | Stack _),
      (Int | Val | Addr | Static_block | Code_pointer | Out_of_heap_data_pointer),
      (Reg _ | Stack _) ) ->
    if distinct then I.mov (reg src) (reg dst)
  | _, Unknown, _, (Reg _ | Stack _ | Unknown)
  | _, (Reg _ | Stack _), _, Unknown ->
    Misc.fatal_errorf
      "Illegal move with an unknown register location (%a to %a)\n" Printreg.reg
      src Printreg.reg dst
  | ( ( Float | Float32 | Vec128 | Vec256 | Vec512 | Mask | Int | Val | Addr
      | Static_block | Code_pointer | Out_of_heap_data_pointer | Valx2 ),
      (Reg _ | Stack _),
      _,
      _ ) ->
    Misc.fatal_errorf
      "Illegal move between registers of differing types (%a to %a)\n"
      Printreg.reg src Printreg.reg dst

(* A stack slot that takes one word, as an integer. *)
let stack_slot_as_int (r : Reg.t) : X86_ast.arg =
  match reg r with
  | Mem addr -> Mem { addr with typ = QWORD }
  | Imm _ | Sym _ | Reg8L _ | Reg8H _ | Reg16 _ | Reg32 _ | Reg64 _ | Regf _
  | Regmask _ | Mem64_RIP _ ->
    Misc.fatal_errorf "Not a stack slot: %a" Printreg.reg r

let stack_to_stack_move (src : Reg.t) (dst : Reg.t) =
  assert (Cmm.equal_machtype_component src.typ dst.typ);
  if not (Reg.equal_location src.loc dst.loc)
  then
    match src.typ with
    | Int | Static_block | Code_pointer | Out_of_heap_data_pointer | Val | Float
    | Float32 | Mask ->
      (* The slot takes one word, which is copied through r15 whatever its type.
         Not calling move because r15 is not in int_reg_name. *)
      I.mov (stack_slot_as_int src) r15;
      I.mov r15 (stack_slot_as_int dst)
    | Addr | Vec128 | Vec256 | Vec512 | Valx2 ->
      Misc.fatal_errorf
        "Unexpected register type for stack to stack move: from %a to %a\n"
        Printreg.reg src Printreg.reg dst

(* A move between a register and a slot of a probe handler wrapper. These slots
   are packed, which does not align those of 128-bit vectors. *)
let move_wrapper_slot (src : Reg.t) (dst : Reg.t) =
  match src.typ, dst.typ with
  | (Vec128 | Valx2), (Vec128 | Valx2) ->
    movpd ~unaligned:true (reg src) (reg dst)
  | ( ( Vec128 | Valx2 | Int | Static_block | Code_pointer
      | Out_of_heap_data_pointer | Val | Addr | Float | Float32 | Vec256
      | Vec512 | Mask ),
      _ ) ->
    move src dst

let move_allowing_stack_to_stack src dst =
  match Reg.is_stack src, Reg.is_stack dst with
  | true, true -> stack_to_stack_move src dst
  | _ -> move_wrapper_slot src dst

(* Entry point for tail recursive calls *)
let tailrec_entry_point = ref None

(* Emit tracing probes *)

let probe_handler_wrapper_name probe_label =
  let w = Printf.sprintf "probe_wrapper_%s" (Label.to_string probe_label) in
  Cmm_helpers.make_symbol w |> S.create_global

let emit_call_probe_handler_wrapper i ~enabled_at_init ~probe_label =
  assert !frame_required;
  let wrap_label = probe_handler_wrapper_name probe_label in
  (* We emit a cmp instruction that is effectively a nop: it only sets flags
     that are not read anywhere. To enable the probe, cmp is replaced with call
     by changing the first byte of the encoding from 3d to e8. The operand of
     the call is a displacement relative to the next instruction. Hence, the
     immediate operand of cmp is set up to have that value. *)
  if enabled_at_init
  then I.call (sym (S.encode wrap_label))
  else if !Clflags.pic_code
  then (
    (* Manually emit encoding of cmp and an explicit relocation on it as needed
       for a call instruction, to ensure a correct result, instead of relying on
       an assembler that might choose a different encoding which produces an
       incorrect relocation and changes the meaning of the program. *)
    (* Emit the required encoding of "cmp $0, %eax" directly using .byte *)
    D.int8 (Numbers.Int8.of_int_exn 0x3d);
    D.int8 (Numbers.Int8.of_int_exn 0);
    D.int8 (Numbers.Int8.of_int_exn 0);
    D.int8 (Numbers.Int8.of_int_exn 0);
    D.int8 (Numbers.Int8.of_int_exn 0);
    (* Emit the relocation for the call target *)
    (* [rel_size] is the number of bytes taken by the operand of cmp/call that
       needs to be relocated. It is used to form reloc's offset.
       [rel_offset_from_next] is the distance from the start of the relocated
       bytes to the start to the next instruction after the call. It used to
       form reloc's expr for call's operand (see above). [rel_size] is equal to
       [rel_offset_from_next] because the relocated operand is the last one and
       arch is little endian. *)
    let rel_size = 4L in
    let rel_offset_from_next = 4L in
    D.reloc_x86_64_plt32 ~offset_from_this:rel_size ~target_symbol:wrap_label
      ~addend:rel_offset_from_next)
  else
    (* Emit absolute value, no relocation. The immediate operand of cmp is the
       offset of the wrapper from the current instruction's address "." minus
       the length of the current instruction, which is 5, and the wrapper is
       emitted at the end of the compilation unit. *)
    I.cmp (sym (Printf.sprintf "%s - . - 5" (S.encode wrap_label))) eax;
  (* Live registers are saved by the probe wrapper, so they are not recorded as
     gc roots at the probe site. *)
  let stack_live = Reg.Set.filter Reg.is_stack i.live in
  record_frame stack_live (Dbg_other i.dbg)

(* Emit trap handler notes *)

type traps =
  { mutable push_traps : L.t list;
    mutable pop_traps : L.t list;
    mutable enter_traps : L.Set.t
  }

let traps = { push_traps = []; pop_traps = []; enter_traps = L.Set.empty }

let reset_traps () =
  traps.push_traps <- [];
  traps.pop_traps <- [];
  traps.enter_traps <- L.Set.empty

let emit_pop_trap_label () =
  let lbl = L.create Text in
  D.define_label lbl;
  traps.pop_traps <- lbl :: traps.pop_traps

let emit_push_trap_label handler =
  let lbl = L.create Text in
  D.define_label lbl;
  traps.push_traps <- lbl :: traps.push_traps;
  traps.enter_traps <- L.Set.add handler traps.enter_traps

(* Emit Code *)

module Address_sanitizer : sig
  type memory_access =
    | Load
    | Store_initialize
    | Store_modify

  (** Implements
      [https://github.com/google/sanitizers/wiki/AddressSanitizerAlgorithm#mapping].
  *)
  val emit_sanitize :
    ?dependencies:X86_ast.arg array ->
    instr:instruction ->
    address:X86_ast.arg ->
    Cmm.memory_chunk ->
    memory_access ->
    unit
end = struct
  type memory_access =
    | Load
    | Store_initialize
    | Store_modify

  module Memory_chunk_size : sig
    type t

    val of_memory_chunk : Cmm.memory_chunk -> t

    val to_bytes : t -> int

    val to_bytes_log2 : t -> int

    val is_small : t -> bool
  end = struct
    type t =
      | I8
      | I16
      | I32
      | I64
      | I128
      | I256
      | I512

    let of_memory_chunk : Cmm.memory_chunk -> t = function
      | Byte_unsigned | Byte_signed -> I8
      | Sixteen_unsigned | Sixteen_signed -> I16
      | Thirtytwo_unsigned | Thirtytwo_signed | Single _ -> I32
      | Word_int | Word_static_block | Word_code_pointer
      | Word_out_of_heap_data_pointer | Word_mask | Word_val | Double ->
        I64
      | Onetwentyeight_unaligned | Onetwentyeight_aligned -> I128
      | Twofiftysix_unaligned | Twofiftysix_aligned -> I256
      | Fivetwelve_unaligned | Fivetwelve_aligned -> I512

    external to_bytes_log2 : t -> int = "%identity"

    let to_bytes t = 1 lsl to_bytes_log2 t

    let is_small = function
      | I8 | I16 | I32 -> true
      | I64 | I128 | I256 | I512 -> false
  end

  let mov_address ~offset src dest =
    match (src : X86_ast.arg), offset with
    | Mem { idx = Vector _; _ }, _ ->
      Misc.fatal_error "Cannot load vectorized address."
    | ( Mem
          { scale = 1;
            base = None;
            sym = None;
            displ = 0;
            idx = Scalar idx;
            arch = _;
            typ = _
          },
        0 ) ->
      I.mov (Reg64 idx) dest
    | Mem ({ idx = Scalar _; _ } as mem), offset ->
      I.lea (Mem { mem with displ = mem.displ + offset }) dest
    | Mem64_RIP (ty, sym, displ), offset ->
      I.lea (Mem64_RIP (ty, sym, displ + offset)) dest
    | ( ( Imm _ | Sym _ | Reg8L _ | Reg8H _ | Reg16 _ | Reg32 _ | Reg64 _
        | Regf _ | Regmask _ ),
        offset ) ->
      I.lea src dest;
      if offset <> 0 then I.add (int offset) dest

  let[@inline always] is_stack_16_byte_aligned () =
    (* Yes, sadly this does result in materially better assembly than
       [(!stack_offset mod 16) = 0]
       https://github.com/oxcaml/oxcaml/issues/2187 *)
    !stack_offset land 15 = 0

  let asan_report_function simd_regs memory_chunk_size memory_access :
      X86_ast.arg =
    let chunk_size = Memory_chunk_size.to_bytes_log2 memory_chunk_size in
    let access =
      match memory_access with
      | Load -> 0
      | Store_initialize | Store_modify -> 1
    in
    let index = (chunk_size lsl 1) + access in
    (* We take extra care to structure our code such that these are statically
       allocated as manifest constants in a flat array. *)
    match (simd_regs : Regs.Save_simd_regs.t) with
    | Save_none | Save_xmm -> (
      (* We combine the Save_none and Save_xmm cases here because the only
         reason we have different asan report functions is due to conditional
         GCC compilation for backend support, and all supported backends have
         SSE2 (which is not the case for avx/avx512) *)
      match index with
      | 0 -> Sym "caml_asan_report_load1_noabort"
      | 1 -> Sym "caml_asan_report_store1_noabort"
      | 2 -> Sym "caml_asan_report_load2_noabort"
      | 3 -> Sym "caml_asan_report_store2_noabort"
      | 4 -> Sym "caml_asan_report_load4_noabort"
      | 5 -> Sym "caml_asan_report_store4_noabort"
      | 6 -> Sym "caml_asan_report_load8_noabort"
      | 7 -> Sym "caml_asan_report_store8_noabort"
      | 8 -> Sym "caml_asan_report_load16_noabort"
      | 9 -> Sym "caml_asan_report_store16_noabort"
      | 10 -> Sym "caml_asan_report_load32_noabort"
      | 11 -> Sym "caml_asan_report_store32_noabort"
      | 12 -> Sym "caml_asan_report_load64_noabort"
      | 13 -> Sym "caml_asan_report_store64_noabort"
      | _ -> assert false)
    | Save_ymm -> (
      match index with
      | 0 -> Sym "caml_asan_report_load1_noabort_avx"
      | 1 -> Sym "caml_asan_report_store1_noabort_avx"
      | 2 -> Sym "caml_asan_report_load2_noabort_avx"
      | 3 -> Sym "caml_asan_report_store2_noabort_avx"
      | 4 -> Sym "caml_asan_report_load4_noabort_avx"
      | 5 -> Sym "caml_asan_report_store4_noabort_avx"
      | 6 -> Sym "caml_asan_report_load8_noabort_avx"
      | 7 -> Sym "caml_asan_report_store8_noabort_avx"
      | 8 -> Sym "caml_asan_report_load16_noabort_avx"
      | 9 -> Sym "caml_asan_report_store16_noabort_avx"
      | 10 -> Sym "caml_asan_report_load32_noabort_avx"
      | 11 -> Sym "caml_asan_report_store32_noabort_avx"
      | 12 -> Sym "caml_asan_report_load64_noabort_avx"
      | 13 -> Sym "caml_asan_report_store64_noabort_avx"
      | _ -> assert false)
    | Save_zmm -> (
      match index with
      | 0 -> Sym "caml_asan_report_load1_noabort_avx512"
      | 1 -> Sym "caml_asan_report_store1_noabort_avx512"
      | 2 -> Sym "caml_asan_report_load2_noabort_avx512"
      | 3 -> Sym "caml_asan_report_store2_noabort_avx512"
      | 4 -> Sym "caml_asan_report_load4_noabort_avx512"
      | 5 -> Sym "caml_asan_report_store4_noabort_avx512"
      | 6 -> Sym "caml_asan_report_load8_noabort_avx512"
      | 7 -> Sym "caml_asan_report_store8_noabort_avx512"
      | 8 -> Sym "caml_asan_report_load16_noabort_avx512"
      | 9 -> Sym "caml_asan_report_store16_noabort_avx512"
      | 10 -> Sym "caml_asan_report_load32_noabort_avx512"
      | 11 -> Sym "caml_asan_report_store32_noabort_avx512"
      | 12 -> Sym "caml_asan_report_load64_noabort_avx512"
      | 13 -> Sym "caml_asan_report_store64_noabort_avx512"
      | _ -> assert false)

  (* CR-soon ksvetlitski: find a way to accomplish this without breaking the
     abstraction barrier of [X86_ast]. *)
  let[@inline always] uses_register register (arg : X86_ast.arg) =
    match arg with
    | Reg8L register' | Reg16 register' | Reg32 register' | Reg64 register' ->
      equal_reg64 register register'
    | Mem { idx = Scalar register'; base = None; scale; _ } ->
      scale <> 0 && equal_reg64 register register'
    | Mem { idx = Scalar register'; base = Some register''; _ } ->
      equal_reg64 register register' || equal_reg64 register register''
    | Mem { idx = Vector _; _ }
    | Regf _ | Regmask _ | Imm _ | Sym _ | Reg8H _
    | Mem64_RIP (_, _, _) ->
      false

  (* The C code snippets in the comments throughout this function refer to the
     implementation given in
     [https://github.com/google/sanitizers/wiki/AddressSanitizerAlgorithm#mapping].
     I'd recommend reading that first for reference before touching this
     function. *)
  let emit_shadow_check ?(dependencies = [||]) ?(offset = 0) ~address ~report
      (memory_chunk : Cmm.memory_chunk) =
    let[@inline always] need_to_save_register register =
      uses_register register address
      || Array.exists (uses_register register) dependencies
    in
    let memory_chunk_size = Memory_chunk_size.of_memory_chunk memory_chunk in
    (* -------- Begin prologue -------- *)
    let need_to_save_rdi = need_to_save_register RDI in
    if need_to_save_rdi then push rdi;
    (* For the remainder of this function [rdi] will hold [address]. It's vital
       that we do this now before we change the contents of any other registers,
       because we don't want to clobber any of [address]'s component registers.

       You could do this at the end of the prologue if you wanted to; the point
       is just that you have to do this before you modify the contents of any
       registers (other than [rsp]). *)
    mov_address ~offset address rdi;
    let need_to_save_r11 = need_to_save_register R11 in
    if need_to_save_r11 then push r11;
    let need_to_save_r10 =
      Memory_chunk_size.is_small memory_chunk_size && need_to_save_register R10
    in
    if need_to_save_r10 then push r10;
    (* -------- End prologue -------- *)
    let asan_check_succeded_label = L.create Text in
    I.mov rdi r11;
    (* These constants come from
       [https://github.com/google/sanitizers/wiki/AddressSanitizerAlgorithm#64-bit]. *)
    I.shr (int 3) r11;
    let shadow_address = mem64 BYTE 0x7FFF8000 (Scalar R11) in
    let () =
      if not (Memory_chunk_size.is_small memory_chunk_size)
      then (
        I.cmp (int 0) shadow_address;
        I.je (emit_asm_label_arg asan_check_succeded_label)
        (* There is no slow-path check for word-sized and larger accesses *))
      else (
        I.movzx shadow_address r11;
        I.test (Reg8L R11) (Reg8L R11);
        I.je (emit_asm_label_arg asan_check_succeded_label);
        (* Begin the [SlowPathCheck]. Place [last_accessed_byte] in [r10]. ```
           last_accessed_byte = (address & 7) + kAccessSize - 1; ``` *)
        I.mov rdi r10;
        I.and_ (int 7) r10;
        let () =
          (* [ + kAccessSize - 1 ] *)
          match Memory_chunk_size.to_bytes memory_chunk_size with
          | 1 -> ()
          | 2 -> I.inc r10
          | 4 -> I.add (int 3) r10
          | _ -> assert false
        in
        (* [ return (last_accessed_byte >= shadow_value) ] *)
        I.cmp (Reg8L R11) (Reg8L R10);
        I.jl (emit_asm_label_arg asan_check_succeded_label))
    in
    (* [ ReportError(address, kAccessSize, kIsWrite); ] *)
    let () =
      let need_to_align_stack = not (is_stack_16_byte_aligned ()) in
      if need_to_align_stack
      then
        (* [push rax] is a single-byte instruction, as opposed to something like
           [push 0] which is a 2-byte instruction. *)
        push rax;
      (* Pass base address to report function. *)
      if offset <> 0 then I.add (int (-offset)) rdi;
      (* The asan report wrappers preserve all registers except for [r11] (which
         is clobbered), in order to minimize the amount of spilling we have to
         do here. [address] is already in [rdi], and this function accepts just
         a single argument. *)
      I.call report;
      if need_to_align_stack then pop rax
    in
    D.define_label asan_check_succeded_label;
    if need_to_save_r10 then pop r10;
    if need_to_save_r11 then pop r11;
    if need_to_save_rdi then pop rdi

  let[@inline always] emit_sanitize ?dependencies ~instr ~address
      (memory_chunk : Cmm.memory_chunk) memory_access =
    (* Checking [Config.with_address_sanitizer] is redundant, but we do it
       because it's a compile-time constant, so it enables the compiler to
       completely optimize-out the AddressSanitizer code when the compiler was
       configured without it. *)
    if Config.with_address_sanitizer && !Arch.is_asan_enabled
    then
      match memory_access with
      (* We can elide the ASAN check for stores made to initialize record fields
         on the grounds that the backing memory for freshly allocated records is
         provided directly by the runtime and guaranteed to be safe to use. *)
      | Store_initialize -> ()
      | Load | Store_modify -> (
        let report =
          (* The instruction still needs its arguments after the report. *)
          asan_report_function
            (must_save_simd_regs (Reg.add_set_array instr.live instr.arg))
            (Memory_chunk_size.of_memory_chunk memory_chunk)
            memory_access
        in
        match memory_chunk with
        | Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
        | Thirtytwo_unsigned | Thirtytwo_signed | Single _ | Word_int
        | Word_static_block | Word_code_pointer | Word_out_of_heap_data_pointer
        | Word_mask | Word_val | Double | Onetwentyeight_aligned ->
          emit_shadow_check ?dependencies ~address ~report memory_chunk
        | Onetwentyeight_unaligned ->
          emit_shadow_check ?dependencies ~address ~report Byte_unsigned;
          emit_shadow_check ?dependencies ~offset:15 ~address ~report
            Byte_unsigned
        | Twofiftysix_unaligned | Twofiftysix_aligned ->
          emit_shadow_check ?dependencies ~address ~report Byte_unsigned;
          emit_shadow_check ?dependencies ~offset:31 ~address ~report
            Byte_unsigned
        | Fivetwelve_unaligned | Fivetwelve_aligned ->
          emit_shadow_check ?dependencies ~address ~report Byte_unsigned;
          emit_shadow_check ?dependencies ~offset:63 ~address ~report
            Byte_unsigned)
end

let emit_atomic instr (op : Cmm.atomic_op) (size : Cmm.atomic_bitwidth) addr =
  let first_memory_arg_index =
    match op with
    | Compare_set -> 2
    | Fetch_and_add -> 1
    | Add | Sub | Land | Lor | Lxor -> 1
    | Exchange -> 1
    | Compare_exchange -> 2
  in
  let src_index = first_memory_arg_index - 1 in
  let typ, src =
    match size with
    | Thirtytwo -> X86_ast.DWORD, arg32 instr src_index
    | Sixtyfour | Word_int | Word_val -> X86_ast.QWORD, arg instr src_index
  in
  let dst = addressing addr typ instr first_memory_arg_index in
  Address_sanitizer.emit_sanitize ~dependencies:[| src |] ~instr ~address:dst
    Thirtytwo_unsigned Store_modify;
  match op with
  | Fetch_and_add ->
    assert (Reg.same_loc instr.res.(0) instr.arg.(0));
    I.lock_xadd src dst
  | Add -> I.lock_add src dst
  | Sub -> I.lock_sub src dst
  | Land -> I.lock_and src dst
  | Lor -> I.lock_or src dst
  | Lxor -> I.lock_xor src dst
  | Compare_set ->
    (* compare_with is already in rax, set_to is src *)
    assert (Reg.is_reg instr.arg.(1));
    assert (Reg.same_loc instr.arg.(0) phys_rax);
    let res8, res = res8 instr 0, res instr 0 in
    I.lock_cmpxchg src dst;
    I.set E res8;
    I.movzx res8 res
  | Compare_exchange ->
    (* compare_with is already in rax, set_to is src, res in rax *)
    assert (Reg.is_reg instr.arg.(1));
    assert (Reg.same_loc instr.arg.(0) phys_rax);
    assert (Reg.same_loc instr.res.(0) phys_rax);
    I.lock_cmpxchg src dst
  | Exchange ->
    (* no need for a "lock" prefix for XCHG with a memory operand *)
    assert (Reg.is_reg instr.arg.(0));
    I.xchg src dst

let emit_reinterpret_cast (cast : Cmm.reinterpret_cast) i =
  let open Simd_instrs in
  let distinct = not (Reg.same_loc i.arg.(0) i.res.(0)) in
  match cast with
  | Int64_of_value | Int64_of_pointer | Value_of_int64 ->
    if distinct then I.mov (arg i 0) (res i 0)
  | Float_of_float32 | Float32_of_float ->
    if distinct then movss (arg i 0) (res i 0)
  | V128_of_vec (Vec128 | Vec256 | Vec512) ->
    if distinct then movpd ~unaligned:false (argX i 0) (res i 0)
  | V256_of_vec Vec128 ->
    if distinct then movpd ~unaligned:false (arg i 0) (resX i 0)
  | V256_of_vec Vec256 ->
    (* CR-soon mslater: align vec256/512 stack slots *)
    if distinct
    then
      if Reg.is_stack i.arg.(0) || prefer_load_form (arg i 0) (res i 0)
      then I.simd vmovupd_Y_Ym256 [| arg i 0; res i 0 |]
      else I.simd vmovupd_Ym256_Y [| arg i 0; res i 0 |]
  | V256_of_vec Vec512 ->
    if distinct
    then
      if Reg.is_stack i.res.(0)
      then I.simd vmovupd_Ym256_Y [| argY i 0; res i 0 |]
      else I.simd vmovupd_Y_Ym256 [| argY i 0; res i 0 |]
  | V512_of_vec (Vec128 | Vec256 | Vec512) ->
    if distinct
    then
      if Reg.is_stack i.res.(0)
      then I.simd vmovupd_Zm512_Z [| argZ i 0; res i 0 |]
      else I.simd vmovupd_Z_Zm512 [| argZ i 0; res i 0 |]
  | Float_of_int64 | Int64_of_float -> movq (arg i 0) (res i 0)
  | Float32_of_int32 -> movd (arg32 i 0) (res i 0)
  | Int32_of_float32 -> movd (arg i 0) (res32 i 0)
  | Mask_of_int64 | Int64_of_mask -> kmov (arg i 0) (res i 0)

let emit_static_cast (cast : Cmm.static_cast) i =
  let open Simd_instrs in
  let distinct = not (Reg.same_loc i.arg.(0) i.res.(0)) in
  match cast with
  | Float_of_int64 Float64 ->
    sse_or_avx_dst cvtsi2sd_X_r64m64 vcvtsi2sd_X_X_r64m64 (arg i 0) (res i 0)
  | Int64_of_float Float64 ->
    sse_or_avx cvttsd2si_r64_Xm64 vcvttsd2si_r64_Xm64 (arg i 0) (res i 0)
  | Float_of_int64 Float32 ->
    sse_or_avx_dst cvtsi2ss_X_r64m64 vcvtsi2ss_X_X_r64m64 (arg i 0) (res i 0)
  | Int64_of_float Float32 ->
    sse_or_avx cvttss2si_r64_Xm32 vcvttss2si_r64_Xm32 (arg i 0) (res i 0)
  | Float_of_float32 ->
    sse_or_avx_dst cvtss2sd vcvtss2sd_X_X_Xm32 (arg i 0) (res i 0)
  | Float32_of_float ->
    sse_or_avx_dst cvtsd2ss vcvtsd2ss_X_X_Xm64 (arg i 0) (res i 0)
  | Scalar_of_v128 Float64x2 | Scalar_of_v256 Float64x4 ->
    if distinct then movsd (argX i 0) (res i 0)
  | V128_of_scalar Float64x2 | V256_of_scalar Float64x4 ->
    if distinct then movsd (arg i 0) (resX i 0)
  | Scalar_of_v128 Int64x2 | Scalar_of_v256 Int64x4 -> movq (argX i 0) (res i 0)
  | V128_of_scalar Int64x2 | V256_of_scalar Int64x4 -> movq (arg i 0) (resX i 0)
  | Scalar_of_v128 Int32x4 | Scalar_of_v256 Int32x8 ->
    movd (argX i 0) (res32 i 0)
  | V128_of_scalar Int32x4 | V256_of_scalar Int32x8 ->
    movd (arg32 i 0) (resX i 0)
  | Scalar_of_v128 Float32x4 | Scalar_of_v256 Float32x8 ->
    if distinct then movss (argX i 0) (res i 0)
  | V128_of_scalar Float32x4 | V256_of_scalar Float32x8 ->
    if distinct then movss (arg i 0) (resX i 0)
  | Scalar_of_v128 Float16x8
  | V128_of_scalar Float16x8
  | Scalar_of_v256 Float16x16
  | V256_of_scalar Float16x16 ->
    Misc.fatal_error "float16 scalar type not supported"
  | Scalar_of_v128 Int16x8 | Scalar_of_v256 Int16x16 ->
    movd (argX i 0) (res32 i 0)
  | Scalar_of_v128 Int8x16 | Scalar_of_v256 Int8x32 ->
    movd (argX i 0) (res32 i 0)
  | V128_of_scalar Int16x8
  | V128_of_scalar Int8x16
  | V256_of_scalar Int16x16
  | V256_of_scalar Int8x32 ->
    (* [movw] and [movb] cannot operate on vector registers. Moving 32 bits is
       OK because the argument is an untagged int and these operations leave the
       top bits of the vector unspecified. *)
    movd (arg32 i 0) (resX i 0)
  | Scalar_of_v512 Float64x8 -> if distinct then movsd (argX i 0) (res i 0)
  | V512_of_scalar Float64x8 -> if distinct then movsd (arg i 0) (resX i 0)
  | Scalar_of_v512 Int64x8 -> movq (argX i 0) (res i 0)
  | V512_of_scalar Int64x8 -> movq (arg i 0) (resX i 0)
  | Scalar_of_v512 Int32x16 -> movd (argX i 0) (res32 i 0)
  | V512_of_scalar Int32x16 -> movd (arg32 i 0) (resX i 0)
  | Scalar_of_v512 Float32x16 -> if distinct then movss (argX i 0) (res i 0)
  | V512_of_scalar Float32x16 -> if distinct then movss (arg i 0) (resX i 0)
  | Scalar_of_v512 Float16x32 | V512_of_scalar Float16x32 ->
    Misc.fatal_error "float16 scalar type not supported"
  | Scalar_of_v512 Int16x32 -> movd (argX i 0) (res32 i 0)
  | Scalar_of_v512 Int8x64 -> movd (argX i 0) (res32 i 0)
  | V512_of_scalar Int16x32 | V512_of_scalar Int8x64 ->
    (* [movw] and [movb] cannot operate on vector registers. Moving 32 bits is
       OK because the argument is an untagged int and these operations leave the
       top bits of the vector unspecified. *)
    movd (arg32 i 0) (resX i 0)

let assert_loc (loc : Simd.loc) arg =
  (match Reg.is_reg arg with
  | true -> assert (Simd.loc_allows_reg loc)
  | false -> assert (Simd.loc_allows_mem loc));
  match Simd.loc_is_pinned loc with
  | Some RAX -> assert (Reg.same_loc arg phys_rax)
  | Some RDI -> assert (Reg.same_loc arg phys_rdi)
  | Some RCX -> assert (Reg.same_loc arg phys_rcx)
  | Some RDX -> assert (Reg.same_loc arg phys_rdx)
  | Some XMM0 -> assert (Reg.same_loc arg (phys_xmm0v ()))
  | None -> ()

let check_simd_instr ?mode (simd : Simd.instr) imm instr =
  (match simd.imm with
  | Imm_none | Imm_reg -> assert (Option.is_none imm)
  | Imm_spec -> assert (Option.is_some imm));
  let addr_used_or_not_provided = ref (Option.is_none mode) in
  let use_addr () =
    assert (not !addr_used_or_not_provided);
    addr_used_or_not_provided := true
  in
  let args_used =
    Iarray.fold_left
      (fun idx (arg : Simd.arg) ->
        if not (Simd.loc_allows_reg arg.loc) then assert (Option.is_some mode);
        match Simd.loc_allows_mem arg.loc, mode with
        | true, Some (mode, _) ->
          use_addr ();
          idx + num_args_addressing mode
        | _ ->
          assert_loc arg.loc instr.arg.(idx);
          idx + 1)
      0 simd.args
  in
  assert !addr_used_or_not_provided;
  assert (args_used = Array.length instr.arg);
  let res_used =
    match simd.res with
    | Res_none -> 0
    | Arg rr ->
      Iarray.fold_left
        (fun r a ->
          let len = Simd.loc_reg_count (Iarray.get simd.args a).loc in
          let a = Simd.unarized_reg_index simd.args a in
          for idx = 0 to len - 1 do
            assert (Reg.same_loc instr.arg.(a + idx) instr.res.(r + idx))
          done;
          r + len)
        0 rr
    | Res rr ->
      Iarray.iteri
        (fun i ({ loc; _ } : Simd.arg) -> assert_loc loc instr.res.(i))
        rr;
      Iarray.length rr
  in
  assert (res_used = Array.length instr.res);
  (* Gathers require that all args are distinct registers. *)
  if
    String.starts_with ~prefix:"vpgather" simd.mnemonic
    || String.starts_with ~prefix:"vgather" simd.mnemonic
  then
    let module Set = Reg.UsingLocEquality.Set in
    let set = Array.fold_right Set.add instr.arg Set.empty in
    assert (Set.cardinal set = Array.length instr.arg)

let to_arg_with_width loc instr i =
  match Simd.loc_register_width loc with
  | Some R8 -> arg8 instr i
  | Some R16 -> arg16 instr i
  | Some R32 -> arg32 instr i
  | Some R128 -> arg_as_xmm (arg instr i)
  | Some R256 -> arg_as_ymm (arg instr i)
  | Some R512 -> arg_as_zmm (arg instr i)
  | Some R64 | None -> arg instr i

let to_res_with_width loc instr i =
  match Simd.loc_register_width loc with
  | Some R8 -> res8 instr i
  | Some R16 -> res16 instr i
  | Some R32 -> res32 instr i
  | Some R128 -> arg_as_xmm (res instr i)
  | Some R256 -> arg_as_ymm (res instr i)
  | Some R512 -> arg_as_zmm (res instr i)
  | Some R64 | None -> res instr i

let to_addr_width loc : X86_ast.data_type =
  match Simd.loc_memory_width loc with
  | M8 -> BYTE
  | M16 -> WORD
  | M32 -> DWORD
  | M64 -> QWORD
  | M128 -> VEC128
  | M256 -> VEC256
  | M512 -> VEC512
  | M32X | M32Y | M32Z | M64X | M64Y | M64Z ->
    (* Will not be used by the assembler. *)
    NONE

let emit_simd_sanitize ~address ~instr ~loc ~kind =
  if Config.with_address_sanitizer && !Arch.is_asan_enabled
  then
    let chunk : Cmm.memory_chunk option =
      match Simd.loc_memory_width loc with
      | M8 -> Some Byte_unsigned
      | M16 -> Some Sixteen_unsigned
      | M32 -> Some Thirtytwo_unsigned
      | M64 -> Some Word_int
      (* Conservatively assumes unaligned memory; generates slower checks. *)
      | M128 -> Some Onetwentyeight_unaligned
      | M256 -> Some Twofiftysix_unaligned
      | M512 -> Some Fivetwelve_unaligned
      (* We do not sanitize gather/scatter instructions. *)
      | M32X | M32Y | M32Z | M64X | M64Y | M64Z -> None
    in
    match chunk with
    | None -> ()
    | Some chunk ->
      (* May duplicate dependencies, including anything in [address]. *)
      let arg = Array.init (Array.length instr.arg) (fun i -> arg instr i) in
      let res = Array.init (Array.length instr.res) (fun i -> res instr i) in
      let dependencies = Array.append arg res in
      Address_sanitizer.emit_sanitize ~dependencies ~instr ~address chunk kind
  else ()

let emit_simd_instr ?mode (simd : Simd.instr) imm instr =
  check_simd_instr ?mode simd imm instr;
  let args =
    Iarray.fold_left
      (fun (idx, args) (arg : Simd.arg) ->
        if Simd.arg_is_implicit arg
        then idx + 1, args
        else
          match Simd.loc_allows_mem arg.loc, mode with
          | true, Some (mode, kind) ->
            let n = num_args_addressing mode in
            let typ = to_addr_width arg.loc in
            let address = addressing mode typ instr idx in
            (* We do not sanitize masked loads and stores, which only access the
               unmasked elements. *)
            if not (Simd.instr_expects_mask simd)
            then emit_simd_sanitize ~address ~instr ~loc:arg.loc ~kind;
            idx + n, address :: args
          | _ -> idx + 1, to_arg_with_width arg.loc instr idx :: args)
      (0, []) simd.args
    |> fun (_, args) -> List.rev args
  in
  let args =
    match simd.res with
    | Res_none | Arg _ -> args
    | Res rr ->
      Iarray.fold_left
        (fun (idx, acc) ({ loc; enc } : Simd.arg) ->
          match enc with
          | Implicit | Immediate | Mask -> idx, acc
          | RM_r | RM_rm | Vex_v ->
            idx + 1, to_res_with_width loc instr idx :: acc)
        (0, args) rr
      |> snd
  in
  let args =
    match imm with
    | None -> List.rev args
    | Some imm -> X86_dsl.int imm :: List.rev args
  in
  I.simd simd (Array.of_list args)

(* Only used for instructions that have an implicit memory operand. Explicit
   load/store operations are sanitized automatically by [emit_simd_instr]. *)
let emit_implicit_simd_sanitize (op : Simd.operation) instr =
  if
    Config.with_address_sanitizer && !Arch.is_asan_enabled
    && Simd.is_memory_operation op
  then
    let simd = Simd.Pseudo_instr.instr op.instr in
    match[@warning "-4"] simd.id with
    | Maskmovdqu | Vmaskmovdqu ->
      let address = addressing identity_addressing VEC128 instr 2 in
      emit_simd_sanitize ~address ~instr ~loc:(Temp [| M128 |])
        ~kind:Store_modify
    | _ ->
      (* Must handle all impure cases in [Simd.class_of_operation] *)
      Misc.fatal_errorf
        "Don't know how to sanitize implicit memory operand of %s" simd.mnemonic

let emit_simd ?mode (op : Simd.operation) instr =
  let open Simd_instrs in
  emit_implicit_simd_sanitize op instr;
  let imm = op.imm in
  match op.instr with
  | Instruction simd -> emit_simd_instr ?mode simd imm instr
  | Sequence seq -> (
    match seq.id with
    | Sqrtss | Sqrtsd | Roundss | Roundsd ->
      (* Avoids partial register stall *)
      if not (equal_arg (arg instr 0) (res instr 0))
      then sse_or_avx_dst xorpd vxorpd_X_X_Xm128 (res instr 0) (res instr 0);
      emit_simd_instr ?mode seq.instr imm instr
    | Pcompare_string p | Vpcompare_string p ->
      let cond : X86_ast.condition =
        match p with
        | Pcmpestra -> A
        | Pcmpestrc -> B
        | Pcmpestro -> O
        | Pcmpestrs -> S
        | Pcmpestrz -> E
        | Pcmpistra -> A
        | Pcmpistrc -> B
        | Pcmpistro -> O
        | Pcmpistrs -> S
        | Pcmpistrz -> E
      in
      emit_simd_instr ?mode seq.instr imm instr;
      I.set cond (res8 instr 0);
      I.movzx (res8 instr 0) (res instr 0)
    | Ptestz | Vptestz_X | Vptestz_Y | Kflag Zf ->
      emit_simd_instr ?mode seq.instr imm instr;
      I.set E (res8 instr 0);
      I.movzx (res8 instr 0) (res instr 0)
    | Ptestc | Vptestc_X | Vptestc_Y | Kflag Cf ->
      emit_simd_instr ?mode seq.instr imm instr;
      I.set B (res8 instr 0);
      I.movzx (res8 instr 0) (res instr 0)
    | Ptestnzc | Vptestnzc_X | Vptestnzc_Y ->
      emit_simd_instr ?mode seq.instr imm instr;
      I.set A (res8 instr 0);
      I.movzx (res8 instr 0) (res instr 0))

let emit_simd_instr_with_memory_arg (simd : Simd.Mem.operation) i mode =
  match simd with
  | Load op -> emit_simd ~mode:(mode, Load) op i
  | Store op -> emit_simd ~mode:(mode, Store_modify) op i

let emit_combine_edx_eax dst =
  let rdx = X86_ast.Reg64 RDX in
  (* RDTSC and RDPMC fill the low 32 bits of the result registers. On processors
     that support the Intel 64 architecture, the high-order 32 bits of each of
     RAX and RDX are cleared. *)
  I.sal (int 32) rdx;
  (* Preserve the shifted high half when the destination is rdx. *)
  match reg64 dst with
  | RAX -> I.or_ rdx (reg dst)
  | RDX -> I.or_ rax (reg dst)
  | RBX | RCX | RSP | RBP | RSI | RDI | R8 | R9 | R10 | R11 | R12 | R13 | R14
  | R15 ->
    I.mov rax (reg dst);
    I.or_ rdx (reg dst)

let prologue_stack_offset () =
  assert !frame_required;
  frame_size () - 8 - if fp then 8 else 0

let emit_linear_label ~fallthrough ~is_dwarf_only_label ~is_loop_header label =
  let lbl = L.create_int ~is_dwarf_only_label Text (Label.to_int label) in
  (* A label that only delimits a DWARF range is not a branch target: aligning
     it would make the generated code depend on debugging information. *)
  if !fastcode_flag && not is_dwarf_only_label
  then
    (* Aligning loop headers to 16 bytes makes it less likely that a small loop
       body straddles a 64-byte cache line boundary. AMD Zen 4 can only fetch
       from a single 64-byte cache line per cycle, so a short loop crossing a
       cache line boundary has a 1-cycle frontend penalty on every iteration. 16
       bytes matches what GCC and Clang emit for -falign-loops. Padding before a
       loop header that is entered by fallthrough from outside the loop is
       executed (as nops) only once per loop entry. *)
    if is_loop_header && !Oxcaml_flags.align_loops
    then D.align ~fill:Nop ~bytes:16
    else if not fallthrough
    then D.align ~fill:Nop ~bytes:4;
  D.define_label lbl

(* Emit an instruction *)
let emit_instr ~first ~last ~fallthrough i =
  let open Simd_instrs in
  emit_debug_info_linear i;
  match i.desc with
  | Lend -> ()
  | Lprologue ->
    assert !prologue_required;
    (* Shrink-wrap can place prologues in non-entry blocks. A Lepilogue_close on
       an adjacent path may have left the CFA offset in a wrong state. Since any
       prologue block is reachable only when stack_offset = 0 (guaranteed by
       can_place_prologues), the CFA is always rsp+8 here; reset it explicitly
       before the relative adjustments below. *)
    D.cfi_def_cfa_offset ~bytes:8;
    if fp
    then (
      I.push rbp;
      D.cfi_adjust_cfa_offset ~bytes:8;
      cfi_rbp_saved ();
      I.mov rsp rbp);
    (if !frame_required
     then
       let n = prologue_stack_offset () in
       if n <> 0
       then (
         I.sub (int n) rsp;
         D.cfi_adjust_cfa_offset ~bytes:n));
    cfi_frame := true
  | Lepilogue_open ->
    (* Deallocate the stack frame before a return or tail call *)
    let n = prologue_stack_offset () in
    if n <> 0
    then (
      I.add (int n) rsp;
      D.cfi_adjust_cfa_offset ~bytes:(-n));
    if fp
    then (
      I.pop rbp;
      D.cfi_adjust_cfa_offset ~bytes:(-8));
    cfi_frame := false
  | Lepilogue_close ->
    (* reset CFA back cause function body may continue *)
    let n = prologue_stack_offset () in
    let n = if fp then n + 8 else n in
    if n <> 0 then D.cfi_adjust_cfa_offset ~bytes:n;
    cfi_frame := true
  | Lop (Move | Spill | Reload) -> move i.arg.(0) i.res.(0)
  | Lop (Const_int n) ->
    if Nativeint.equal n 0n
    then
      match i.res.(0).loc with
      | Reg _ ->
        (* Clearing the bottom half also clears the top half (except for
           64-bit-only registers where the behaviour is as if the operands were
           64 bit). *)
        I.xor (res32 i 0) (res32 i 0)
      | Stack _ -> I.mov (int 0) (res i 0)
      | Unknown ->
        Misc.fatal_errorf "Unknown register location %a\n" Printreg.reg
          i.res.(0)
    else if Nativeint.compare n 0n > 0 && Nativeint.compare n 0xFFFF_FFFFn <= 0
    then
      match i.res.(0).loc with
      | Reg _ ->
        (* Similarly, setting only the bottom half clears the top half. *)
        I.mov (nat n) (res32 i 0)
      | Stack _ -> I.mov (nat n) (res i 0)
      | Unknown ->
        Misc.fatal_errorf "Unknown register location %a\n" Printreg.reg
          i.res.(0)
    else I.mov (nat n) (res i 0)
  | Lop (Const_float32 f) -> (
    match f with
    | 0x0000_0000l ->
      (* +0.0 *)
      sse_or_avx_dst xorpd vxorpd_X_X_Xm128 (res i 0) (res i 0)
    | _ ->
      (* float32 constants take up 8 bytes when we emit them with
         [float_literal] (see the conversion from int32 to int64 below). Thus,
         we load the lower half. Note that this is different from Cmm 32-bit
         floats ([Csingle]), which are emitted as 4-byte constants. *)
      let lbl = add_float_constant (Int64.of_int32 f) in
      movss (mem64_rip REAL4 (L.encode lbl)) (res i 0))
  | Lop (Const_float f) -> (
    match f with
    | 0x0000_0000_0000_0000L ->
      (* +0.0 *)
      sse_or_avx_dst xorpd vxorpd_X_X_Xm128 (res i 0) (res i 0)
    | _ ->
      let lbl = add_float_constant f in
      movsd (mem64_rip REAL8 (L.encode lbl)) (res i 0))
  | Lop (Const_vec128 { word0; word1 }) -> (
    match word1, word0 with
    | 0x0000_0000_0000_0000L, 0x0000_0000_0000_0000L ->
      sse_or_avx_dst xorpd vxorpd_X_X_Xm128 (res i 0) (res i 0)
    | _ ->
      let lbl = add_vec128_constant { word0; word1 } in
      movpd ~unaligned:false (mem64_rip VEC128 (L.encode lbl)) (res i 0))
  | Lop (Const_vec256 { word0; word1; word2; word3 }) -> (
    let all_zero =
      List.for_all (fun w -> Int64.equal w 0L) [word3; word2; word1; word0]
    in
    match all_zero with
    | true -> I.simd vxorpd_Y_Y_Ym256 [| res i 0; res i 0; res i 0 |]
    | false ->
      let lbl = add_vec256_constant { word0; word1; word2; word3 } in
      I.simd vmovapd_Y_Ym256 [| mem64_rip VEC256 (L.encode lbl); res i 0 |])
  | Lop
      (Const_vec512 { word0; word1; word2; word3; word4; word5; word6; word7 })
    -> (
    let all_zero =
      List.for_all
        (fun w -> Int64.equal w 0L)
        [word7; word6; word5; word4; word3; word2; word1; word0]
    in
    match all_zero with
    | true -> I.simd vpxorq_Z_Z_Zm512 [| res i 0; res i 0; res i 0 |]
    | false ->
      let lbl =
        add_vec512_constant
          { word0; word1; word2; word3; word4; word5; word6; word7 }
      in
      I.simd vmovapd_Z_Zm512 [| mem64_rip VEC512 (L.encode lbl); res i 0 |])
  | Lop (Const_mask n) -> (
    match n with
    | 0L -> I.simd kxorq [| res i 0; res i 0; res i 0 |]
    | -1L -> I.simd kxnorq [| res i 0; res i 0; res i 0 |]
    | _ ->
      (* Float constants are simply 64 bits of static storage, so we may use
         them as masks. *)
      let lbl = add_float_constant n in
      I.simd kmovq_K_Km64 [| mem64_rip QWORD (L.encode lbl); res i 0 |])
  | Lop (Const_symbol s) ->
    add_used_symbol s.sym_name;
    load_symbol_addr s (res i 0)
  | Lcall_op Lcall_ind ->
    I.call (arg i 0);
    record_frame i.live (Dbg_other i.dbg)
  | Lcall_op (Lcall_imm { func }) ->
    add_used_symbol func.sym_name;
    emit_call func;
    record_frame i.live (Dbg_other i.dbg)
  | Lcall_op Ltailcall_ind -> I.jmp (arg i 0)
  | Lcall_op (Ltailcall_imm { func }) ->
    if String.equal func.sym_name !function_name
    then
      match !tailrec_entry_point with
      | None -> Misc.fatal_error "jump to missing tailrec entry point"
      | Some tailrec_entry_point ->
        I.jmp (emit_label_arg ~section:Text tailrec_entry_point)
    else (
      add_used_symbol func.sym_name;
      emit_jump func)
  | Lcall_op (Lextcall { func; alloc; stack_ofs; stack_align; ty_args; _ }) ->
    (* Fuse each fat-pointer argument, adding its offset register into its base
       register, as part of emitting the call itself, so no GC safepoint can
       separate the addition from the call. *)
    let (_ : int) =
      List.fold_left
        (fun k (ty_arg : Cmm.exttype) ->
          match ty_arg with
          | XFat_pointer ->
            I.add (arg i (k + 1)) (arg i k);
            k + 2
          | XInt | XInt8 | XInt16 | XInt32 | XInt64 | XMask | XFloat | XFloat32
          | XVec128 | XVec256 | XVec512 ->
            k + 1
          | XDummy_int | XDummy_float -> k)
        0 ty_args
    in
    add_used_symbol func;
    if stack_ofs > 0
    then (
      I.mov rsp r13;
      I.lea (mem64 QWORD stack_ofs (Scalar RSP)) r12;
      load_symbol_addr (Cmm.global_symbol ~ty:Cmm.typ_code_pointer func) rax;
      (match stack_align with
      | Align_16 ->
        emit_call
          (Cmm.global_symbol ~ty:Cmm.typ_code_pointer "caml_c_call_stack_args")
      | Align_32 ->
        emit_call
          (Cmm.global_symbol ~ty:Cmm.typ_code_pointer
             "caml_c_call_stack_args_avx")
      | Align_64 ->
        emit_call
          (Cmm.global_symbol ~ty:Cmm.typ_code_pointer
             "caml_c_call_stack_args_avx512"));
      record_frame i.live (Dbg_other i.dbg))
    else if alloc
    then (
      load_symbol_addr (Cmm.global_symbol ~ty:Cmm.typ_code_pointer func) rax;
      emit_call (Cmm.global_symbol ~ty:Cmm.typ_code_pointer "caml_c_call");
      record_frame i.live (Dbg_other i.dbg))
    else
      let switch_stacks = not Config.no_stack_checks in
      if switch_stacks
      then (
        I.mov rsp r13;
        D.cfi_remember_state ();
        D.cfi_def_cfa_register ~reg:"r13";
        (* NB: gdb has asserts on contiguous stacks that mean it will not unwind
           through this unless we were to tag this calling frame with
           cfi_signal_frame in its definition. *)
        I.mov (domain_field Domainstate.Domain_c_stack) rsp);
      emit_call (Cmm.global_symbol ~ty:Cmm.typ_code_pointer func);
      if switch_stacks
      then (
        I.mov r13 rsp;
        D.cfi_restore_state ())
  | Lop (Stackoffset n) -> emit_stack_offset n
  | Lop (Load { memory_chunk; addressing_mode; _ }) -> (
    let[@inline always] load ~dest data_type instruction =
      let address = addressing addressing_mode data_type i 0 in
      Address_sanitizer.emit_sanitize ~address ~instr:i memory_chunk Load;
      instruction address dest
    in
    match memory_chunk with
    | Word_int | Word_static_block | Word_code_pointer
    | Word_out_of_heap_data_pointer | Word_val ->
      load ~dest:(res i 0) QWORD I.mov
    | Word_mask ->
      load ~dest:(res i 0) QWORD (fun src dst ->
          I.simd kmovq_K_Km64 [| src; dst |])
    | Byte_unsigned -> load ~dest:(res i 0) BYTE I.movzx
    | Byte_signed -> load ~dest:(res i 0) BYTE I.movsx
    | Sixteen_unsigned -> load ~dest:(res i 0) WORD I.movzx
    | Sixteen_signed -> load ~dest:(res i 0) WORD I.movsx
    | Thirtytwo_unsigned -> load ~dest:(res32 i 0) DWORD I.mov
    | Thirtytwo_signed -> load ~dest:(res i 0) DWORD I.movsxd
    | Onetwentyeight_unaligned ->
      load ~dest:(res i 0) VEC128 (movpd ~unaligned:true)
    | Onetwentyeight_aligned ->
      load ~dest:(res i 0) VEC128 (movpd ~unaligned:false)
    | Twofiftysix_unaligned ->
      load ~dest:(res i 0) VEC256 (fun src dst ->
          I.simd vmovupd_Y_Ym256 [| src; dst |])
    | Twofiftysix_aligned ->
      load ~dest:(res i 0) VEC256 (fun src dst ->
          I.simd vmovapd_Y_Ym256 [| src; dst |])
    | Fivetwelve_unaligned ->
      load ~dest:(res i 0) VEC512 (fun src dst ->
          I.simd vmovupd_Z_Zm512 [| src; dst |])
    | Fivetwelve_aligned ->
      load ~dest:(res i 0) VEC512 (fun src dst ->
          I.simd vmovapd_Z_Zm512 [| src; dst |])
    | Single { reg = Float64 } ->
      load ~dest:(res i 0) REAL4 (sse_or_avx_dst cvtss2sd vcvtss2sd_X_X_Xm32)
    | Single { reg = Float32 } -> load ~dest:(res i 0) REAL4 movss
    | Double -> load ~dest:(res i 0) REAL8 movsd)
  | Lop (Store (chunk, addr, is_modify)) -> (
    let memory_access : Address_sanitizer.memory_access =
      if is_modify then Store_modify else Store_initialize
    in
    let[@inline always] store data_type arg_func instruction =
      let address = addressing addr data_type i 1 in
      let src = arg_func i 0 in
      Address_sanitizer.emit_sanitize ~dependencies:[| src |] ~instr:i ~address
        chunk memory_access;
      instruction src address
    in
    match chunk with
    | Word_int | Word_static_block | Word_code_pointer
    | Word_out_of_heap_data_pointer | Word_val ->
      store QWORD arg I.mov
    | Word_mask ->
      store QWORD arg (fun src dst -> I.simd kmovq_m64_K [| src; dst |])
    | Byte_unsigned | Byte_signed -> store BYTE arg8 I.mov
    | Sixteen_unsigned | Sixteen_signed -> store WORD arg16 I.mov
    | Thirtytwo_signed | Thirtytwo_unsigned -> store DWORD arg32 I.mov
    | Onetwentyeight_unaligned -> store VEC128 arg (movpd ~unaligned:true)
    | Onetwentyeight_aligned -> store VEC128 arg (movpd ~unaligned:false)
    | Twofiftysix_unaligned ->
      store VEC256 arg (fun src dst -> I.simd vmovupd_Ym256_Y [| src; dst |])
    | Twofiftysix_aligned ->
      store VEC256 arg (fun src dst -> I.simd vmovapd_Ym256_Y [| src; dst |])
    | Fivetwelve_unaligned ->
      store VEC512 arg (fun src dst -> I.simd vmovupd_Zm512_Z [| src; dst |])
    | Fivetwelve_aligned ->
      store VEC512 arg (fun src dst -> I.simd vmovapd_Zm512_Z [| src; dst |])
    | Single { reg = Float64 } ->
      let src = arg i 0 in
      sse_or_avx_dst cvtsd2ss vcvtsd2ss_X_X_Xm64 src xmm15;
      let address = addressing addr REAL4 i 1 in
      Address_sanitizer.emit_sanitize ~dependencies:[| src; xmm15 |] ~instr:i
        ~address chunk memory_access;
      movss xmm15 address
    | Single { reg = Float32 } -> store REAL4 arg movss
    | Double -> store REAL8 arg movsd)
  | Lop (Specific (Istore_int (n, addr, is_modify))) ->
    let address = addressing addr QWORD i 0 in
    let src = nat n in
    let memory_access : Address_sanitizer.memory_access =
      if is_modify then Store_modify else Store_initialize
    in
    Address_sanitizer.emit_sanitize ~dependencies:[| src |] ~instr:i ~address
      Word_int memory_access;
    I.mov src address
  | Lop (Alloc { bytes = n; dbginfo; mode = Heap }) ->
    assert (n <= (Config.max_young_wosize + 1) * Arch.size_addr);
    let gc_save_simd = must_save_simd_regs i.live in
    if !fastcode_flag
    then (
      I.sub (int n) r15;
      I.cmp (domain_field Domainstate.Domain_young_limit) r15;
      let lbl_call_gc = L.create Text in
      let lbl_frame = Cmm.new_label () in
      I.jb (emit_asm_label_arg lbl_call_gc);
      let lbl_after_alloc = L.create Text in
      D.define_label lbl_after_alloc;
      I.lea (mem64 NONE 8 (Scalar R15)) (res i 0);
      call_gc_sites
        := { gc_lbl = lbl_call_gc;
             gc_return_lbl = lbl_after_alloc;
             gc_dbg = i.dbg;
             gc_frame_lbl = lbl_frame;
             gc_frame_size = frame_size ();
             gc_live_offset = compute_live_offset i.live;
             gc_frame_dbg = Dbg_alloc dbginfo;
             gc_save_simd
           }
           :: !call_gc_sites)
    else (
      (match n with
      | 16 -> emit_call (global_gc_sym "caml_alloc1" ~simd:gc_save_simd)
      | 24 -> emit_call (global_gc_sym "caml_alloc2" ~simd:gc_save_simd)
      | 32 -> emit_call (global_gc_sym "caml_alloc3" ~simd:gc_save_simd)
      | _ ->
        I.sub (int n) r15;
        emit_call (global_gc_sym "caml_allocN" ~simd:gc_save_simd));
      let label = record_frame_label i.live (Dbg_alloc dbginfo) in
      D.define_label label;
      I.lea (mem64 NONE 8 (Scalar R15)) (res i 0))
  | Lop (Alloc { bytes = n; dbginfo = _; mode = Local }) ->
    let r = res i 0 in
    I.mov (domain_field Domainstate.Domain_local_sp) r;
    I.sub (int n) r;
    I.mov r (domain_field Domainstate.Domain_local_sp);
    I.cmp (domain_field Domainstate.Domain_local_limit) r;
    let lbl_call = L.create Text in
    I.j L (emit_asm_label_arg lbl_call);
    let lbl_after_alloc = L.create Text in
    D.define_label lbl_after_alloc;
    I.add (domain_field Domainstate.Domain_local_top) r;
    I.add (int 8) r;
    local_realloc_sites
      := { lr_lbl = lbl_call;
           lr_dbg = i.dbg;
           lr_return_lbl = lbl_after_alloc;
           lr_frame_size = frame_size ();
           lr_save_simd = must_save_simd_regs i.live
         }
         :: !local_realloc_sites
  | Lop Poll ->
    (* same comparison as [Alloc] *)
    I.cmp (domain_field Domainstate.Domain_young_limit) r15;
    let gc_call_label = L.create Text in
    let lbl_after_poll = L.create Text in
    let lbl_frame = Cmm.new_label () in
    I.jb (emit_asm_label_arg gc_call_label);
    call_gc_sites
      := { gc_lbl = gc_call_label;
           gc_return_lbl = lbl_after_poll;
           gc_dbg = i.dbg;
           gc_frame_lbl = lbl_frame;
           gc_frame_size = frame_size ();
           gc_live_offset = compute_live_offset i.live;
           gc_frame_dbg = Dbg_alloc [];
           gc_save_simd = must_save_simd_regs i.live
         }
         :: !call_gc_sites;
    D.define_label lbl_after_poll
  | Lop Pause -> I.pause ()
  | Lop (Intop (Icomp cmp)) ->
    if
      Reg.is_reg i.res.(0)
      && not
           (Reg.equal_location i.res.(0).loc i.arg.(0).loc
           || Reg.equal_location i.res.(0).loc i.arg.(1).loc)
    then begin
      I.xor (res32 i 0) (res32 i 0);
      I.cmp (arg i 1) (arg i 0);
      I.set (cond cmp) (res8 i 0)
    end
    else begin
      I.cmp (arg i 1) (arg i 0);
      I.set (cond cmp) al;
      I.movzx al (res i 0)
    end
  | Lop (Intop_imm (Icomp cmp, n)) ->
    let emit_cmp () =
      match cmp, n with
      | (Ceq | Cne), 0 -> output_test_zero i.arg.(0)
      | (Ceq | Cne | Clt | Cgt | Cle | Cge | Cult | Cugt | Cule | Cuge), _ ->
        I.cmp (int n) (arg i 0)
    in
    if
      Reg.is_reg i.res.(0)
      && not (Reg.equal_location i.res.(0).loc i.arg.(0).loc)
    then begin
      I.xor (res32 i 0) (res32 i 0);
      emit_cmp ();
      I.set (cond cmp) (res8 i 0)
    end
    else begin
      emit_cmp ();
      I.set (cond cmp) al;
      I.movzx al (res i 0)
    end
  | Lop (Intop_imm (Iand, n))
    when n >= 0 && n <= 0xFFFF_FFFF && Reg.is_reg i.res.(0) ->
    I.and_ (int n) (res32 i 0)
  | Lop (Intop Ixor)
    when Reg.equal_location i.arg.(1).loc i.res.(0).loc && Reg.is_reg i.res.(0)
    ->
    I.xor (res32 i 0) (res32 i 0)
  | Lop (Intop Inot) -> I.not_ (res i 0)
  | Lop (Intop (Idiv { signed = true } | Imod { signed = true })) ->
    I.cqo ();
    I.idiv (arg i 1)
  | Lop (Intop (Idiv { signed = false } | Imod { signed = false })) ->
    I.xor (Reg32 RDX) (Reg32 RDX);
    I.div (arg i 1)
  | Lop (Int128op Iadd128) ->
    I.add (arg i 2) (res i 0);
    I.adc (arg i 3) (res i 1)
  | Lop (Int128op Isub128) ->
    I.sub (arg i 2) (res i 0);
    I.sbb (arg i 3) (res i 1)
  | Lop (Int128op (Imul64 { signed = true })) -> I.imul (arg i 1) None
  | Lop (Int128op (Imul64 { signed = false })) -> I.mul (arg i 1)
  | Lop (Intop ((Ilsl | Ilsr | Iasr) as op)) ->
    (* We have i.arg.(0) = i.res.(0) and i.arg.(1) = %rcx *)
    instr_for_intop op cl (res i 0)
  | Lop (Intop (Imulh { signed = true })) -> I.imul (arg i 1) None
  | Lop (Intop (Imulh { signed = false })) -> I.mul (arg i 1)
  | Lop (Intop Iadd) when Reg.equal_location i.arg.(1).loc i.res.(0).loc ->
    I.add (arg i 0) (res i 0)
  | Lop (Intop Iadd) when not (Reg.equal_location i.arg.(0).loc i.res.(0).loc)
    ->
    I.lea (mem64 NONE 0 ~base:(arg64 i 0) (arg_idx i 1)) (res i 0)
  | Lop (Intop ((Iadd | Isub | Imul | Iand | Ior | Ixor) as op)) ->
    (* We have i.arg.(0) = i.res.(0) *)
    instr_for_intop op (arg i 1) (res i 0)
  | Lop (Intop_imm (Iadd, n))
    when not (Reg.equal_location i.arg.(0).loc i.res.(0).loc) ->
    I.lea (mem64 NONE n (arg_idx i 0)) (res i 0)
  | Lop (Intop_imm (Isub, n))
    when not (Reg.equal_location i.arg.(0).loc i.res.(0).loc) ->
    I.lea (mem64 NONE (-n) (arg_idx i 0)) (res i 0)
  | Lop (Intop_imm (Iadd, 1) | Intop_imm (Isub, -1)) -> I.inc (res i 0)
  | Lop (Intop_imm (Iadd, -1) | Intop_imm (Isub, 1)) -> I.dec (res i 0)
  | Lop (Intop_imm (op, n)) ->
    (* We have i.arg.(0) = i.res.(0) *)
    instr_for_intop op (int n) (res i 0)
  | Lop (Intop_atomic { op; size; addr }) -> emit_atomic i op size addr
  | Lop (Floatop (Float64, Icompf cmp)) ->
    let cond, need_swap = float_cond_and_need_swap cmp in
    let r0, r1 = res i 0, res i 1 in
    let a0, a1 = if need_swap then arg i 1, arg i 0 else arg i 0, arg i 1 in
    cmp_sse_or_avx cmpsd vcmpsd_X_X_Xm64 cond a1 a0 r1;
    movq r1 r0;
    I.neg r0
  | Lop (Floatop (Float32, Icompf cmp)) ->
    let cond, need_swap = float_cond_and_need_swap cmp in
    let r0, r0_32, r1 = res i 0, res32 i 0, res i 1 in
    let a0, a1 = if need_swap then arg i 1, arg i 0 else arg i 0, arg i 1 in
    cmp_sse_or_avx cmpss vcmpss_X_X_Xm32 cond a1 a0 r1;
    movd r1 r0_32;
    (* CMPSS only sets the bottom 32 bits of the result, so we sign-extend to
       copy the result to the top 32 bits. *)
    I.movsxd r0_32 r0;
    I.neg r0
  | Lop (Floatop (Float64, Inegf)) ->
    sse_or_avx_dst xorpd vxorpd_X_X_Xm128
      (mem64_rip VEC128 (S.encode S.Predef.caml_negf_mask))
      (res i 0)
  | Lop (Floatop (Float64, Iabsf)) ->
    sse_or_avx_dst andpd vandpd_X_X_Xm128
      (mem64_rip VEC128 (S.encode S.Predef.caml_absf_mask))
      (res i 0)
  | Lop (Floatop (Float32, Inegf)) ->
    sse_or_avx_dst xorps vxorps_X_X_Xm128
      (mem64_rip VEC128 (S.encode S.Predef.caml_negf32_mask))
      (res i 0)
  | Lop (Floatop (Float32, Iabsf)) ->
    sse_or_avx_dst andps vandps_X_X_Xm128
      (mem64_rip VEC128 (S.encode S.Predef.caml_absf32_mask))
      (res i 0)
  | Lop (Floatop (width, ((Iaddf | Isubf | Imulf | Idivf) as floatop))) ->
    instr_for_floatop width floatop (arg i 0) (arg i 1) (res i 0)
  | Lop Opaque ->
    assert (Array.equal (fun a b -> Reg.equal_location a.loc b.loc) i.arg i.res)
  | Lop (Specific (Ilea addr)) -> I.lea (addressing addr NONE i 0) (res i 0)
  | Lop (Specific (Ioffset_loc (n, addr))) ->
    I.add (int n) (addressing addr QWORD i 0)
  | Lop (Specific (Ifloatarithmem (Float64, op, addr))) ->
    let address = addressing addr REAL8 i 1 in
    let dest = res i 0 in
    Address_sanitizer.emit_sanitize ~dependencies:[| dest |] ~instr:i ~address
      Double Load;
    instr_for_floatarithmem Float64 op (arg i 0) address dest
  | Lop (Specific (Ifloatarithmem (Float32, op, addr))) ->
    let address = addressing addr REAL4 i 1 in
    let dest = res i 0 in
    Address_sanitizer.emit_sanitize ~dependencies:[| dest |] ~instr:i ~address
      (Single { reg = Float32 })
      Load;
    instr_for_floatarithmem Float32 op (arg i 0) address dest
  | Lop (Specific (Ibswap { bitwidth = Sixteen })) ->
    I.xchg ah al;
    I.movzx (res16 i 0) (res i 0)
  | Lop (Specific (Ibswap { bitwidth = Thirtytwo })) -> I.bswap (res32 i 0)
  | Lop (Specific (Ibswap { bitwidth = Sixtyfour })) -> I.bswap (res i 0)
  | Lop (Specific Isextend32) -> I.movsxd (arg32 i 0) (res i 0)
  | Lop (Specific Izextend32) -> I.mov (arg32 i 0) (res32 i 0)
  | Lop (Specific Ineg) -> I.neg (res i 0)
  | Lop (Intop Iclz) ->
    (* CR-someday gyorsh: can we do it at selection? mshinwell: We need to
       address this and the similar CRs below. My feeling is that we should try
       to do this earlier, based on previous experience with similar things, but
       maybe the change should be left for later. mshinwell: The current
       situation is fine for now. *)
    if Arch.Extension.enabled LZCNT
    then I.simd lzcnt_r64_r64m64 [| arg i 0; res i 0 |]
    else
      let lbl_z = L.create Text in
      let lbl_nz = L.create Text in
      I.bsr (arg i 0) (res i 0);
      I.je (emit_asm_label_arg lbl_z);
      I.xor (int 63) (res i 0);
      I.jmp (emit_asm_label_arg lbl_nz);
      D.define_label lbl_z;
      I.mov (int 64) (res i 0);
      D.define_label lbl_nz
  | Lop (Intop Ictz) ->
    (* CR-someday gyorsh: can we do it at selection? *)
    if Arch.Extension.enabled BMI
    then I.simd tzcnt_r64_r64m64 [| arg i 0; res i 0 |]
    else
      let lbl_nz = L.create Text in
      I.bsf (arg i 0) (res i 0);
      I.jne (emit_asm_label_arg lbl_nz);
      I.mov (int 64) (res i 0);
      D.define_label lbl_nz
  | Lop (Intop Ipopcnt) -> I.simd popcnt_r64_r64m64 [| arg i 0; res i 0 |]
  | Lop (Csel tst) ->
    let len = Array.length i.arg in
    let ifso = i.arg.(len - 2) in
    let ifnot = i.arg.(len - 1) in
    assert (Reg.same_loc ifnot i.res.(0));
    let taken c = I.cmov c (reg ifso) (res i 0) in
    emit_test i tst ~taken
  | Lop (Specific Irdtsc) ->
    I.rdtsc ();
    emit_combine_edx_eax i.res.(0)
  | Lop (Specific Irdpmc) ->
    assert (equal_reg64 (arg64 i 0) RCX);
    I.rdpmc ();
    emit_combine_edx_eax i.res.(0)
  | Lop Trace_pc_guard_gate -> Emit_sancov.emit_gate ~res:(res i 0)
  | Lop (Trace_pc_guard index) ->
    Emit_sancov.emit_call !sancov ~live:i.live ~move ~emit_call ~index
  | Lop (Specific Ilfence) -> I.lfence ()
  | Lop (Specific Isfence) -> I.sfence ()
  | Lop (Specific Imfence) -> I.mfence ()
  | Lop (Specific Ipackf32) ->
    let arg0, arg1 = i.arg.(0), i.arg.(1) in
    assert (Reg.is_reg arg0 && Reg.is_reg arg1 && Reg.same_loc arg0 i.res.(0));
    if Arch.Extension.enabled AVX
    then I.simd vunpcklps_X_X_Xm128 [| arg i 1; res i 0; res i 0 |]
    else I.simd unpcklps [| arg i 1; res i 0 |]
  | Lop (Specific (Isimd op)) -> emit_simd op i
  | Lop (Specific (Isimd_mem (op, addressing_mode))) ->
    emit_simd_instr_with_memory_arg op i addressing_mode
  | Lop (Specific (Illvm_intrinsic intr)) ->
    Misc.fatal_errorf
      "Emit: Unexpected llvm_intrinsic %s: not using LLVM backend" intr
  | Lop (Static_cast cast) -> emit_static_cast cast i
  | Lop (Reinterpret_cast cast) -> emit_reinterpret_cast cast i
  | Lop (Specific (Icldemote addr)) ->
    let address = addressing addr QWORD i 0 in
    (* This isn't really a [Load] or a [Store], but it is closer to [Store]
       semantically. *)
    Address_sanitizer.emit_sanitize ~instr:i ~address Word_val Store_modify;
    I.cldemote address
  | Lop (Specific (Iprefetch { is_write; locality; addr })) ->
    let address = addressing addr QWORD i 0 in
    let memory_access : Address_sanitizer.memory_access =
      if is_write then Store_modify else Load
    in
    (* While it is *technically* legal to issue a prefetch to an invalid
       address, it comes with a performance penalty. Quoting from the Intel
       Optimization Reference Manual section 9.3.1: > Prefetching to addresses
       that are not mapped to physical pages can experience non-deterministic
       performance penalty. For example specifying a NULL pointer (0L) as
       address for a prefetch can cause long delays.

       On these grounds I would consider prefetching invalid addresses to
       usually be a bug, and so we do sanitize such accesses. *)
    Address_sanitizer.emit_sanitize ~instr:i ~address Word_val memory_access;
    let locality : X86_ast.prefetch_temporal_locality_hint =
      match locality with
      | Nonlocal -> Nta
      | Low -> T2
      | Moderate -> T1
      | High -> T0
    in
    I.prefetch is_write locality address
  | Lop Begin_region ->
    I.mov (domain_field Domainstate.Domain_local_sp) (res i 0)
  | Lop End_region -> I.mov (arg i 0) (domain_field Domainstate.Domain_local_sp)
  | Lop (Name_for_debugger _) -> ()
  | Lcall_op (Lprobe { enabled_at_init; name; handler_code_sym }) ->
    let probe_label = Cmm.new_label () in
    Probe_emission.add_probe ~probe_label ~probe_insn:i ~probe_name:name
      ~probe_enabled_at_init:enabled_at_init
      ~probe_handler_code_sym:handler_code_sym ~stack_offset:!stack_offset
      ~num_stack_slots:(Stack_class.Tbl.copy num_stack_slots)
      ~contains_calls:!contains_calls;
    D.define_label (label_to_asm_label ~section:Text probe_label);
    I.nop ();
    (* for uprobes and usdt probes as well *)
    (* A probe site does not directly call the probe handler. There is an
       intervening wrapper that deals with getting the arguments to the probe in
       the correct place and managing the spilling/reloading of live registers.
       See [emit_probe_handler_wrapper] below. *)
    emit_call_probe_handler_wrapper i ~enabled_at_init ~probe_label
  | Lop (Probe_is_enabled { name; enabled_at_init }) ->
    let semaphore_sym =
      Probe_emission.find_or_add_semaphore name enabled_at_init i.dbg
    in
    (* Load unsigned 2-byte integer value of the semaphore. According to the
       documentation [1], semaphores are of type unsigned short. [1]
       https://sourceware.org/systemtap/wiki/UserSpaceProbeImplementation *)
    (* OCaml has it's own semaphore, in addition to system tap, to control ocaml
       probe handlers independently from stap probe handlers. It is placed
       immediately after stap semaphore, and is the same size - hence offset
       2. *)
    I.mov (addressing (Ibased (semaphore_sym, Global, 2)) WORD i 0) (res16 i 0);
    (* If the semaphore is 0, then the result is 0, otherwise 1. *)
    I.cmp (int 0) (res16 i 0);
    I.set (cond Cne) (res8 i 0);
    I.movzx (res8 i 0) (res i 0)
  | Lop Dls_get -> I.mov (domain_field Domainstate.Domain_dls_state) (res i 0)
  | Lop Tls_get -> I.mov (domain_field Domainstate.Domain_tls_state) (res i 0)
  | Lop Domain_index -> I.mov (domain_field Domainstate.Domain_id) (res i 0)
  | Lop Thread_self_id ->
    I.mov (domain_field Domainstate.Domain_thread_id) (res i 0)
  | Lreloadretaddr -> ()
  | Lreturn -> I.ret ()
  | Llabel_for_jump_target { label; is_loop_header } ->
    (* The code laid out before the label may run in the other state. *)
    let frame =
      match Label.Tbl.find_opt frame_at_labels label with
      | Some frame when not (Bool.equal frame !cfi_frame) -> Some frame
      | Some _ | None -> None
    in
    if Option.is_some frame then keep_cfa_of_return_address ();
    emit_linear_label ~fallthrough ~is_dwarf_only_label:false ~is_loop_header
      label;
    Option.iter
      (fun frame ->
        D.cfi_def_cfa_offset ~bytes:(cfa_offset ~frame);
        cfi_frame := frame)
      frame
  | Llabel_for_dwarf label ->
    emit_linear_label ~fallthrough ~is_dwarf_only_label:true
      ~is_loop_header:false label
  | Lbranch lbl -> I.jmp (emit_label_arg ~section:Text lbl)
  | Lcondbranch (tst, lbl) ->
    emit_test i tst ~taken:(fun c -> I.j c (emit_label_arg ~section:Text lbl))
  | Lcondbranch3 (lbl0, lbl1, lbl2) -> (
    I.cmp (int 1) (arg i 0);
    (match lbl0 with
    | None -> ()
    | Some lbl -> I.jb (emit_label_arg ~section:Text lbl));
    (match lbl1 with
    | None -> ()
    | Some lbl -> I.je (emit_label_arg ~section:Text lbl));
    match lbl2 with
    | None -> ()
    | Some lbl -> I.ja (emit_label_arg ~section:Text lbl))
  | Lswitch jumptbl ->
    let lbl = L.create Text in
    (* rax and rdx are clobbered by the Lswitch, meaning that no variable that
       is live across the Lswitch is assigned to rax or rdx. However, the
       argument to Lswitch can still be assigned to one of these two registers,
       so we must be careful not to clobber it before use. *)
    let tmp1, tmp2 =
      if Reg.equal_location i.arg.(0).loc (Reg (P RAX))
      then phys_rdx, phys_rax
      else phys_rax, phys_rdx
    in
    I.lea (mem64_rip NONE (L.encode lbl)) (reg tmp1);
    I.movsxd
      (mem64 DWORD 0 (arg_idx i 0) ~scale:4 ~base:(reg64 tmp1))
      (reg tmp2);
    I.add (reg tmp2) (reg tmp1);
    I.jmp (reg tmp1);
    let table = { table_lbl = lbl; elems = jumptbl } in
    jump_tables := table :: !jump_tables
  | Lentertrap ->
    if fp
    then
      let delta =
        frame_size () - 16
        (* retaddr + rbp *)
      in
      I.lea (mem64 NONE delta (Scalar RSP)) rbp
  | Ladjust_stack_offset { delta_bytes } ->
    keep_cfa_of_return_address ();
    D.cfi_adjust_cfa_offset ~bytes:delta_bytes;
    stack_offset := !stack_offset + delta_bytes
  | Lpushtrap { lbl_handler } ->
    let lbl_handler = label_to_asm_label ~section:Text lbl_handler in
    emit_push_trap_label lbl_handler;
    let load_label_addr s arg =
      if !Clflags.pic_code
      then I.lea (mem64_rip NONE (L.encode s)) arg
      else I.mov (emit_asm_label_arg s) arg
    in
    load_label_addr lbl_handler r11;
    I.push r11;
    D.cfi_adjust_cfa_offset ~bytes:8;
    I.push (domain_field Domainstate.Domain_exn_handler);
    D.cfi_adjust_cfa_offset ~bytes:8;
    I.mov rsp (domain_field Domainstate.Domain_exn_handler);
    stack_offset := !stack_offset + 16
  | Lpoptrap _ ->
    emit_pop_trap_label ();
    I.pop (domain_field Domainstate.Domain_exn_handler);
    D.cfi_adjust_cfa_offset ~bytes:(-8);
    I.add (int 8) rsp;
    D.cfi_adjust_cfa_offset ~bytes:(-8);
    stack_offset := !stack_offset - 16
  | Lraise k -> (
    let call_raise sym =
      emit_call (Cmm.global_symbol ~ty:Cmm.typ_code_pointer sym);
      record_frame Reg.Set.empty (Dbg_raise i.dbg);
      (* Add a nop if this is the last instruction of this function, so that the
         return address (used in backtraces) lies in the right function. *)
      if last then I.nop ()
    in
    match k with
    | Lambda.Raise_regular ->
      I.mov (int 0) (domain_field Domainstate.Domain_backtrace_pos);
      call_raise "caml_raise_exn"
    | Lambda.Raise_reraise -> call_raise "caml_reraise_exn"
    | Lambda.Raise_notrace ->
      I.mov (domain_field Domainstate.Domain_exn_handler) rsp;
      I.pop (domain_field Domainstate.Domain_exn_handler);
      I.pop r11;
      I.jmp r11)
  | Lstackcheck { max_frame_size_bytes } ->
    if Config.no_stack_checks
    then
      emit_stack_probes ~size_in_bytes:max_frame_size_bytes
        ~save_registers:(not first)
    else
      emit_stack_check ~size_in_bytes:max_frame_size_bytes
        ~save_registers:(not first)
        ~save_simd:(must_save_simd_regs i.live)
        ~cfa_offset:(cfa_offset ~frame:!cfi_frame)
        ~rbp_saved:(fp && !cfi_frame)

let emit_instr ~first ~last ~fallthrough i =
  try emit_instr ~first ~last ~fallthrough i with
  | I.Extension_disabled _ as exn -> raise exn
  | exn ->
    Format.eprintf "Exception whilst emitting instruction:@ %a\n"
      Printlinear.instr i;
    raise exn

let[@warning "-fragile-match"] is_Lend = function Lend -> true | _ -> false

let rec emit_all ~first ~fallthrough i =
  if is_Lend i.desc
  then ()
  else
    let last = is_Lend i.next.desc in
    (try emit_instr ~first ~last ~fallthrough i with
    | I.Extension_disabled _ as exn -> raise exn
    | exn ->
      Format.eprintf "Exception whilst emitting instruction:@ %a\n"
        Printlinear.instr i;
      raise exn);
    (match i.desc with
    | Lcall_op (Lextcall { alloc; stack_ofs; _ }) ->
      (* [caml_c_call] or [caml_c_call_stack_args]. *)
      call_precedes := alloc || stack_ofs > 0
    | Lraise (Raise_regular | Raise_reraise) ->
      (* A [nop] follows the call when it ends the function. *)
      call_precedes := not last
    | Lcall_op (Lcall_ind | Lcall_imm _) -> call_precedes := true
    | Llabel_for_dwarf _ | Ladjust_stack_offset _ | Lepilogue_close -> ()
    | Lprologue | Lepilogue_open | Lend | Lreloadretaddr | Lreturn | Lentertrap
    | Lpoptrap _ | Lop _
    | Lcall_op (Ltailcall_ind | Ltailcall_imm _ | Lprobe _)
    | Llabel_for_jump_target _ | Lbranch _ | Lcondbranch _ | Lcondbranch3 _
    | Lswitch _ | Lpushtrap _
    | Lraise Raise_notrace
    | Lstackcheck _ ->
      call_precedes := false);
    let fallthrough =
      match i.desc with
      | Llabel_for_dwarf _ -> fallthrough
      | Lprologue | Lepilogue_open | Lepilogue_close | Lend | Lreloadretaddr
      | Lreturn | Lentertrap | Lpoptrap _ | Lop _ | Lcall_op _
      | Llabel_for_jump_target _ | Lbranch _ | Lcondbranch _ | Lcondbranch3 _
      | Lswitch _ | Ladjust_stack_offset _ | Lpushtrap _ | Lraise _
      | Lstackcheck _ ->
        Linear.has_fallthrough i.desc
    in
    emit_all ~first:false ~fallthrough i.next

(* Whether the prologue is in the first block of the function. Every other block
   then runs with the frame of the function. *)
let rec prologue_in_entry_block (i : Linear.instruction) =
  match i.desc with
  | Lprologue -> true
  | Lop _ | Lreloadretaddr | Llabel_for_dwarf _ | Ladjust_stack_offset _
  | Lstackcheck _ ->
    prologue_in_entry_block i.next
  | Lend | Lepilogue_open | Lepilogue_close | Lcall_op _ | Lreturn
  | Llabel_for_jump_target _ | Lbranch _ | Lcondbranch _ | Lcondbranch3 _
  | Lswitch _ | Lentertrap | Lpushtrap _ | Lpoptrap _ | Lraise _ ->
    false

(* With shrink-wrapped prologues, a block can be laid out after code that runs
   with the frame of the function while the block runs without it, or the
   reverse. The CFI directives describe the code in the order it is laid out, so
   the CFA is set again at the labels where the two differ. This computes, for
   each label, whether the frame is allocated when control reaches it.

   A label that follows a call is left to the branches that lead to it, if there
   are any: the call may not return. Code that runs without the frame is reached
   without going through a call, so it is given its state before that. A block
   that needs no frame and is reached in both states keeps the first one. *)
let compute_frame_at_labels (body : Linear.instruction) =
  let code_at = Label.Tbl.create 16 in
  let rec index (i : Linear.instruction) =
    match i.desc with
    | Lend -> ()
    | Llabel_for_jump_target { label; is_loop_header = _ } ->
      Label.Tbl.replace code_at label i.next;
      index i.next
    | Lprologue | Lepilogue_open | Lepilogue_close | Lop _ | Lcall_op _
    | Lreloadretaddr | Lreturn | Llabel_for_dwarf _ | Lbranch _ | Lcondbranch _
    | Lcondbranch3 _ | Lswitch _ | Lentertrap | Ladjust_stack_offset _
    | Lpushtrap _ | Lpoptrap _ | Lraise _ | Lstackcheck _ ->
      index i.next
  in
  index body;
  let branches = Stack.create () in
  let after_calls = Queue.create () in
  let branch frame label =
    if not (Label.Tbl.mem frame_at_labels label)
    then (
      Label.Tbl.replace frame_at_labels label frame;
      Stack.push label branches)
  in
  let rec scan ~after_call frame (i : Linear.instruction) =
    match i.desc with
    | Lend -> ()
    | Llabel_for_jump_target { label; is_loop_header = _ } ->
      if after_call
      then Queue.push (label, frame) after_calls
      else if not (Label.Tbl.mem frame_at_labels label)
      then (
        Label.Tbl.replace frame_at_labels label frame;
        scan ~after_call:false frame i.next)
    | Lprologue -> scan ~after_call:false true i.next
    | Lepilogue_open -> scan ~after_call:false false i.next
    | Lbranch label -> branch frame label
    | Lcondbranch (_, label) ->
      branch frame label;
      scan ~after_call:false frame i.next
    | Lcondbranch3 (label0, label1, label2) -> (
      Option.iter (branch frame) label0;
      Option.iter (branch frame) label1;
      Option.iter (branch frame) label2;
      match label0, label1, label2 with
      | Some _, Some _, Some _ -> ()
      | None, _, _ | _, None, _ | _, _, None ->
        scan ~after_call:false frame i.next)
    | Lswitch labels -> Array.iter (branch frame) labels
    | Lpushtrap { lbl_handler } ->
      branch frame lbl_handler;
      scan ~after_call:false frame i.next
    | Lcall_op (Ltailcall_imm { func }) ->
      if String.equal func.sym_name !function_name
      then Option.iter (branch frame) !tailrec_entry_point
    | Lcall_op (Ltailcall_ind | Lextcall { returns = false; _ })
    | Lreturn | Lraise _ | Lepilogue_close ->
      ()
    | Lcall_op (Lcall_ind | Lcall_imm _ | Lextcall { returns = true; _ }) ->
      scan ~after_call:true frame i.next
    | Ladjust_stack_offset _ | Llabel_for_dwarf _ ->
      scan ~after_call frame i.next
    | Lop _
    | Lcall_op (Lprobe _)
    | Lreloadretaddr | Lentertrap | Lpoptrap _ | Lstackcheck _ ->
      scan ~after_call:false frame i.next
  in
  let scan_from label =
    scan ~after_call:false
      (Label.Tbl.find frame_at_labels label)
      (Label.Tbl.find code_at label)
  in
  scan ~after_call:false false body;
  let rec drain () =
    match Stack.pop_opt branches with
    | Some label ->
      scan_from label;
      drain ()
    | None -> (
      match Queue.take_opt after_calls with
      | Some (label, frame) ->
        if not (Label.Tbl.mem frame_at_labels label)
        then (
          Label.Tbl.replace frame_at_labels label frame;
          scan_from label);
        drain ()
      | None -> ())
  in
  drain ()

let all_functions = ref []

let emit_function_type_and_size fun_sym =
  (* Note: Symbol types and sizes are only needed on some platforms/systems.
     These functions check internally whether they are needed. *)
  D.type_symbol ~ty:Function fun_sym;
  D.size fun_sym

(* Counters on the machine instructions of a function *)

let is_direct_target (target : X86_ast.arg) =
  match target with
  | Sym _ -> true
  | Imm _ | Reg8L _ | Reg8H _ | Reg16 _ | Reg32 _ | Reg64 _ | Regf _ | Regmask _
  | Mem _ | Mem64_RIP _ ->
    false

let emitted_instruction_kind (instr : X86_ast.instruction) :
    Emitted_counters.instruction_kind =
  match instr with
  | J _ -> Cond_jump
  | JMP target -> if is_direct_target target then Jump else Indirect_jump
  | CALL target -> if is_direct_target target then Call else Indirect_call
  | CMOV _ -> Cmov
  | ADD _ | ADC _ | AND _ | BSF _ | BSR _ | BSWAP _ | CDQ | CLDEMOTE _ | CMP _
  | CQO | DEC _ | HLT | IDIV _ | DIV _ | IMUL _ | MUL _ | INC _ | LEA _
  | LOCK_CMPXCHG _ | LOCK_XADD _ | LOCK_ADD _ | LOCK_SUB _ | LOCK_AND _
  | LOCK_OR _ | LOCK_XOR _ | LEAVE | MOV _ | MOVSX _ | MOVSXD _ | MOVZX _
  | NEG _ | NOP | NOT _ | OR _ | PAUSE | POP _ | PREFETCH _ | PUSH _ | RDTSC
  | RDPMC | LFENCE | SFENCE | MFENCE | RET | SAL _ | SAR _ | SET _ | SHR _
  | SUB _ | SBB _ | TEST _ | UD2 | XCHG _ | XOR _ | SIMD _ ->
    Other

(* The out-of-line code is the code emitted after the body of the function: GC
   calls, local and stack reallocations, safety errors. *)
let count_emitted_instructions ~fun_start ~fun_body_end ~fun_end counters =
  let count_range ~from_pos ~to_pos =
    List.iter
      (fun (line : X86_ast.asm_line) ->
        match line with
        | Directive _ -> ()
        | Ins instr ->
          Emitted_counters.count counters (emitted_instruction_kind instr))
      (X86_proc.output_range ~from_pos ~to_pos)
  in
  count_range ~from_pos:fun_start ~to_pos:fun_body_end;
  Emitted_counters.start_out_of_line counters;
  count_range ~from_pos:fun_body_end ~to_pos:fun_end

(* Emission of a function declaration *)

let fundecl fundecl =
  Emit_sancov.start_function !sancov;
  let fun_end_label, fundecl =
    match Emitaux.Dwarf_helpers.record_dwarf_for_fundecl fundecl with
    | None -> None, fundecl
    | Some { fun_end_label; fundecl } -> Some fun_end_label, fundecl
  in
  function_name := fundecl.fun_name;
  fastcode_flag := fundecl.fun_fast;
  tailrec_entry_point := fundecl.fun_tailrec_entry_point_label;
  contains_calls := fundecl.fun_contains_calls;
  stack_offset := 0;
  call_gc_sites := [];
  local_realloc_sites := [];
  clear_safety_checks ();
  clear_stack_realloc ();
  Stack_class.Tbl.copy_values ~from:fundecl.fun_num_stack_slots
    ~to_:num_stack_slots;
  prologue_required := fundecl.fun_prologue_required;
  frame_required := fundecl.fun_frame_required;
  all_functions := fundecl :: !all_functions;
  let fun_start = current_output_pos () in
  emit_named_text_section fundecl.fun_name;
  D.align ~fill:Nop ~bytes:16;
  add_def_symbol fundecl.fun_name;
  let fundecl_sym = S.create_global fundecl.fun_name in
  if
    is_macosx system
    && (not !Clflags.output_c_object)
    && is_generic_function fundecl.fun_name
  then (* PR#4690 *)
    D.private_extern fundecl_sym
  else global_maybe_protected fundecl_sym;
  (*= Even if the function name is Local, still emit an actual linker symbol for
      it. This provides symbols for perf, gdb, and similar tools.

      This means that, for example, the function [let g (x: int) = x] will be
      emitted as follows on GAS-like systems (and with slightly different label
      names on macOS):

      camlFile__g_0_1_code:
      .LcamlFile__g_0_1_code:
         ...
  *)
  D.define_joint_label_and_symbol ~section:Text fundecl_sym;
  emit_debug_info fundecl.fun_dbg;
  D.cfi_startproc ();
  D.comment ("LLVM-MCA-BEGIN " ^ !function_name);
  if (not Config.no_stack_checks) && String.equal !Clflags.runtime_variant "d"
  then
    emit_call
      (Cmm.global_symbol ~ty:Cmm.typ_code_pointer "caml_assert_stack_invariants");
  cfi_frame := false;
  call_precedes := false;
  Label.Tbl.reset frame_at_labels;
  if
    fundecl.fun_prologue_required
    && not (prologue_in_entry_block fundecl.fun_body)
  then compute_frame_at_labels fundecl.fun_body;
  let fun_body_start = current_output_pos () in
  emit_all ~first:true ~fallthrough:true fundecl.fun_body;
  X86_proc.peephole_optimize_from fun_body_start;
  let fun_body_end = current_output_pos () in
  (* The out-of-line code of allocations runs with the frame of the function. *)
  if
    !frame_required && (not !cfi_frame)
    && not (List.is_empty !call_gc_sites && List.is_empty !local_realloc_sites)
  then (
    keep_cfa_of_return_address ();
    D.cfi_def_cfa_offset ~bytes:(frame_size ());
    cfi_frame := true);
  List.iter emit_call_gc !call_gc_sites;
  List.iter emit_local_realloc !local_realloc_sites;
  let gc_jump_pads_end = current_output_pos () in
  emit_call_safety_errors ();
  emit_stack_realloc ();
  call_precedes := false;
  let fun_end = current_output_pos () in
  (* [record_for_expect_asm] runs after the trailing out-of-line code so the
     [%%expect_asm_full] variant can include it (e.g. the stack-realloc
     handler). For the plain variant the body still stops at [fun_body_end] and
     the gc-pad range is unchanged, so its output is identical. *)
  record_for_expect_asm ~name:fundecl.fun_name ~debug_info:fundecl.fun_dbg
    ~fun_body_start
    ~fun_body_end:(if !expect_asm_whole_function then fun_end else fun_body_end)
    ~gc_jump_pads_start:fun_body_end ~gc_jump_pads_end;
  (* This adjustment is relative to the CFA of the frame. Stack reallocation
     code ends with the CFA of its check. *)
  (if !frame_required && !cfi_frame && List.is_empty !stack_realloc
   then
     let n = frame_size () - 8 - if fp then 8 else 0 in
     if n <> 0 then D.cfi_adjust_cfa_offset ~bytes:(-n));
  (match fun_end_label with
  | Some l ->
    let end_label = label_to_asm_label ~section:Text l in
    D.define_label end_label;
    let start_label = L.create_label_for_local_symbol Text fundecl_sym in
    Emitaux.Dwarf_helpers.record_function_range ~function_symbol:fundecl_sym
      ~start_label ~end_label ~offset_past_end_label:None
  | None -> ());
  D.comment ("LLVM-MCA-END " ^ !function_name);
  D.cfi_endproc ();
  emit_function_type_and_size fundecl_sym;
  Emitted_counters.record
    (Option.iter (count_emitted_instructions ~fun_start ~fun_body_end ~fun_end))

(* Emission of data *)

let emit_data_item_actions : Emitaux.emit_data_item_actions =
  { global_maybe_protected;
    symbol_defined = add_def_symbol;
    symbol_used = add_used_symbol
  }

let data l =
  D.data ();
  D.align ~fill:Zero ~bytes:8;
  List.iter (Emitaux.emit_data_item emit_data_item_actions) l

(* Beginning / end of an assembly file *)

let reset_all () =
  X86_proc.reset_asm_code ();
  Emitaux.reset ();
  reset_debug_info ();
  (* PR#5603 *)
  reset_imp_table ();
  Probe_emission.reset ();
  reset_traps ();
  float_constants := [];
  sancov := Emit_sancov.create ();
  all_functions := []

let begin_assembly unix =
  reset_all ();
  if !Oxcaml_flags.internal_assembler && !Emitaux.binary_backend_available
  then X86_proc.register_internal_assembler (Internal_assembler.assemble unix);
  (* We initialize the new assembly directives. *)
  Asm_targets.Asm_label.initialize
    ~new_label:(fun () -> Cmm.new_label () |> Label.to_int)
    ~new_dwarf_label:(fun () -> Label.new_dwarf_label () |> Label.to_int);
  D.initialize ~big_endian:Arch.big_endian
    ~emit_assembly_comments:!Oxcaml_flags.dasm_comments
      (* As a first step, we emit by calling the corresponding x86 emit
         directives. *) ~emit:(fun d -> directive (Directive d));
  let code_begin = Cmm_helpers.make_symbol "code_begin" in
  let code_end = Cmm_helpers.make_symbol "code_end" in
  Emitaux.Dwarf_helpers.begin_dwarf ~code_begin ~code_end ~file_emitter;
  if is_win64 system
  then (
    D.extrn S.Predef.caml_call_gc;
    D.extrn S.Predef.caml_call_gc_sse;
    D.extrn S.Predef.caml_call_gc_avx;
    D.extrn S.Predef.caml_call_gc_avx512;
    D.extrn S.Predef.caml_c_call;
    D.extrn S.Predef.caml_allocN;
    D.extrn S.Predef.caml_allocN_sse;
    D.extrn S.Predef.caml_allocN_avx;
    D.extrn S.Predef.caml_allocN_avx512;
    D.extrn S.Predef.caml_alloc1;
    D.extrn S.Predef.caml_alloc1_sse;
    D.extrn S.Predef.caml_alloc1_avx;
    D.extrn S.Predef.caml_alloc1_avx512;
    D.extrn S.Predef.caml_alloc2;
    D.extrn S.Predef.caml_alloc2_sse;
    D.extrn S.Predef.caml_alloc2_avx;
    D.extrn S.Predef.caml_alloc2_avx512;
    D.extrn S.Predef.caml_alloc3;
    D.extrn S.Predef.caml_alloc3_sse;
    D.extrn S.Predef.caml_alloc3_avx;
    D.extrn S.Predef.caml_alloc3_avx512;
    D.extrn S.Predef.caml_ml_array_bound_error;
    D.extrn S.Predef.caml_ml_array_align_error;
    D.extrn S.Predef.caml_raise_exn);
  if !Clflags.dlcode || Arch.win64
  then (
    (* from amd64.S; could emit these constants on demand *)
    D.switch_to_section Sixteen_byte_literals;
    D.align ~fill:Zero ~bytes:16;
    D.define_symbol_label ~section:Sixteen_byte_literals S.Predef.caml_negf_mask;
    D.int64 0x8000000000000000L;
    D.int64 0L;
    D.align ~fill:Zero ~bytes:16;
    D.define_symbol_label ~section:Sixteen_byte_literals S.Predef.caml_absf_mask;
    D.int64 0x7FFFFFFFFFFFFFFFL;
    D.int64 0xFFFFFFFFFFFFFFFFL;
    D.define_symbol_label ~section:Sixteen_byte_literals
      S.Predef.caml_negf32_mask;
    D.int64 0x80000000L;
    D.int64 0L;
    D.align ~fill:Zero ~bytes:16;
    D.define_symbol_label ~section:Sixteen_byte_literals
      S.Predef.caml_absf32_mask;
    D.int64 0xFFFFFFFF7FFFFFFFL;
    D.int64 0xFFFFFFFFFFFFFFFFL);
  D.data ();
  emit_global_label ~section:Data "data_begin";
  emit_named_text_section code_begin;
  emit_global_label_for_symbol ~section:Text code_begin;
  if is_macosx system then I.nop ();
  (* PR#4690 *)
  Regs.Save_simd_regs.all
  |> List.iter (fun simd ->
      let sym = call_gc_local_sym ~simd in
      (match emit_cmm_symbol sym.sym_global sym.sym_name with
      | `Symbol sym -> D.define_symbol_label ~section:Text sym
      | `Label lbl -> D.define_label lbl);
      D.cfi_startproc ();
      let call_gc = global_gc_sym "caml_call_gc" ~simd in
      I.jmp (rel_plt call_gc);
      D.cfi_endproc ());
  ()

let make_stack_loc ~offset n (r : Reg.t) =
  (* Use "Outgoing" stack locations, instead of "Local", because [slot_offset]
     emits (Outgoing n) directly as offset [n] from the stack pointer, rather
     than a calculation relative to the stack frame, which is incorrect for
     naked floats (arising from live variables or unboxed probe arguments) in
     the wrapper's frame. *)
  let loc = Stack (Outgoing (offset + n)) in
  (* Manufacture stack entry with this register's type *)
  Reg.create_at_location r.typ loc

(* CR mshinwell: Not now, but after code review, it would be better to move this
   code so it's contiguous with the other probe code above. *)

(*= Calls to probe handler wrappers do not follow the standard calling
   convention for OCaml.  Instead, all registers are callee saved: the wrapper
   saves and restores all registers that are live across its (unique) call site.

   There is one wrapper per probe site in the code.  Probe wrappers can never
   be called from anywhere except their unique probe site, since they make
   assumptions about the layout of their caller's stack frame.  Probe wrappers
   create their own stack frames; these will be elided in OCaml backtraces
   but may be displayed in platform debuggers such as gdb.

   The current strategy for argument passing to a probe handler is to spill
   all arguments of the probe, plus all live registers, to stack and then
   reload the arguments into locations expected by the handler.
   This is gratuitously inefficient but easier to reason about correctness.
   This problem is a variation of the "sequentialization of a parallel
   assignment" problem, which admits an optimal and efficient solution.

   The stack layout of the wrapper, before the call to the handler, is as
   follows:
   |     ...    |
   |------------|<-- %rsp at probe site, 16-byte aligned by caller
   | ret        |
   |------------|
   | fp         | only present when Config.with_frame_pointers is true
   |------------|
   | live       | saved live registers
   |------------|
   | r15        | spill to use as a temporary for stack to stack move [2]
   |------------|
   | tmp        | spilled reg and stack arguments of the wrapper
   |------------|<-- 16-byte aligned [1]
   | stack args | arguments passed to handler on the stack (size in loc_offset)
   |------------|<-- %rsp at the call from wrapper to handler, 16-byte aligned

   [1] To ensure that the stack before the call from the wrapper to the handler
   is 16-byte aligned, we align this explicitly. It is a little wasteful,
   but reuses the calculation made by [Proc.loc_arguments].

   [2] Stack to stack moves are only used for probe arguments. An unboxed
   float or mask is copied through r15 as well, as one word, so no temporary
   register of another class is needed. Vectors are not supported there.
*)

let size_of_regs regs =
  Array.fold_right
    (fun r acc ->
      match r.Reg.typ with
      | Int | Addr | Val | Static_block | Code_pointer
      | Out_of_heap_data_pointer ->
        acc + size_int
      | Float | Float32 ->
        (* Float32 slots still take up a full word *)
        acc + size_float
      | Vec128 | Valx2 -> acc + size_vec128
      | Vec256 -> acc + size_vec256
      | Vec512 -> acc + size_vec512
      | Mask -> acc + size_int)
    regs 0

let stack_locations ~offset regs =
  let _, locs =
    Array.fold_right
      (fun r (n, offsets) ->
        let next =
          n
          +
          match r.Reg.typ with
          | Int | Val | Addr | Static_block | Code_pointer
          | Out_of_heap_data_pointer ->
            size_int
          | Float | Float32 ->
            (* Float32 slots still take up a full word *)
            size_float
          | Vec128 | Valx2 -> size_vec128
          | Vec256 -> size_vec256
          | Vec512 -> size_vec512
          | Mask -> size_int
        in
        next, make_stack_loc n r ~offset :: offsets)
      regs (0, [])
  in
  locs |> Array.of_list

let emit_probe_handler_wrapper (p : Probe_emission.probe) =
  let wrap_label = probe_handler_wrapper_name p.probe_label in
  let probe_name = p.probe_name in
  let handler_code_sym = p.probe_handler_code_sym in
  (*= Restore stack frame info as it was at the probe site, so we can easily
     refer to slots in the corresponding frame.  (As per the comment above,
     recall that the wrapper does however have its own frame.) *)
  frame_required := true;
  stack_offset := p.stack_offset;
  Stack_class.Tbl.copy_values ~from:p.num_stack_slots ~to_:num_stack_slots;
  (* Account for the return address that is now pushed on the stack. *)
  stack_offset := !stack_offset + 8;
  (* Emit function entry code *)
  D.comment (Printf.sprintf "probe %s %s" probe_name handler_code_sym);
  emit_named_text_section (S.encode wrap_label);
  D.align ~fill:Nop ~bytes:16;
  D.define_symbol_label ~section:Text wrap_label;
  D.cfi_startproc ();
  if fp
  then (
    push rbp;
    cfi_rbp_saved ();
    I.mov rsp rbp);
  (*= Prepare to call the handler: calculate and allocate stack space.
     Compute the size of stack slots for all live hard registers. *)
  let live =
    Reg.Set.elements p.probe_insn.live
    |> List.filter Reg.is_reg |> Array.of_list
  in
  let live_offset = size_of_regs live in
  (* Compute the size of stack slots for spilling all arguments of the probe. *)
  let aux_offset =
    8
    (* for saving r15 *)
  in
  let tmp_offset = size_of_regs p.probe_insn.arg in
  let loc_args, loc_offset = Proc.loc_arguments (Reg.typv p.probe_insn.arg) in
  (*= Ensure the stack is aligned.
     Assuming that the stack at the probe site is 16-byte aligned,
     [loc_arguments] ensures that [loc_offset] is 16-byte aligned.
     All temporaries are 8 bytes long, the return address is already pushed,
     and optionally the frame pointer is already pushed on the stack. *)
  let wrapper_frame_size k = 8 + (if fp then 8 else 0) + k in
  let k = live_offset + aux_offset + tmp_offset + loc_offset in
  assert (k mod 8 = 0);
  let padding = if wrapper_frame_size k mod 16 = 0 then 0 else 8 in
  let n = k + padding in
  (* Allocate stack space. The wrapper calls the handler, so with stack checks
     it checks the stack whatever the size of its frame, as a function that
     makes a call does. *)
  clear_stack_realloc ();
  if Config.no_stack_checks
  then (
    if Domainstate.stack_guard_stride > 0 && n >= Domainstate.stack_guard_stride
    then emit_stack_probes ~size_in_bytes:n ~save_registers:true)
  else
    (* The arguments of the probe are still in their registers. *)
    emit_stack_check ~size_in_bytes:n ~save_registers:true
      ~save_simd:
        (must_save_simd_regs
           (Reg.add_set_array p.probe_insn.live p.probe_insn.arg))
      ~cfa_offset:(if fp then 16 else 8)
      ~rbp_saved:fp;
  emit_stack_offset n;
  (* Save all live hard registers *)
  let offset = aux_offset + tmp_offset + loc_offset in
  let saved_live = stack_locations ~offset live in
  Array.iteri (fun i reg -> move_wrapper_slot reg saved_live.(i)) live;
  (* Spill r15 to free it to be used as a temporary register for stack to stack
     copying. *)
  let offset = tmp_offset + loc_offset in
  let saved_r15 = make_stack_loc 0 Reg.dummy ~offset in
  I.mov r15 (reg saved_r15);
  (* Spill all arguments of the probe. Some of these may already be on the
     stack, in which case a temporary is used for the move. *)
  let saved_args = stack_locations ~offset:loc_offset p.probe_insn.arg in
  Array.iteri
    (fun i reg -> move_allowing_stack_to_stack reg saved_args.(i))
    p.probe_insn.arg;
  (* Load probe arguments to correct locations for the handler *)
  Array.iteri
    (fun i reg -> move_allowing_stack_to_stack saved_args.(i) reg)
    loc_args;
  (* Reload spilled registers used as temporaries *)
  I.mov (reg saved_r15) r15;
  (* Emit call to handler *)
  add_used_symbol handler_code_sym;
  emit_call (Cmm.global_symbol ~ty:Cmm.typ_code_pointer handler_code_sym);
  (* Record a frame description for the wrapper *)
  let label = Cmm.new_label () in
  let live_offset =
    Array.fold_right
      (fun (r : Reg.t) acc ->
        match (r.loc : Reg.location) with
        | Stack (Outgoing k) -> (
          match r.typ with
          | Val -> k :: acc
          | Int | Static_block | Code_pointer | Out_of_heap_data_pointer | Float
          | Vec128 | Vec256 | Vec512 | Mask | Float32 ->
            acc
          | Valx2 -> k :: (k + Arch.size_addr) :: acc
          | Addr -> Misc.fatal_errorf "bad GC root %a" Printreg.reg r)
        | Stack (Incoming _ | Reg.Local _ | Domainstate _) | Reg _ | Unknown ->
          assert false)
      saved_live []
  in
  record_frame_descr ~label ~frame_size:(wrapper_frame_size n) ~live_offset
    (Dbg_other Debuginfo.none);
  D.define_label (label_to_asm_label ~section:Text label);
  (* After the probe handler has finished executing, restore all live registers
     and free stack space. *)
  Array.iteri (fun i reg -> move_wrapper_slot saved_live.(i) reg) live;
  emit_stack_offset (-n);
  if fp then pop rbp;
  I.ret ();
  if not Config.no_stack_checks
  then (
    (* The stack check is made once the frame pointer is pushed. *)
    if fp then D.cfi_adjust_cfa_offset ~bytes:8;
    emit_stack_realloc ());
  D.cfi_endproc ();
  emit_function_type_and_size wrap_label

let emit_trap_notes () =
  (* Don't emit trap notes on windows and macos systems *)
  let is_system_supported =
    match system with
    | S_macosx -> false (* can be supported with a symbol *)
    | S_gnu | S_solaris | S_linux_elf | S_bsd_elf | S_beos | S_linux -> true
    | S_cygwin | S_mingw | S_mingw64 | S_win64 | S_win32 | S_unknown -> false
    | S_freebsd | S_netbsd | S_openbsd ->
      (* Probably works, as these are ELF-based, but untested. *)
      false
  in
  let emit_labels list =
    List.iter (fun l -> D.label l) list;
    D.int64 0L
  in
  let emit_desc () =
    D.symbol S.Predef.stapsdt_base;
    emit_labels (L.Set.elements traps.enter_traps);
    emit_labels traps.push_traps;
    emit_labels traps.pop_traps
  in
  if
    is_system_supported && !Arch.trap_notes
    && not (L.Set.is_empty traps.enter_traps)
  then (
    D.switch_to_section Note_ocaml_eh;
    Emitaux.emit_elf_note ~section:Note_ocaml_eh ~owner:"OCaml" ~typ:1l
      ~emit_desc;
    (* Reuse stapsdt base section for calculating addresses after prelinking *)
    Emitaux.emit_stapsdt_base_section ();
    (* Switch back to Data section *)
    D.data ())

let end_assembly () =
  if not (Misc.Stdlib.List.is_empty !float_constants)
  then (
    D.switch_to_section Eight_byte_literals;
    D.align ~fill:Zero ~bytes:8;
    List.iter (fun (cst, lbl) -> emit_float_constant cst lbl) !float_constants);
  if not (Misc.Stdlib.List.is_empty !vec128_constants)
  then (
    D.switch_to_section Sixteen_byte_literals;
    D.align ~fill:Zero ~bytes:16;
    List.iter (fun (cst, lbl) -> emit_vec128_constant cst lbl) !vec128_constants);
  if not (Misc.Stdlib.List.is_empty !vec256_constants)
  then (
    D.switch_to_section Thirtytwo_byte_literals;
    D.align ~fill:Zero ~bytes:32;
    List.iter (fun (cst, lbl) -> emit_vec256_constant cst lbl) !vec256_constants);
  if not (Misc.Stdlib.List.is_empty !vec512_constants)
  then (
    D.switch_to_section Sixtyfour_byte_literals;
    D.align ~fill:Zero ~bytes:64;
    List.iter (fun (cst, lbl) -> emit_vec512_constant cst lbl) !vec512_constants);
  Emit_sancov.emit_data !sancov ~add_def_symbol ~emit_call;
  (* Emit probe handler wrappers *)
  List.iter emit_probe_handler_wrapper (Probe_emission.get_probes ());
  emit_named_text_section (Cmm_helpers.make_symbol "jump_tables");
  emit_jump_tables ();
  let code_end = Cmm_helpers.make_symbol "code_end" in
  emit_named_text_section code_end;
  if is_macosx system then I.nop ();
  (* suppress "ld warning: atom sorting error" *)
  emit_global_label_for_symbol ~section:Text code_end;
  emit_imp_table ~section:Text ();
  D.data ();
  D.int64 0L;
  (* PR#6329 *)
  emit_global_label ~section:Data "data_end";
  D.int64 0L;
  D.switch_to_section Read_only_data;
  D.align ~fill:Zero ~bytes:8;
  (* PR#7591 *)
  emit_global_label ~section:Read_only_data "frametable";
  (* MASM can't assemble computed ULEB128 constants, so can't do short frame
     descriptors *)
  Emitaux.disable_short_descriptors := X86_proc.masm;
  (* The binary emitter keeps the strings inline in the frametable section:
     same-section label differences need no relocations. *)
  let debug_strings_section : Asm_targets.Asm_section.t =
    if Option.is_some !X86_proc.internal_assembler
    then Read_only_data
    else Debuginfo_strings
  in
  (* CR sspies: Share the [emit_frames] code with the Arm backend. *)
  emit_frames ~debug_strings_section
    { efa_code_label =
        (fun l ->
          let l = label_to_asm_label ~section:Text l in
          D.label l);
      efa_data_label =
        (fun l ->
          let l = label_to_asm_label ~section:Data l in
          D.label l);
      efa_i8 = (fun n -> D.int8 n);
      efa_i16 = (fun n -> D.int16 n);
      efa_i32 = (fun n -> D.int32 n);
      efa_u8 = (fun n -> D.uint8 n);
      efa_u16 = (fun n -> D.uint16 n);
      efa_u32 = (fun n -> D.uint32 n);
      efa_word = (fun n -> D.targetint (Targetint.of_int_exn n));
      efa_align = (fun n -> D.align ~fill:Zero ~bytes:n);
      efa_label_rel =
        (fun lbl ofs ->
          let lbl = label_to_asm_label ~section:Read_only_data lbl in
          let ofs = Targetint.of_int32 ofs in
          D.between_this_and_label_offset_32bit_expr ~upper:lbl
            ~offset_upper:ofs);
      efa_label_delta =
        (fun upper lower ->
          (* The return-address labels live in the text section. *)
          let upper = label_to_asm_label ~section:Text upper in
          let lower = label_to_asm_label ~section:Text lower in
          D.delta_uleb128 ~upper ~lower);
      efa_def_label =
        (fun l ->
          let lbl = label_to_asm_label ~section:Read_only_data l in
          D.define_label lbl)
    };
  let frametable_sym = S.create_global (Cmm_helpers.make_symbol "frametable") in
  D.size frametable_sym;
  D.data ();
  Probe_emission.emit_probe_notes ~add_def_symbol;
  emit_trap_notes ();
  D.mark_stack_non_executable ();
  (* Note that [mark_stack_non_executable] switches the section on Linux. *)
  if is_win64 system
  then (
    D.comment "External functions";
    String.Set.iter
      (fun s ->
        if not (String.Set.mem s !symbols_defined)
        then D.extrn (S.create_global s))
      !symbols_used;
    symbols_used := String.Set.empty;
    symbols_defined := String.Set.empty);
  let asm =
    if !X86_proc.create_asm_file
    then
      Some
        ((if X86_proc.masm then X86_masm.generate_asm else X86_gas.generate_asm)
           !Emitaux.output_channel)
    else None
  in
  if not !Oxcaml_flags.internal_assembler
  then Emitaux.Dwarf_helpers.emit_dwarf ();
  invoke_expect_asm_callbacks ();
  X86_proc.generate_code asm;
  (* The internal assembler does not work if reset_all is called here *)
  if not !Oxcaml_flags.internal_assembler then reset_all ()
