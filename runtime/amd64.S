/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           */
/*                                                                        */
/*   Copyright 2003 Institut National de Recherche en Informatique et     */
/*     en Automatique.                                                    */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

/* Asm part of the runtime system, AMD64 processor */
/* Must be preprocessed by cpp */

/* PIC mode support based on contribution by Paul Stravers (see PR#4795) */

#define CAML_INTERNALS

#include "caml/m.h"
#include "caml/asm.h"
#include "caml/asm_offsets.h"

#if defined(SYS_macosx)

#define CAMLSEP(x,y) caml_##x##__##y
#define LBL(x) L##x
#define G(r) _##r
#define GREL(r) _##r@GOTPCREL
#define GCALL(r) _##r
#define TEXT_SECTION(name) .text
#define FUNCTION_ALIGN 2
#define EIGHT_ALIGN 3
#define SIXTEEN_ALIGN 4
#define FUNCTION(name) \
        .globl G(name); \
        .align FUNCTION_ALIGN; \
G(name):

#elif defined(SYS_mingw64) || defined(SYS_cygwin)

#define CAMLSEP(x,y) caml_##x##__##y
#define LBL(x) .L##x
#define G(r) r
#undef  GREL
#define GCALL(r) r
#define TEXT_SECTION(name)
#define FUNCTION_ALIGN 4
#define EIGHT_ALIGN 8
#define SIXTEEN_ALIGN 16
#define FUNCTION(name) \
        TEXT_SECTION(G(name)); \
        .globl G(name); \
        .align FUNCTION_ALIGN; \
G(name):

#else /* Unix-like operating systems using ELF binaries */

#define CAMLSEP(x,y) caml_##x##__##y
#define LBL(x) .L##x
#define G(r) r
#define GREL(r) r@GOTPCREL
#define GCALL(r) r@PLT
#if defined(FUNCTION_SECTIONS)
#define TEXT_SECTION(name) .section .text.caml.##name,"ax",%progbits
#else
#define TEXT_SECTION(name)
#endif
#define FUNCTION_ALIGN 4
#define EIGHT_ALIGN 8
#define SIXTEEN_ALIGN 16
#define FUNCTION(name) \
        TEXT_SECTION(G(name)); \
        .globl G(name); \
        TYPE_DIRECTIVE(G(name),@function); \
        .align FUNCTION_ALIGN; \
G(name):

#endif

#define OBJECT(name) \
        .globl G(name); \
        .align EIGHT_ALIGN; \
G(name):

#define END_FUNCTION(name) \
        SIZE_DIRECTIVE(G(name))
#define END_OBJECT(name) \
        TYPE_DIRECTIVE(G(name),@object) \
        SIZE_DIRECTIVE(G(name))

#ifdef WITH_FRAME_POINTERS
#define FRAME_POINTER_SIZE   8
#else
#define FRAME_POINTER_SIZE   0
#endif

#define RETADDR_ENTRY_SIZE   (FRAME_POINTER_SIZE + 8) /* fp? + retaddr */

#ifdef WITH_FRAME_POINTERS
#define ENTER_FUNCTION                      \
        pushq   %rbp; CFI_ADJUST(8); CFI_OFFSET(rbp, -16); \
        movq    %rsp, %rbp;
#define LEAVE_FUNCTION                      \
        popq    %rbp; CFI_ADJUST(-8);
#else
#define ENTER_FUNCTION
#define LEAVE_FUNCTION
#endif

#define STACK_RETADDR_OFFSET(reg, ofs)  \
                            (FRAME_POINTER_SIZE + ofs)(reg)
#define STACK_RETADDR(reg)  STACK_RETADDR_OFFSET(reg, 0)
#define STACK_ARG_1(reg)    STACK_RETADDR_OFFSET(reg, 8)
#define STACK_ARG_2(reg)    STACK_RETADDR_OFFSET(reg, 16)


#ifdef DEBUG
#define CHECK_STACK_ALIGNMENT \
        test $0xf, %rsp; jz 9f; int3; 9:
#define IF_DEBUG(...) __VA_ARGS__
#else
#define CHECK_STACK_ALIGNMENT
#define IF_DEBUG(...)
#endif

#define Stack_cont_last_fiber    Stack_cont_last_fiber_offset
#define Stack_sp                 Stack_sp_offset
#define Stack_exception          Stack_exception_offset
#define Stack_handler            Stack_handler_offset
#define Stack_handler_from_cont  Stack_handler_from_cont_offset
#define Stack_id                 Stack_id_offset
#define Stack_local_sp           Stack_local_sp_offset
#define Stack_local_top          Stack_local_top_offset
#define Stack_local_limit        Stack_local_limit_offset
#define Stack_tls_state          Stack_tls_state_offset
#define Stack_idled_from_high    Stack_idled_from_high_offset
#define Stack_dirty_minor_cycle  Stack_dirty_minor_cycle_offset
#define Stack_mark_cycle         Stack_mark_cycle_offset
#define Handler_value            Handler_value_offset
#define Handler_exception        Handler_exception_offset
#define Handler_effect           Handler_effect_offset
#define Handler_parent           Handler_parent_offset
#define Handler_apply            Handler_apply_offset
#define Handler_is_handled       Handler_is_handled_offset
#define Cstack_stack             Cstack_stack_offset
#define Cstack_sp                Cstack_sp_offset
#define Cstack_prev              Cstack_prev_offset
#define Cstack_async_exn_handler Cstack_async_exn_handler_offset

#if defined(SYS_mingw64) || defined (SYS_cygwin)
#error "Asynchronous exceptions support for Windows isn't finished"
#endif

/* Continuation values
 *
 * A continuation is a two or three word object:
 *
 * - The first field points to a fiber. That fiber will point to
 *   its parent at Handler_parent(Stack_handler(f))
 * - The second field points to the last fiber in the linked-list formed by the
 *   parent pointer
 * - The third field, if present, points to a [gc_regs] struct for a
 *   continuation produced by a preemption
 */
#define Cont_last_fiber 0
#define Cont_gc_regs    8

/******************************************************************************/
/* OCaml values */
/******************************************************************************/

#define WOSIZE_BLOCK_VAL(src, dst) \
  movq -8(src), dst; \
  shrq $10, dst

/******************************************************************************/
/* DWARF */
/******************************************************************************/

/* These amd64-specific register numbers are taken from
   Fig. 3.36 ("DWARF Register Number Mapping") of:

     System V Application Binary Interface
     AMD64 Architecture Processor Supplement
     Version 1.0
     https://github.com/hjl-tools/x86-psABI/wiki/x86-64-psABI-1.0.pdf */

#define DW_CFA_def_cfa_expression 0x0f
#define DW_REG_rbp                6
#define DW_REG_rsp                7
#define DW_REG_r13                13
#define DW_REG_r14                14
#define DW_OP_breg                0x70
#define DW_OP_deref               0x06
#define DW_OP_plus_uconst         0x23

/* The operand of DW_OP_breg is a signed LEB128, so a single byte can only
   encode -64..63: larger non-negative offsets silently decode as negative.
   SLEB128_2 always uses two bytes, which is valid for 0..8191; each use must
   be guarded by an assembly-time range check. */
#define SLEB128_2(x) (((x) & 0x7f) | 0x80), (((x) >> 7) & 0x7f)

/******************************************************************************/
/* Unrolled iteration. */
/******************************************************************************/
#define DO_0_7(X) \
X(0) X(1) X(2) X(3) X(4) X(5) X(6) X(7)

#define DO_0_15(X) \
DO_0_7(X) X(8) X(9) X(10) X(11) X(12) X(13) X(14) X(15)

#define DO_0_31(X) \
DO_0_15(X) \
X(16) X(17) X(18) X(19) X(20) X(21) X(22) X(23) X(24) X(25) X(26) X(27) X(28) X(29) X(30) X(31)


/******************************************************************************/
/* Access to the current domain state block. */
/******************************************************************************/

#define CAML_CONFIG_H_NO_TYPEDEFS
#include "../runtime/caml/config.h"     /* for caml_assert_stack_invariants */

        .set    domain_curr_field, 0
#define DOMAIN_STATE(c_type, name) \
        .equ    domain_field_caml_##name, domain_curr_field ; \
        .set    domain_curr_field, domain_curr_field + 1
#include "../runtime/caml/domain_state.tbl"
#undef DOMAIN_STATE

#define Caml_state(var) (8*domain_field_caml_##var)(%r14)

/* Load address of global [label] in register [dst]. */
#if defined(__PIC__) && !defined(SYS_mingw64) && !defined(SYS_cygwin)
#define LEA_VAR(label,dst) \
        movq    GREL(label)(%rip), dst
#else
#define LEA_VAR(label,dst) \
        leaq    G(label)(%rip), dst
#endif

/******************************************************************************/
/* Stack switching operations */
/******************************************************************************/

/* Switch from OCaml to C stack. Clobbers %r10, %r11.

   If a C function is called which might call back into OCaml,
   then nothing may be pushed to the C stack between SWITCH_OCAML_TO_C
   and the next call on the C stack. (This is to ensure frame pointers
   are correctly maintained if the stack is reallocated) */
#ifdef ASM_CFI_SUPPORTED
#define SWITCH_OCAML_TO_C_CFI                                   \
        CFI_REMEMBER_STATE;                                     \
          /* %rsp points to the c_stack_link. */                \
        .cfi_escape DW_CFA_def_cfa_expression, 5,               \
           DW_OP_breg + DW_REG_rsp, Cstack_sp, DW_OP_deref,     \
           DW_OP_plus_uconst, RETADDR_ENTRY_SIZE
#else
#define SWITCH_OCAML_TO_C_CFI
#endif
#define SWITCH_OCAML_TO_C                                  \
    /* Fill in Caml_state->current_stack->sp */            \
        movq    Caml_state(current_stack), %r10;           \
        movq    %rsp, Stack_sp(%r10);                      \
    /* No need to update Stack_local_sp: if the runtime    \
       needs this value, it will copy it out of            \
       Caml_state first (see caml_refresh_locals). */      \
    /* Fill in Caml_state->c_stack */                      \
        movq    Caml_state(c_stack), %r11;                 \
        movq    %rsp, Cstack_sp(%r11);                     \
        movq    %r10, Cstack_stack(%r11);                  \
    /* Switch to C stack */                                \
        movq    %r11, %rsp;                                \
        SWITCH_OCAML_TO_C_CFI

/* Switch from C to OCaml stack.  Clobbers %r11. */
#define SWITCH_C_TO_OCAML                                           \
    /* Assert that %rsp == Caml_state->c_stack &&
        Caml_state->c_stack->sp == Caml_state->current_stack->sp */ \
        IF_DEBUG(cmpq %rsp, Caml_state(c_stack); je 8f; int3; 8:    \
                 movq Caml_state(current_stack), %r11;              \
                 movq Stack_sp(%r11), %r11;                         \
                 cmpq %r11, Cstack_sp(%rsp); je 8f; int3; 8:)       \
        movq    Cstack_sp(%rsp), %rsp;                              \
        CFI_RESTORE_STATE

/* Load Caml_state->exn_handler into %rsp and restores prior exn_handler.
   Clobbers %r11. */
#define RESTORE_EXN_HANDLER_OCAML              \
        movq    Caml_state(exn_handler), %rsp; \
        CFI_DEF_CFA_REGISTER(DW_REG_rsp);      \
        CFI_DEF_CFA_OFFSET(16);                \
        leaq    Caml_state(exn_handler), %r11; \
        popq    (%r11); CFI_ADJUST(-8)


/* Flush the per-thread cache of dynamic binding values. Clobbers `reg`. */

#define FLUSH_DYNAMIC_CACHE(reg)                    \
        movq    Caml_state(dynamic_bindings), reg; \
        movq    $0, (Dynamic_cache + 0*Dynamic_binding_size + Dynamic_binding_var)(reg) ; \
        movq    $0, (Dynamic_cache + 1*Dynamic_binding_size + Dynamic_binding_var)(reg) ; \
        movq    $0, (Dynamic_cache + 2*Dynamic_binding_size + Dynamic_binding_var)(reg) ; \
        movq    $0, (Dynamic_cache + 3*Dynamic_binding_size + Dynamic_binding_var)(reg) ; \
        movq    $0, (Dynamic_cache + 4*Dynamic_binding_size + Dynamic_binding_var)(reg) ; \
        movq    $0, (Dynamic_cache + 5*Dynamic_binding_size + Dynamic_binding_var)(reg) ; \
        movq    $0, (Dynamic_cache + 6*Dynamic_binding_size + Dynamic_binding_var)(reg) ; \
        movq    $0, (Dynamic_cache + 7*Dynamic_binding_size + Dynamic_binding_var)(reg)

/* See [caml_tls_update_cache]: set (Caml_state->tls_state) to the nearest TLS.
   Must occur after switching stacks. Clobbers reg_stk and reg_tmp. */

#define UPDATE_TLS_CACHE(reg_stk, reg_tmp)          \
9:      movq    Stack_tls_state(reg_stk), reg_tmp;  \
        testq   reg_tmp, reg_tmp;                   \
        jnz     8f;                                 \
        movq    Stack_handler(reg_stk), reg_stk;    \
        movq    Handler_parent(reg_stk), reg_stk;   \
        jmp     9b;                                 \
8:      movq    reg_tmp, Caml_state(tls_state)

/* When ThreadSanitizer instrumentation is enabled, the code must call
   the C functions __tsan_func_entry and __tsan_func_exit to signal
   function entries and exits. They follow the x86_64 calling
   convention of the platform. For efficiency reasons, we don't always
   save all caller-saved registers before calling them, but only the
   registers in use. */

/* Calls __tsan_func_entry on the current return address. [offset] is the
   distance from the current stack pointer to the saved return address, in
   bytes. May clobber all caller-saved registers. */
#if defined(WITH_THREAD_SANITIZER)
#define TSAN_ENTER_FUNCTION(offset)                             \
        /* arg 1: pc of raise */                                \
        movq    STACK_RETADDR_OFFSET(%rsp, offset), C_ARG_1;    \
        SWITCH_OCAML_TO_C;                                      \
        C_call  (GCALL(__tsan_func_entry));                     \
        SWITCH_C_TO_OCAML;

/* Calls __tsan_func_exit. May clobber all caller-saved registers. */
#define TSAN_EXIT_FUNCTION                                      \
        SWITCH_OCAML_TO_C;                                      \
        movq    $0, C_ARG_1;                                    \
        C_call  (GCALL(__tsan_func_exit));                      \
        SWITCH_C_TO_OCAML;
#else
#define TSAN_ENTER_FUNCTION(offset)
#define TSAN_EXIT_FUNCTION
#endif

/* Switch between OCaml stacks. Clobbers %r12.
   Expects old stack in %rsi and target stack in %r10.
   Leaves old stack in %rsi and target stack in %r10. */
#define SWITCH_OCAML_STACKS                               \
        ENTER_FUNCTION                                    \
    /* Save OCaml SP and exn_handler in the stack info */ \
        movq    %rsp, Stack_sp(%rsi);                     \
        movq    Caml_state(exn_handler), %r12;            \
        movq    %r12, Stack_exception(%rsi);              \
    /* Save any local allocations state from Caml_state   \
       which the OCaml code might have changed. */        \
        movq    Caml_state(local_sp), %r12;               \
        movq    %r12, Stack_local_sp(%rsi);               \
    /* switch stacks */                                   \
        movq    %r10, Caml_state(current_stack);          \
        movq    Stack_sp(%r10), %rsp;                     \
        CFI_DEF_CFA_OFFSET(8);                            \
    /* restore exn_handler for new stack */               \
        movq    Stack_exception(%r10), %r12;              \
        movq    %r12, Caml_state(exn_handler);            \
    /* Restore all local allocations state, since this    \
       is now a different stack */                        \
        movq    Stack_local_sp(%r10), %r12;               \
        movq    %r12, Caml_state(local_sp);               \
        movq    Stack_local_top(%r10), %r12;              \
        movq    %r12, Caml_state(local_top);              \
        movq    Stack_local_limit(%r10), %r12;            \
        movq    %r12, Caml_state(local_limit);            \
        LEAVE_FUNCTION

/* Updates the oldest saved frame pointer in the target fiber.

   A fiber stack may need to grow, causing the reallocation of the entire fiber,
   including stack_info and stack_handler structures.
   caml_try_realloc_stack will not be able to update the linked list of
   frame-pointers if it has been split (ie, in a continuation).
   the resume primitives and caml_reperform use this macro to update the oldest
   saved rbp
   (highest one in the stack) in case the fiber was reallocated to reattach the
   frame-pointer linked list.

   REG: Stack_handler(target_fiber)

   The frame pointer will be pushed into the stack immediately after these
   instructions. The offset of the oldest saved rbp in a fiber from the stack
   handler is 48 = 4 words (caml_runstack) + 2 words (rip and rbp).
   */
#ifdef WITH_FRAME_POINTERS
#define UPDATE_BASE_POINTER(REG)                          \
        leaq    -8(%rsp), %r11;                           \
        movq    %r11, -48(REG)
#else
#define UPDATE_BASE_POINTER(REG)
#endif

/******************************************************************************/
/* Save and restore all callee-save registers on stack.
   Keep the stack 16-aligned. */
/******************************************************************************/

#if defined(SYS_mingw64) || defined(SYS_cygwin)

/* Win64 API: callee-save regs are rbx, rbp, rsi, rdi, r12-r15, xmm6-xmm15 */

// CR-someday mslater: support wider SIMD on Windows

#define PUSH_CALLEE_SAVE_REGS                               \
        pushq   %rbx; CFI_ADJUST (8); CFI_OFFSET(rbx, -16); \
        pushq   %rbp; CFI_ADJUST (8); CFI_OFFSET(rbp, -24); \
                    /* Allows debugger to walk the stack */ \
        pushq   %rsi; CFI_ADJUST (8); CFI_OFFSET(rsi, -32); \
        pushq   %rdi; CFI_ADJUST (8); CFI_OFFSET(rdi, -40); \
        pushq   %r12; CFI_ADJUST (8); CFI_OFFSET(r12, -48); \
        pushq   %r13; CFI_ADJUST (8); CFI_OFFSET(r13, -56); \
        pushq   %r14; CFI_ADJUST (8); CFI_OFFSET(r14, -64); \
        pushq   %r15; CFI_ADJUST (8); CFI_OFFSET(r15, -72); \
        subq    $(10*16), %rsp; CFI_ADJUST (10*16);         \
        movupd  %xmm6, 0*16(%rsp);                          \
        movupd  %xmm7, 1*16(%rsp);                          \
        movupd  %xmm8, 2*16(%rsp);                          \
        movupd  %xmm9, 3*16(%rsp);                          \
        movupd  %xmm10, 4*16(%rsp);                         \
        movupd  %xmm11, 5*16(%rsp);                         \
        movupd  %xmm12, 6*16(%rsp);                         \
        movupd  %xmm13, 7*16(%rsp);                         \
        movupd  %xmm14, 8*16(%rsp);                         \
        movupd  %xmm15, 9*16(%rsp)

#define POP_CALLEE_SAVE_REGS                                \
        movupd  0*16(%rsp), %xmm6;                          \
        movupd  1*16(%rsp), %xmm7;                          \
        movupd  2*16(%rsp), %xmm8;                          \
        movupd  3*16(%rsp), %xmm9;                          \
        movupd  4*16(%rsp), %xmm10;                         \
        movupd  5*16(%rsp), %xmm11;                         \
        movupd  6*16(%rsp), %xmm12;                         \
        movupd  7*16(%rsp), %xmm13;                         \
        movupd  8*16(%rsp), %xmm14;                         \
        movupd  9*16(%rsp), %xmm15;                         \
        addq    $(10*16), %rsp; CFI_ADJUST (-10*16);        \
        popq    %r15; CFI_ADJUST(-8); CFI_SAME_VALUE(r15);  \
        popq    %r14; CFI_ADJUST(-8); CFI_SAME_VALUE(r14);  \
        popq    %r13; CFI_ADJUST(-8); CFI_SAME_VALUE(r13);  \
        popq    %r12; CFI_ADJUST(-8); CFI_SAME_VALUE(r12);  \
        popq    %rdi; CFI_ADJUST(-8); CFI_SAME_VALUE(rdi);  \
        popq    %rsi; CFI_ADJUST(-8); CFI_SAME_VALUE(rsi);  \
        popq    %rbp; CFI_ADJUST(-8); CFI_SAME_VALUE(rbp);  \
        popq    %rbx; CFI_ADJUST(-8); CFI_SAME_VALUE(rbx)

#define CALLEE_SAVE_REGS_SIZE (8 * 8 + 10 * 16)

#else

/* Unix API: callee-save regs are rbx, rbp, r12-r15 */

#define PUSH_CALLEE_SAVE_REGS \
        pushq   %rbx; CFI_ADJUST(8); CFI_OFFSET(rbx, -16); \
        pushq   %rbp; CFI_ADJUST(8); CFI_OFFSET(rbp, -24); \
        pushq   %r12; CFI_ADJUST(8); CFI_OFFSET(r12, -32); \
        pushq   %r13; CFI_ADJUST(8); CFI_OFFSET(r13, -40); \
        pushq   %r14; CFI_ADJUST(8); CFI_OFFSET(r14, -48); \
        pushq   %r15; CFI_ADJUST(8); CFI_OFFSET(r15, -56)

#define POP_CALLEE_SAVE_REGS \
        popq    %r15; CFI_ADJUST(-8); CFI_SAME_VALUE(r15); \
        popq    %r14; CFI_ADJUST(-8); CFI_SAME_VALUE(r14); \
        popq    %r13; CFI_ADJUST(-8); CFI_SAME_VALUE(r13); \
        popq    %r12; CFI_ADJUST(-8); CFI_SAME_VALUE(r12); \
        popq    %rbp; CFI_ADJUST(-8); CFI_SAME_VALUE(rbp); \
        popq    %rbx; CFI_ADJUST(-8); CFI_SAME_VALUE(rbx)

#define CALLEE_SAVE_REGS_SIZE (6 * 8)

#endif

#define C_call(target) CHECK_STACK_ALIGNMENT; call target

/******************************************************************************/
/* Registers holding arguments of C functions. */
/******************************************************************************/

#if defined(SYS_mingw64) || defined(SYS_cygwin)
#define C_ARG_1 %rcx
#define C_ARG_2 %rdx
#define C_ARG_3 %r8
#define C_ARG_4 %r9
#else
#define C_ARG_1 %rdi
#define C_ARG_2 %rsi
#define C_ARG_3 %rdx
#define C_ARG_4 %rcx
#endif

        .text

#if defined(FUNCTION_SECTIONS)
/* The section names, and matching symbols, caml_hot__code_begin and
   caml_hot__code_end are used by OCamlFDO. They need to match each
   other, have C linkage names, and match the hard-wired names in OCamlFDO.
*/

        TEXT_SECTION(caml_hot__code_begin)
        .globl  G(caml_hot__code_begin)
G(caml_hot__code_begin):

        TEXT_SECTION(caml_hot__code_end)
        .globl  G(caml_hot__code_end)
G(caml_hot__code_end):
#endif

/******************************************************************************/
/* text section */
/******************************************************************************/

/* Allocation functions and GC interface.
   Referenced from C code in runtime/startup_nat.c */

        TEXT_SECTION(caml_system__code_begin)
        .globl  G(caml_system__code_begin)
G(caml_system__code_begin):
        ret  /* just one instruction, so that debuggers don't display
        caml_system__code_begin instead of caml_call_gc */

/******************************************************************************/
/* Allocation */
/******************************************************************************/

#define GC_REGS_NO 0
#define GC_REGS_XMM 1
#define GC_REGS_YMM 2
#define GC_REGS_ZMM 3

#define Gc_regs_kind 13*8

/* Loading and saving SIMD registers XMM/YMM/ZMM */

#define SIMD_REGS_OFFSET (14*8)
    /* gc_regs_bucket starts with 13 int64 regs, then the simd kind */

#define SAVE_NO_REGS
#define RESTORE_NO_REGS

#define SAVE_XMM(i) movupd %xmm##i, (i*16 + SIMD_REGS_OFFSET)(%r15);
#define SAVE_XMM_REGS DO_0_15(SAVE_XMM)

#define RESTORE_XMM(i) movupd (i*16 + SIMD_REGS_OFFSET)(%r15), %xmm##i;
#define RESTORE_XMM_REGS DO_0_15(RESTORE_XMM)

#define SAVE_YMM(i) vmovupd %ymm##i, (i*32 + SIMD_REGS_OFFSET)(%r15);
#define SAVE_YMM_REGS DO_0_15(SAVE_YMM)

#define RESTORE_YMM(i) vmovupd (i*32 + SIMD_REGS_OFFSET)(%r15), %ymm##i;
#define RESTORE_YMM_REGS DO_0_15(RESTORE_YMM)

#define SAVE_ZMM(i) vmovupd %zmm##i, (i*64 + SIMD_REGS_OFFSET)(%r15);
#define RESTORE_ZMM(i) vmovupd (i*64 + SIMD_REGS_OFFSET)(%r15), %zmm##i;

#define K_REGS_OFFSET (SIMD_REGS_OFFSET + 32*64)

#define SAVE_K_REGS                                  \
        kmovq   %k1, (0*8 + K_REGS_OFFSET)(%r15);    \
        kmovq   %k2, (1*8 + K_REGS_OFFSET)(%r15);    \
        kmovq   %k3, (2*8 + K_REGS_OFFSET)(%r15);    \
        kmovq   %k4, (3*8 + K_REGS_OFFSET)(%r15);    \
        kmovq   %k5, (4*8 + K_REGS_OFFSET)(%r15);    \
        kmovq   %k6, (5*8 + K_REGS_OFFSET)(%r15);    \
        kmovq   %k7, (6*8 + K_REGS_OFFSET)(%r15);

#define RESTORE_K_REGS                               \
        kmovq   (0*8 + K_REGS_OFFSET)(%r15), %k1;    \
        kmovq   (1*8 + K_REGS_OFFSET)(%r15), %k2;    \
        kmovq   (2*8 + K_REGS_OFFSET)(%r15), %k3;    \
        kmovq   (3*8 + K_REGS_OFFSET)(%r15), %k4;    \
        kmovq   (4*8 + K_REGS_OFFSET)(%r15), %k5;    \
        kmovq   (5*8 + K_REGS_OFFSET)(%r15), %k6;    \
        kmovq   (6*8 + K_REGS_OFFSET)(%r15), %k7;

#define SAVE_ZMM_REGS DO_0_31(SAVE_ZMM) SAVE_K_REGS
#define RESTORE_ZMM_REGS DO_0_31(RESTORE_ZMM) RESTORE_K_REGS

/* Save all of the registers that may be in use to a free gc_regs bucket.
   Returns: bucket in %r15. Clobbers %r11 (after saving it) */
#define SAVE_ALL_REGS(simd)                            \
    /* First, save the young_ptr. */                   \
        movq    %r15, Caml_state(young_ptr);           \
    /* Now, use %r15 to point to the gc_regs bucket */ \
    /* We save %r11 first to allow it to be scratch */ \
        movq    Caml_state(gc_regs_buckets), %r15;     \
        movq    %r11, 11*8(%r15);                      \
        movq    0(%r15), %r11; /* next ptr */          \
        movq    %r11, Caml_state(gc_regs_buckets);     \
        movq    %rax,         0*8(%r15);               \
        movq    %rbx,         1*8(%r15);               \
        movq    %rdi,         2*8(%r15);               \
        movq    %rsi,         3*8(%r15);               \
        movq    %rdx,         4*8(%r15);               \
        movq    %rcx,         5*8(%r15);               \
        movq    %r8,          6*8(%r15);               \
        movq    %r9,          7*8(%r15);               \
        movq    %r12,         8*8(%r15);               \
        movq    %r13,         9*8(%r15);               \
        movq    %r10,        10*8(%r15);               \
             /* %r11 is at   11*8(%r15); */            \
        movq    %rbp,        12*8(%r15);               \
        movq    $GC_REGS_##simd, Gc_regs_kind(%r15);   \
        SAVE_ ## simd ## _REGS

/* Undo SAVE_ALL_REGS. Expects gc_regs bucket in %r15 */
#define RESTORE_ALL_REGS(simd)                         \
    /* Restore %rax, freeing up the next ptr slot */   \
        movq    0*8(%r15), %rax;                       \
        movq    Caml_state(gc_regs_buckets), %r11;     \
        movq    %r11, 0(%r15); /* next ptr */          \
        movq    %r15, Caml_state(gc_regs_buckets);     \
           /* above:  0*8(%r15),%rax; */               \
        movq          1*8(%r15),%rbx;                  \
        movq          2*8(%r15),%rdi;                  \
        movq          3*8(%r15),%rsi;                  \
        movq          4*8(%r15),%rdx;                  \
        movq          5*8(%r15),%rcx;                  \
        movq          6*8(%r15),%r8;                   \
        movq          7*8(%r15),%r9;                   \
        movq          8*8(%r15),%r12;                  \
        movq          9*8(%r15),%r13;                  \
        movq         10*8(%r15),%r10;                  \
        movq         11*8(%r15),%r11;                  \
        movq         12*8(%r15),%rbp;                  \
        RESTORE_ ## simd ## _REGS;                     \
        movq    Caml_state(young_ptr), %r15

// CR-soon mslater: save SIMD registers under TSAN

/* Save non-callee saved registers that may be in use to a free gc_regs
   bucket, except for %rbp and %xmm8-%xmm15 as they are not used to pass
   arguments and return values in the System V amd64 ABI.
   Returns: bucket in %r15. Clobbers %r11 (after saving it) */
#ifdef WITH_THREAD_SANITIZER
#define TSAN_SAVE_CALLER_REGS                            \
    /* First, save the young_ptr. */                     \
        movq    %r15, Caml_state(young_ptr);             \
    /* Now, use %r15 to point to the gc_regs bucket */   \
    /* We save %r11 first to allow it to be scratch */   \
        movq    Caml_state(gc_regs_buckets), %r15;       \
        movq    %r11, 11*8(%r15);                        \
        movq    0(%r15), %r11; /* next ptr */            \
        movq    %r11, Caml_state(gc_regs_buckets);       \
        movq    %rax,         0*8(%r15);                 \
        movq    %rdi,         2*8(%r15);                 \
        movq    %rsi,         3*8(%r15);                 \
        movq    %rdx,         4*8(%r15);                 \
        movq    %rcx,         5*8(%r15);                 \
        movq    %r8,          6*8(%r15);                 \
        movq    %r9,          7*8(%r15);                 \
        movq    %r10,        10*8(%r15);                 \
             /* %r11 is at   11*8(%r15); */              \
        movupd  %xmm0,   (0*16 + SIMD_REGS_OFFSET)(%r15) \
        movupd  %xmm1,   (1*16 + SIMD_REGS_OFFSET)(%r15) \
        movupd  %xmm2,   (2*16 + SIMD_REGS_OFFSET)(%r15) \
        movupd  %xmm3,   (3*16 + SIMD_REGS_OFFSET)(%r15) \
        movupd  %xmm4,   (4*16 + SIMD_REGS_OFFSET)(%r15) \
        movupd  %xmm5,   (5*16 + SIMD_REGS_OFFSET)(%r15) \
        movupd  %xmm6,   (6*16 + SIMD_REGS_OFFSET)(%r15) \
        movupd  %xmm7,   (7*16 + SIMD_REGS_OFFSET)(%r15) ;
#else
#define TSAN_SAVE_CALLER_REGS
#endif

/* Restore registers saved by TSAN_SAVE_CALLER_REGS. Expects gc_regs bucket in
   %r15 */
#ifdef WITH_THREAD_SANITIZER
#define TSAN_RESTORE_CALLER_REGS                         \
    /* Restore %rax, freeing up the next ptr slot */     \
        movq    0*8(%r15), %rax;                         \
        movq    Caml_state(gc_regs_buckets), %r11;       \
        movq    %r11, 0(%r15); /* next ptr */            \
        movq    %r15, Caml_state(gc_regs_buckets);       \
           /* above:  0*8(%r15),%rax; */                 \
        movq          2*8(%r15),%rdi;                    \
        movq          3*8(%r15),%rsi;                    \
        movq          4*8(%r15),%rdx;                    \
        movq          5*8(%r15),%rcx;                    \
        movq          6*8(%r15),%r8;                     \
        movq          7*8(%r15),%r9;                     \
        movq         10*8(%r15),%r10;                    \
        movq         11*8(%r15),%r11;                    \
        movupd    (0*16 + SIMD_REGS_OFFSET)(%r15),%xmm0; \
        movupd    (1*16 + SIMD_REGS_OFFSET)(%r15),%xmm1; \
        movupd    (2*16 + SIMD_REGS_OFFSET)(%r15),%xmm2; \
        movupd    (3*16 + SIMD_REGS_OFFSET)(%r15),%xmm3; \
        movupd    (4*16 + SIMD_REGS_OFFSET)(%r15),%xmm4; \
        movupd    (5*16 + SIMD_REGS_OFFSET)(%r15),%xmm5; \
        movupd    (6*16 + SIMD_REGS_OFFSET)(%r15),%xmm6; \
        movupd    (7*16 + SIMD_REGS_OFFSET)(%r15),%xmm7; \
        movq    Caml_state(young_ptr), %r15
#else
#define TSAN_RESTORE_CALLER_REGS
#endif

#define Make_call_realloc_stack(suffix, simd)        \
    FUNCTION(caml_call_realloc_stack ## suffix)      \
    CFI_STARTPROC                                  ; \
        CFI_SIGNAL_FRAME;                            \
        ENTER_FUNCTION;                              \
        SAVE_ALL_REGS(simd);                         \
        movq    RETADDR_ENTRY_SIZE(%rsp), C_ARG_1; /* argument */ \
        SWITCH_OCAML_TO_C;                           \
        C_call  (GCALL(caml_try_realloc_stack));     \
        SWITCH_C_TO_OCAML;                           \
        cmpq    $0, %rax;                            \
        jz      1f;                                  \
        RESTORE_ALL_REGS(simd);                      \
        LEAVE_FUNCTION;                              \
        ret;                                         \
1:      /* Restore the gc_regs bucket popped by SAVE_ALL_REGS */ \
        movq    Caml_state(gc_regs_buckets), %r11;   \
        movq    %r11, 0(%r15); /* next ptr */        \
        movq    %r15, Caml_state(gc_regs_buckets);   \
        SWITCH_OCAML_TO_C;                           \
        LEA_VAR(caml_exn_Stack_overflow, %rdi);      \
        C_call  (GCALL(caml_raise_async));           \
    CFI_ENDPROC                          ;           \
    END_FUNCTION(caml_call_realloc_stack ## suffix)


Make_call_realloc_stack(, NO)
Make_call_realloc_stack(_sse, XMM)
Make_call_realloc_stack(_avx, YMM)
Make_call_realloc_stack(_avx512, ZMM)

#define Make_call_gc(suffix, simd)                   \
    FUNCTION(caml_call_gc##suffix) ;                 \
    CFI_STARTPROC                     ;              \
        ENTER_FUNCTION;                              \
LBL(caml_call_gc ## suffix):                         \
        SAVE_ALL_REGS(simd);                         \
        LEAVE_FUNCTION;                              \
        jmp G(caml_do_call_gc);                      \
    CFI_ENDPROC;                                     \
    END_FUNCTION(caml_call_gc ## suffix)

Make_call_gc(, NO)
Make_call_gc(_sse, XMM)
Make_call_gc(_avx, YMM)
Make_call_gc(_avx512, ZMM)

FUNCTION(caml_do_call_gc)
CFI_STARTPROC
        CFI_SIGNAL_FRAME
        ENTER_FUNCTION
        movq    %r15, Caml_state(gc_regs)
        TSAN_ENTER_FUNCTION(0)
        SWITCH_OCAML_TO_C
        C_call (GCALL(caml_garbage_collection))
        SWITCH_C_TO_OCAML
        TSAN_EXIT_FUNCTION
        /* Non-zero [preemption_pending] means we should preempt. */
        cmpq    $0, Caml_state(preemption_pending)
        je      LBL(restore_regs_and_ret)
        CFI_REMEMBER_STATE
        LEAVE_FUNCTION
        jmp     G(caml_preempt)
        CFI_RESTORE_STATE
LBL(restore_regs_and_ret):
        /* We're not preempting, so restore registers and return back to the
           user */
        movq    Caml_state(gc_regs), %r15
        /* When preempted continuations resume, they always jump back here, with
           the address for the continuation on the stack */
        movq    Gc_regs_kind(%r15), %r11
        cmpq    $GC_REGS_NO, %r11
        jne     1f
        RESTORE_ALL_REGS(NO)
        jmp     4f
1:      cmpq    $GC_REGS_XMM, %r11
        jne     2f
        RESTORE_ALL_REGS(XMM)
        jmp     4f
2:      cmpq    $GC_REGS_YMM, %r11
        jne      3f
        RESTORE_ALL_REGS(YMM)
        jmp     4f
3:      RESTORE_ALL_REGS(ZMM)
4:      LEAVE_FUNCTION
        ret
CFI_ENDPROC
END_FUNCTION(caml_do_call_gc)

FUNCTION(caml_raise_stack_overflow_nat)
CFI_STARTPROC
        CFI_SIGNAL_FRAME
        /* We assume that we are always on the OCaml stack at this point.
           The SIGSEGV handler doesn't actually check that the faulting
           address lies in OCaml code, so it seems theoretically possible
           for the code here to be reached via a segfault from C, but
           in practice this seems most unlikely.  The current situation will
           suffice as this patch is only a temporary measure in any case. */
        movq    %r15, Caml_state(young_ptr)
        SWITCH_OCAML_TO_C
    /* Enter the C function, using [call] to ensure stack alignment. This
       call never returns. */
        C_call  (GCALL(caml_raise_stack_overflow))
CFI_ENDPROC
END_FUNCTION(caml_raise_stack_overflow_nat)

#define r15_sub_words(n) subq $8+8*n, %r15
#define r15_sub_1        r15_sub_words(1)
#define r15_sub_2        r15_sub_words(2)
#define r15_sub_3        r15_sub_words(3)
#define r15_sub_N        /* do nothing */

#define Make_alloc_fun(base_name, words, simd) \
FUNCTION(base_name ## simd)                    \
CFI_STARTPROC;                                 \
        ENTER_FUNCTION;                        \
        r15_sub_ ## words ;                    \
        cmpq    Caml_state(young_limit), %r15; \
        jb      LBL(caml_call_gc ## simd);     \
        LEAVE_FUNCTION;                        \
        ret;                                   \
CFI_ENDPROC ;                                  \
END_FUNCTION(base_name ## simd) ;

#define Make_alloc_funs(words) \
Make_alloc_fun(caml_alloc ## words, words,) \
Make_alloc_fun(caml_alloc ## words, words, _sse) \
Make_alloc_fun(caml_alloc ## words, words, _avx) \
Make_alloc_fun(caml_alloc ## words, words, _avx512)

Make_alloc_funs(1) /* caml_alloc1* */
Make_alloc_funs(2) /* caml_alloc2* */
Make_alloc_funs(3) /* caml_alloc3* */
Make_alloc_funs(N) /* caml_allocN* */

#define Make_call_local_realloc(suffix, simd)        \
    FUNCTION(caml_call_local_realloc ## suffix) ;    \
    CFI_STARTPROC               ;                    \
        CFI_SIGNAL_FRAME;                            \
        ENTER_FUNCTION;                              \
        SAVE_ALL_REGS(simd);                         \
        SWITCH_OCAML_TO_C;                           \
        C_call  (GCALL(caml_local_realloc));         \
        SWITCH_C_TO_OCAML;                           \
        RESTORE_ALL_REGS(simd);                      \
        LEAVE_FUNCTION;                              \
        ret;                                         \
   CFI_ENDPROC                  ;                    \
   END_FUNCTION(caml_call_local_realloc ## suffix)

Make_call_local_realloc(, NO)
Make_call_local_realloc(_sse, XMM)
Make_call_local_realloc(_avx, YMM)
Make_call_local_realloc(_avx512, ZMM)

/******************************************************************************/
/* Call a C function from OCaml */
/******************************************************************************/

/* Update [young_limit] when returning from non-noalloc extern calls.
   Here is C code that can be used to generate RET_FROM_C_CALL for a
   new back-end.

     #include <stdatomic.h>
     #include <stdint.h>

     typedef struct { _Atomic(uint64_t) young_limit;
                      int64_t action_pending; } caml_domain_state;

     void ret_from_c_call(caml_domain_state *dom_st)
     {
       if (__builtin_expect(dom_st->action_pending, 0))
         atomic_store_explicit(&dom_st->young_limit, (uint64_t)-1,
                               memory_order_relaxed);
     }

*/
#define RET_FROM_C_CALL                         \
        /* Test the least-significant byte of action_pending */ \
        cmpb    $0, Caml_state(action_pending); \
        jne     1f;                             \
        ret;                                    \
1:      movq    $-1, Caml_state(young_limit);   \
        ret

FUNCTION(caml_c_call)
CFI_STARTPROC
        CFI_SIGNAL_FRAME
        ENTER_FUNCTION
        TSAN_SAVE_CALLER_REGS
        TSAN_ENTER_FUNCTION(0)
        TSAN_RESTORE_CALLER_REGS
LBL(caml_c_call):
    /* Arguments:
        C arguments         : %rdi, %rsi, %rdx, %rcx, %r8, and %r9
        C function          : %rax */
    /* Switch from OCaml to C */
        SWITCH_OCAML_TO_C
    /* Make the alloc ptr available to the C code */
        movq    %r15, Caml_state(young_ptr)
    /* Call the function (address in %rax) */
        C_call  (*%rax)
    /* Prepare for return to OCaml */
        movq    Caml_state(young_ptr), %r15
    /* Load ocaml stack and restore global variables */
        SWITCH_C_TO_OCAML
#ifdef WITH_THREAD_SANITIZER
    /* Save return value registers. Since the called function could be
       anything, it may have returned its result (if any) in %rax:%rdx
       and/or %xmm0:%xmm1 (%rdx and %xmm1 for unboxed product returns). */
        pushq   %rax; CFI_ADJUST(8);
        pushq   %rdx; CFI_ADJUST(8);
        subq    $32, %rsp; CFI_ADJUST(32);
        movupd  %xmm0, (%rsp)
        movupd  %xmm1, 16(%rsp)
        TSAN_EXIT_FUNCTION
    /* Restore return value registers */
        movupd  (%rsp), %xmm0
        movupd  16(%rsp), %xmm1
        addq    $32, %rsp; CFI_ADJUST(-32);
        popq    %rdx; CFI_ADJUST(-8);
        popq    %rax; CFI_ADJUST(-8);
#endif
        LEAVE_FUNCTION
    /* Return to OCaml caller */
        RET_FROM_C_CALL
CFI_ENDPROC
END_FUNCTION(caml_c_call)

#if defined(SYS_mingw64) || defined (SYS_cygwin)
/* Allocate the shadow store on Windows (the c_stack_link store was used \
   in calling caml_c_call_copy_stack_args) */
#define SHADOW_STORE    subq $32, %rsp;
#else
#define SHADOW_STORE
#endif

#define copy_stack_correct_rsp        /* nothing */
#define copy_stack_correct_rsp_avx    andq $-32, %rsp
#define copy_stack_correct_rsp_avx512 andq $-64, %rsp

/* To correctly maintain frame pointers during stack reallocation,
   the runtime assumes that the caml_c_call stub does not push
   anything to the stack before the first frame pointer on the C stack.
   To guarantee this when stack arguments are used, the actual pushing
   of arguments is done by these separate functions */

#define Make_c_call_stack_args(suffix) \
    FUNCTION(caml_c_call_copy_stack_args ## suffix) ;                   \
    CFI_STARTPROC                                      ;                \
    /* Set up a frame pointer even without WITH_FRAME_POINTERS,         \
       which we use to pop an unknown number of arguments later */      \
        pushq   %rbp; CFI_ADJUST(8);                                    \
        movq    %rsp, %rbp;                                             \
        CFI_DEF_CFA_REGISTER(DW_REG_rbp);                               \
    /* Copy arguments from OCaml to C stack */                          \
        cmpq   %r13, %r12;                                              \
        je      1f       ;                                              \
        copy_stack_correct_rsp ## suffix;                               \
0:                                                                      \
        subq    $8, %r12;                                               \
        cmpq    %r13, %r12;                                             \
        jb      1f        ;                                             \
        push    (%r12);                                                 \
        jmp     0b    ;                                                 \
1:                                                                      \
        SHADOW_STORE;                                                   \
    /* Call the function (address in %rax) */                           \
        C_call  (*%rax);                                                \
    /* Pop arguments back off the stack */                              \
        movq    %rbp, %rsp;                                             \
        CFI_DEF_CFA_REGISTER(DW_REG_rsp);                               \
        popq    %rbp; CFI_ADJUST(-8);                                   \
        ret         ;                                                   \
    CFI_ENDPROC                 ;                                       \
    END_FUNCTION(caml_c_call_copy_stack_args ## suffix)    ;            \
                                                                        \
    FUNCTION(caml_c_call_stack_args ## suffix) ;                        \
    CFI_STARTPROC                       ;                               \
        CFI_SIGNAL_FRAME;                                               \
        ENTER_FUNCTION;                                                 \
    /* Arguments:                                                       \
        C arguments         : %rdi, %rsi, %rdx, %rcx, %r8, and %r9      \
        C function          : %rax                                      \
        C stack args        : begin=%r13 end=%r12 */                    \
    /* Switch from OCaml to C */                                        \
        SWITCH_OCAML_TO_C;                                              \
    /* Make the alloc ptr available to the C code */                    \
        movq    %r15, Caml_state(young_ptr);                            \
    /* Copy the arguments and call */                                   \
        C_call  (GCALL(caml_c_call_copy_stack_args ## suffix));         \
    /* Prepare for return to OCaml */                                   \
        movq    Caml_state(young_ptr), %r15;                            \
    /* Load ocaml stack and restore global variables */                 \
        SWITCH_C_TO_OCAML;                                              \
    /* Return to OCaml caller */                                        \
        LEAVE_FUNCTION;                                                 \
        RET_FROM_C_CALL         ;                                       \
    CFI_ENDPROC                 ;                                       \
    END_FUNCTION(caml_c_call_stack_args ## suffix);

/* We don't need an SSE variant for this because the stack is always
   16-aligned */
Make_c_call_stack_args()
Make_c_call_stack_args(_avx)
Make_c_call_stack_args(_avx512)

/******************************************************************************/
/* Start the OCaml program */
/******************************************************************************/

FUNCTION(caml_start_program)
CFI_STARTPROC
        CFI_SIGNAL_FRAME
    /* Save callee-save and registers */
        PUSH_CALLEE_SAVE_REGS
#if defined(WITH_THREAD_SANITIZER)
    /* We can't use the TSAN_ENTER_FUNCTION macro as it assumes an OCaml stack,
       and we are on a C stack. */
        /* Save C_ARG_1 before C call */
        pushq   C_ARG_1; CFI_ADJUST(8)
        /* Read return address */
        movq    (8 + CALLEE_SAVE_REGS_SIZE)(%rsp), C_ARG_1
        C_call  (GCALL(__tsan_func_entry))
        popq    C_ARG_1; CFI_ADJUST(-8)
#endif
    /* Load Caml_state into r14 (was passed as an argument from C) */
        movq    C_ARG_1, %r14
    /* Initial entry point is G(caml_program) */
        LEA_VAR(caml_program, %r12)
#ifdef DEBUG
        movq    $0, %rax  /* dummy */
        movq    $0, %rbx  /* dummy */
        movq    $0, %rdi  /* dummy */
        movq    $0, %rsi  /* dummy */
#endif
    /* Common code for caml_start_program and caml_callback* */
LBL(caml_start_program):
    /* Load young_ptr into %r15 */
        movq    Caml_state(young_ptr), %r15
    /* Build struct c_stack_link on the C stack */
        subq    $SIZEOF_C_STACK_LINK, %rsp; CFI_ADJUST(SIZEOF_C_STACK_LINK)
        movq    $0, Cstack_stack(%rsp)
        movq    $0, Cstack_sp(%rsp)
        movq    Caml_state(c_stack), %r10
        movq    %r10, Cstack_prev(%rsp)
        movq    Caml_state(async_exn_handler), %r10
        movq    %r10, Cstack_async_exn_handler(%rsp)
        movq    %rsp, Caml_state(c_stack)
    /* Load the OCaml stack.
       Stack space used here must be accounted for in caml_maybe_expand_stack */
        movq    Caml_state(current_stack), %r11
        movq    Stack_sp(%r11), %r10
#if Stack_padding_word
    /* If the stack has a padding word, advance an additional word so that it
       will be 16-aligned when entering OCaml */
        subq    $8, %r10
#endif
    /* Store the stack pointer to allow DWARF unwind */
        subq    $16, %r10
        movq    %rsp, 0(%r10) /* C_STACK_SP */
    /* Store the gc_regs for callbacks during a GC */
        movq    Caml_state(gc_regs), %r11
        movq    %r11, 8(%r10)
    /* Build a handler for exceptions raised in OCaml on the OCaml stack. */
        subq    $16, %r10
        lea     LBL(109)(%rip), %r11
        movq    %r11, 8(%r10)
    /* link in the previous exn_handler so that copying stacks works */
        movq    Caml_state(exn_handler), %r11
        movq    %r11, 0(%r10)
        movq    %r10, Caml_state(exn_handler)
        movq    %r10, Caml_state(async_exn_handler)
    /* Switch stacks and call the OCaml code */
        movq    %r10, %rsp
#ifdef ASM_CFI_SUPPORTED
        /* Use some tricky DWARF to find the parent C stack frame, by
           reading the C_STACK_SP slot from the top of the OCaml frame.

           Note that we can't use Caml_state->c_stack, since that always
           points to the innermost C frame, and the debugger needs to be
           able to unwind nested alternating C/OCaml stacks. */
        CFI_REMEMBER_STATE
        .cfi_escape DW_CFA_def_cfa_expression, 3 + 2,                 \
            /* %rsp points to the exn handler on the OCaml stack */   \
            /* %rsp + 16 contains the C_STACK_SP */                   \
          DW_OP_breg + DW_REG_rsp, 16 /* exn handler */, DW_OP_deref, \
          DW_OP_plus_uconst,                                          \
             SIZEOF_C_STACK_LINK  /* struct c_stack_link */ +         \
             6*8 /* callee save regs */ +                             \
             8   /* ret addr */
#endif
        CHECK_STACK_ALIGNMENT;
        call    *%r12
LBL(108):
    /* pop exn handler */
        movq    0(%rsp), %r11
        movq    %r11, Caml_state(exn_handler)
        leaq    16(%rsp), %r10
        jmp     1f
#ifdef ASM_CFI_SUPPORTED
        /* Switch to some different tricky DWARF to find the parent C frame,
           this time by using Caml_state->c_stack.

           We can no longer reliably read C_STACK_SP from the OCaml frame,
           since if we got here via an exception that may have been clobbered.
           However, we now know we're the innermost frame (since we're running),
           so we can get the right stack pointer from Caml_state->c_stack. */
        .ifge 8*domain_field_caml_c_stack - 8192
        .error "Caml_state(c_stack) out of range for 2-byte SLEB128"
        .endif
        .cfi_escape DW_CFA_def_cfa_expression, 4 + 2,                 \
            /* load Caml_state(c_stack) */                            \
          DW_OP_breg + DW_REG_r14,                                    \
            SLEB128_2(8*domain_field_caml_c_stack), DW_OP_deref,      \
          DW_OP_plus_uconst,                                          \
             SIZEOF_C_STACK_LINK  /* struct c_stack_link */ +         \
             6*8 /* callee save regs */ +                             \
             8   /* ret addr */
#endif
LBL(109):
    /* Exception handler*/
    /* Mark the bucket as an exception result and return it */
        orq     $2, %rax
        /* exn handler already popped here */
        movq    %rsp, %r10
1:  /* restore GC regs */
        movq    8(%r10), %r11
        movq    %r11, Caml_state(gc_regs)
        addq    $16, %r10
#if Stack_padding_word
    /* Pop the additional alignment padding word */
        addq    $8, %r10
#endif
    /* Update alloc ptr */
        movq    %r15, Caml_state(young_ptr)
    /* No need to update Stack_local_sp: if the runtime needs this value, it
       will copy it out of Caml_state first (see caml_refresh_locals). */
    /* Return to C stack. */
        movq    Caml_state(current_stack), %r11
        movq    %r10, Stack_sp(%r11)
        movq    Caml_state(c_stack), %rsp
        CFI_RESTORE_STATE
    /* Pop the struct c_stack_link */
        movq    Cstack_async_exn_handler(%rsp), %r10
        movq    %r10, Caml_state(async_exn_handler)
        movq    Cstack_prev(%rsp), %r10
        movq    %r10, Caml_state(c_stack)
        addq    $SIZEOF_C_STACK_LINK, %rsp; CFI_ADJUST(-SIZEOF_C_STACK_LINK)
#if defined(WITH_THREAD_SANITIZER)
    /* We can't use the TSAN_EXIT_FUNCTION macro as it assumes an OCaml stack,
       and we are on a C stack. */
        /* Save %rax before C call */
        pushq   %rax; CFI_ADJUST(8)
        movq    $0, C_ARG_1
        C_call  (GCALL(__tsan_func_exit))
        popq    %rax; CFI_ADJUST(-8)
#endif
    /* Restore callee-save registers. */
        POP_CALLEE_SAVE_REGS
    /* Return to caller. */
        ret
CFI_ENDPROC
END_FUNCTION(caml_start_program)

/******************************************************************************/
/* Exceptions */
/******************************************************************************/

/* Raise an exception from OCaml */

FUNCTION(caml_raise_exn)
CFI_STARTPROC
        CFI_SIGNAL_FRAME
        ENTER_FUNCTION
LBL(caml_raise_exn):
        LEA_VAR(caml_backtrace_active, %rdi)
        testb   $1, (%rdi)
        jne   LBL(116)
        CFI_REMEMBER_STATE
        RESTORE_EXN_HANDLER_OCAML
        ret
        CFI_RESTORE_STATE
LBL(116):
        movq    $0, Caml_state(backtrace_pos)
LBL(117):
        movq    %rsp, %r13        /* Save OCaml stack pointer */
        CFI_DEF_CFA_REGISTER(DW_REG_r13)
        movq    %rax, %r12        /* Save exception bucket */
        movq    Caml_state(c_stack), %rsp
        movq    %rax, C_ARG_1     /* arg 1: exception bucket */
        movq    %r13, C_ARG_2     /* arg 2: passed rsp */
        movq    Caml_state(exn_handler), C_ARG_3
                                  /* arg 3: sp of handler */
        C_call  (GCALL(caml_stash_backtrace_wrapper))
        movq    %r12, %rax        /* Recover exception bucket */
        RESTORE_EXN_HANDLER_OCAML
        ret
CFI_ENDPROC
END_FUNCTION(caml_raise_exn)

#if defined(WITH_THREAD_SANITIZER)
/* When TSan support is enabled, this routine should be called just before
   raising an exception. It calls __tsan_func_exit for every OCaml frame about
   to be exited due to the exception.
   Takes no arguments, clobbers C_ARG_1, C_ARG_2, C_ARG_3 and potentially all
   caller-saved registers of the C calling convention. */
FUNCTION(caml_tsan_exit_on_raise_asm)
CFI_STARTPROC
        ENTER_FUNCTION
        movq    STACK_RETADDR(%rsp), C_ARG_1   /* arg 1: pc of raise */
        leaq    STACK_ARG_1(%rsp), C_ARG_2  /* arg 2: sp at raise */
        movq    Caml_state(exn_handler), C_ARG_3 /* arg 3: sp of handler */
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_tsan_exit_on_raise))
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        ret
CFI_ENDPROC
END_FUNCTION(caml_tsan_exit_on_raise_asm)
#endif

FUNCTION(caml_reraise_exn)
CFI_STARTPROC
        ENTER_FUNCTION
        LEA_VAR(caml_backtrace_active, %rdi)
        testb   $1, (%rdi)
        jne   LBL(117)
        RESTORE_EXN_HANDLER_OCAML
        ret
CFI_ENDPROC
END_FUNCTION(caml_reraise_exn)

/* Raise an exception from C */

FUNCTION(caml_raise_exception)
CFI_STARTPROC
        ENTER_FUNCTION
        movq    C_ARG_1, %r14                /* Caml_state */
        movq    C_ARG_2, %rax
    /* Load young_ptr into %r15 */
        movq    Caml_state(young_ptr), %r15
    /* Discard the C stack pointer and reset to ocaml stack */
        movq    Caml_state(current_stack), %r10
        movq    Stack_sp(%r10), %rsp         /* FIXME: CFI */
#if defined(WITH_THREAD_SANITIZER)
    /* Call __tsan_func_exit for every OCaml stack frame exited due to the
       exception */
        movq    STACK_RETADDR(%rsp), C_ARG_1   /* arg 1: pc of raise */
        leaq    STACK_ARG_1(%rsp), C_ARG_2  /* arg 2: sp at raise */
        movq    Caml_state(exn_handler), C_ARG_3 /* arg 3: sp of handler */
        pushq   %rax; CFI_ADJUST(8)
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_tsan_exit_on_raise))
        SWITCH_C_TO_OCAML
        popq    %rax; CFI_ADJUST(-8)
#endif
        jmp LBL(caml_raise_exn)
CFI_ENDPROC
END_FUNCTION(caml_raise_exception)

/******************************************************************************/
/* Callback from C to OCaml */
/******************************************************************************/

FUNCTION(caml_callback_asm)
CFI_STARTPROC
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers C_ARG_1, C_ARG_2, C_ARG_3 before C call
     */
        pushq   C_ARG_1; CFI_ADJUST(8)
        pushq   C_ARG_2; CFI_ADJUST(8)
        pushq   C_ARG_3; CFI_ADJUST(8)
        movq    24(%rsp), C_ARG_1 /* Read return address */
        C_call  (GCALL(__tsan_func_entry))
        popq    C_ARG_3; CFI_ADJUST(-8)
        popq    C_ARG_2; CFI_ADJUST(-8)
        popq    C_ARG_1; CFI_ADJUST(-8)
#endif
    /* Save callee-save registers */
        PUSH_CALLEE_SAVE_REGS
    /* Initial loading of arguments */
        movq    C_ARG_1, %r14      /* Caml_state */
        movq    C_ARG_2, %rbx      /* closure */
        movq    0(C_ARG_3), %rax   /* argument */
        movq    0(%rbx), %r12      /* code pointer */
        movq    $0, %rdi           /* dummy */
        movq    $0, %rsi           /* dummy */
        jmp     LBL(caml_start_program)
CFI_ENDPROC
END_FUNCTION(caml_callback_asm)

FUNCTION(caml_callback2_asm)
CFI_STARTPROC
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers C_ARG_1, C_ARG_2, C_ARG_3 before C call
     */
        pushq   C_ARG_1; CFI_ADJUST(8)
        pushq   C_ARG_2; CFI_ADJUST(8)
        pushq   C_ARG_3; CFI_ADJUST(8)
        movq    24(%rsp), C_ARG_1 /* Read return address */
        C_call  (GCALL(__tsan_func_entry))
        popq    C_ARG_3; CFI_ADJUST(-8)
        popq    C_ARG_2; CFI_ADJUST(-8)
        popq    C_ARG_1; CFI_ADJUST(-8)
#endif
    /* Save callee-save registers */
        PUSH_CALLEE_SAVE_REGS
    /* Initial loading of arguments */
        movq    C_ARG_1, %r14      /* Caml_state */
        movq    C_ARG_2, %rdi      /* closure */
        movq    0(C_ARG_3), %rax   /* first argument */
        movq    8(C_ARG_3), %rbx   /* second argument */
        LEA_VAR(caml_apply2L, %r12)/* code pointer */
        movq    $0, %rsi           /* dummy */
        jmp     LBL(caml_start_program)
CFI_ENDPROC
END_FUNCTION(caml_callback2_asm)

FUNCTION(caml_callback3_asm)
CFI_STARTPROC
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers C_ARG_1, C_ARG_2, C_ARG_3 before C call
     */
        pushq   C_ARG_1; CFI_ADJUST(8)
        pushq   C_ARG_2; CFI_ADJUST(8)
        pushq   C_ARG_3; CFI_ADJUST(8)
        movq    24(%rsp), C_ARG_1 /* Read return address */
        C_call  (GCALL(__tsan_func_entry))
        popq    C_ARG_3; CFI_ADJUST(-8)
        popq    C_ARG_2; CFI_ADJUST(-8)
        popq    C_ARG_1; CFI_ADJUST(-8)
#endif
    /* Save callee-save registers */
        PUSH_CALLEE_SAVE_REGS
    /* Initial loading of arguments */
        movq    C_ARG_1, %r14      /* Caml_state */
        movq    0(C_ARG_3), %rax   /* first argument */
        movq    8(C_ARG_3), %rbx   /* second argument */
        movq    C_ARG_2, %rsi      /* closure */
        movq    16(C_ARG_3), %rdi  /* third argument */
        LEA_VAR(caml_apply3L, %r12)/* code pointer */
        jmp     LBL(caml_start_program)
CFI_ENDPROC
END_FUNCTION(caml_callback3_asm)

/******************************************************************************/
/* Fibers */
/******************************************************************************/

FUNCTION(caml_perform)
CFI_STARTPROC
    /*  %rax: effect to perform */
        movq    Caml_state(current_stack), %rsi /* %rsi := old stack */
        LEA_VAR(caml_minor_cycles_started, %r11)
        movq    (%r11), %r11
        cmpq    %r11, Stack_dirty_minor_cycle(%rsi)
        je      LBL(perform_dirty_recorded)
        movq    %rax, %r12                      /* save effect across C call */
        movq    %rsi, %r13                      /* save old stack across C call */
        movq    %rsi, C_ARG_1
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_record_dirty_suspended_stack))
        SWITCH_C_TO_OCAML
        movq    %r12, %rax
        movq    %r13, %rsi
LBL(perform_dirty_recorded):
        movq    %rsp, Stack_sp(%rsi)
        leaq    Stack_cont_last_fiber(%rsi), %rbx /* %rbx := &old_stack->cont_last_fiber */
        leaq    1(%rsi), %rdi                     /* %rdi (last_fiber) := Val_ptr(old stack) */
        movq    $0, Cont_gc_regs(%rbx)
LBL(do_perform):
    /*  %rdi: last_fiber
        %rsi: old stack */
#if defined(WITH_THREAD_SANITIZER)
    /* Signal to TSan all stack frames exited by the perform. */
        ENTER_FUNCTION
        TSAN_SAVE_CALLER_REGS
        movq    STACK_RETADDR(%rsp), C_ARG_1  /* arg 1: pc of perform */
        leaq    STACK_ARG_1(%rsp), C_ARG_2    /* arg 2: sp at perform */
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_tsan_exit_on_perform))
        SWITCH_C_TO_OCAML
        TSAN_RESTORE_CALLER_REGS
        LEAVE_FUNCTION
#endif
    /* Record fiber id */
        cmpb    $0, G(caml_cpu_ptwrite)(%rip)
        je      1f
        ptwriteq Stack_id(%rsi)
1:      movq    %rdi, Cont_last_fiber(%rbx) /* Set last fiber in continuation */
        movq    Stack_handler(%rsi), %r11  /* %r11 := old stack -> handler */
        movq    Handler_parent(%r11), %r10 /* %r10 := parent stack */
        cmpq    $1, Handler_effect(%r11)   /* handler is Val_unit? */
        je      LBL(112)
#if defined(WITH_THREAD_SANITIZER)
     /* Save non-callee-saved registers %rax, %rdi, %rsi, %r10, %r11 before C
        call */
        pushq   %rax; CFI_ADJUST(8);
        pushq   %rdi; CFI_ADJUST(8);
        pushq   %rsi; CFI_ADJUST(8);
        pushq   %r10; CFI_ADJUST(8);
        pushq   %r11; CFI_ADJUST(8);
     /* Match the TSan-enter made from caml_runstack */
        TSAN_EXIT_FUNCTION
        popq   %r11; CFI_ADJUST(-8);
        popq   %r10; CFI_ADJUST(-8);
        popq   %rsi; CFI_ADJUST(-8);
        popq   %rdi; CFI_ADJUST(-8);
        popq   %rax; CFI_ADJUST(-8);
#endif
        SWITCH_OCAML_STACKS /* preserves r11 and rsi */
     /* We have to null the Handler_parent after the switch because the
        Handler_parent is needed to unwind the stack for backtraces */
        movq    $0, Handler_parent(%r11) /* Set parent of performer to NULL */
     /* If the departing stack owned the TLS state, recompute the cache.
        Note each [caml_perform] only exits a single fiber, so we will find
        the owner while reperforming (if needed). */
        cmpq    $0, Stack_tls_state(%rsi)
        je      6f
        movq    %r10, %rcx
        UPDATE_TLS_CACHE(%rcx, %rdx)
6:
        cmpq    $0, Handler_is_handled(%r11)
        jne     LBL(perform_promote_to_handled)
        movq    Handler_effect(%r11), %rsi  /* %rsi := effect handler */
        movq    Handler_apply(%r11), %r10   /* %r10 := apply stub */
        FLUSH_DYNAMIC_CACHE(%r11)
        jmp     LBL(caml_perform_enter)
LBL(perform_promote_to_handled):
    /* Promote 3-arg (eff, cont, last_fiber) to 4-arg
       (eff, Val_null, cont, last_fiber) for handled handlers. */
        movq    %rdi, %rsi                  /* arg 4: last_fiber */
        movq    %rbx, %rdi                  /* arg 3: cont */
        xorl    %ebx, %ebx                  /* arg 2: Val_null */
        movq    Handler_effect(%r11), %rdx  /* closure: effect handler */
        movq    Handler_apply(%r11), %r10   /* %r10 := 4-arg apply stub */
        FLUSH_DYNAMIC_CACHE(%r11)
LBL(caml_perform_enter):
        jmp     *%r10
LBL(112):
    /* Switch back to original performer before raising Effect.Unhandled
       (no-op unless this is a reperform). Save a valid suspension frame
       before calling caml_continuation_use_noexc, since darkening an
       embedded continuation during marking may scan the current stack. */
        ENTER_FUNCTION
        movq    %rbx, C_ARG_1
        SWITCH_OCAML_TO_C
    /* Save %rax (effect, needed later by caml_raise_unhandled_effect)
       across the C call. Reserve 16 bytes to keep %rsp 16-byte aligned. */
        subq    $16, %rsp; CFI_ADJUST(16)
        movq    %rax, 0(%rsp)
        C_call  (GCALL(caml_continuation_use_noexc)) /* %rax := Val_ptr(last_fiber) */
        movq    %rax, %r10
        movq    0(%rsp), %rax
        addq    $16, %rsp; CFI_ADJUST(-16)
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
    /* Check if stack null, then already used */
        cmpq    $1, %r10
        je      LBL(raise_resume_failure)
        leaq    -Stack_cont_last_fiber(%rbx), %r10 /* %r10 := head stack */
        movq    Caml_state(current_stack), %rsi
        SWITCH_OCAML_STACKS
    /* Recompute the cached TLS state. */
        movq    %r10, %rcx
        UPDATE_TLS_CACHE(%rcx, %rdx)
    /* No parent stack. If this is a preemption effect (Cont_gc_regs is
       non-zero) then just continue execution. Otherwise, raise
       Effect.Unhandled. */
        cmpq    $0, Cont_gc_regs(%rbx)
        jne     LBL(preemption_unhandled)
        CFI_REMEMBER_STATE
        ENTER_FUNCTION
#if defined(WITH_THREAD_SANITIZER)
        /* We must let the TSan runtime know that we switched back to the
           original performer stack. For that, we perform the necessary calls
           to __tsan_func_entry via caml_tsan_entry_on_resume.
           Note that from TSan's point of view, we just exited all stack
           frames, including those of the main fiber. This is ok, because we
           re-enter them immediately via caml_tsan_entry_on_resume below. */
        TSAN_SAVE_CALLER_REGS
        movq    STACK_RETADDR(%rsp), C_ARG_1       /* arg 1: pc of perform */
        leaq    STACK_ARG_1(%rsp), C_ARG_2         /* arg 2: sp at perform */
        movq    %r10, C_ARG_3                      /* arg 3: performer stack */
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_tsan_entry_on_resume))
        SWITCH_C_TO_OCAML
        TSAN_ENTER_FUNCTION(0)
        TSAN_RESTORE_CALLER_REGS
#endif
        movq    %rax, C_ARG_1
        LEA_VAR(caml_raise_unhandled_effect, %rax)
        jmp     LBL(caml_c_call)
        CFI_RESTORE_STATE
LBL(preemption_unhandled):
    /* When preemptions are unhandled, we resume them rather than raising */
        movq   %rbx, C_ARG_1
        SWITCH_OCAML_TO_C
        C_call (GCALL(caml_continuation_use_noexc)) /* %rax := stack */
        SWITCH_C_TO_OCAML
    /* jump into the preemption-resume path (in caml_continue), which will
       handle redoing the interrupted allocation, restoring registers, and
       returning to user code */
        movq   Cont_gc_regs(%rbx), %rdx
        movq   $0, Cont_gc_regs(%rbx)
        jmp    LBL(resume_preemption)
LBL(raise_resume_failure):
        ENTER_FUNCTION
        TSAN_ENTER_FUNCTION(0)
        LEA_VAR(caml_raise_resume_failure, %rax)
        jmp     LBL(caml_c_call)
CFI_ENDPROC
END_FUNCTION(caml_perform)

FUNCTION(caml_reperform)
CFI_STARTPROC
    /*  %rax: effect to reperform
        %rbx: continuation
        %rdi: last_fiber */

     /* Raise immediately if the continuation has already been consumed;
        falling into [do_perform] would overwrite [Cont_last_fiber]. */
        cmpq    $1, Cont_last_fiber(%rbx)
        je      LBL(raise_resume_failure)
        leaq    -Stack_cont_last_fiber(%rbx), %r10 /* %r10 := head stack */

     /* If a minor collection idled the continuation's stacks during this
        perform (moving them), %rdi is stale: wake the stacks in place
        and reload the last fiber from the continuation. */
        cmpq    $0, Stack_idled_from_high(%r10)
        je      LBL(reperform_check_dirty)

        movq    %rbx, C_ARG_1
        SWITCH_OCAML_TO_C
    /* Save %rax (the effect) across the C call. Reserve 16 bytes to
       keep %rsp 16-byte aligned. */
        subq    $16, %rsp; CFI_ADJUST(16)
        movq    %rax, 0(%rsp)
        C_call  (GCALL(caml_cont_wake_stacks))
    /* %r10 := zero if the stacks could not be woken, in which case the
       last fiber is still stale and must not be used. */
        movq    %rax, %r10
        movq    0(%rsp), %rax
        addq    $16, %rsp; CFI_ADJUST(-16)
        SWITCH_C_TO_OCAML
        testq   %r10, %r10
        jz      LBL(raise_resume_failure) /* could not wake: raise */
        movq    Cont_last_fiber(%rbx), %rdi
        leaq    -Stack_cont_last_fiber(%rbx), %r10 /* %r10 := head stack */
     /* Record the continuation head in dirty_suspended_stacks in case a minor
        GC drained the buffer before this reperform appended a stack with young
        pointers. */
LBL(reperform_check_dirty):
        LEA_VAR(caml_minor_cycles_started, %r11)
        movq    (%r11), %r11
        cmpq    %r11, Stack_dirty_minor_cycle(%r10)
        je      LBL(reperform_append)
        movq    %rax, %r12               /* save effect across C call */
        movq    %rdi, %r13               /* save last_fiber across C call */
        movq    %r10, C_ARG_1            /* C_ARG_1 := head stack */
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_record_dirty_suspended_stack))
        SWITCH_C_TO_OCAML
        movq    %r12, %rax
        movq    %r13, %rdi
LBL(reperform_append):
        movq    Caml_state(current_stack), %rsi  /* %rsi := old stack */
        movq    Stack_handler_from_cont(%rdi), %r10
        movq    %rsi, Handler_parent(%r10)       /* Append to last_fiber */
        leaq    1(%rsi), %rdi  /* %rdi (last_fiber) := Val_ptr(old stack) */
     /* Need to update the oldest saved frame pointer here as the execution of
        the handler may have caused the current fiber stack to reallocate. */
        UPDATE_BASE_POINTER(%r10)
        jmp     LBL(do_perform)
CFI_ENDPROC
END_FUNCTION(caml_reperform)

FUNCTION(caml_perform_handled)
CFI_STARTPROC
    /*  %rax: handler
        %rbx: op */
        movq    Caml_state(current_stack), %rsi /* %rsi := old stack */
        movq    Stack_handler(%rsi), %r11
        cmpq    $0, Handler_is_handled(%r11)
        je      LBL(perform_handled_slow)
        LEA_VAR(caml_minor_cycles_started, %r11)
        movq    (%r11), %r11
        cmpq    %r11, Stack_dirty_minor_cycle(%rsi)
        je      LBL(perform_handled_dirty_recorded)
        CFI_REMEMBER_STATE
        ENTER_FUNCTION
        movq    %rax, %r12                      /* save handler across C call */
        movq    %rsi, %r13                      /* save old stack across C call */
        movq    %rsi, C_ARG_1
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_record_dirty_suspended_stack))
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        CFI_RESTORE_STATE
        movq    %r12, %rax
        movq    %r13, %rsi
LBL(perform_handled_dirty_recorded):
        movq    %rsp, Stack_sp(%rsi)
        leaq    Stack_cont_last_fiber(%rsi), %rdi /* %rdi := cont */
        movq    $0, Cont_gc_regs(%rdi)
LBL(do_perform_handled):
    /*  %rax: handler
        %rbx: op
        %rdi: continuation
        %rsi: old stack */
#if defined(WITH_THREAD_SANITIZER)
        ENTER_FUNCTION
        TSAN_SAVE_CALLER_REGS
        movq    STACK_RETADDR(%rsp), C_ARG_1
        leaq    STACK_ARG_1(%rsp), C_ARG_2
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_tsan_exit_on_perform))
        SWITCH_C_TO_OCAML
        TSAN_RESTORE_CALLER_REGS
        LEAVE_FUNCTION
#endif
        cmpb    $0, G(caml_cpu_ptwrite)(%rip)
        je      1f
        ptwriteq Stack_id(%rsi)
1:      leaq    1(%rsi), %rcx
        movq    %rcx, Cont_last_fiber(%rdi) /* Set last fiber in continuation */
        movq    Stack_handler(%rsi), %r11   /* %r11 := old stack -> handler */
        movq    Handler_parent(%r11), %r10  /* %r10 := parent stack */
#if defined(WITH_THREAD_SANITIZER)
        pushq   %rax; CFI_ADJUST(8);
        pushq   %rdi; CFI_ADJUST(8);
        pushq   %rsi; CFI_ADJUST(8);
        pushq   %r10; CFI_ADJUST(8);
        pushq   %r11; CFI_ADJUST(8);
        TSAN_EXIT_FUNCTION
        popq    %r11; CFI_ADJUST(-8);
        popq    %r10; CFI_ADJUST(-8);
        popq    %rsi; CFI_ADJUST(-8);
        popq    %rdi; CFI_ADJUST(-8);
        popq    %rax; CFI_ADJUST(-8);
#endif
        CFI_REMEMBER_STATE
        SWITCH_OCAML_STACKS /* preserves r11 and rsi */
        movq    $0, Handler_parent(%r11)    /* Set parent of performer to NULL */
        cmpq    $0, Stack_tls_state(%rsi)
        je      6f
        movq    %r10, %rcx
        UPDATE_TLS_CACHE(%rcx, %rdx)
6:
        addq    $1, %rsi                    /* arg 4: last_fiber := Val_ptr(old) */
        movq    Handler_effect(%r11), %rdx  /* closure: effect handler */
        movq    Handler_apply(%r11), %r10   /* %r10 := 4-arg apply stub */
        FLUSH_DYNAMIC_CACHE(%r11)
        jmp     LBL(caml_perform_enter)
LBL(perform_handled_slow):
        CFI_RESTORE_STATE
    /* Current stack is not a handled handler (mixed Stdlib.Effect, main stack,
       or C callback barrier). Box into the internal handled-effect envelope
       and perform via caml_perform. */
        ENTER_FUNCTION
        movq    %rax, C_ARG_1
        movq    %rbx, C_ARG_2
        SWITCH_OCAML_TO_C
        movq    %r15, Caml_state(young_ptr)
        C_call  (GCALL(caml_box_handled_effect))
        movq    Caml_state(young_ptr), %r15
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        jmp     G(caml_perform)
CFI_ENDPROC
END_FUNCTION(caml_perform_handled)

FUNCTION(caml_reperform_handled)
CFI_STARTPROC
    /*  %rax: handler
        %rbx: op
        %rdi: continuation
        %rsi: last_fiber */
        cmpq    $1, Cont_last_fiber(%rdi)
        je      LBL(raise_resume_failure)
        movq    Caml_state(current_stack), %r10
        movq    Stack_handler(%r10), %r11
        cmpq    $0, Handler_is_handled(%r11)
        je      LBL(reperform_handled_slow)
        leaq    -Stack_cont_last_fiber(%rdi), %r10 /* %r10 := head stack */
        cmpq    $0, Stack_idled_from_high(%r10)
        je      LBL(reperform_handled_check_dirty)
        CFI_REMEMBER_STATE
        ENTER_FUNCTION
        movq    %rax, %r12
        movq    %rdi, %r13
        movq    %rdi, C_ARG_1
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_cont_wake_stacks))
        movq    %rax, %r10
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        CFI_RESTORE_STATE
        movq    %r12, %rax
        movq    %r13, %rdi
        testq   %r10, %r10
        jz      LBL(raise_resume_failure)
        movq    Cont_last_fiber(%rdi), %rsi
        leaq    -Stack_cont_last_fiber(%rdi), %r10 /* %r10 := head stack */
LBL(reperform_handled_check_dirty):
        LEA_VAR(caml_minor_cycles_started, %r11)
        movq    (%r11), %r11
        cmpq    %r11, Stack_dirty_minor_cycle(%r10)
        je      LBL(reperform_handled_append)
        CFI_REMEMBER_STATE
        ENTER_FUNCTION
        movq    %rax, %r12
        movq    %rdi, %r13
        movq    %r10, C_ARG_1
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_record_dirty_suspended_stack))
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        CFI_RESTORE_STATE
        movq    %r12, %rax
        movq    %r13, %rdi
        movq    Cont_last_fiber(%rdi), %rsi
LBL(reperform_handled_append):
        movq    %rsi, %r10                       /* %r10 := last_fiber */
        movq    Caml_state(current_stack), %rsi  /* %rsi := old stack */
        movq    Stack_handler_from_cont(%r10), %r10
        movq    %rsi, Handler_parent(%r10)       /* Append to last_fiber */
        UPDATE_BASE_POINTER(%r10)
        jmp     LBL(do_perform_handled)
LBL(reperform_handled_slow):
        ENTER_FUNCTION
        movq    %rdi, %r12                       /* save cont */
        movq    %rsi, %r13                       /* save last_fiber */
        movq    %rax, C_ARG_1
        movq    %rbx, C_ARG_2
        movq    %r12, C_ARG_3
        SWITCH_OCAML_TO_C
        movq    %r15, Caml_state(young_ptr)
        C_call  (GCALL(caml_box_handled_effect_reperform))
        movq    Caml_state(young_ptr), %r15
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        movq    %r12, %rbx                       /* arg 2: cont */
        movq    %r13, %rdi                       /* arg 3: last_fiber */
        jmp     G(caml_reperform)
CFI_ENDPROC
END_FUNCTION(caml_reperform_handled)

/* Perform a preemption.
   Called from [caml_do_call_gc] after [caml_garbage_collection] and
   before restoring registers, when [Caml_state->preemption_pending] is
   non-zero.
*/
FUNCTION(caml_preempt)
CFI_STARTPROC
        CFI_SIGNAL_FRAME
        /* Restore the young_ptr that was saved at the beginning of
           SAVE_ALL_REGS, in caml_call_gc */
        movq Caml_state(young_ptr), %r15
        SWITCH_OCAML_TO_C
        /* We're about to store the current gc_regs in a continuation, so we
           need to make sure there's another one available for the preemption
           handler */
        C_call  (GCALL(caml_ensure_gc_regs))
        movq    Caml_state(current_stack), C_ARG_1
        C_call  (GCALL(caml_record_dirty_suspended_stack))
        C_call  (GCALL(caml_get_preemption_effect)) /* %rax := Preemption */
        SWITCH_C_TO_OCAML
        movq    $0, Caml_state(preemption_pending)
        movq    Caml_state(current_stack), %rsi /* %rsi := old stack */
        leaq    Stack_cont_last_fiber(%rsi), %rbx /* %rbx := embedded cont */
        leaq    1(%rsi), %rdi   /* %rdi (last_fiber) := Val_ptr(old stack) */
        movq    Caml_state(gc_regs), %r12
        movq    %r12, Cont_gc_regs(%rbx) /* save gc_regs in continuation */
        /* clear gc_regs, as we'll be leaving the runtime after the effect is
           performed */
        movq    $0, Caml_state(gc_regs)
        /* Perform the preemption effect */
        jmp     LBL(do_perform)
CFI_ENDPROC
END_FUNCTION(caml_preempt)

/* The TSan instrumentation shared by the resume primitives */
#if defined(WITH_THREAD_SANITIZER)
#define RESUME_SWITCH_TSAN \
    /* Save non-callee-saved registers %rax, %rdx, %rsi and %r10 before C call */ \
        ENTER_FUNCTION ; \
        pushq   %rax; CFI_ADJUST(8); \
        pushq   %rdx; CFI_ADJUST(8); \
        pushq   %rsi; CFI_ADJUST(8); \
        pushq   %r10; CFI_ADJUST(8); \
    /* Necessary to include the caller in the TSan backtrace */ \
        TSAN_ENTER_FUNCTION(32) ; \
        popq    %r10; CFI_ADJUST(-8); \
        popq    %rsi; CFI_ADJUST(-8); \
        popq    %rdx; CFI_ADJUST(-8); \
        popq    %rax; CFI_ADJUST(-8); \
        TSAN_SAVE_CALLER_REGS ; \
    /* Signal to TSan all stack frames exited by the perform. */ \
        movq    Stack_sp(%r10), %r11 ; \
        movq    STACK_RETADDR(%r11), C_ARG_1 ; /* arg 1: pc of perform */ \
        leaq    STACK_ARG_1(%r11), C_ARG_2 ;   /* arg 2: sp at perform */ \
        movq    %r10, C_ARG_3 ;                /* arg 3: fiber */ \
        SWITCH_OCAML_TO_C ; \
        C_call  (GCALL(caml_tsan_entry_on_resume)) ; \
        SWITCH_C_TO_OCAML ; \
        TSAN_RESTORE_CALLER_REGS ; \
        LEAVE_FUNCTION
#else
#define RESUME_SWITCH_TSAN
#endif

/* Consume the continuation in %rax, make the current stack its parent, and
   switch to it. The payload register %rbx (and, for the backtrace variant,
   the restored backtrace) is preserved across the switch. On a preemption
   continuation this jumps to LBL(resume_preemption); otherwise it falls
   through to the caller's tail. Shared by caml_continue / caml_discontinue /
   caml_discontinue_with_backtrace. */
#define DO_RESUME_SWITCH \
    /* Fast path: when not marking (or already marked in this major cycle) \
       and not idled, take Cont_last_fiber directly without a C call. */ \
        leaq   -Stack_cont_last_fiber(%rax), %r10 ; /* %r10 := head stack */ \
        LEA_VAR(caml_gc_phase, %rcx) ; \
        cmpl   $0, (%rcx) ;             /* Phase_sweep_main (not marking)? */ \
        je     0f ; \
        LEA_VAR(caml_major_cycles_completed, %rcx) ; \
        movq   (%rcx), %rcx ; \
        leaq   2(%rcx, %rcx), %rcx ;    /* Cont_mark_done(completed + 1) */ \
        cmpq   %rcx, Stack_mark_cycle(%r10) ; \
        jne    1f ; \
0:      movq   Cont_last_fiber(%rax), %r13 ; /* %r13 := Val_ptr(last_fiber) */ \
        cmpq   $1, %r13 ;               /* Val_ptr(NULL)? */ \
        je     1f ; \
        cmpq   $0, Stack_idled_from_high(%r10) ; \
        jne    1f ; \
        movq   $1, Cont_last_fiber(%rax) ; /* Val_ptr(NULL) */ \
        movq   Cont_gc_regs(%rax), %rdx ; \
        movq   $0, Cont_gc_regs(%rax) ; \
        jmp    2f ; \
1:      movq   %rax, %r13 ;             /* %r13 := the continuation */ \
        pushq  Cont_gc_regs(%rax) ;     /* 0 for normal, gc_regs for preemption */ \
        CFI_ADJUST(8) ; \
        movq   %rax, C_ARG_1 ; \
        SWITCH_OCAML_TO_C ; \
        C_call (GCALL(caml_continuation_use_noexc)) ; /* %rax := Val_ptr(last_fiber) */ \
        SWITCH_C_TO_OCAML ; \
    /* check if stack null, then already used */ \
        cmpq   $1, %rax ; \
        je     LBL(continuation_already_resumed) ; \
        movq   $0, Cont_gc_regs(%r13) ; \
        leaq   -Stack_cont_last_fiber(%r13), %r10 ; /* %r10 := head stack */ \
        movq   %rax, %r13 ;             /* %r13 := Val_ptr(last_fiber) */ \
        popq   %rdx; CFI_ADJUST(-8) ; \
2:      RESUME_SWITCH_TSAN ; \
    /* Record fiber id */ \
        cmpb    $0, G(caml_cpu_ptwrite)(%rip) ; \
        je      3f ; \
        ptwriteq Stack_id(%r10) ; \
    /* Add current stack to the last fiber */ \
3:      movq    Stack_handler_from_cont(%r13), %rdi ; \
        movq    Caml_state(current_stack), %rsi ; \
        movq    %rsi, Handler_parent(%rdi) ; \
    /* Need to update the oldest saved frame pointer here as the current \
       fiber stack may have been reallocated or we may be resuming a \
       computation that was not originally run here. */ \
        UPDATE_BASE_POINTER(%rdi) ; \
        SWITCH_OCAML_STACKS ; \
        FLUSH_DYNAMIC_CACHE(%r13) ; \
    /* Recompute the cached TLS state. */ \
        movq    %r10, %r13 ; \
        UPDATE_TLS_CACHE(%r13, %rcx) ; \
        testq   %rdx, %rdx ;               /* Do we have a gc_regs? */ \
        jnz     LBL(resume_preemption)

FUNCTION(caml_continue)
CFI_STARTPROC
    /* %rax -> continuation, %rbx -> value */
        DO_RESUME_SWITCH
LBL(caml_continue_enter):
    /* Return the value to the perform site on the resumed stack.

       Handled fibers usually enter [caml_perform_handled] with [push]
       and [jmp] rather than [call], so we resume them with [pop] and
       [jmp] to leave the hardware return stack buffer
       undisturbed. Ordinary fibers usually enter [caml_perform] with
       [call], so we resume them with [ret]. Either sequence jumps to
       the same address when an effect crosses between the two handler
       kinds. */
        movq    %rbx, %rax
        movq    Stack_handler(%r10), %rcx
        cmpq    $0, Handler_is_handled(%rcx)
        je      LBL(caml_continue_ret)
        CFI_REMEMBER_STATE
        popq    %rcx
        CFI_ADJUST(-8)
        CFI_REGISTER(rip, rcx)
        jmp     *%rcx
LBL(caml_continue_ret):
        CFI_RESTORE_STATE
        ret
LBL(resume_preemption): /* %rdx -> gc_regs */
        /* This continuation represents a preemption, meaning we have to restore
           its gc_regs before resuming */
        movq    %rdx, Caml_state(gc_regs)  /* Save gc_regs */
        movq    %r15, Caml_state(young_ptr)
        /* Before restoring registers, redo whatever allocation was interrupted
           by preemption. This ensures r15 will point to a valid allocation in
           the (possibly new) young heap. */
        ENTER_FUNCTION /* Push frame pointer so that
                          caml_redo_preempted_allocation sees the expected stack
                          layout, and restore_regs_and_ret can pop it. */
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_redo_preempted_allocation))
        SWITCH_C_TO_OCAML
        /* Jump into the second half of caml_do_call_gc, which will restore the
           registers and `ret` to resume */
LBL(caml_continue_preempted):
        jmp     LBL(restore_regs_and_ret)
LBL(continuation_already_resumed):
    /* Drop the gc_regs slot pushed by DO_RESUME_SWITCH, so that the
       caller's return address is on top of the stack again if it is
       scanned during the raise. */
        addq    $8, %rsp
        CFI_ADJUST(-8)
        ENTER_FUNCTION
        TSAN_ENTER_FUNCTION(0) /* Necessary to include the caller in the TSan
                                  backtrace */
        LEA_VAR(caml_raise_resume_failure, %rax)
        jmp LBL(caml_c_call)
CFI_ENDPROC
END_FUNCTION(caml_continue)

FUNCTION(caml_discontinue)
CFI_STARTPROC
    /* %rax -> continuation, %rbx -> exn */
        DO_RESUME_SWITCH
LBL(caml_discontinue_enter):
    /* Raise the exception within the resumed computation. */
        movq    %rbx, %rax
        jmp     G(caml_raise_exn)
CFI_ENDPROC
END_FUNCTION(caml_discontinue)

FUNCTION(caml_discontinue_with_backtrace)
CFI_STARTPROC
    /* %rax -> continuation, %rbx -> exn, %rdi -> backtrace */
    /* Restore the provided backtrace before switching and reraising. The
       backtrace buffer lives in the domain state, so restoring it before the
       stack switch is fine. The continuation is carried in %r12 and the
       exception in %rbx across the C call; both are C-callee-saved. */
        movq    %rdi, C_ARG_2                 /* arg 2: backtrace */
        movq    %rbx, C_ARG_1                 /* arg 1: exn */
        movq    %rax, %r12                    /* save continuation */
        SWITCH_OCAML_TO_C
        C_call  (GCALL(caml_restore_raw_backtrace))
        SWITCH_C_TO_OCAML
        movq    %r12, %rax                    /* restore continuation */
        DO_RESUME_SWITCH
LBL(caml_discontinue_with_backtrace_enter):
    /* Reraise the exception within the resumed computation. */
        movq    %rbx, %rax
        jmp     G(caml_reraise_exn)
CFI_ENDPROC
END_FUNCTION(caml_discontinue_with_backtrace)

/* Run a function on a new stack,
   then invoke either the value or exception handler */
FUNCTION(caml_runstack)
CFI_STARTPROC
        CFI_SIGNAL_FRAME
        ENTER_FUNCTION
#ifdef WITH_THREAD_SANITIZER
     /* Save non-callee-saved registers %rax and %rdi before C call */
        pushq   %rax; CFI_ADJUST(8);
        pushq   %rdi; CFI_ADJUST(8);
     /* Necessary to include the caller of caml_runstack in TSan backtrace */
        TSAN_ENTER_FUNCTION(16)
        popq   %rdi; CFI_ADJUST(-8);
        popq   %rax; CFI_ADJUST(-8);
#endif
    /* %rax -> fiber, %rbx -> fun, %rdi -> arg */
        andq    $-2, %rax       /* %rax = Ptr_val(%rax) */
    /* save old stack pointer and exception handler */
        movq    Caml_state(current_stack), %rcx
        movq    Caml_state(exn_handler), %r10
        movq    %rsp, Stack_sp(%rcx)
        movq    %r10, Stack_exception(%rcx)
    /* save local allocations state that the OCaml code might have modified */
        movq    Caml_state(local_sp), %r10
        movq    %r10, Stack_local_sp(%rcx)
    /* Load new stack pointer and set parent */
        movq    Stack_handler(%rax), %r11
        movq    %rcx, Handler_parent(%r11)
        movq    %rax, Caml_state(current_stack)
        movq    Stack_sp(%rax), %r11
#if Stack_padding_word
    /* If the stack has a padding word, advance an additional word so that it
       will be 16-aligned when entering OCaml */
        subq    $8, %r11
#endif
    /* Load all local allocations state for the new stack */
        movq    Stack_local_sp(%rax), %r10
        movq    %r10, Caml_state(local_sp)
        movq    Stack_local_top(%rax), %r10
        movq    %r10, Caml_state(local_top)
        movq    Stack_local_limit(%rax), %r10
        movq    %r10, Caml_state(local_limit)
    /* Create an exception handler on the target stack
       after 16byte DWARF & gc_regs block (which is unused here) */
        subq    $32, %r11
        leaq    LBL(fiber_exn_handler)(%rip), %r10
        movq    %r10, 8(%r11)
    /* link the previous exn_handler so that copying stacks works */
        movq    Stack_exception(%rax), %r10
        movq    %r10, 0(%r11)
        movq    %r11, Caml_state(exn_handler)
    /* Switch to the new stack */
        movq    %r11, %rsp
        FLUSH_DYNAMIC_CACHE(%r11)
    /* If the new fiber is preemptible, cache its TLS state. */
        movq    Stack_tls_state(%rax), %r10
        testq   %r10, %r10
        jz      6f
        movq    %r10, Caml_state(tls_state)
6:
#ifdef ASM_CFI_SUPPORTED
        CFI_REMEMBER_STATE
    /* Offset from %rsp to the parent field of this fiber's handler */
#define RUNSTACK_PARENT_OFFSET                  \
  (16 /* exn */ +                               \
   8 /* gc_regs slot (unused) */ +              \
   8 /* C_STACK_SP for DWARF (unused) */ +      \
   16 * Stack_padding_word +                    \
   Handler_parent)
        .ifge RUNSTACK_PARENT_OFFSET - 8192
        .error "RUNSTACK_PARENT_OFFSET out of range for 2-byte SLEB128"
        .endif
        .cfi_escape DW_CFA_def_cfa_expression, 4+3+2,           \
          DW_OP_breg + DW_REG_rsp,                              \
            SLEB128_2(RUNSTACK_PARENT_OFFSET), DW_OP_deref,     \
          DW_OP_plus_uconst, Stack_sp, DW_OP_deref,             \
          DW_OP_plus_uconst, RETADDR_ENTRY_SIZE
#undef RUNSTACK_PARENT_OFFSET
#endif
        movq    %rdi, %rax /* first argument */
        CHECK_STACK_ALIGNMENT;
LBL(caml_runstack_enter):
        callq   *(%rbx) /* closure in %rbx (second argument) */
LBL(frame_runstack):
        leaq    32(%rsp), %r11 /* SP with exn handler popped */
#if Stack_padding_word
    /* Pop the additional alignment padding word *and* the stack padding word,
       so that %r11 points to the handler struct. */
        addq    $16, %r11
#endif
        movq    Handler_value(%r11), %rbx
1:      movq    Caml_state(current_stack), C_ARG_1 /* arg to caml_free_stack */
    /* The old (currently the current) stack is about to be freed, so
       there is nothing to do in terms of local allocations state. */
    /* restore parent stack and exn_handler into Caml_state */
        movq    Handler_parent(%r11), %r10
        movq    Stack_exception(%r10), %r11
        movq    %r10, Caml_state(current_stack)
        movq    %r11, Caml_state(exn_handler)
    /* Restore all local allocations state for the new stack */
        movq    Stack_local_sp(%r10), %r11
        movq    %r11, Caml_state(local_sp)
        movq    Stack_local_top(%r10), %r11
        movq    %r11, Caml_state(local_top)
        movq    Stack_local_limit(%r10), %r11
        movq    %r11, Caml_state(local_limit)
        FLUSH_DYNAMIC_CACHE(%r11)
    /* If the dying fiber owned the TLS state, recompute the cache. */
        cmpq    $0, Stack_tls_state(C_ARG_1)
        je      6f
        movq    %r10, %r11
        UPDATE_TLS_CACHE(%r11, %rcx)
6:
    /* free old stack by switching directly to c_stack; is a no-alloc call */
        movq    Stack_sp(%r10), %r13 /* saved across C call */
        CFI_RESTORE_STATE
        CFI_REMEMBER_STATE
        CFI_DEF_CFA_REGISTER(DW_REG_r13)
        movq    %rax, %r12 /* save %rax across C call */
        movq    Caml_state(c_stack), %rsp
        C_call  (GCALL(caml_free_stack))
    /* switch directly to parent stack with correct return */
        movq    %r13, %rsp
        CFI_RESTORE_STATE
    /* signal to TSan that we exit caml_runstack (no registers to save here) */
        TSAN_EXIT_FUNCTION
        movq    %r12, %rax
    /* Invoke handle_value (or handle_exn) */
        LEAVE_FUNCTION
LBL(caml_runstack_exit):
        jmp     *(%rbx)
LBL(caml_runstack_exn):
LBL(fiber_exn_handler):
        leaq    16(%rsp), %r11
#if Stack_padding_word
    /* Pop the additional alignment padding word *and* the stack padding word,
       so that %r11 points to the handler struct. */
        addq    $16, %r11
#endif
        movq    Handler_exception(%r11), %rbx
        jmp     1b
CFI_ENDPROC
END_FUNCTION(caml_runstack)

FUNCTION(caml_ml_array_bound_error)
CFI_STARTPROC
        ENTER_FUNCTION
    /* No registers require saving before C call to TSan */
        TSAN_ENTER_FUNCTION(0)
        LEA_VAR(caml_array_bound_error_asm, %rax)
        jmp     LBL(caml_c_call)
CFI_ENDPROC
END_FUNCTION(caml_ml_array_bound_error)

FUNCTION(caml_ml_array_align_error)
CFI_STARTPROC
        ENTER_FUNCTION
        LEA_VAR(caml_array_align_error_asm, %rax)
        jmp     LBL(caml_c_call)
CFI_ENDPROC
END_FUNCTION(caml_ml_array_align_error)

FUNCTION(caml_assert_stack_invariants)
CFI_STARTPROC
        movq    Caml_state(current_stack), %r11
        movq    %rsp, %r10
        subq    %r11, %r10      /* %r10: number of bytes left on stack */
        /* can be two words over: the return addresses */
        cmp     $((Stack_threshold_words + Stack_ctx_words - 2)*8), %r10
        jge     1f
        int3
1:      ret
CFI_ENDPROC
END_FUNCTION(caml_assert_stack_invariants)

#ifdef WITH_ADDRESS_SANITIZER

/******************************************************************************/
/* AddressSanitizer reports */
/******************************************************************************/

/* OCaml code calls [caml_asan_report_<access><size>_noabort<suffix>] with the
   address of an invalid access in %rdi, and goes on with the access when the
   report returns. These functions preserve all the general-purpose registers
   except %r11, and the vector and mask registers that the suffix names: xmm
   without a suffix, ymm for [_avx], zmm and the masks for [_avx512]. They
   align the stack themselves. */

#define ASAN_REPORT_SAVE_AREA_XMM (SIMD_REGS_OFFSET + 16*16)
#define ASAN_REPORT_SAVE_AREA_YMM (SIMD_REGS_OFFSET + 16*32)
#define ASAN_REPORT_SAVE_AREA_ZMM (K_REGS_OFFSET + 7*8)

#define Make_asan_report(access, size, suffix, simd)                 \
    FUNCTION(caml_asan_report_##access##size##_noabort##suffix);     \
    CFI_STARTPROC;                                                   \
        pushq   %rbp; CFI_ADJUST(8); CFI_OFFSET(rbp, -16);           \
        movq    %rsp, %rbp; CFI_DEF_CFA_REGISTER(rbp);               \
        pushq   %rax;                                                \
        pushq   %rcx;                                                \
        pushq   %rdx;                                                \
        pushq   %rsi;                                                \
        pushq   %rdi;                                                \
        pushq   %r8;                                                 \
        pushq   %r9;                                                 \
        pushq   %r10;                                                \
        pushq   %r15; CFI_OFFSET(r15, -88);                          \
        subq    $ASAN_REPORT_SAVE_AREA_##simd, %rsp;                 \
        andq    $-16, %rsp;                                          \
    /* The macros that save the vector registers are relative to %r15 */ \
        movq    %rsp, %r15;                                          \
        SAVE_##simd##_REGS                                           \
        movq    $size, %rsi;                                         \
        call    GCALL(__asan_report_##access##_n_noabort);           \
        RESTORE_##simd##_REGS                                        \
        leaq    -9*8(%rbp), %rsp;                                    \
        popq    %r15; CFI_SAME_VALUE(r15);                           \
        popq    %r10;                                                \
        popq    %r9;                                                 \
        popq    %r8;                                                 \
        popq    %rdi;                                                \
        popq    %rsi;                                                \
        popq    %rdx;                                                \
        popq    %rcx;                                                \
        popq    %rax;                                                \
        popq    %rbp; CFI_DEF_CFA_REGISTER(rsp); CFI_ADJUST(-8);     \
        CFI_SAME_VALUE(rbp);                                         \
        ret;                                                         \
    CFI_ENDPROC;                                                     \
    END_FUNCTION(caml_asan_report_##access##size##_noabort##suffix)

#define Make_asan_reports(size)                  \
    Make_asan_report(load, size, , XMM);         \
    Make_asan_report(load, size, _avx, YMM);     \
    Make_asan_report(load, size, _avx512, ZMM);  \
    Make_asan_report(store, size, , XMM);        \
    Make_asan_report(store, size, _avx, YMM);    \
    Make_asan_report(store, size, _avx512, ZMM)

Make_asan_reports(1)
Make_asan_reports(2)
Make_asan_reports(4)
Make_asan_reports(8)
Make_asan_reports(16)
Make_asan_reports(32)
Make_asan_reports(64)

#endif /* WITH_ADDRESS_SANITIZER */

        TEXT_SECTION(caml_system__code_end)
        .globl  G(caml_system__code_end)
G(caml_system__code_end):

/* Frametable - GC roots for callback */
/* Uses the same naming convention as ocamlopt generated modules. */
        .data
        .globl  G(caml_system__frametable)
        .align  EIGHT_ALIGN
G(caml_system__frametable):
        .quad   2            /* two descriptors */
        /* Each descriptor is preceded by a "delta" byte. These return-to-C
           descriptors do not fit the "short" format, so each escapes: a 0
           delta byte followed by a descriptor in the medium format (which
           carries its own relative return address). See frame_descriptors.h. */
        .byte   0            /* escape: medium descriptor follows */
        .4byte  LBL(108) - . /* return address into callback */
        .value  -1           /* negative frame size => use callback link */
        .value  0            /* no roots here */
        .byte   0            /* escape: medium descriptor follows */
        .4byte  LBL(frame_runstack) - . /* return address into fiber_val_handler */
        .value  -1                      /* negative frame size => use callback link */
        .value  0                       /* no roots here */

#if defined(SYS_macosx)
        .literal16
#elif defined(SYS_mingw64) || defined(SYS_cygwin)
        .section .rdata,"dr"
#else
        .section    .rodata.cst16,"aM",@progbits,16
#endif
        .globl  G(caml_negf_mask)
        .align  SIXTEEN_ALIGN
G(caml_negf_mask):
        .quad   0x8000000000000000, 0
        .globl  G(caml_absf_mask)
        .align  SIXTEEN_ALIGN
G(caml_absf_mask):
        .quad   0x7FFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF
        .globl  G(caml_negf32_mask)
        .align  SIXTEEN_ALIGN
G(caml_negf32_mask):
        .quad   0x80000000, 0
        .globl  G(caml_absf32_mask)
        .align  SIXTEEN_ALIGN
G(caml_absf32_mask):
        .quad   0xFFFFFFFF7FFFFFFFL, 0xFFFFFFFFFFFFFFFF

        NONEXECSTACK_NOTE

#ifndef SYS_macosx
/* Record effect machinery branch offsets for magic trace */
.pushsection .note.ocaml_eff,"?",%note
.balign 4
        .long   LBL(ocaml_eff_owner_end) - LBL(ocaml_eff_owner)
        .long   LBL(ocaml_eff_desc_end) - LBL(ocaml_eff_desc)
        .long   2
LBL(ocaml_eff_owner):
        .asciz  "OCaml"
LBL(ocaml_eff_owner_end):
        .balign 4
LBL(ocaml_eff_desc):
        .quad   LBL(caml_runstack_enter) - G(caml_runstack)
        .quad   LBL(caml_runstack_exit) - G(caml_runstack)
        .quad   LBL(caml_runstack_exn) - G(caml_runstack)
        .quad   LBL(caml_perform_enter) - G(caml_perform)
        .quad   LBL(caml_continue_enter) - G(caml_continue)
        .quad   LBL(caml_continue_preempted) - G(caml_continue)
        .quad   LBL(caml_discontinue_enter) - G(caml_discontinue)
        .quad   LBL(caml_discontinue_with_backtrace_enter) - G(caml_discontinue_with_backtrace)
        .quad   0
LBL(ocaml_eff_desc_end):
        .balign 4
.popsection
#endif
