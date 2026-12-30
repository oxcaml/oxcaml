/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*             Xavier Leroy, projet Gallium, INRIA Rocquencourt           */
/*             Tom Kelly, OCaml Labs Consultancy, UK                      */
/*                                                                        */
/*   Copyright 2013 Institut National de Recherche en Informatique et     */
/*     en Automatique.                                                    */
/*   Copyright 2022 OCaml Labs Consultancy Ltd.                           */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

/* Asm part of the runtime system, ARM processor, 64-bit mode */
/* Must be preprocessed by cpp */

#define CAML_INTERNALS

#include "caml/m.h"
#include "caml/asm.h"
#include "caml/asm_offsets.h"

/* Special registers */

#define DOMAIN_STATE_PTR x28
#define TRAP_PTR x26
#define ALLOC_PTR x27
#define ADDITIONAL_ARG x8
#define STACK_ARG_BEGIN x20
#define STACK_ARG_END x21
#define TMP x16
#define TMPW w16
#define TMP2 x17

#define C_ARG_1 x0
#define C_ARG_2 x1
#define C_ARG_3 x2
#define C_ARG_4 x3

/* DWARF

   These ARM64 specific register numbers are coming from
   Table 4 ("Mapping from DWARF register numbers to Arm
   64-bit architecture registers") of:

     https://developer.arm.com/documentation/ihi0057/latest

 */

#define DW_REG_x21                21
#define DW_REG_x29                29
#define DW_REG_sp                 31

/* The operand of DW_OP_breg is a signed LEB128, so a single byte can only
   encode -64..63: larger non-negative offsets silently decode as negative.
   SLEB128_2 always uses two bytes, which is valid for 0..8191; each use must
   be guarded by an assembly-time range check. */
#define SLEB128_2(x) (((x) & 0x7f) | 0x80), (((x) >> 7) & 0x7f)


        .set    domain_curr_field, 0
#if defined(SYS_macosx)
#define DOMAIN_STATE(c_type, name) DOMAIN_STATE c_type, name
        .macro DOMAIN_STATE c_type, name
        .equ    domain_field_caml_\name, domain_curr_field
        .set    domain_curr_field, domain_curr_field + 1
        .endm
#else
#define DOMAIN_STATE(c_type, name) \
        .equ    domain_field_caml_##name, domain_curr_field ; \
        .set    domain_curr_field, domain_curr_field + 1
#endif
#include "../runtime/caml/domain_state.tbl"
#undef DOMAIN_STATE

#define Caml_state(var) [DOMAIN_STATE_PTR, 8*domain_field_caml_##var]

/* Globals and labels */
#if defined(SYS_macosx)
#define CAMLSEP(x,y) caml_##x##__##y
#define G(sym) _##sym
#define L(lbl) L##lbl
#else
#define CAMLSEP(x,y) caml_##x##__##y
#define G(sym) sym
#define L(lbl) .L##lbl
#endif

#if defined(SYS_macosx)

#define ADDRGLOBAL(reg,symb) ADDRGLOBAL reg, symb
        .macro ADDRGLOBAL reg, symb
        adrp        TMP2, G(\symb)@GOTPAGE
        ldr         \reg, [TMP2, G(\symb)@GOTPAGEOFF]
        .endm
#elif defined(__PIC__)
#define ADDRGLOBAL(reg,symb) \
        adrp    TMP2, :got:G(symb); \
        ldr     reg, [TMP2, #:got_lo12:G(symb)]
#else

#define ADDRGLOBAL(reg,symb) \
        adrp    reg, G(symb); \
        add     reg, reg, #:lo12:G(symb)

#endif

#if defined(FUNCTION_SECTIONS)
#define TEXT_SECTION(name) .section .text.caml.##name,"ax",%progbits
#else
#define TEXT_SECTION(name)
#endif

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

#if defined(SYS_macosx)

#define FUNCTION(name) FUNCTION name
        .macro FUNCTION name
        TEXT_SECTION(G(\name))
        .align 2
        .globl G(\name)
G(\name):
        .endm
#define END_FUNCTION(name)

#define OBJECT(name) OBJECT name
        .macro OBJECT name
        .data
        .align  3
        .globl  G(\name)
G(\name):
        .endm
#define END_OBJECT(name)

#else

#define FUNCTION(name) \
        TEXT_SECTION(name); \
        .align  2; \
        .globl  G(name); \
        TYPE_DIRECTIVE(G(name),%function) \
G(name):
#define END_FUNCTION(name) \
        SIZE_DIRECTIVE(G(name))

#define OBJECT(name) \
        .data; \
        .align  3; \
        .globl  G(name); \
        TYPE_DIRECTIVE(G(name),%object) \
G(name):
#define END_OBJECT(name) \
        SIZE_DIRECTIVE(G(name))
#endif

/* Function prologue and epilogue */

.macro ENTER_FUNCTION
        CFI_OFFSET(29, -16)
        CFI_OFFSET(30, -8)
        stp     x29, x30, [sp, -16]!
        CFI_ADJUST(16)
        add     x29, sp, #0
.endm

.macro LEAVE_FUNCTION
        ldp     x29, x30, [sp], 16
        CFI_ADJUST(-16)
.endm

/* Stack switching operations */

#define Stack_cont_last_fiber(reg) [reg, #Stack_cont_last_fiber_offset]
#define Stack_sp(reg)           [reg, #Stack_sp_offset]
#define Stack_exception(reg)    [reg, #Stack_exception_offset]
#define Stack_handler(reg)      [reg, #Stack_handler_offset]
#define Stack_handler_from_cont(reg) \
                                [reg, #Stack_handler_from_cont_offset]
#define Stack_local_sp(reg)     [reg, #Stack_local_sp_offset]
#define Stack_local_top(reg)    [reg, #Stack_local_top_offset]
#define Stack_local_limit(reg)  [reg, #Stack_local_limit_offset]
#define Stack_tls_state(reg)    [reg, #Stack_tls_state_offset]
#define Stack_idled_from_high(reg) \
                                [reg, #Stack_idled_from_high_offset]
#define Stack_dirty_minor_cycle(reg) \
                                [reg, #Stack_dirty_minor_cycle_offset]
#define Stack_mark_cycle(reg)   [reg, #Stack_mark_cycle_offset]
#define Handler_value(reg)      [reg, #Handler_value_offset]
#define Handler_exception(reg)  [reg, #Handler_exception_offset]
#define Handler_effect(reg)     [reg, #Handler_effect_offset]
#define Handler_parent(reg)     [reg, #Handler_parent_offset]
#define Handler_apply(reg)      [reg, #Handler_apply_offset]
#define Handler_is_handled(reg) [reg, #Handler_is_handled_offset]
#define Cstack_stack(reg)       [reg, #Cstack_stack_offset]
#define Cstack_sp(reg)          [reg, #Cstack_sp_offset]
#define Cstack_prev(reg)        [reg, #Cstack_prev_offset]
#define Cstack_async_exn_handler(reg) \
                                [reg, #Cstack_async_exn_handler_offset]

/* Continuation values
 *
 * A continuation is a two or three word object:
 *
 * - The first field points to a fiber. That fiber will point to
 *   its parent at Handler_parent(Stack_handler(f))
 * - The second field points to the last fiber in the linked-list formed by
 *   the parent pointer
 * - The third field, if present, points to a [gc_regs] struct for a
 *   continuation produced by a preemption
 */
#define Cont_last_fiber(reg) [reg]
#define Cont_gc_regs(reg)    [reg, #8]

.macro WOSIZE_BLOCK_VAL dst, src
        ldr     \dst, [\src, #-8]
        lsr     \dst, \dst, #10
.endm

/* Switch from OCaml to C stack.

   If a C function is called which might call back into OCaml,
   then nothing may be pushed to the C stack between SWITCH_OCAML_TO_C
   and the next call on the C stack. (This is to ensure frame pointers
   are correctly maintained if the stack is reallocated) */
.macro SWITCH_OCAML_TO_C
    /* Fill in Caml_state->current_stack->sp */
        ldr     TMP, Caml_state(current_stack)
        mov     TMP2, sp
        str     TMP2, Stack_sp(TMP)
    /* No need to update Stack_local_sp: if the runtime
       needs this value, it will copy it out of
       Caml_state first (see caml_refresh_locals). */
    /* Fill in Caml_state->c_stack */
        ldr     TMP2, Caml_state(c_stack)
        str     TMP, Cstack_stack(TMP2)
        mov     TMP, sp
        str     TMP, Cstack_sp(TMP2)
    /* Switch to C stack */
        mov     sp, TMP2
#ifdef ASM_CFI_SUPPORTED
        CFI_REMEMBER_STATE
    /* sp  points to the c_stack_link. */
        .cfi_escape DW_CFA_def_cfa_expression, 5,                 \
           DW_OP_breg + DW_REG_sp, Cstack_sp_offset, DW_OP_deref, \
           DW_OP_plus_uconst, 16 /* fp + retaddr */
#endif
.endm

/* Switch from C to OCaml stack. */
.macro SWITCH_C_TO_OCAML
        ldr     TMP, Cstack_sp(sp)
        mov     sp, TMP
        CFI_RESTORE_STATE
.endm

/* Save all of the registers that may be in use to a free gc_regs bucket
   and store ALLOC_PTR and TRAP_PTR back to Caml_state
   At the end the saved registers are placed in Caml_state(gc_regs)
 */
.macro SAVE_ALL_REGS
    /* First, save the young_ptr & exn_handler */
        str     ALLOC_PTR, Caml_state(young_ptr)
        str     TRAP_PTR, Caml_state(exn_handler)
    /* Now, use TMP to point to the gc_regs bucket */
        ldr     TMP, Caml_state(gc_regs_buckets)
        ldr     TMP2, [TMP, 0] /* next ptr */
        str     TMP2, Caml_state(gc_regs_buckets)
    /* Save allocatable registers */
        stp     x0, x1, [TMP, 16]
        stp     x2, x3, [TMP, 32]
        stp     x4, x5, [TMP, 48]
        stp     x6, x7, [TMP, 64]
        stp     x8, x9, [TMP, 80]
        stp     x10, x11, [TMP, 96]
        stp     x12, x13, [TMP, 112]
        stp     x14, x15, [TMP, 128]
        stp     x19, x20, [TMP, 144]
        stp     x21, x22, [TMP, 160]
        stp     x23, x24, [TMP, 176]
        str     x25, [TMP, 192]
    /* Save caller-save floating-point registers
       (callee-saves are preserved by C functions,
	but only the low 64-bits are preserved,
	save the entire register here for simplicity).  */
        stp     q0, q1, [TMP, 208]
        stp     q2, q3, [TMP, 240]
        stp     q4, q5, [TMP, 272]
        stp     q6, q7, [TMP, 304]
        stp     q8, q9, [TMP, 336]
        stp     q10, q11, [TMP, 368]
        stp     q12, q13, [TMP, 400]
        stp     q14, q15, [TMP, 432]
        stp     q16, q17, [TMP, 464]
        stp     q18, q19, [TMP, 496]
        stp     q20, q21, [TMP, 528]
        stp     q22, q23, [TMP, 560]
        stp     q24, q25, [TMP, 592]
        stp     q26, q27, [TMP, 624]
        stp     q28, q29, [TMP, 656]
        stp     q30, q31, [TMP, 688]
        add     TMP, TMP, #16
        str     TMP, Caml_state(gc_regs)
.endm

/* Undo SAVE_ALL_REGS by loading the registers saved in Caml_state(gc_regs)
   and refreshing ALLOC_PTR & TRAP_PTR from Caml_state */
.macro RESTORE_ALL_REGS
    /* Restore x0, x1, freeing up the next ptr slot */
        ldr     TMP, Caml_state(gc_regs)
        sub     TMP, TMP, #16
    /* Restore registers */
        ldp     x0, x1, [TMP, 16]
        ldp     x2, x3, [TMP, 32]
        ldp     x4, x5, [TMP, 48]
        ldp     x6, x7, [TMP, 64]
        ldp     x8, x9, [TMP, 80]
        ldp     x10, x11, [TMP, 96]
        ldp     x12, x13, [TMP, 112]
        ldp     x14, x15, [TMP, 128]
        ldp     x19, x20, [TMP, 144]
        ldp     x21, x22, [TMP, 160]
        ldp     x23, x24, [TMP, 176]
        ldr     x25, [TMP, 192]
        ldp     q0, q1, [TMP, 208]
        ldp     q2, q3, [TMP, 240]
        ldp     q4, q5, [TMP, 272]
        ldp     q6, q7, [TMP, 304]
        ldp     q8, q9, [TMP, 336]
        ldp     q10, q11, [TMP, 368]
        ldp     q12, q13, [TMP, 400]
        ldp     q14, q15, [TMP, 432]
        ldp     q16, q17, [TMP, 464]
        ldp     q18, q19, [TMP, 496]
        ldp     q20, q21, [TMP, 528]
        ldp     q22, q23, [TMP, 560]
        ldp     q24, q25, [TMP, 592]
        ldp     q26, q27, [TMP, 624]
        ldp     q28, q29, [TMP, 656]
        ldp     q30, q31, [TMP, 688]
    /* Put gc_regs struct back in bucket linked list */
        ldr     TMP2, Caml_state(gc_regs_buckets)
        str     TMP2, [TMP, 0]  /* next ptr */
        str     TMP, Caml_state(gc_regs_buckets)
    /* Reload new allocation pointer & exn handler */
        ldr     ALLOC_PTR, Caml_state(young_ptr)
        ldr     TRAP_PTR, Caml_state(exn_handler)
.endm

/* Flush the per-thread cache of dynamic binding values. */

.macro FLUSH_DYNAMIC_CACHE
        ldr     TMP, Caml_state(dynamic_bindings)
        str     xzr, [TMP, (Dynamic_cache + 0*Dynamic_binding_size + Dynamic_binding_var)]
        str     xzr, [TMP, (Dynamic_cache + 1*Dynamic_binding_size + Dynamic_binding_var)]
        str     xzr, [TMP, (Dynamic_cache + 2*Dynamic_binding_size + Dynamic_binding_var)]
        str     xzr, [TMP, (Dynamic_cache + 3*Dynamic_binding_size + Dynamic_binding_var)]
        str     xzr, [TMP, (Dynamic_cache + 4*Dynamic_binding_size + Dynamic_binding_var)]
        str     xzr, [TMP, (Dynamic_cache + 5*Dynamic_binding_size + Dynamic_binding_var)]
        str     xzr, [TMP, (Dynamic_cache + 6*Dynamic_binding_size + Dynamic_binding_var)]
        str     xzr, [TMP, (Dynamic_cache + 7*Dynamic_binding_size + Dynamic_binding_var)]
.endm

/* See [caml_tls_update_cache]: set (Caml_state->tls_state) to the nearest TLS.
   Must occur after switching stacks. Clobbers \stk and TMP. */

.macro UPDATE_TLS_CACHE stk
9:      ldr     TMP, Stack_tls_state(\stk)
        cbnz    TMP, 8f
        ldr     \stk, Stack_handler(\stk)
        ldr     \stk, Handler_parent(\stk)
        b       9b
8:      str     TMP, Caml_state(tls_state)
.endm

/* Updates the oldest saved frame pointer in the target fiber.

   A fiber stack may need to grow, causing the reallocation of the entire fiber,
   including stack_info and stack_handler structures.
   caml_try_realloc_stack will not be able to update the linked list of
   frame-pointers if it has been split (i.e., in a continuation).
   the resume primitives and caml_reperform use this macro to update the oldest
   saved x29
   (highest one in the stack) in case the fiber was reallocated to reattach the
   frame-pointer linked list.

   REG: Stack_handler(target_fiber)

   The frame pointer will be pushed into the stack immediately after these
   instructions. The offset of the oldest saved x29 in a fiber from the stack
   handler is 48 = 4 words (caml_runstack) + 2 words (x30 and x29).
   */
#ifdef WITH_FRAME_POINTERS
.macro UPDATE_BASE_POINTER reg
        sub     TMP2, sp, 16
        str     TMP2, [\reg, -48]
.endm
#else
.macro UPDATE_BASE_POINTER reg
.endm
#endif

#if defined(WITH_THREAD_SANITIZER) /* { */

/* Push the current value of the link register to the stack. */
.macro TSAN_SETUP_C_CALL
        CFI_OFFSET(30, -16)
        str     x30, [sp, -16]!
        CFI_ADJUST(16)
.endm

/* Restore the value of the link register from the stack. */
.macro TSAN_CLEANUP_AFTER_C_CALL
        ldr     x30, [sp], 16
        CFI_ADJUST(-16)
.endm

/* Invoke a C function, switching back and forth the OCaml and C stacks. */
.macro TSAN_C_CALL fun
        SWITCH_OCAML_TO_C
        TSAN_SETUP_C_CALL
        bl      \fun
        TSAN_CLEANUP_AFTER_C_CALL
        SWITCH_C_TO_OCAML
.endm

/* Invoke __tsan_func_entry(return address in the caller) */
.macro TSAN_ENTER_FUNCTION
        mov     x0, x30        /* arg1: return address in caller */
        TSAN_C_CALL G(__tsan_func_entry)
.endm

/* Invoke __tsan_func_exit(0) */
.macro TSAN_EXIT_FUNCTION
        mov     x0, xzr
        TSAN_C_CALL G(__tsan_func_exit)
.endm

/* This is similar to SAVE_ALL_REGS, but only saving the caller-saved
   registers. */
.macro TSAN_SAVE_CALLER_REGS
    /* First, save the young_ptr & exn_handler */
        str     ALLOC_PTR, Caml_state(young_ptr)
        str     TRAP_PTR, Caml_state(exn_handler)
    /* Now, use TMP to point to the gc_regs bucket */
        ldr     TMP, Caml_state(gc_regs_buckets)
        ldr     TMP2, [TMP, 0] /* next ptr */
        str     TMP2, Caml_state(gc_regs_buckets)
    /* Save caller-saved registers */
        stp     x0, x1, [TMP, 16]
        stp     x2, x3, [TMP, 32]
        stp     x4, x5, [TMP, 48]
        stp     x6, x7, [TMP, 64]
        stp     x8, x9, [TMP, 80]
        stp     x10, x11, [TMP, 96]
        stp     x12, x13, [TMP, 112]
        stp     x14, x15, [TMP, 128]
    /* Save caller-save floating-point registers */
        stp     q0, q1, [TMP, 208]
        stp     q2, q3, [TMP, 240]
        stp     q4, q5, [TMP, 272]
        stp     q6, q7, [TMP, 304]
        stp     q8, q9, [TMP, 336]
        stp     q10, q11, [TMP, 368]
        stp     q12, q13, [TMP, 400]
        stp     q14, q15, [TMP, 432]
        stp     q16, q17, [TMP, 464]
        stp     q18, q19, [TMP, 496]
        stp     q20, q21, [TMP, 528]
        stp     q22, q23, [TMP, 560]
        stp     q24, q25, [TMP, 592]
        stp     q26, q27, [TMP, 624]
        stp     q28, q29, [TMP, 656]
        stp     q30, q31, [TMP, 688]
        add     TMP, TMP, #16
        str     TMP, Caml_state(gc_regs)
.endm

/* This is similar to RESTORE_ALL_REGS, but only restoring the caller-saved
   registers. */
.macro TSAN_RESTORE_CALLER_REGS
    /* Restore x0, x1, freeing up the next ptr slot */
        ldr     TMP, Caml_state(gc_regs)
        sub     TMP, TMP, #16
    /* Restore registers */
        ldp     x0, x1, [TMP, 16]
        ldp     x2, x3, [TMP, 32]
        ldp     x4, x5, [TMP, 48]
        ldp     x6, x7, [TMP, 64]
        ldp     x8, x9, [TMP, 80]
        ldp     x10, x11, [TMP, 96]
        ldp     x12, x13, [TMP, 112]
        ldp     x14, x15, [TMP, 128]
        ldp     q0, q1, [TMP, 208]
        ldp     q2, q3, [TMP, 240]
        ldp     q4, q5, [TMP, 272]
        ldp     q6, q7, [TMP, 304]
        ldp     q8, q9, [TMP, 336]
        ldp     q10, q11, [TMP, 368]
        ldp     q12, q13, [TMP, 400]
        ldp     q14, q15, [TMP, 432]
        ldp     q16, q17, [TMP, 464]
        ldp     q18, q19, [TMP, 496]
        ldp     q20, q21, [TMP, 528]
        ldp     q22, q23, [TMP, 560]
        ldp     q24, q25, [TMP, 592]
        ldp     q26, q27, [TMP, 624]
        ldp     q28, q29, [TMP, 656]
        ldp     q30, q31, [TMP, 688]
    /* Put gc_regs struct back in bucket linked list */
        ldr     TMP2, Caml_state(gc_regs_buckets)
        str     TMP2, [TMP, 0]  /* next ptr */
        str     TMP, Caml_state(gc_regs_buckets)
    /* Reload new allocation pointer & exn handler */
        ldr     ALLOC_PTR, Caml_state(young_ptr)
        ldr     TRAP_PTR, Caml_state(exn_handler)
.endm

#else /* } { */

.macro TSAN_ENTER_FUNCTION
.endm

.macro TSAN_EXIT_FUNCTION
.endm

.macro TSAN_SAVE_CALLER_REGS
.endm

.macro TSAN_RESTORE_CALLER_REGS
.endm

#endif /* } WITH_THREAD_SANITIZER */

/* Allocation functions and GC interface */
        TEXT_SECTION(caml_system__code_begin)
        .globl  G(caml_system__code_begin)
G(caml_system__code_begin):

FUNCTION(caml_call_realloc_stack)
        CFI_STARTPROC
        CFI_SIGNAL_FRAME
    /* Save return address and frame pointer */
        ENTER_FUNCTION
    /* Save all registers (including ALLOC_PTR & TRAP_PTR) */
        SAVE_ALL_REGS
        ldr     C_ARG_1, [sp, 16] /* argument */
        SWITCH_OCAML_TO_C
        bl      G(caml_try_realloc_stack)
        SWITCH_C_TO_OCAML
        cbz     x0, 1f
        RESTORE_ALL_REGS
    /* Free stack space and return to caller */
        LEAVE_FUNCTION
        ret
1:  /* Restore the gc_regs bucket popped by SAVE_ALL_REGS */
        ldr     TMP, Caml_state(gc_regs)
        sub     TMP, TMP, #16
        ldr     TMP2, Caml_state(gc_regs_buckets)
        str     TMP2, [TMP, 0]  /* next ptr */
        str     TMP, Caml_state(gc_regs_buckets)
    /* Raise the Stack_overflow exception */
        LEAVE_FUNCTION
        add     sp, sp, 16 /* pop argument */
        SWITCH_OCAML_TO_C
        ADDRGLOBAL(x0, caml_exn_Stack_overflow)
        b       G(caml_raise_async)
        CFI_ENDPROC
END_FUNCTION(caml_call_realloc_stack)

/* Raise a Stack_overflow exception after a guard-page fault.
   SP here may point into a guard page, so we have to check and fix
   that in caml_raise_stack_overflow. */

FUNCTION(caml_raise_stack_overflow_nat)
        CFI_STARTPROC
        CFI_SIGNAL_FRAME
        str     ALLOC_PTR, Caml_state(young_ptr)
        SWITCH_OCAML_TO_C
        b       G(caml_raise_stack_overflow)
        CFI_ENDPROC
END_FUNCTION(caml_raise_stack_overflow_nat)

FUNCTION(caml_call_gc)
        CFI_STARTPROC
L(caml_call_gc):
        CFI_SIGNAL_FRAME
    /* Save return address and frame pointer */
        ENTER_FUNCTION
    /* Store all registers (including ALLOC_PTR & TRAP_PTR) */
        SAVE_ALL_REGS
        TSAN_ENTER_FUNCTION
        SWITCH_OCAML_TO_C
    /* Call the garbage collector */
        bl      G(caml_garbage_collection)
        SWITCH_C_TO_OCAML
        TSAN_EXIT_FUNCTION
    /* Non-zero [preemption_pending] means we should preempt. */
        ldr     TMP, Caml_state(preemption_pending)
        cbnz    TMP, G(caml_preempt)
L(resume_from_preempt):
    /* When preempted continuations resume, they always jump back here, with
       a frame for the continuation on the stack */
        RESTORE_ALL_REGS
    /* Free stack space and return to caller */
        LEAVE_FUNCTION
        ret
        CFI_ENDPROC
END_FUNCTION(caml_call_gc)

/* Perform a preemption.
   Called from [caml_call_gc] after [caml_garbage_collection] and
   before restoring registers, when [Caml_state->preemption_pending] is
   non-zero.
*/
FUNCTION(caml_preempt)
        CFI_STARTPROC
        CFI_SIGNAL_FRAME
    /* Inherit caml_call_gc's frame */
        CFI_ADJUST(16)
        CFI_OFFSET(29, -16)
        CFI_OFFSET(30, -8)
    /* Restore the young_ptr that was saved at the beginning of SAVE_ALL_REGS,
       in caml_call_gc */
        ldr     ALLOC_PTR, Caml_state(young_ptr)
    /* We're about to store the current gc_regs in a continuation, so we
       need to make sure there's another one available for the preemption
       handler */
        SWITCH_OCAML_TO_C
        bl      G(caml_ensure_gc_regs)
        ldr     C_ARG_1, Caml_state(current_stack)
        bl      G(caml_record_dirty_suspended_stack)
        bl      G(caml_get_preemption_effect) /* x0 := Effect.Preemption */
        SWITCH_C_TO_OCAML
        str     xzr, Caml_state(preemption_pending)
        ldr     x2, Caml_state(current_stack) /* x2 := old stack */
        add     x1, x2, #Stack_cont_last_fiber_offset /* x1 := embedded cont */
        add     x3, x2, #1                    /* x3 (last_fiber) := Val_ptr(old stack) */
        ldr     TMP, Caml_state(gc_regs)
        str     TMP, Cont_gc_regs(x1)         /* save gc_regs in continuation */
    /* Clear gc_regs, as we'll be leaving the runtime after the effect is
       performed */
        str     xzr, Caml_state(gc_regs)
    /* Pop the frame saved by caml_call_gc, restoring x29 and x30, so that
       SWITCH_OCAML_STACKS in do_perform saves the correct return address */
        ldp     x29, x30, [sp], 16
        CFI_ADJUST(-16)
    /* Perform the preemption effect */
        b       L(do_perform)
        CFI_ENDPROC
END_FUNCTION(caml_preempt)

FUNCTION(caml_alloc1)
        CFI_STARTPROC
        ldr     TMP, Caml_state(young_limit)
        sub     ALLOC_PTR, ALLOC_PTR, #16
        cmp     ALLOC_PTR, TMP
        b.lo    L(caml_call_gc)
        ret
        CFI_ENDPROC
END_FUNCTION(caml_alloc1)

FUNCTION(caml_alloc2)
        CFI_STARTPROC
        ldr     TMP, Caml_state(young_limit)
        sub     ALLOC_PTR, ALLOC_PTR, #24
        cmp     ALLOC_PTR, TMP
        b.lo    L(caml_call_gc)
        ret
        CFI_ENDPROC
END_FUNCTION(caml_alloc2)

FUNCTION(caml_alloc3)
        CFI_STARTPROC
        ldr     TMP, Caml_state(young_limit)
        sub     ALLOC_PTR, ALLOC_PTR, #32
        cmp     ALLOC_PTR, TMP
        b.lo    L(caml_call_gc)
        ret
        CFI_ENDPROC
END_FUNCTION(caml_alloc3)

FUNCTION(caml_allocN)
        CFI_STARTPROC
        ldr     TMP, Caml_state(young_limit)
        sub     ALLOC_PTR, ALLOC_PTR, ADDITIONAL_ARG
        cmp     ALLOC_PTR, TMP
        b.lo    L(caml_call_gc)
        ret
        CFI_ENDPROC
END_FUNCTION(caml_allocN)

/* Reallocate the locals stack.  This is like caml_call_gc, above. */
FUNCTION(caml_call_local_realloc)
        CFI_STARTPROC
L(caml_call_local_realloc):
        CFI_SIGNAL_FRAME
    /* Save return address and frame pointer */
        ENTER_FUNCTION
    /* Store all registers (including ALLOC_PTR & TRAP_PTR) */
        SAVE_ALL_REGS
        SWITCH_OCAML_TO_C
    /* Call the runtime to reallocate the local stack */
        bl      G(caml_local_realloc)
        SWITCH_C_TO_OCAML
        RESTORE_ALL_REGS
    /* Free stack space and return to caller */
        LEAVE_FUNCTION
        ret
        CFI_ENDPROC
END_FUNCTION(caml_call_local_realloc)

/* Call a C function from OCaml */
/* Function to call is in ADDITIONAL_ARG */

.macro RET_FROM_C_CALL
        ldr     TMP, Caml_state(action_pending)
        cbnz    TMP, 1f
        ret
1:      mov     TMP, #-1
        str     TMP, Caml_state(young_limit)
        ret
.endm

FUNCTION(caml_c_call)
        CFI_STARTPROC
        CFI_SIGNAL_FRAME
        ENTER_FUNCTION
        TSAN_SAVE_CALLER_REGS
        TSAN_ENTER_FUNCTION
        TSAN_RESTORE_CALLER_REGS
    /* Switch from OCaml to C */
        SWITCH_OCAML_TO_C
    /* Make the exception handler alloc ptr available to the C code */
        str     ALLOC_PTR, Caml_state(young_ptr)
        str     TRAP_PTR, Caml_state(exn_handler)
    /* Call the function */
        blr     ADDITIONAL_ARG
    /* Reload new allocation pointer & exn handler */
        ldr     ALLOC_PTR, Caml_state(young_ptr)
        ldr     TRAP_PTR, Caml_state(exn_handler)
    /* Load ocaml stack */
        SWITCH_C_TO_OCAML
#if defined(WITH_THREAD_SANITIZER)
    /* Save return value registers. Since the called function could be
       anything, it may have returned its result (if any) in x0:x1 and/or
       q0:q3 (q2:q3 for homogeneous aggregate returns). */
        stp     x0, x1, [sp, -16]!
        CFI_ADJUST(16)
        stp     q0, q1, [sp, -32]!
        CFI_ADJUST(32)
        stp     q2, q3, [sp, -32]!
        CFI_ADJUST(32)
        TSAN_EXIT_FUNCTION
    /* Restore return value registers */
        ldp     q2, q3, [sp], 32
        CFI_ADJUST(-32)
        ldp     q0, q1, [sp], 32
        CFI_ADJUST(-32)
        ldp     x0, x1, [sp], 16
        CFI_ADJUST(-16)
#endif
    /* Return */
        LEAVE_FUNCTION
        RET_FROM_C_CALL
        CFI_ENDPROC
END_FUNCTION(caml_c_call)

FUNCTION(caml_c_call_stack_args)
        CFI_STARTPROC
        CFI_SIGNAL_FRAME
    /* Arguments:
        C arguments  : x0 to x7, d0 to d7
        C function   : ADDITIONAL_ARG
        C stack args : begin=STACK_ARG_BEGIN
                       end=STACK_ARG_END */
        ENTER_FUNCTION
    /* Switch from OCaml to C */
        SWITCH_OCAML_TO_C
    /* Make the exception handler alloc ptr available to the C code */
        str     ALLOC_PTR, Caml_state(young_ptr)
        str     TRAP_PTR, Caml_state(exn_handler)
    /* Copy the arguments and call */
        bl      G(caml_c_call_copy_stack_args)
    /* Reload new allocation pointer & exn handler */
        ldr     ALLOC_PTR, Caml_state(young_ptr)
        ldr     TRAP_PTR, Caml_state(exn_handler)
    /* Switch from C to OCaml */
        SWITCH_C_TO_OCAML
    /* Return */
        LEAVE_FUNCTION
        RET_FROM_C_CALL
        CFI_ENDPROC
END_FUNCTION(caml_c_call_stack_args)

/* To correctly maintain frame pointers during stack reallocation,
   the runtime assumes that the caml_c_call stub does not push
   anything to the stack before the first frame pointer on the C stack.
   To guarantee this when stack arguments are used, the actual pushing
   of arguments is done by this separate function */
FUNCTION(caml_c_call_copy_stack_args)
        CFI_STARTPROC
        ENTER_FUNCTION
        CFI_DEF_CFA_REGISTER(DW_REG_x29)
    /* Copy arguments from OCaml to C stack
       NB: STACK_ARG_{BEGIN,END} are 16-byte aligned */
1:      sub     STACK_ARG_END, STACK_ARG_END, 16
        cmp     STACK_ARG_END, STACK_ARG_BEGIN
        b.lo    2f
        ldp     TMP, TMP2, [STACK_ARG_END]
        stp     TMP, TMP2, [sp, -16]!
        b       1b
2:  /* Call the function */
        blr     ADDITIONAL_ARG
    /* Restore stack */
        mov     sp, x29
        CFI_DEF_CFA_REGISTER(DW_REG_sp)
        LEAVE_FUNCTION
        ret
        CFI_ENDPROC
END_FUNCTION(caml_c_call_copy_stack_args)


/* Start the OCaml program */

FUNCTION(caml_start_program)
        CFI_STARTPROC
        CFI_SIGNAL_FRAME

#if defined(WITH_THREAD_SANITIZER)
        str     x0, [sp, -16]!
        CFI_ADJUST(16)
    /* We can't use the TSAN_ENTER_FUNCTION macro, as it assumes to run on an
       OCaml stack, and we are still on a C stack at this point. */
        mov     x0, x30        /* arg1: return address in caller */
        TSAN_SETUP_C_CALL
        bl      G(__tsan_func_entry)
        TSAN_CLEANUP_AFTER_C_CALL
        ldr     x0, [sp], 16
        CFI_ADJUST(-16)
#endif
    /* domain state is passed as arg from C */
        mov     TMP, C_ARG_1
    /* Initial entry point is caml_program */
        ADDRGLOBAL(TMP2, caml_program)

/* Code shared with caml_callback* */
/* Address of domain state is in TMP */
/* Address of OCaml code to call is in TMP2 */
/* Arguments to the OCaml code are in x0...x7 */

L(jump_to_caml):
    /* Set up stack frame and save callee-save registers */
        CFI_OFFSET(29, -224)
        CFI_OFFSET(30, -216)
        stp     x29, x30, [sp, -224]!
        CFI_ADJUST(224)
        add     x29, sp, #0
        stp     x19, x20, [sp, 16]
        stp     x21, x22, [sp, 32]
        stp     x23, x24, [sp, 48]
        stp     x25, x26, [sp, 64]
        stp     x27, x28, [sp, 80]
        stp     q8, q9, [sp, 96]
        stp     q10, q11, [sp, 128]
        stp     q12, q13, [sp, 160]
        stp     q14, q15, [sp, 192]
    /* Load domain state pointer from argument */
        mov     DOMAIN_STATE_PTR, TMP
    /* Reload allocation pointer */
        ldr     ALLOC_PTR, Caml_state(young_ptr)
    /* No need to update Stack_local_sp: if the runtime needs this value, it
       will copy it out of Caml_state first (see caml_refresh_locals). */
    /* Build (16-byte aligned) struct c_stack_link on the C stack */
        ldr     x8, Caml_state(c_stack)
        ldr     x9, Caml_state(async_exn_handler)
        stp     x8, x9, [sp, -16]!
                /* C_stack_prev, C_stack_async_exn_handler */
        CFI_ADJUST(16)
        stp     xzr, xzr, [sp, -16]! /* C_stack_stack, C_stack_sp */
        CFI_ADJUST(16)
        mov     x8, sp
        str     x8, Caml_state(c_stack)
    /* Load the OCaml stack */
        ldr     x8, Caml_state(current_stack)
        ldr     x8, Stack_sp(x8)
    /* Store the gc_regs for callbacks during a GC */
        ldr     x9, Caml_state(gc_regs)
        str     x9, [x8, -8]!
    /* Store the stack pointer to allow DWARF unwind */
        mov     x9, sp
        str     x9, [x8, -8]! /* C_stack_sp */
    /* Setup a trap frame to catch exceptions escaping the OCaml code */
        ldr     x9, Caml_state(exn_handler)
        adr     x10, L(trap_handler)
        stp     x9, x10, [x8, -16]!
        mov     TRAP_PTR, x8
    /* Note that the async exception handler chain always goes through
       Caml_state, unlike the normal exception handler chain, which goes
       through the TRAP_PTR register. */
        str     x8, Caml_state(async_exn_handler)
    /* Switch stacks and call the OCaml code */
        mov     sp, x8
#ifdef ASM_CFI_SUPPORTED
        CFI_REMEMBER_STATE
        .cfi_escape DW_CFA_def_cfa_expression, 3 + 2 + 2 + 2,         \
            /* sp points to the exn handler on the OCaml stack */     \
            /* sp + 16 contains the C_STACK_SP */                     \
          DW_OP_breg + DW_REG_sp, 16 /* exn handler */, DW_OP_deref,  \
            /* 32     struct c_stack_link + pad */                    \
            /* 10*8   callee-save GPRs (x19..x28) */                  \
            /* 8*16   callee-save FPRs (q8..q15) */                   \
            /* 16     fp + ret addr */                                \
            /* split to keep each ULEB128 in 1 byte (<= 127) */       \
          DW_OP_plus_uconst, 127, DW_OP_plus_uconst, 127,             \
          DW_OP_plus_uconst, 2
#endif
    /* Call the OCaml code */
        blr     TMP2
L(caml_retaddr):
    /* Pop the trap frame, restoring Caml_state->exn_handler */
        ldr     x8, [sp], 16
        CFI_ADJUST(-16)
        str     x8, Caml_state(exn_handler)
L(return_result):
    /* restore GC regs */
        ldp     x8, x9, [sp], 16
        CFI_ADJUST(-16)
        str     x9, Caml_state(gc_regs)
    /* Update allocation pointer */
        str     ALLOC_PTR, Caml_state(young_ptr)
    /* Return to C stack */
        ldr     x8, Caml_state(current_stack)
        mov     x9, sp
        str     x9, Stack_sp(x8)
        ldr     x9, Caml_state(c_stack)
        mov     sp, x9
        CFI_RESTORE_STATE
    /* Restore saved async exception pointer */
        ldr     x8, Cstack_async_exn_handler(sp)
        str     x8, Caml_state(async_exn_handler)
    /* Pop the struct c_stack_link */
        ldr     x8, Cstack_prev(sp)
        add     sp, sp, 32
        CFI_ADJUST(-32)
        str     x8, Caml_state(c_stack)
#if defined(WITH_THREAD_SANITIZER)
    /* We can't use the TSAN_EXIT_FUNCTION macro, as it assumes to run on an
       OCaml stack, and we are back to a C stack at this point. */
        str     x0, [sp, -16]!
        CFI_ADJUST(16)
        mov     x0, xzr
        TSAN_SETUP_C_CALL
        bl      G(__tsan_func_exit)
        TSAN_CLEANUP_AFTER_C_CALL
        ldr     x0, [sp], 16
        CFI_ADJUST(-16)
#endif
    /* Reload callee-save registers and return address */
        ldp     x19, x20, [sp, 16]
        ldp     x21, x22, [sp, 32]
        ldp     x23, x24, [sp, 48]
        ldp     x25, x26, [sp, 64]
        ldp     x27, x28, [sp, 80]
        ldp     q8, q9, [sp, 96]
        ldp     q10, q11, [sp, 128]
        ldp     q12, q13, [sp, 160]
        ldp     q14, q15, [sp, 192]
        ldp     x29, x30, [sp], 224
        CFI_ADJUST(-224)
    /* Return to C caller */
        ret
        CFI_ENDPROC
END_FUNCTION(caml_start_program)

/* The trap handler */

        .align  2
L(trap_handler):
        CFI_STARTPROC
    /* Save exception pointer */
        str     TRAP_PTR, Caml_state(exn_handler)
    /* Encode exception bucket as an exception result */
        orr     x0, x0, #2
    /* Return it */
        b       L(return_result)
        CFI_ENDPROC

/* Exceptions */

.macro JUMP_TO_TRAP_PTR
    /* Cut stack at current trap handler */
        mov     sp, TRAP_PTR
    /* Pop previous handler and jump to it */
        ldp     TRAP_PTR, TMP, [sp], 16
        br      TMP
.endm

/* Raise an exception from OCaml */
FUNCTION(caml_raise_exn)
        CFI_STARTPROC
    /* Test if backtrace is active */
        ADDRGLOBAL(TMP, caml_backtrace_active)
        ldrb    TMPW, [TMP]
        cbnz    TMP, 2f
1:
        JUMP_TO_TRAP_PTR
2:  /* Zero backtrace_pos */
        str     xzr, Caml_state(backtrace_pos)
L(caml_reraise_exn_stash):
    /* Preserve exception bucket in callee-save register x19 */
        mov     x19, x0
    /* Stash the backtrace */
                               /* arg1: exn bucket, already in x0 */
        mov     x1, x30        /* arg2: pc of raise */
        mov     x2, sp         /* arg3: sp of raise */
        mov     x3, TRAP_PTR   /* arg4: sp of handler */
    /* Switch to C stack */
        ldr     TMP, Caml_state(c_stack)
        mov     sp, TMP
        bl      G(caml_stash_backtrace)
    /* Restore exception bucket and raise */
        mov     x0, x19
        b       1b
        CFI_ENDPROC
END_FUNCTION(caml_raise_exn)

FUNCTION(caml_reraise_exn)
        CFI_STARTPROC
        ADDRGLOBAL(TMP, caml_backtrace_active)
        ldrb    TMPW, [TMP]
        cbnz    TMP, L(caml_reraise_exn_stash)
        JUMP_TO_TRAP_PTR
        CFI_ENDPROC
END_FUNCTION(caml_reraise_exn)

#if defined(WITH_THREAD_SANITIZER)
/* When TSan support is enabled, this routine should be called just before
   raising an exception. It calls __tsan_func_exit for every OCaml frame about
   to be exited due to the exception.
   Takes no arguments, clobbers x0, x1, x2 and potentially all
   caller-saved registers of the C calling convention. */
FUNCTION(caml_tsan_exit_on_raise_asm)
        CFI_STARTPROC
        mov     x0, x30        /* arg1: pc of raise */
        mov     x1, sp         /* arg2: sp of raise */
        mov     x2, TRAP_PTR   /* arg3: sp of handler */
        TSAN_C_CALL G(caml_tsan_exit_on_raise)
        ret
        CFI_ENDPROC
END_FUNCTION(caml_tsan_exit_on_raise_asm)
#endif

/* Raise an exception from C */

FUNCTION(caml_raise_exception)
        CFI_STARTPROC
    /* Load the domain state ptr */
        mov     DOMAIN_STATE_PTR, C_ARG_1
    /* Load the exception bucket */
        mov     x0, C_ARG_2
    /* Reload trap ptr and alloc ptr */
        ldr     TRAP_PTR, Caml_state(exn_handler)
        ldr     ALLOC_PTR, Caml_state(young_ptr)
    /* Discard the C stack pointer and reset to ocaml stack */
        ldr     TMP, Caml_state(current_stack)
        ldr     TMP, Stack_sp(TMP)
        mov     sp, TMP
#if defined(WITH_THREAD_SANITIZER)
        str     x0, [sp, -16]! /* preserve exception bucket */
        CFI_ADJUST(16)
    /* Call __tsan_func_exit for every OCaml stack frame exited due to the
       exception */
        mov     x1, TMP
        ldr     x0, [x1, 8]    /* arg1: pc of raise */
        /* This stack address adjustment is required to compensate the
           saving of x29 and x30 in SWITCH_OCAML_STACKS, which causes
           Stack_sp() to be 16 bytes lower than expected. */
        add     x1, x1, 16     /* arg2: sp of raise */
        mov     x2, TRAP_PTR   /* arg3: sp of handler */
        TSAN_C_CALL G(caml_tsan_exit_on_raise)
        ldr     x0, [sp], 16
        CFI_ADJUST(-16)
#endif
    /* Restore frame and link on return to OCaml */
        LEAVE_FUNCTION
        b       G(caml_raise_exn)
        CFI_ENDPROC
END_FUNCTION(caml_raise_exception)

/* Callback from C to OCaml */

FUNCTION(caml_callback_asm)
        CFI_STARTPROC
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers x0, x1, x2 and x30 before C call */
        stp     x0, x1, [sp, -16]!
        CFI_ADJUST(16)
        stp     x2, x30, [sp, -16]!
        CFI_ADJUST(16)
        mov     x0, x30 /* return address */
        bl      G(__tsan_func_entry)
        ldp     x2, x30, [sp], 16
        CFI_ADJUST(-16)
        ldp     x0, x1, [sp], 16
        CFI_ADJUST(-16)
#endif
    /* Initial shuffling of arguments */
    /* (x0 = Caml_state, x1 = closure, [x2] = first arg) */
        mov     TMP, x0
        ldr     x0, [x2]        /* x0 = first arg */
                                /* x1 = closure environment */
        ldr     TMP2, [x1]       /* code pointer */
        b       L(jump_to_caml)
        CFI_ENDPROC
END_FUNCTION(caml_callback_asm)

FUNCTION(caml_callback2_asm)
        CFI_STARTPROC
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers x0, x1, x2 and x30 before C call */
        stp     x0, x1, [sp, -16]!
        CFI_ADJUST(16)
        stp     x2, x30, [sp, -16]!
        CFI_ADJUST(16)
        mov     x0, x30 /* return address */
        bl      G(__tsan_func_entry)
        ldp     x2, x30, [sp], 16
        CFI_ADJUST(-16)
        ldp     x0, x1, [sp], 16
        CFI_ADJUST(-16)
#endif
    /* Initial shuffling of arguments */
    /* (x0 = Caml_state, x1 = closure, [x2] = arg1, [x2,8] = arg2) */
        mov     TMP, x0
        mov     TMP2, x1
        ldp     x0, x1, [x2, 0] /* x0 = first arg, x1 = second arg */
        mov     x2, TMP2         /* x2 = closure environment */
        ADDRGLOBAL(TMP2, caml_apply2L)
        b       L(jump_to_caml)
        CFI_ENDPROC
END_FUNCTION(caml_callback2_asm)

FUNCTION(caml_callback3_asm)
        CFI_STARTPROC
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers x0, x1, x2 and x30 before C call */
        stp     x0, x1, [sp, -16]!
        CFI_ADJUST(16)
        stp     x2, x30, [sp, -16]!
        CFI_ADJUST(16)
        mov     x0, x30 /* return address */
        bl      G(__tsan_func_entry)
        ldp     x2, x30, [sp], 16
        CFI_ADJUST(-16)
        ldp     x0, x1, [sp], 16
        CFI_ADJUST(-16)
#endif
    /* Initial shuffling of arguments */
    /* (x0 = Caml_state, x1 = closure, [x2] = arg1, [x2,8] = arg2,
        [x2,16] = arg3) */
        mov     TMP, x0
        mov     x3, x1          /* x3 = closure environment */
        ldp     x0, x1, [x2, 0] /* x0 = first arg, x1 = second arg */
        ldr     x2, [x2, 16]    /* x2 = third arg */
        ADDRGLOBAL(TMP2, caml_apply3L)
        b       L(jump_to_caml)
        CFI_ENDPROC
END_FUNCTION(caml_callback3_asm)

/* Fibers */

/* Switch between OCaml stacks. Clobbers TMP and switches TRAP_PTR
   Preserves old_stack and new_stack registers */
.macro SWITCH_OCAML_STACKS old_stack, new_stack
    /* Save frame pointer and return address for old_stack */
        ENTER_FUNCTION
    /* Save OCaml SP and exn_handler in the stack info */
        mov     TMP, sp
        str     TMP, Stack_sp(\old_stack)
        str     TRAP_PTR, Stack_exception(\old_stack)
    /* Save any local allocations state from Caml_state
       which the OCaml code might have changed. */
        ldr     TMP, Caml_state(local_sp)
        str     TMP, Stack_local_sp(\old_stack)
    /* switch stacks */
        str     \new_stack, Caml_state(current_stack)
        ldr     TMP, Stack_sp(\new_stack)
        mov     sp, TMP
    /* restore exn_handler for new stack */
        ldr     TRAP_PTR, Stack_exception(\new_stack)
        str     TRAP_PTR, Caml_state(exn_handler)
    /* Restore all local allocations state, since this
       is now a different stack */
        ldr     TMP, Stack_local_sp(\new_stack)
        str     TMP, Caml_state(local_sp)
        ldr     TMP, Stack_local_top(\new_stack)
        str     TMP, Caml_state(local_top)
        ldr     TMP, Stack_local_limit(\new_stack)
        str     TMP, Caml_state(local_limit)
    /* Restore frame pointer and return address for new_stack */
        LEAVE_FUNCTION
.endm

/*
 * A continuation is a one word object that points to a fiber. A fiber [f] will
 * point to its parent at Handler_parent(Stack_handler(f)). In the following,
 * the [last_fiber] refers to the last fiber in the linked-list formed by the
 * parent pointer.
 */

FUNCTION(caml_perform)
        CFI_STARTPROC
    /*  x0: effect to perform */
        ldr     x2, Caml_state(current_stack) /* x2 := old stack */
        ADDRGLOBAL(TMP, caml_minor_cycles_started)
        ldr     TMP, [TMP]
        ldr     TMP2, Stack_dirty_minor_cycle(x2)
        cmp     TMP, TMP2
        b.eq    1f
        mov     x19, x0
        mov     x21, x30
        mov     C_ARG_1, x2
        SWITCH_OCAML_TO_C
        bl      G(caml_record_dirty_suspended_stack)
        SWITCH_C_TO_OCAML
        mov     x30, x21
        mov     x0, x19
        ldr     x2, Caml_state(current_stack) /* x2 := old stack */
1:      mov     TMP, sp
        str     TMP, Stack_sp(x2)
        add     x1, x2, #Stack_cont_last_fiber_offset /* x1 := &old_stack->cont_last_fiber */
        add     x3, x2, #1                    /* x3 := Val_ptr(old stack) */
        str     xzr, Cont_gc_regs(x1)
L(do_perform):
    /*  x0: effect to perform
        x1: continuation
        x2: old_stack
        x3: last_fiber */
#if defined(WITH_THREAD_SANITIZER)
    /* Signal to TSan all stack frames exited by the perform. */
        TSAN_SAVE_CALLER_REGS
        mov     x0, x30 /* arg 1: pc of perform */
        mov     x1, sp  /* arg 2: sp of perform */
        TSAN_C_CALL G(caml_tsan_exit_on_perform)
        TSAN_RESTORE_CALLER_REGS
#endif
        str     x3, Cont_last_fiber(x1) /* Set last fiber in continuation */
        ldr     x9, Stack_handler(x2)  /* x9 := old stack -> handler */
        ldr     x10, Handler_parent(x9) /* x10 := parent stack */
        ldr     TMP, Handler_effect(x9)
        cmp     TMP, 1
        beq     1f
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers x0, x1, x2, x3, x9 and x10 */
        stp     x0, x1, [sp, -16]!
        CFI_ADJUST(16)
        stp     x2, x3, [sp, -16]!
        CFI_ADJUST(16)
        stp     x9, x10, [sp, -16]!
        CFI_ADJUST(16)
    /* Match the TSan-enter made from caml_runstack */
        TSAN_EXIT_FUNCTION
        ldp     x9, x10, [sp], 16
        CFI_ADJUST(-16)
        ldp     x2, x3, [sp], 16
        CFI_ADJUST(-16)
        ldp     x0, x1, [sp], 16
        CFI_ADJUST(-16)
#endif
        SWITCH_OCAML_STACKS x2, x10
        FLUSH_DYNAMIC_CACHE
    /*  we have to null the Handler_parent after the switch because
        the Handler_parent is needed to unwind the stack for backtraces */
        str     xzr, Handler_parent(x9) /* Set parent of performer to NULL */
    /* If the departing stack owned the TLS state, recompute the cache.
       Note each [caml_perform] only exits a single fiber, so we will find
       the owner while reperforming (if needed). */
        ldr     TMP, Stack_tls_state(x2)
        cbz     TMP, 6f
        mov     x8, x10
        UPDATE_TLS_CACHE x8
6:
        ldr     TMP, Handler_is_handled(x9)
        cbnz    TMP, 7f
        ldr     TMP, Handler_effect(x9)
        ldr     TMP2, Handler_apply(x9)
        mov     x2, x3                 /* x2 := last_fiber */
        mov     x3, TMP                /* x3 := effect handler */
        br      TMP2
7:
    /* Promote 3-arg (eff, cont, last_fiber) to 4-arg
       (eff, Val_null, cont, last_fiber) for handled handlers. */
        mov     x2, x1                 /* arg 3: cont */
        mov     x1, xzr                /* arg 2: Val_null */
        ldr     x4, Handler_effect(x9) /* closure: effect handler */
        ldr     TMP2, Handler_apply(x9)
        br      TMP2
1:
    /*  switch back to original performer before raising Effect.Unhandled
        (no-op unless this is a reperform). Save a valid suspension frame
        before calling caml_continuation_use_noexc, since darkening an
        embedded continuation during marking may scan the current stack. */
        ENTER_FUNCTION
        SWITCH_OCAML_TO_C
    /* Save x0 (effect, needed later by caml_raise_unhandled_effect) and x30
       across the C call. The continuation in x1 is saved in callee-saved
       x19. */
        stp     x0, x30, [sp, -16]!
        CFI_ADJUST(16)
        mov     x19, x1
        mov     x0, x1 /* pass continuation to caml_continuation_use_noexc */
        bl      G(caml_continuation_use_noexc) /* x0 := Val_ptr(last_fiber) */
        mov     x10, x0
        mov     x1, x19 /* restore continuation */
        ldp     x0, x30, [sp], 16
        CFI_ADJUST(-16)
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
    /* Check if stack null, then already used */
        cmp     x10, #1
        b.eq    2f
        sub     x10, x1, #Stack_cont_last_fiber_offset /* x10 := head stack */
        ldr     x9, Caml_state(current_stack)
        SWITCH_OCAML_STACKS x9, x10
    /* Recompute the cached TLS state. */
        mov     x8, x10
        UPDATE_TLS_CACHE x8
    /*  No parent stack. If this is a preemption effect (Cont_gc_regs is
        non-zero) then just continue execution. Otherwise, raise
        Effect.Unhandled. */
        ldr     TMP, Cont_gc_regs(x1)
        cbnz    TMP, L(preemption_unhandled)
        CFI_REMEMBER_STATE
#if defined(WITH_THREAD_SANITIZER)
        /* We must let the TSan runtime know that we switched back to the
           original performer stack. For that, we perform the necessary calls
           to __tsan_func_entry via caml_tsan_entry_on_resume.
           Note that from TSan's point of view, we just exited all stack
           frames, including those of the main fiber. This is ok, because we
           re-enter them immediately via caml_tsan_entry_on_resume below. */
        TSAN_SAVE_CALLER_REGS
        mov     x0, x30 /* arg 1: pc of perform */
        mov     x1, sp  /* arg 2: sp of perform */
        mov     x2, x10 /* arg 3: performer stack */
        TSAN_C_CALL G(caml_tsan_entry_on_resume)
        TSAN_RESTORE_CALLER_REGS
#endif
        ADDRGLOBAL(ADDITIONAL_ARG, caml_raise_unhandled_effect)
        b       G(caml_c_call)
        CFI_RESTORE_STATE
L(preemption_unhandled):
    /* When preemptions are unhandled, we resume them rather than raising. Load
       gc_regs from the continuation into callee-saved x25 before the C call,
       since x1 will not survive it. */
        ldr     x25, Cont_gc_regs(x1)         /* x25 := gc_regs */
        str     xzr, Cont_gc_regs(x1)
        mov     C_ARG_1, x1                   /* C_ARG_1 = continuation */
        stp     x29, x30, [sp, -16]!
        CFI_ADJUST(16)
        add     x29, sp, #0
        SWITCH_OCAML_TO_C
        bl      G(caml_continuation_use_noexc)
        SWITCH_C_TO_OCAML
        ldp     x29, x30, [sp], 16
        CFI_ADJUST(-16)
    /* Jump into the preemption-resume path (in caml_continue), which handles
       redoing the interrupted allocation, restoring registers, and
       returning to user code. */
        b       L(resume_preemption)
2:
L(raise_resume_failure):
        ADDRGLOBAL(ADDITIONAL_ARG, caml_raise_resume_failure)
        b       G(caml_c_call)
        CFI_ENDPROC
END_FUNCTION(caml_perform)

FUNCTION(caml_reperform)
        CFI_STARTPROC
    /*  x0: effect to reperform
        x1: continuation
        x2: last_fiber */

     /* Raise immediately if the continuation has already been consumed;
        falling into [do_perform] would overwrite [Cont_last_fiber]. */
        ldr     TMP, Cont_last_fiber(x1)
        cmp     TMP, #1
        b.eq    L(raise_resume_failure)
        sub     TMP, x1, #Stack_cont_last_fiber_offset /* TMP := head stack */

     /* If a minor collection idled the continuation's stacks during this
        perform (moving them), x2 is stale: wake the stacks in place
        and reload the last fiber from the continuation. */
        ldr     TMP2, Stack_idled_from_high(TMP)
        cbz     TMP2, 1f

        mov     x19, x0                       /* save the effect */
        mov     x20, x1                       /* save the continuation */
        mov     x21, x30                      /* [bl] below clobbers the
                                                 perform-site return
                                                 address, which do_perform
                                                 saves at the switch */
        mov     C_ARG_1, x1
        SWITCH_OCAML_TO_C
        bl      G(caml_cont_wake_stacks)
    /* TMP2 := zero if the stacks could not be woken, in which case the
       last fiber is still stale and must not be used. */
        mov     TMP2, x0
        SWITCH_C_TO_OCAML
        mov     x30, x21
        mov     x0, x19
        mov     x1, x20
        cbz     TMP2, L(raise_resume_failure) /* could not wake: raise */
        ldr     x2, Cont_last_fiber(x1)       /* the woken last fiber */
        sub     TMP, x1, #Stack_cont_last_fiber_offset /* TMP := head stack */
    /* If this is an embedded continuation, record the continuation head in
       dirty_suspended_stacks if not already recorded this minor cycle. */
1:      ADDRGLOBAL(TMP2, caml_minor_cycles_started)
        ldr     TMP2, [TMP2]
        ldr     x9, Stack_dirty_minor_cycle(TMP)
        cmp     TMP2, x9
        b.eq    2f
        mov     x19, x0
        mov     x20, x1
        mov     x21, x30
        mov     x22, x2
        mov     C_ARG_1, TMP
        SWITCH_OCAML_TO_C
        bl      G(caml_record_dirty_suspended_stack)
        SWITCH_C_TO_OCAML
        mov     x30, x21
        mov     x0, x19
        mov     x1, x20
        mov     x2, x22
2:      ldr     TMP, Stack_handler_from_cont(x2)
        ldr     x2, Caml_state(current_stack) /* x2 := old stack */
        str     x2, Handler_parent(TMP) /* Append to last_fiber */
        add     x3, x2, 1 /* x3 (last_fiber) := Val_ptr(old stack) */
    /* Need to update the oldest saved frame pointer here as the execution of
       the handler may have caused the current fiber stack to reallocate. */
        UPDATE_BASE_POINTER TMP
        b       L(do_perform)
        CFI_ENDPROC
END_FUNCTION(caml_reperform)

FUNCTION(caml_perform_handled)
        CFI_STARTPROC
    /*  x0: handler
        x1: op */
        ldr     x3, Caml_state(current_stack) /* x3 := old stack */
        ldr     x9, Stack_handler(x3)
        ldr     TMP, Handler_is_handled(x9)
        cbz     TMP, L(perform_handled_slow)
        ADDRGLOBAL(TMP, caml_minor_cycles_started)
        ldr     TMP, [TMP]
        ldr     TMP2, Stack_dirty_minor_cycle(x3)
        cmp     TMP, TMP2
        b.eq    1f
        CFI_REMEMBER_STATE
        ENTER_FUNCTION
        mov     x19, x0
        mov     x20, x1
        mov     C_ARG_1, x3
        SWITCH_OCAML_TO_C
        bl      G(caml_record_dirty_suspended_stack)
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        CFI_RESTORE_STATE
        mov     x0, x19
        mov     x1, x20
        ldr     x3, Caml_state(current_stack)
1:      mov     TMP, sp
        str     TMP, Stack_sp(x3)
        add     x2, x3, #Stack_cont_last_fiber_offset /* x2 := cont */
        str     xzr, Cont_gc_regs(x2)
L(do_perform_handled):
    /*  x0: handler
        x1: op
        x2: continuation
        x3: old_stack */
#if defined(WITH_THREAD_SANITIZER)
        TSAN_SAVE_CALLER_REGS
        mov     x0, x30
        mov     x1, sp
        TSAN_C_CALL G(caml_tsan_exit_on_perform)
        TSAN_RESTORE_CALLER_REGS
#endif
        add     TMP, x3, #1
        str     TMP, Cont_last_fiber(x2) /* Set last fiber in continuation */
        ldr     x9, Stack_handler(x3)    /* x9 := old stack -> handler */
        ldr     x10, Handler_parent(x9)  /* x10 := parent stack */
#if defined(WITH_THREAD_SANITIZER)
        stp     x0, x1, [sp, -16]!
        CFI_ADJUST(16)
        stp     x2, x3, [sp, -16]!
        CFI_ADJUST(16)
        stp     x9, x10, [sp, -16]!
        CFI_ADJUST(16)
        TSAN_EXIT_FUNCTION
        ldp     x9, x10, [sp], 16
        CFI_ADJUST(-16)
        ldp     x2, x3, [sp], 16
        CFI_ADJUST(-16)
        ldp     x0, x1, [sp], 16
        CFI_ADJUST(-16)
#endif
        CFI_REMEMBER_STATE
        SWITCH_OCAML_STACKS x3, x10
        FLUSH_DYNAMIC_CACHE
        str     xzr, Handler_parent(x9)
        ldr     TMP, Stack_tls_state(x3)
        cbz     TMP, 6f
        mov     x8, x10
        UPDATE_TLS_CACHE x8
6:
        add     x3, x3, #1               /* arg 4: last_fiber := Val_ptr(old) */
        ldr     x4, Handler_effect(x9)   /* closure: effect handler */
        ldr     TMP2, Handler_apply(x9)
        br      TMP2
L(perform_handled_slow):
        CFI_RESTORE_STATE
        ENTER_FUNCTION
        SWITCH_OCAML_TO_C
        str     ALLOC_PTR, Caml_state(young_ptr)
        str     TRAP_PTR, Caml_state(exn_handler)
        bl      G(caml_box_handled_effect)
        ldr     ALLOC_PTR, Caml_state(young_ptr)
        ldr     TRAP_PTR, Caml_state(exn_handler)
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        b       G(caml_perform)
        CFI_ENDPROC
END_FUNCTION(caml_perform_handled)

FUNCTION(caml_reperform_handled)
        CFI_STARTPROC
    /*  x0: handler
        x1: op
        x2: continuation
        x3: last_fiber */
        ldr     TMP, Cont_last_fiber(x2)
        cmp     TMP, #1
        b.eq    L(raise_resume_failure)
        ldr     x9, Caml_state(current_stack)
        ldr     x9, Stack_handler(x9)
        ldr     TMP, Handler_is_handled(x9)
        cbz     TMP, L(reperform_handled_slow)
        sub     TMP, x2, #Stack_cont_last_fiber_offset /* TMP := head stack */
        ldr     TMP2, Stack_idled_from_high(TMP)
        cbz     TMP2, 1f
        CFI_REMEMBER_STATE
        ENTER_FUNCTION
        mov     x19, x0
        mov     x20, x1
        mov     x21, x2
        mov     C_ARG_1, x2
        SWITCH_OCAML_TO_C
        bl      G(caml_cont_wake_stacks)
        mov     TMP2, x0
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        CFI_RESTORE_STATE
        mov     x0, x19
        mov     x1, x20
        mov     x2, x21
        cbz     TMP2, L(raise_resume_failure)
        ldr     x3, Cont_last_fiber(x2)
        sub     TMP, x2, #Stack_cont_last_fiber_offset
1:      ADDRGLOBAL(TMP2, caml_minor_cycles_started)
        ldr     TMP2, [TMP2]
        ldr     x9, Stack_dirty_minor_cycle(TMP)
        cmp     TMP2, x9
        b.eq    2f
        CFI_REMEMBER_STATE
        ENTER_FUNCTION
        mov     x19, x0
        mov     x20, x1
        mov     x21, x2
        mov     x22, x3
        mov     C_ARG_1, TMP
        SWITCH_OCAML_TO_C
        bl      G(caml_record_dirty_suspended_stack)
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        CFI_RESTORE_STATE
        mov     x0, x19
        mov     x1, x20
        mov     x2, x21
        mov     x3, x22
2:      ldr     TMP, Stack_handler_from_cont(x3)
        ldr     x3, Caml_state(current_stack) /* x3 := old stack */
        str     x3, Handler_parent(TMP)       /* Append to last_fiber */
        UPDATE_BASE_POINTER TMP
        b       L(do_perform_handled)
L(reperform_handled_slow):
        ENTER_FUNCTION
        mov     x19, x2                       /* save cont */
        mov     x20, x3                       /* save last_fiber */
        SWITCH_OCAML_TO_C
        str     ALLOC_PTR, Caml_state(young_ptr)
        str     TRAP_PTR, Caml_state(exn_handler)
        bl      G(caml_box_handled_effect_reperform)
        ldr     ALLOC_PTR, Caml_state(young_ptr)
        ldr     TRAP_PTR, Caml_state(exn_handler)
        SWITCH_C_TO_OCAML
        LEAVE_FUNCTION
        mov     x1, x19                       /* arg 2: cont */
        mov     x2, x20                       /* arg 3: last_fiber */
        b       G(caml_reperform)
        CFI_ENDPROC
END_FUNCTION(caml_reperform_handled)

/* Consume the continuation in x0, make the current stack its parent, and switch
   to it. The payload register x22 is preserved across the switch. On a
   preemption continuation this branches to L(resume_preemption); otherwise it
   falls through to the caller's tail. After the switch, x30 is the perform-site
   return address and TRAP_PTR is the resumed stack's handler. Shared by
   caml_continue / caml_discontinue / caml_discontinue_with_backtrace. */
.macro DO_RESUME_SWITCH
        CFI_OFFSET(29, -16)
        CFI_OFFSET(30, -8)
        stp     x29, x30, [sp, -16]!
        CFI_ADJUST(16)
        add     x29, sp, #0
        mov     x24, x0                       /* x24 := the continuation */
    /* Fast path for embedded unique continuations: when not marking (or
       already marked in this major cycle) and not idled, take Cont_last_fiber
       directly without a C call. */
        sub     TMP, x0, #Stack_cont_last_fiber_offset /* TMP := head stack */
        ADDRGLOBAL(TMP2, caml_gc_phase)
        ldr     w9, [TMP2]
        cbz     w9, 0f
        ADDRGLOBAL(TMP2, caml_major_cycles_completed)
        ldr     x9, [TMP2]
        add     x9, x9, #1
        lsl     x9, x9, #1                    /* Cont_mark_done(completed + 1) */
        add     TMP2, TMP, #Stack_mark_cycle_offset
        ldar    TMP2, [TMP2]                  /* acquire load of mark_cycle */
        cmp     TMP2, x9
        b.ne    1f
0:      ldr     x23, Cont_last_fiber(x0)      /* x23 := Val_ptr(last_fiber) */
        cmp     x23, #1                       /* Val_ptr(NULL)? */
        b.eq    1f
        ldr     TMP2, Stack_idled_from_high(TMP)
        cbnz    TMP2, 1f
        mov     x9, #1                        /* Val_ptr(NULL) */
        str     x9, Cont_last_fiber(x0)
        ldr     x25, Cont_gc_regs(x0)
        str     xzr, Cont_gc_regs(x0)
        mov     x0, TMP
        b       2f
1:      ldr     x25, Cont_gc_regs(x0)
    /* Consume the continuation on the C stack: this may scan its stacks
       (see [caml_darken_cont]), and with stack checks the OCaml stack
       only has the red zone to spare. */
        SWITCH_OCAML_TO_C
        bl      G(caml_continuation_use_noexc) /* x0 := Val_ptr(last_fiber) */
        SWITCH_C_TO_OCAML
    /* Check if stack null, then already used */
        cmp     x0, #1
        b.eq    L(continuation_already_resumed)
        str     xzr, Cont_gc_regs(x24)
        mov     x23, x0                       /* x23 := Val_ptr(last_fiber) */
        sub     x0, x24, #Stack_cont_last_fiber_offset /* x0 := head stack */
2:
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers x0, x1, x2, x3 and x4 */
        stp     x0, x1, [sp, -16]!
        CFI_ADJUST(16)
        stp     x2, x3, [sp, -16]!
        CFI_ADJUST(16)
        str     x4, [sp, -16]!
        CFI_ADJUST(16)
    /* Necessary to include the caller in the TSan backtrace */
        TSAN_ENTER_FUNCTION
        ldr     x4, [sp], 16
        CFI_ADJUST(-16)
        ldp     x2, x3, [sp], 16
        CFI_ADJUST(-16)
        ldp     x0, x1, [sp], 16
        CFI_ADJUST(-16)
        TSAN_SAVE_CALLER_REGS
    /* Signal to TSan all stack frames exited by the perform. */
        mov     x2, x0           /* arg 3: fiber */
        ldr     x1, Stack_sp(x0)
        ldr     x0, [x1, 8]      /* arg 1: pc of perform */
        /* This stack address adjustment is required to compensate the
           saving of x29 and x30 in SWITCH_OCAML_STACKS, which causes
           Stack_sp() to be 16 bytes lower than expected. */
        add     x1, x1, 16       /* arg 2: sp at perform */
        TSAN_C_CALL G(caml_tsan_entry_on_resume)
        TSAN_RESTORE_CALLER_REGS
#endif
    /* Add current stack to the end */
        sub     x23, x23, 1 /* x23 = Ptr_val(last_fiber) */
        ldr     x8, Stack_handler(x23)
        ldr     x9, Caml_state(current_stack)
        str     x9, Handler_parent(x8)
    /* Pop our frame before stack switch */
        ldp     x29, x30, [sp], 16
        CFI_ADJUST(-16)
        SWITCH_OCAML_STACKS x9, x0
        FLUSH_DYNAMIC_CACHE
    /* Recompute the cached TLS state. */
        mov     x8, x0
        UPDATE_TLS_CACHE x8
    /* Is this a preemption continuation? */
        cbnz    x25, L(resume_preemption)
.endm

FUNCTION(caml_continue)
        CFI_STARTPROC
    /*  x0: continuation
        x1: value */
        mov     x22, x1                       /* x22 := value */
        DO_RESUME_SWITCH
    /* Return the value to the perform site on the resumed stack.

       Handled fibers usually enter [caml_perform_handled] with [adr]
       and [b] rather than [bl], so we resume them with [br TMP] (not
       [br x30], which some cores predict as a return) to leave the
       hardware return address stack undisturbed. Ordinary fibers
       usually enter [caml_perform] with [bl], so we resume them with
       [ret]. Either sequence branches to the same address when an
       effect crosses between the two handler kinds. */
        ldr     TMP, Stack_handler(x0)
        ldr     TMP, Handler_is_handled(TMP)
        mov     x0, x22
        cbz     TMP, 6f
        mov     TMP, x30
        br      TMP
6:      ret
L(resume_preemption): /* x25 -> gc_regs */
    /* This continuation represents a preemption, meaning we have to restore
       its gc_regs before resuming */
        str     x25, Caml_state(gc_regs)
        str     ALLOC_PTR, Caml_state(young_ptr)
    /* Before restoring registers, redo whatever allocation was interrupted by
       preemption. This ensures ALLOC_PTR will point to a valid allocation in
       the (possibly new) young heap. */
    /* Push a frame so caml_redo_preempted_allocation sees the expected stack
       layout, and L(resume_from_preempt) can pop it. */
        stp     x29, x30, [sp, -16]!
        CFI_ADJUST(16)
        add     x29, sp, #0
        SWITCH_OCAML_TO_C
        bl      G(caml_redo_preempted_allocation)
        SWITCH_C_TO_OCAML
    /* Jump into the second half of caml_call_gc, which will restore the
       registers and `ret` to resume */
        b       L(resume_from_preempt)
L(continuation_already_resumed):
    /* Pop the frame pushed by DO_RESUME_SWITCH, which the normal path pops
       before switching stacks.  This restores x30 as well as sp, which
       caml_c_call records as the return address for use during scanning. */
        ldp     x29, x30, [sp], 16
        CFI_ADJUST(-16)
        ADDRGLOBAL(ADDITIONAL_ARG, caml_raise_resume_failure)
        b       G(caml_c_call)
        CFI_ENDPROC
END_FUNCTION(caml_continue)

FUNCTION(caml_discontinue)
        CFI_STARTPROC
    /*  x0: continuation
        x1: exn */
        mov     x22, x1                       /* x22 := exn */
        DO_RESUME_SWITCH
    /* Raise the exception within the resumed computation. */
        mov     x0, x22
        b       G(caml_raise_exn)
        CFI_ENDPROC
END_FUNCTION(caml_discontinue)

FUNCTION(caml_discontinue_with_backtrace)
        CFI_STARTPROC
    /*  x0: continuation
        x1: exn
        x2: backtrace */
        mov     x22, x1                       /* x22 := exn (callee saved) */
    /* Restore the provided backtrace before switching and reraising. The
       backtrace buffer lives in the domain state, so restoring it before the
       stack switch is fine. The continuation and x30 are carried in
       callee-saved registers across the C call: x30 still holds our caller's
       return address, which caml_reraise_exn passes to caml_stash_backtrace
       as the pc of the reraise, and the bl below clobbers it. */
        mov     x24, x0                       /* x24 := continuation */
        mov     x19, x30                      /* x19 := return address */
        SWITCH_OCAML_TO_C
        mov     x0, x22                       /* arg 1: exn */
        mov     x1, x2                        /* arg 2: backtrace */
        bl      G(caml_restore_raw_backtrace)
        SWITCH_C_TO_OCAML
        mov     x0, x24                       /* restore continuation */
        mov     x30, x19                      /* restore return address */
        DO_RESUME_SWITCH
    /* Reraise the exception within the resumed computation.
       caml_reraise_exn preserves the just-restored backtrace. */
        mov     x0, x22
        b       G(caml_reraise_exn)
        CFI_ENDPROC
END_FUNCTION(caml_discontinue_with_backtrace)

/* Run a function on a new stack, then either
   return the value or invoke exception handler */
FUNCTION(caml_runstack)
        CFI_STARTPROC
#if defined(WITH_THREAD_SANITIZER)
    /* Save non-callee-saved registers x0, x1 and x2 */
        stp     x0, x1, [sp, -16]!
        CFI_ADJUST(16)
        str     x2, [sp, -16]!
        CFI_ADJUST(16)
    /* Necessary to include the caller of caml_runstack in the TSan backtrace */
        TSAN_ENTER_FUNCTION
        ldr     x2, [sp], 16
        CFI_ADJUST(-16)
        ldp     x0, x1, [sp], 16
        CFI_ADJUST(-16)
#endif
        CFI_SIGNAL_FRAME
    /*  x0: fiber
        x1: fun
        x2: arg */
        ENTER_FUNCTION
        sub     x0, x0, 1  /* x0 := Ptr_val(x0) */
        ldr     x3, [x1]   /* code pointer */
    /*  save old stack pointer and exception handler */
        ldr     x8, Caml_state(current_stack) /* x8 := old stack */
        mov     TMP, sp
        str     TMP, Stack_sp(x8)
        str     TRAP_PTR, Stack_exception(x8)
    /* save local allocations state that the OCaml code might have modified */
        ldr     TMP, Caml_state(local_sp)
        str     TMP, Stack_local_sp(x8)
    /* Load new stack pointer and set parent */
        ldr     TMP, Stack_handler(x0)
        str     x8, Handler_parent(TMP)
        str     x0, Caml_state(current_stack)
        ldr     x9, Stack_sp(x0) /* x9 := sp of new stack */
    /* Load all local allocations state for the new stack */
        ldr     TMP, Stack_local_sp(x0)
        str     TMP, Caml_state(local_sp)
        ldr     TMP, Stack_local_top(x0)
        str     TMP, Caml_state(local_top)
        ldr     TMP, Stack_local_limit(x0)
        str     TMP, Caml_state(local_limit)
    /* Create an exception handler on the target stack
       after 16byte DWARF & gc_regs block (which is unused here) */
        sub     x9, x9, 32
        adr     TMP, L(fiber_exn_handler)
        str     TMP, [x9, 8]
    /* link the previous exn_handler so that copying stacks works */
        ldr     TMP, Stack_exception(x0)
        str     TMP, [x9]
        mov     TRAP_PTR, x9
    /* Switch to the new stack */
        mov     sp, x9
        FLUSH_DYNAMIC_CACHE
    /* If the new fiber is preemptible, cache its TLS state. */
        ldr     TMP, Stack_tls_state(x0)
        cbz     TMP, 6f
        str     TMP, Caml_state(tls_state)
6:
#ifdef ASM_CFI_SUPPORTED
        CFI_REMEMBER_STATE
    /* Offset from sp to the parent field of this fiber's handler */
#define RUNSTACK_PARENT_OFFSET                  \
  (16 /* exn */ +                               \
   8 /* gc_regs slot (unused) */ +              \
   8 /* C_STACK_SP for DWARF (unused) */ +      \
   Handler_parent_offset)
        .ifge RUNSTACK_PARENT_OFFSET - 8192
        .error "RUNSTACK_PARENT_OFFSET out of range for 2-byte SLEB128"
        .endif
        .cfi_escape DW_CFA_def_cfa_expression, 4+3+2,       \
          DW_OP_breg + DW_REG_sp,                           \
            SLEB128_2(RUNSTACK_PARENT_OFFSET), DW_OP_deref, \
          DW_OP_plus_uconst, Stack_sp_offset, DW_OP_deref,  \
          DW_OP_plus_uconst, 16 /* fp + ret addr */
#undef RUNSTACK_PARENT_OFFSET
#endif
    /* Call the function on the new stack */
        mov     x0, x2
        blr     x3
L(frame_runstack):
        add     x8, sp, 32 /* x8 := stack_handler */
        ldr     x19, Handler_value(x8) /* saved across C call */
1:
        mov     x20, x0     /* save return across C call */
        ldr     x0, Caml_state(current_stack) /* arg to caml_free_stack */
    /* The old (currently the current) stack is about to be freed, so
       there is nothing to do in terms of local allocations state. */
    /* restore parent stack and exn_handler into Caml_state */
        ldr     TMP, Handler_parent(x8)
        str     TMP, Caml_state(current_stack)
        ldr     TRAP_PTR, Stack_exception(TMP)
        str     TRAP_PTR, Caml_state(exn_handler)
    /* Restore all local allocations state for the new stack.
       The new stack is in TMP. */
        ldr     TMP2, Stack_local_sp(TMP)
        str     TMP2, Caml_state(local_sp)
        ldr     TMP2, Stack_local_top(TMP)
        str     TMP2, Caml_state(local_top)
        ldr     TMP2, Stack_local_limit(TMP)
        str     TMP2, Caml_state(local_limit)
    /* free old stack by switching directly to c_stack;
       is a no-alloc call */
        ldr     x21, Stack_sp(TMP) /* saved across C call */
        CFI_RESTORE_STATE
        CFI_REMEMBER_STATE
        CFI_DEF_CFA_REGISTER(DW_REG_x21)
        FLUSH_DYNAMIC_CACHE
    /* If the dying fiber owned the TLS state, recompute the cache. */
        ldr     TMP, Stack_tls_state(x0)
        cbz     TMP, 6f
        ldr     x8, Caml_state(current_stack)
        UPDATE_TLS_CACHE x8
6:
        ldr     TMP, Caml_state(c_stack)
        mov     sp, TMP
        bl      G(caml_free_stack)
    /* switch directly to parent stack */
        mov     sp, x21
        CFI_RESTORE_STATE
    /* Signal to TSan that we exit caml_runstack (no registers to save here) */
        TSAN_EXIT_FUNCTION
    /* pick correct return value */
        mov     x0, x20
        mov     x1, x19
        ldr     TMP, [x19]  /* code pointer */
    /* Invoke handle_value (or handle_exn) */
        LEAVE_FUNCTION
        br      TMP
L(fiber_exn_handler):
        add     x8, sp, 16  /* x8 := stack_handler */
        ldr     x19, Handler_exception(x8)
        b       1b
        CFI_ENDPROC
END_FUNCTION(caml_runstack)

FUNCTION(caml_ml_array_bound_error)
        CFI_STARTPROC
    /* Load address of [caml_array_bound_error_asm] in ADDITIONAL_ARG */
        ADDRGLOBAL(ADDITIONAL_ARG, caml_array_bound_error_asm)
    /* Call that function */
        b       G(caml_c_call)
        CFI_ENDPROC
END_FUNCTION(caml_ml_array_bound_error)

         TEXT_SECTION(caml_system__code_end)
        .globl  G(caml_system__code_end)
G(caml_system__code_end):

/* Frametable - GC roots for callback */
/* Uses the same naming convention as ocamlopt generated modules. */
OBJECT(CAMLSEP(system,frametable))
        .quad   2                   /* two descriptors */
        /* Each descriptor is preceded by a "delta" byte. These return-to-C
           descriptors do not fit the "short" format, so each escapes: a 0
           delta byte followed by a descriptor in the medium format (which
           carries its own relative return address). See frame_descriptors.h. */
        .byte   0                   /* escape: medium descriptor follows */
        .4byte  L(caml_retaddr) - . /* return address into callback */
        .short  -1                  /* negative frame size => use callback link */
        .short  0                   /* no roots */
        .byte   0                   /* escape: medium descriptor follows */
        .4byte  L(frame_runstack) - . /* return address into fiber handler */
        .short  -1                    /* negative frame size => use callback link */
        .short  0                     /* no roots here */
        END_OBJECT(CAMLSEP(system,frametable))

        NONEXECSTACK_NOTE
