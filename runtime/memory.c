/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*              Damien Doligez, projet Para, INRIA Rocquencourt           */
/*                                                                        */
/*   Copyright 1996 Institut National de Recherche en Informatique et     */
/*     en Automatique.                                                    */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

#define CAML_INTERNALS

#include <string.h>
#include <stdlib.h>
#include <stdio.h>
#include <stdarg.h>
#include <stddef.h>
#include <assert.h>
#include <stdalign.h>
#if defined(_WIN32)
#include <malloc.h>
#endif
#include "caml/config.h"
#include "caml/custom.h"
#include "caml/misc.h"
#include "caml/fail.h"
#include "caml/memory.h"
#include "caml/memprof.h"
#include "caml/major_gc.h"
#include "caml/mlvalues.h"
#include "caml/signals.h"
#include "caml/shared_heap.h"
#include "caml/domain.h"
#include "caml/alloc.h"
#include "caml/fiber.h"
#include "caml/platform.h"
#include "caml/runtime_events.h"
#include "caml/tsan.h"

/* Note [MM]: Enforcing the memory model.

   Multicore OCaml implements the memory consistency model defined in

     Bounding Data Races in Space and Time (PLDI '18)
     Stephen Dolan, KC Sivaramakrishnan, Anil Madhavapeddy.

   Unlike the C++ (also used in C11) memory model, this model gives
   well-defined behaviour to data races, ensuring that they do not
   affect unrelated computations. In C++, plain (non-atomic) accesses
   have undefined semantics if they race, so it is necessary to use at
   least relaxed atomics to implement all accesses.

   However, simply using C++ relaxed atomics for non-atomic accesses
   and C++ SC atomics for atomic ones is not enough, since the OCaml
   memory model is stronger. The prototypical example where C++
   exhibits a behaviour not allowed by OCaml is below. Assume that the
   reference b and the atomic reference a are initially 0:

       Thread 1            Thread 2
       Atomic.set a 1;     let x = !b in
       b := 1              let y = Atomic.get a in
                           ...
       Outcome: x = 1, y = 0

   This outcome is not permitted by the OCaml memory model, as can be
   seen from the operational model: if !b sees the write b := 1, then
   the Atomic.set must have executed before the Atomic.get, and since
   it is atomic the most recent set must be returned by the get,
   yielding y = 1. In the equivalent axiomatic model, this would be a
   violation of Causality.

   If this example is naively translated to C++ (using atomic_{load,
   store} for atomics, and atomic_{load, store}_explicit(...,
   memory_order_relaxed) for nonatomics), then this outcome becomes
   possible. The C++ model specifies that there is a total order on SC
   accesses, but this total order is surprisingly weak. In this
   example, we can have:

       x = !b ...
          [happens-before]
       y = Atomic.get a
          [SC-before]
       Atomic.set a 1
          [happens-before]
       b := 1

   Sadly, the composition of happens-before and SC-before does not add
   up to anything useful, and the C++ model permits the read 'x = !b'
   to read from the write 'b := 1' in this example, allowing the
   outcome above.

   To remedy this, we need to strengthen the relaxed accesses used for
   non-atomic loads and stores. The most straightforward way to do
   this is to use acquire loads and release stores instead of relaxed
   for non-atomic accesses, which ensures that all reads-from edges
   appear in the C++ synchronises-with relation, outlawing the outcome
   above.

   Using release stores for all writes also ensures publication safety
   for newly-allocated objects, and isn't necessary for initialising
   writes. The cost is free on x86, but requires a fence in
   caml_modify on weakly-ordered architectures (ARM, Power).

   However, instead of using acquire loads for all reads, an
   optimisation is possible. (Optimising reads is more important than
   optimising writes because reads are vastly more common). The OCaml
   memory model does not require ordering between non-atomic reads,
   which acquire loads provide. The acquire semantics are only
   necessary between a non-atomic read and an atomic access or a
   write, so we delay the acquire fence until one of those operations
   occurs.

   So, our non-atomic reads are implemented as standard relaxed loads,
   but non-atomic writes and atomic operations (in this file, below)
   contain an odd-looking line:

      atomic_thread_fence(memory_order_acquire)

   which serves to upgrade previous relaxed loads to acquire loads.
   This encodes the OCaml memory model in the primitives provided by
   the C++ model.

   On x86, all loads and all stores have acquire/release semantics by
   default anyway, so all of these fences compile away to nothing
   (They're still useful, though: they serve to inhibit an overeager C
   compiler's optimisations). On ARMv8, actual hardware fences are
   generated -- except that the atomic read-modify-writes below omit them
   when the RMW executes as a single LSE atomic, which is itself a full
   ordering point (see the dispatch helpers before caml_atomic_exchange_field:
   an LSE RMW is redundant with the fences, but the baseline LL/SC expansion
   is not; ocaml/ocaml#10972 and
   https://github.com/sebpop/ocaml-arm64-barrier-proofs).
*/

/* Note [MMMOC]: Mixing the Memory Models of OCaml and C.

   Note [MM] above document how the code generated by the OCaml
   compiler, and the memory-access helper functions it uses like
   [caml_modify], coordinate to provide a convenient memory model to
   pure OCaml programs.

   On the other hand, hybrid OCaml/C programs are written in two
   languages with two different memory models, and we currently do not
   know how to reason formally about the result. This affects C code
   that is written using the OCaml FFI, typically in user libraries,
   but also the C code of the OCaml runtime itself.

   The current recommendations for the runtime code are as follows:

   - For runtime data structures that are only used from C code, we
     should use C11 atomics.

   - But for the OCaml heap and any other data that is accessed both
     from the C runtime and from the OCaml mutator, we currently use
     (volatile *) following the Linux model
     (https://www.open-std.org/jtc1/sc22/wg21/docs/papers/2020/p0124r7.html):

       1. Using C11 atomics does not provide any correctness
          guarantees in presence of races coming from OCaml accesses, we
          need to reason on the assembly level anyway.

       2. Using consume or acquire or sequential may be too expensive
          (for a general use in the [Field] macro).

       3. Using relaxed and [volatile *] may be too weak in general,
          as our C code assumes a dependency ordering (reading fields
          after seeing a constructor).

       4. But in practice many usage patterns of [volatile *]
          (and possibly [relaxed]) are safe with C compilers. The
          dangerous patterns are unlikely to be met in real-life OCaml
          FFI code. We currently use a [volatile *] cast in Field
          for this reason.

   Note that these recommendations do not constitute a proper memory
   model for mixed OCaml/C programs. To be used safely, they should
   come with a set of guidelines on C programming patterns to avoid
   (and compilers, optimizers, compiler options to avoid...), similar
   to the Linux document
   https://www.kernel.org/doc/Documentation/RCU/rcu_dereference.txt on
   RCU dereference. We do not currently have such a document.
*/

Caml_inline void write_barrier(
  value obj, intnat field, value old_val, value new_val)
{
  /*
    Here we'd like to assert:
      CAMLassert (Is_block(obj));
      CAMLassert (Color_val(obj) != NOT_MARKABLE);
    but can't because [obj] may be a pointer to the middle of a block
  */

  if (!Is_young(obj)) {

    if (Is_block(old_val)) {
       /* if old is in the minor heap,
          then this is in a remembered set already */
       if (Is_young(old_val)) return;
       /* old is a block and in the major heap */
       if (caml_marking_started())
         caml_darken(Caml_state, old_val, 0);
     }
     /* this update is creating a new link from major to minor, remember it */
     if (Is_block_and_young(new_val)) {
       Ref_table_add(&Caml_state->minor_tables->major_ref, Op_val(obj) + field);
     }
   }
}

CAMLno_tsan /* We remove the ThreadSanitizer instrumentation of memory accesses
               by the compiler and instrument manually, because we want
               ThreadSanitizer to see a plain store here (this is necessary to
               detect data races). */
CAMLexport CAMLweakdef void caml_modify (volatile value *fp, value val)
{
#if defined(WITH_THREAD_SANITIZER) && defined(NATIVE_CODE)
  __tsan_func_entry(__builtin_return_address(0));
#endif

  write_barrier((value)fp, 0, *fp, val);

  /* See Note [MM] above */
  atomic_thread_fence(memory_order_acquire);

#if defined(WITH_THREAD_SANITIZER) && defined(NATIVE_CODE)
  /* The release store below is not instrumented because of the
   * CAMLno_tsan. We signal it to ThreadSanitizer as a plain store (see
   * ocaml-multicore/ocaml-tsan/pull/22#issuecomment-1377439074 on Github).
   */
  __tsan_write8((void *)fp);
  __tsan_func_exit(NULL);
#endif

  atomic_store_release(&Op_atomic_val((value)fp)[0], val);
}

/* Dependent memory is all memory blocks allocated out of the heap
   that depend on the GC (and finalizers) for deallocation.
   For the GC to take dependent memory into account when computing
   its automatic speed setting,
   you must call [caml_alloc_dependent_memory] when you allocate some
   dependent memory, and [caml_free_dependent_memory] when you
   free it.  In both cases, you pass as argument the size (in bytes)
   of the block being allocated or freed.
*/
CAMLexport void caml_alloc_dependent_memory (value v, mlsize_t nbytes)
{
  if (nbytes == 0) return;
  CAMLassert (Is_block (v));
  /* Maximum dependent allocation before a minor GC or a major slice */
  uintnat max_alloc =
    Bsize_wsize (Caml_state->minor_heap_wsz) / 100 * caml_custom_minor_ratio;
  if (Is_young (v)){
    Caml_state->stat_minor_dependent_bytes += nbytes;
    add_to_dependent_table (&Caml_state->minor_tables->dependent, v, nbytes);
    Caml_state->minor_dependent_bsz += nbytes;
    if (Caml_state->minor_dependent_bsz > max_alloc) {
      caml_request_minor_gc ();
    }
  } else {
    caml_add_dependent_bytes (Caml_state->shared_heap, nbytes);
    Caml_state->allocated_dependent_bytes += nbytes;
    if (Caml_state->allocated_dependent_bytes > max_alloc){
      CAML_EV_COUNTER (EV_C_REQUEST_MAJOR_ALLOC_SHR, 1);
      caml_request_major_slice(1);
    }
  }
}

CAMLexport void caml_free_dependent_memory (value v, mlsize_t nbytes)
{
  CAMLassert (Is_block (v));
  if (Is_young (v)){
    Caml_state->minor_dependent_bsz -= nbytes;
  }else{
    caml_add_dependent_bytes (Caml_state->shared_heap, -nbytes);
  }
}

CAMLexport void caml_adjust_gc_speed (mlsize_t res, mlsize_t max)
{
  /* No-op, present only for compatibility */
}

CAMLexport void caml_adjust_minor_gc_speed (mlsize_t res, mlsize_t max)
{
  /* No-op, present only for compatibility */
}

/* You must use [caml_initialize] to store the initial value in a field of a
   block, unless you are sure the value is not a young block, in which case a
   plain assignment would do.

   [caml_initialize] never calls the GC, so you may call it while a block is
   unfinished (i.e. just after a call to [caml_alloc_shr].) */
CAMLno_tsan /* Avoid instrumenting initializing writes with TSan: they should
               never cause data races (albeit for reasons outside of the C11
               memory model). */
CAMLexport CAMLweakdef void caml_initialize (volatile value *fp, value val)
{
#ifdef DEBUG
  /* Previous value should not be a pointer.
     In the debug runtime, it can be either a TMC placeholder,
     or an uninitialized value canary (Debug_uninit_{major,minor}). */
  CAMLassert(Is_long(*fp) || *fp == Debug_uninit_major
             || *fp == Debug_uninit_minor);
#endif
  *fp = val;
  if (!Is_young((value)fp) && Is_block_and_young (val))
    Ref_table_add(&Caml_state->minor_tables->major_ref, fp);
}

CAMLprim value caml_atomic_make(value v)
{
  CAMLparam1(v);
  value ref = caml_alloc_small(1, 0);
  Field(ref, 0) = v;
  CAMLreturn(ref);
}

CAMLprim value caml_atomic_load_field (value obj, value vfield)
{
  intnat field = Long_val(vfield);
  /* See Note [MM] above */
  atomic_thread_fence(memory_order_acquire);
  return atomic_load(&Op_atomic_val(obj)[field]);
}

CAMLprim value caml_atomic_load (value ref)
{
  return caml_atomic_load_field(ref, Val_long(0));
}


/* [write_barrier] and several other functions in this file ([caml_modify],
   [caml_atomic_exchange_field], etc.) each have two variants:

   1. write_barrier - [obj] must be heap allocated
   2. write_barrier_local - [obj] can be allocated on either stack or heap

   In general, the local versions are used by mutations generated from OCaml
   code where the value being modified may be locally allocated. */
Caml_inline void write_barrier_local(
  value obj, intnat field, value old_val, value new_val)
{
  if (Color_val(obj) == NOT_MARKABLE) {
    /* This function should not be used on external values, except in safe
       contexts where only immediate values are involved
       (cf. [caml_modify_local]). */
    CAMLassert(caml_is_stack(obj)
      || (!Is_block(old_val) && !Is_block(new_val)));
  } else {
    write_barrier(obj, field, old_val, new_val);
  }
}


/* stores are implemented as exchanges */
/* AArch64: a seq_cst read-modify-write is a full ordering point -- making the
   acquire/release fences Note [MM] places around it redundant -- ONLY when it
   executes as a single LSE atomic (SWPAL / CASAL / LDADDAL / LDCLRAL / LDSETAL
   / LDEORAL).  The baseline ARMv8.0 LL/SC expansion (LDAXR ... STLXR) is NOT a
   full ordering point: an STLXR does not order a program-order-later plain
   store, so the fences are load-bearing there (ocaml/ocaml#10972; herd7 proofs
   at https://github.com/sebpop/ocaml-arm64-barrier-proofs).

   We therefore issue the RMW as an explicit LSE instruction (skipping the
   fences) whenever we know one runs, and otherwise keep the fenced C11
   sequence:
     - __ARM_FEATURE_ATOMICS defined: the C compiler already emits LSE directly,
       so plain C11 (no fences) is a full ordering point.
     - else, on Linux: dispatch at run time on HWCAP_ATOMICS.  When the CPU has
       LSE we emit the LSE instruction ourselves with inline asm (so the choice
       does not depend on how the C compiler lowers C11 atomics -- outline vs
       LL/SC); otherwise we keep the fenced C11 sequence.
     - otherwise: keep the fenced C11 sequence. */
#if defined(__aarch64__) && !defined(__ARM_FEATURE_ATOMICS) && defined(__linux__)
#include <sys/auxv.h>
#ifndef HWCAP_ATOMICS
#include <asm/hwcap.h>
#endif
#ifndef HWCAP_ATOMICS
#define HWCAP_ATOMICS (1u << 8)
#endif
#define CAML_AARCH64_LSE_RUNTIME_DISPATCH

Caml_inline int caml_aarch64_has_lse(void)
{
  static atomic_int cache = -1;
  int v = atomic_load_explicit(&cache, memory_order_relaxed);
  if (v < 0) {
    v = (getauxval(AT_HWCAP) & HWCAP_ATOMICS) != 0;
    atomic_store_explicit(&cache, v, memory_order_relaxed);
  }
  return v;
}

/* Enable the LSE (armv8.1-a) encodings for the inline asm below, even when the
   translation unit is built for plain ARMv8.0.  Emitted once, ahead of every
   LSE instruction. */
__asm__(".arch_extension lse");

/* Explicit LSE atomics, used only when caml_aarch64_has_lse().  Each is
   acquire+release (AL), hence a full ordering point, so no surrounding fence is
   needed.  They return the old value. */
Caml_inline value caml_lse_swap(atomic_value *p, value v)
{
  value old;
  __asm__ __volatile__("swpal %2, %0, [%1]"
                       : "=&r" (old) : "r" (p), "r" (v) : "memory");
  return old;
}
Caml_inline value caml_lse_compare_exchange(atomic_value *p, value expected,
                                            value newv)
{
  value witnessed = expected;
  __asm__ __volatile__("casal %0, %2, [%1]"
                       : "+&r" (witnessed) : "r" (p), "r" (newv) : "memory");
  return witnessed;
}
Caml_inline value caml_lse_fetch_add(atomic_value *p, value a)
{
  value old;
  __asm__ __volatile__("ldaddal %2, %0, [%1]"
                       : "=&r" (old) : "r" (p), "r" (a) : "memory");
  return old;
}
Caml_inline value caml_lse_fetch_and(atomic_value *p, value a)
{
  /* LDCLR clears the bits set in its operand ([p] &= ~operand), so pass the
     complement of the AND mask. */
  value old, clr = ~a;
  __asm__ __volatile__("ldclral %2, %0, [%1]"
                       : "=&r" (old) : "r" (p), "r" (clr) : "memory");
  return old;
}
Caml_inline value caml_lse_fetch_or(atomic_value *p, value a)
{
  value old;
  __asm__ __volatile__("ldsetal %2, %0, [%1]"
                       : "=&r" (old) : "r" (p), "r" (a) : "memory");
  return old;
}
Caml_inline value caml_lse_fetch_xor(atomic_value *p, value a)
{
  value old;
  __asm__ __volatile__("ldeoral %2, %0, [%1]"
                       : "=&r" (old) : "r" (p), "r" (a) : "memory");
  return old;
}
#endif

static value atomic_exchange_field (value obj, intnat field, value v)
{
  value ret;
  atomic_value *p = &Op_atomic_val(obj)[field];
#if defined(__aarch64__) && defined(__ARM_FEATURE_ATOMICS)
  /* LSE swpal is a full ordering point: no fences (Note [MM]). */
  ret = atomic_exchange(p, v);
#elif defined(CAML_AARCH64_LSE_RUNTIME_DISPATCH)
  if (caml_aarch64_has_lse()) {
    ret = caml_lse_swap(p, v);
  } else {
    atomic_thread_fence(memory_order_acquire);
    ret = atomic_exchange(p, v);
    atomic_thread_fence(memory_order_release);
  }
#else
  /* See Note [MM] above */
  atomic_thread_fence(memory_order_acquire);
  ret = atomic_exchange(p, v);
  atomic_thread_fence(memory_order_release); /* generates `dmb ish` on Arm64*/
#endif
  return ret;
}

CAMLprim value caml_atomic_exchange_field (value obj, value vfield, value v)
{
  intnat field = Long_val(vfield);
  value ret;
  /* if [obj] is null, then [field] lives off-heap and is not scanned by GC */
  CAMLassert(Is_null(obj) || Color_val(obj) != NOT_MARKABLE);
  ret = atomic_exchange_field(obj, field, v);
  if (!Is_null(obj))
    /* [obj->field] is externally-managed memory */
    write_barrier(obj, field, ret, v);
  return ret;
}

CAMLprim value caml_atomic_exchange_field_local (value obj, value vfield,
                                                 value v)
{
  intnat field = Long_val(vfield);
  value ret = atomic_exchange_field(obj, field, v);
  if (!Is_null(obj))
    write_barrier_local(obj, field, ret, v);
  return ret;
}

CAMLprim value caml_atomic_exchange (value ref, value v)
{
  return caml_atomic_exchange_field(ref, Val_long(0), v);
}


CAMLprim value caml_atomic_set_field (value ref, value vfield, value v)
{
  caml_atomic_exchange_field(ref, vfield, v);
  return Val_unit;
}

CAMLprim value caml_atomic_set(value ref, value v)
{
  return caml_atomic_set_field(ref, Val_long(0), v);
}

static value atomic_compare_exchange_field (
  value obj, intnat field, value oldv, value newv, int* success)
{
  atomic_value* p = &Op_atomic_val(obj)[field];
#if defined(__aarch64__) && defined(__ARM_FEATURE_ATOMICS)
  *success = atomic_compare_exchange_strong(p, &oldv, newv);
#elif defined(CAML_AARCH64_LSE_RUNTIME_DISPATCH)
  if (caml_aarch64_has_lse()) {
    value witnessed = caml_lse_compare_exchange(p, oldv, newv);
    *success = (witnessed == oldv);
    oldv = witnessed;
  } else {
    *success = atomic_compare_exchange_strong(p, &oldv, newv);
    atomic_thread_fence(memory_order_release);
  }
#else
  *success = atomic_compare_exchange_strong(p, &oldv, newv);
  atomic_thread_fence(memory_order_release); /* generates `dmb ish` on Arm64*/
#endif
  return oldv;
}

CAMLprim value caml_atomic_compare_exchange_field (
  value obj, value vfield, value oldv, value newv)
{
  intnat field = Long_val(vfield);
  int success;
  value ret;
  CAMLassert(Is_null(obj) || Color_val(obj) != NOT_MARKABLE);
  ret = atomic_compare_exchange_field(obj, field, oldv, newv, &success);
  if (success && !Is_null(obj)) {
    write_barrier(obj, field, ret, newv);
  }
  return ret;
}

CAMLprim value caml_atomic_compare_exchange_field_local (
  value obj, value vfield, value oldv, value newv)
{
  intnat field = Long_val(vfield);
  int success;
  value ret = atomic_compare_exchange_field(obj, field, oldv, newv, &success);
  if (success && !Is_null(obj)) {
    write_barrier_local(obj, field, ret, newv);
  }
  return ret;
}

CAMLprim value caml_atomic_compare_exchange (value ref, value oldv, value newv)
{
  return caml_atomic_compare_exchange_field(ref, Val_long(0), oldv, newv);
}

CAMLprim value caml_atomic_cas_field(
  value obj, value vfield, value oldv, value newv)
{
  if (caml_atomic_compare_exchange_field(obj, vfield, oldv, newv) == oldv) {
    return Val_true;
  } else {
    return Val_false;
  }
}

CAMLprim value caml_atomic_cas_field_local(
  value obj, value vfield, value oldv, value newv)
{
  if (caml_atomic_compare_exchange_field_local(obj, vfield, oldv, newv)
      == oldv) {
    return Val_true;
  } else {
    return Val_false;
  }
}

CAMLprim value caml_atomic_cas(value ref, value oldv, value newv)
{
  return caml_atomic_cas_field(ref, Val_long(0), oldv, newv);
}

CAMLprim value caml_atomic_fetch_add_field (value obj, value vfield, value incr)
{
  intnat field = Long_val(vfield);
  atomic_value *p = &Op_atomic_val(obj)[field];
  value a = 2 * Long_val(incr);
  value ret;
#if defined(__aarch64__) && defined(__ARM_FEATURE_ATOMICS)
  ret = atomic_fetch_add(p, a);
#elif defined(CAML_AARCH64_LSE_RUNTIME_DISPATCH)
  if (caml_aarch64_has_lse()) {
    ret = caml_lse_fetch_add(p, a);
  } else {
    ret = atomic_fetch_add(p, a);
    atomic_thread_fence(memory_order_release);
  }
#else
  ret = atomic_fetch_add(p, a);
  atomic_thread_fence(memory_order_release); /* generates `dmb ish` on Arm64*/
#endif
  return ret;
}

CAMLprim value caml_atomic_fetch_add (value ref, value incr)
{
  return caml_atomic_fetch_add_field(ref, Val_long(0), incr);
}

CAMLprim value caml_atomic_add_field (value obj, value vfield, value incr)
{
  intnat field = Long_val(vfield);
  atomic_value *p = &Op_atomic_val(obj)[field];
  value a = 2 * Long_val(incr);
#if defined(__aarch64__) && defined(__ARM_FEATURE_ATOMICS)
  (void) atomic_fetch_add(p, a);
#elif defined(CAML_AARCH64_LSE_RUNTIME_DISPATCH)
  if (caml_aarch64_has_lse()) {
    (void) caml_lse_fetch_add(p, a);
  } else {
    (void) atomic_fetch_add(p, a);
    atomic_thread_fence(memory_order_release);
  }
#else
  (void) atomic_fetch_add(p, a); /* ignore the result */
  atomic_thread_fence(memory_order_release); /* generates `dmb ish` on Arm64*/
#endif
  return Val_unit;
}

CAMLprim value caml_atomic_add(value obj, value incr)
{
  return caml_atomic_add_field(obj, Val_long(0), incr);
}

CAMLprim value caml_atomic_sub_field (value obj, value vfield, value incr)
{
  intnat field = Long_val(vfield);
  atomic_value *p = &Op_atomic_val(obj)[field];
  value a = 2 * Long_val(incr);
#if defined(__aarch64__) && defined(__ARM_FEATURE_ATOMICS)
  (void) atomic_fetch_sub(p, a);
#elif defined(CAML_AARCH64_LSE_RUNTIME_DISPATCH)
  if (caml_aarch64_has_lse()) {
    (void) caml_lse_fetch_add(p, -a); /* no LSE sub: add the negated addend */
  } else {
    (void) atomic_fetch_sub(p, a);
    atomic_thread_fence(memory_order_release);
  }
#else
  (void) atomic_fetch_sub(p, a); /* ignore the result */
  atomic_thread_fence(memory_order_release); /* generates `dmb ish` on Arm64*/
#endif
  return Val_unit;
}

CAMLprim value caml_atomic_sub(value obj, value incr)
{
  return caml_atomic_sub_field(obj, Val_long(0), incr);
}

CAMLprim value caml_atomic_land_field (value obj, value vfield, value incr)
{
  intnat field = Long_val(vfield);
  atomic_value *p = &Op_atomic_val(obj)[field];
#if defined(__aarch64__) && defined(__ARM_FEATURE_ATOMICS)
  (void) atomic_fetch_and(p, incr);
#elif defined(CAML_AARCH64_LSE_RUNTIME_DISPATCH)
  if (caml_aarch64_has_lse()) {
    (void) caml_lse_fetch_and(p, incr);
  } else {
    (void) atomic_fetch_and(p, incr);
    atomic_thread_fence(memory_order_release);
  }
#else
  (void) atomic_fetch_and(p, incr); /* ignore the result */
  atomic_thread_fence(memory_order_release); /* generates `dmb ish` on Arm64*/
#endif
  return Val_unit;
}

CAMLprim value caml_atomic_land(value obj, value incr)
{
  return caml_atomic_land_field(obj, Val_long(0), incr);
}

CAMLprim value caml_atomic_lor_field (value obj, value vfield, value incr)
{
  intnat field = Long_val(vfield);
  atomic_value *p = &Op_atomic_val(obj)[field];
#if defined(__aarch64__) && defined(__ARM_FEATURE_ATOMICS)
  (void) atomic_fetch_or(p, incr);
#elif defined(CAML_AARCH64_LSE_RUNTIME_DISPATCH)
  if (caml_aarch64_has_lse()) {
    (void) caml_lse_fetch_or(p, incr);
  } else {
    (void) atomic_fetch_or(p, incr);
    atomic_thread_fence(memory_order_release);
  }
#else
  (void) atomic_fetch_or(p, incr); /* ignore the result */
  atomic_thread_fence(memory_order_release); /* generates `dmb ish` on Arm64*/
#endif
  return Val_unit;
}

CAMLprim value caml_atomic_lor(value obj, value incr)
{
  return caml_atomic_lor_field(obj, Val_long(0), incr);
}

CAMLprim value caml_atomic_lxor_field (value obj, value vfield, value incr)
{
  intnat field = Long_val(vfield);
  atomic_value *p = &Op_atomic_val(obj)[field];
  value a = 2 * Long_val(incr);
#if defined(__aarch64__) && defined(__ARM_FEATURE_ATOMICS)
  (void) atomic_fetch_xor(p, a);
#elif defined(CAML_AARCH64_LSE_RUNTIME_DISPATCH)
  if (caml_aarch64_has_lse()) {
    (void) caml_lse_fetch_xor(p, a);
  } else {
    (void) atomic_fetch_xor(p, a);
    atomic_thread_fence(memory_order_release);
  }
#else
  (void) atomic_fetch_xor(p, a); /* ignore the result */
  atomic_thread_fence(memory_order_release); /* generates `dmb ish` on Arm64*/
#endif
  return Val_unit;
}

CAMLprim value caml_atomic_lxor(value obj, value incr)
{
  return caml_atomic_lxor_field(obj, Val_long(0), incr);
}

CAMLexport int caml_is_stack (value v)
{
  if (!Is_block(v)) return 0;
  if (Color_hd(Hd_val(v)) != NOT_MARKABLE) return 0;

  // We elide a call to caml_refresh_locals here for speed, since we never
  // read the local sp.

  /* [v] may be allocated on the local stack of the current fiber or any of
     its ancestors. The ancestors are suspended beneath the current fiber, so
     their local stacks are live and scanned by the GC. */
  for (struct stack_info* stack = Caml_state->current_stack;
       stack != NULL;
       stack = Stack_parent(stack)) {

    struct caml_local_arenas* loc = stack->local_arenas;
    if (loc == NULL) continue;

    /* Search local arenas, starting from the largest (last) */
    for (int i = 0; i < loc->count; i++) {
      struct caml_local_arena arena = loc->arenas[i];
      if (arena.base <= (char*)v && (char*)v < arena.base + arena.length)
        return 1;
    }
  }

  return 0;
}

/* This version of [caml_modify] may additionally be used to mutate
   locally-allocated objects. (This version is used by mutations
   generated from OCaml code when the value being modified may be
   locally allocated) */
CAMLexport void caml_modify_local (value obj, intnat i, value val)
{
  if (Color_hd(Hd_val(obj)) == NOT_MARKABLE) {
    /* This function should not be used on external values, but we have seen
       some cases where it has been, in safe contexts where only immediate
       values are involved. */
    CAMLassert(caml_is_stack(obj)
      || (!Is_block(val) && !Is_block(Field(obj, i))));
    Field(obj, i) = val;
  } else {
    caml_modify(&Field(obj, i), val);
  }
}

CAMLexport caml_local_arenas* caml_refresh_locals(struct stack_info* stack)
{
  caml_local_arenas* s = stack->local_arenas;

  // OCaml code may have updated [Caml_state->local_sp], so sync it to
  // the [stack_info] structure, in the case where we are working with
  // the current stack.

  if (stack == Caml_state->current_stack) {
    Caml_state->current_stack->local_sp = Caml_state->local_sp;
  }

  return s;
}

CAMLexport void caml_use_local_arenas(caml_local_arenas* s, uintnat local_sp)
{
  Caml_state->current_stack->local_arenas = s;
  if (s != NULL) {
    struct caml_local_arena a = s->arenas[s->count - 1];
    void* top = (void*)(a.base + a.length);
    Caml_state->current_stack->local_sp = local_sp;
    /* If the stack is already using this arena, keep its limit, which
       [caml_trim_local_arenas] may have raised. */
    if (Caml_state->current_stack->local_top != top) {
      Caml_state->current_stack->local_top = top;
      Caml_state->current_stack->local_limit = - a.length;
    }
  } else {
    Caml_state->current_stack->local_sp = 0;
    Caml_state->current_stack->local_top = NULL;
    Caml_state->current_stack->local_limit = 0;
  }

  // Sync changes to the root of [Caml_state], ready for OCaml code.
  Caml_state->local_sp = Caml_state->current_stack->local_sp;
  Caml_state->local_top = Caml_state->current_stack->local_top;
  Caml_state->local_limit = Caml_state->current_stack->local_limit;
}

uintnat caml_free_local_arenas(caml_local_arenas* s) {

  if (s == NULL) return 0;

  uintnat bsize = 0;
  for (int i = 0; i < s->count; i++) {
    caml_stat_free(s->arenas[i].base);
    CAML_EV_COUNTER(EV_C_LOCAL_ARENA_FREED, s->arenas[i].length);
    bsize += s->arenas[i].length;
  }
  atomic_fetch_add(Stack_stat(arenas_freed), s->count);
  atomic_fetch_add(Stack_stat(arenas_freed_bytes), bsize);

  caml_stat_free(s);
  return bsize;
}

/* Free the local arenas of [stack] which hold no allocated block. */
static void local_arenas_free_empty(struct stack_info* stack)
{
  caml_local_arenas* s = stack->local_arenas;
  if (s == NULL) return;

  /* Walk the allocated blocks from the newest, at [local_sp] in the
     newest arena, to the oldest. A [Local_uninit_hd] header means
     that the block at that offset is in an older arena. Free each
     arena in which the walk finds no block. */
  intnat sp = stack->local_sp;
  int freed = 0;
  uintnat freed_bsize = 0;
  for (int i = s->count - 1; i >= 0; -- i) {
    struct caml_local_arena* arena = &s->arenas[i];
    char *arena_top = arena->base + arena->length;
    bool in_use = false; /* Has the walk found a block in arena [i]? */
    while (sp < 0) {
      CAMLassert(-sp <= (intnat)arena->length);
      header_t hd = *(header_t*)(arena_top + sp);
      if (hd == Local_uninit_hd) {
        CAMLassert(i > 0); /* unused blocks can't occur in first arena */
        break;
      }
      in_use = true;
      sp += Bhsize_hd(hd);
    }

    if (!in_use) {
      caml_stat_free(arena->base);
      CAML_EV_COUNTER(EV_C_LOCAL_ARENA_FREED, arena->length);
      freed_bsize += arena->length;
      ++ freed;
      arena->base = NULL;
    }
  }
  if (freed == 0) return;

  atomic_fetch_add(Stack_stat(arenas_freed), freed);
  atomic_fetch_add(Stack_stat(arenas_freed_bytes), freed_bsize);
  CAML_GC_MESSAGE(LOCALS,
                  "Fiber %"ARCH_INT64_PRINTF_FORMAT"d: trimmed %d local "
                  "arenas, %"ARCH_INTNAT_PRINTF_FORMAT"u bytes.\n",
                  (ARCH_INT64_TYPE)stack->id, freed, freed_bsize);

  /* Close the gaps in the table. */
  int kept = 0;
  for (int j = 0; j < s->count; j++) {
    if (s->arenas[j].base != NULL)
      s->arenas[kept++] = s->arenas[j];
  }
  if (kept == 0) {
    CAMLassert(stack->local_sp == 0);
    caml_stat_free(s);
    stack->local_arenas = NULL;
    stack->local_top = NULL;
    stack->local_limit = 0;
  } else {
    /* Allocation continues in the newest arena which is left. If that
       is the arena which was the newest before, it keeps its limit. */
    struct caml_local_arena newest = s->arenas[kept - 1];
    void* top = (void*)(newest.base + newest.length);
    s->count = kept;
    s->next_length = newest.length;
    if (stack->local_top != top) {
      stack->local_top = top;
      stack->local_limit = - (intnat)newest.length;
    }
    CAMLassert(stack->local_limit <= stack->local_sp);
  }
}

/* Whether [caml_trim_local_arenas] returns the unused pages of the
   newest arena of a stack to the operating system. Set by the
   madvise_local_arenas GC tweak. Off by default, because returning
   part of a transparent hugepage splits it. */
uintnat caml_madvise_local_arenas = 0;

/* The address of the start of the page which contains [addr]. */
static uintnat page_start(char* addr)
{
  return (uintnat)addr & ~((uintnat)caml_plat_pagesize - 1);
}

/* Return to the operating system the pages of the newest arena of
   [stack] which are below every allocated block. The arena keeps its
   address and its size, and the stack can use the pages again.

   Allocation in the newest arena goes down from [local_top + local_sp],
   and calls [caml_local_realloc] when it reaches [local_top +
   local_limit]. So we raise [local_limit] to the lowest page which we
   keep, and [caml_local_realloc] lowers it again, page by page, as the
   stack uses the pages below. Then no page below the limit has been
   used since we returned it, and we do not return it again. */
static void local_arenas_release_pages(struct stack_info* stack)
{
  if (stack->local_arenas == NULL) return;

  char* top = stack->local_top;
  uintnat lo = caml_round_up((uintnat)(top + stack->local_limit),
                             caml_plat_pagesize);
  uintnat hi = page_start(top + stack->local_sp);
  if (hi <= lo) return;
  /* If this fails, we try again at the next major cycle. */
  if (!caml_mem_dontneed((void*)lo, hi - lo)) return;

  stack->local_limit = (char*)hi - top;
  CAML_EV_COUNTER(EV_C_LOCAL_ARENA_TRIMMED, hi - lo);
  atomic_fetch_add(Stack_stat(arenas_released_bytes), hi - lo);
  CAML_GC_MESSAGE(LOCALS,
                  "Fiber %"ARCH_INT64_PRINTF_FORMAT"d: returned %"
                  ARCH_INTNAT_PRINTF_FORMAT"u bytes of its newest local "
                  "arena to the operating system.\n",
                  (ARCH_INT64_TYPE)stack->id, hi - lo);
}

void caml_trim_local_arenas(struct stack_info* stack)
{
  if (stack->local_arenas == NULL) return;

  local_arenas_free_empty(stack);
  if (caml_madvise_local_arenas) local_arenas_release_pages(stack);
  if (stack == Caml_state->current_stack) {
    /* Sync the changes to [Caml_state], ready for OCaml code. */
    Caml_state->local_top = stack->local_top;
    Caml_state->local_limit = stack->local_limit;
  }
}

/* The size in bytes of a stack's first local arena; each later arena is
   four times the size of the one before. Set by the init_local_arena_size
   GC tweak, and read when a stack makes its first local allocation. */
uintnat caml_init_local_arena_bsize = Init_local_arena_bsize;

void caml_local_realloc(void)
{
  caml_local_arenas* s = caml_refresh_locals(Caml_state->current_stack);
  intnat i;
  char* arena;
  if (s != NULL) {
    struct caml_local_arena newest = s->arenas[s->count - 1];
    if (Caml_state->local_sp >= - (intnat)newest.length) {
      /* The newest arena has room for this allocation, below a limit
         which [local_arenas_release_pages] raised. Lower the limit to
         the page which the allocation reaches. */
      char* top = newest.base + newest.length;
      uintnat page = page_start(top + Caml_state->local_sp);
      intnat limit = (page < (uintnat)newest.base) ?
        - (intnat)newest.length : (char*)page - top;
      Caml_state->current_stack->local_limit = limit;
      Caml_state->local_limit = limit;
      return;
    }
  }

  if (s == NULL) {
    s = caml_stat_alloc(Local_arenas_bsize(Init_local_arenas_capacity));
    s->count = 0;
    s->capacity = Init_local_arenas_capacity;
    s->next_length = 0;
  } else if (s->count == s->capacity) {
    /* Make room for one more arena. Arenas grow exponentially so
     * this is O(log^2 N), not O(N^2) in local memory size. */
    s = caml_stat_resize_noexc(s, Local_arenas_bsize(s->capacity + 1));
    if (s == NULL)
      caml_fatal_error("Local allocation stack overflow - out of memory");
    ++ s->capacity;
    /* [s] may have moved. */
    Caml_state->current_stack->local_arenas = s;
    CAML_GC_MESSAGE(LOCALS,
                    "Fiber %"ARCH_INT64_PRINTF_FORMAT"d: local arena table "
                    "grown to %d arenas.\n",
                    (ARCH_INT64_TYPE)Caml_state->current_stack->id,
                    s->capacity);
  }

  do {
    if (s->next_length == 0) {
      uintnat init_bsize = caml_init_local_arena_bsize;
      if (init_bsize == 0 || init_bsize % sizeof(value) != 0 ||
          init_bsize > CAML_INTNAT_MAX / 4) {
        caml_fatal_error("Bad init_local_arena_size %"
                         ARCH_INTNAT_PRINTF_FORMAT "u: must be a non-zero "
                         "multiple of the word size", init_bsize);
      }
      s->next_length = init_bsize;
    } else {
      /* overflow check */
      if (s->next_length > CAML_INTNAT_MAX / 4) {
        caml_fatal_error("Local allocation stack overflow - arena too large");
      }
      s->next_length *= 4;
    }
    /* may need to loop, if a very large allocation was requested */
  } while (Caml_state->local_sp + s->next_length < 0);

  arena = caml_stat_alloc_noexc(s->next_length);
  if (arena == NULL)
    caml_fatal_error("Local allocation stack overflow - out of memory");
#ifdef DEBUG
  for (i = 0; i < s->next_length; i += sizeof(value)) {
    *((header_t*)(arena + i)) = Debug_uninit_local;
  }
#endif
  for (i = Caml_state->local_sp; i < 0; i += sizeof(value)) {
    *((header_t*)(arena + s->next_length + i)) = Local_uninit_hd;
  }
  CAML_GC_MESSAGE(LOCALS,
                  "Fiber %"ARCH_INT64_PRINTF_FORMAT"d: new local arena %d, "
                  "%"ARCH_INTNAT_PRINTF_FORMAT"d bytes.\n",
                  (ARCH_INT64_TYPE)Caml_state->current_stack->id,
                  s->count, s->next_length);
  CAML_EV_COUNTER(EV_C_LOCAL_ARENA_CREATED, s->next_length);
  caml_atomic_counter_incr(Stack_stat(arenas_created));
  atomic_fetch_add(Stack_stat(arenas_created_bytes), s->next_length);
  s->count++;
  s->arenas[s->count-1].length = s->next_length;
  s->arenas[s->count-1].base = arena;
  caml_use_local_arenas(s, Caml_state->local_sp);
  CAMLassert(Caml_state->local_limit <= Caml_state->local_sp);
}

CAMLexport value caml_alloc_local_reserved(mlsize_t wosize, tag_t tag,
  reserved_t reserved)
{
#if defined(NATIVE_CODE) && defined(STACK_ALLOCATION)
  intnat sp = Caml_state->local_sp;
  header_t* hp;
  sp -= Bhsize_wosize(wosize);
  Caml_state->local_sp = sp;
  if (sp < Caml_state->local_limit)
    caml_local_realloc();
  hp = (header_t*)((char*)Caml_state->local_top + sp);
  *hp = Make_header_with_reserved(wosize, tag, NOT_MARKABLE, reserved);
  return Val_hp(hp);
#else
  if (wosize <= Max_young_wosize) {
    return caml_alloc_small_with_reserved(wosize, tag, reserved);
  } else {
    /* The return value is initialised directly using Field.
       This is invalid if it may create major -> minor pointers.
       So, perform a minor GC to prevent this. (See caml_array_make) */
    caml_minor_collection();
    return caml_alloc_shr_reserved(wosize, tag, reserved);
  }
#endif
}

CAMLexport value caml_alloc_local(mlsize_t wosize, tag_t tag)
{
  return caml_alloc_local_reserved(wosize, tag, 0);
}

CAMLprim value caml_local_stack_offset(value blk)
{
#ifdef NATIVE_CODE
  intnat sp = Caml_state->local_sp;
  return Val_long(-sp);
#else
  return Val_long(0);
#endif
}

caml_region_t caml_region_begin(void)
{
  return Caml_state->local_sp;
}

void caml_region_end(caml_region_t r)
{
  Caml_state->local_sp = r;
}

/* If direct allocations since the last major slice exceed this
   * percentage of the minor heap size, request a major
   * slice. Prevents major collection starvation when allocation is
   * dominated by major-heap direct allocation. */

#define DIRECT_WORDS_REQUEST_PERCENT 20

static void update_direct_words(caml_domain_state *dom_st, mlsize_t whsize)
{
  caml_update_major_allocated_words(dom_st, whsize, 1 /* direct */);
  if (dom_st->allocated_words_direct >
      dom_st->minor_heap_wsz / 100 * DIRECT_WORDS_REQUEST_PERCENT) {
    CAML_EV_COUNTER (EV_C_REQUEST_MAJOR_ALLOC_SHR, 1);
    caml_request_major_slice(1);
  }
}

void caml_add_blocks_to_heap(void *base, size_t size,
                             void (*free_callback)(void *, size_t))
{
  Caml_check_caml_state();
  struct caml_heap_state *local = Caml_state->shared_heap;
  caml_add_extent(local, base, size, free_callback);

  update_direct_words(Caml_state, Wsize_bsize(size));
}

Caml_inline value alloc_shr(mlsize_t wosize, tag_t tag, reserved_t reserved,
                            int noexc)
{
  Caml_check_caml_state();
  caml_domain_state *dom_st = Caml_state;
  value *v = caml_shared_try_alloc(dom_st->shared_heap,
                                   wosize, tag, reserved);
  if (v == NULL) {
    if (!noexc)
      caml_fatal_out_of_memory();
    else
      return (value)NULL;
  }

  update_direct_words(dom_st, Whsize_wosize(wosize));

#ifdef DEBUG
  if (Scannable_tag(tag)) {
    /* We don't check the reserved bits here because this is OK even for mixed
       blocks. */
    for (mlsize_t i = 0; i < wosize; i++)
      Op_hp(v)[i] = Debug_uninit_major;
  }
#endif
  caml_memprof_sample_block(Val_hp(v), wosize,
                            Whsize_wosize(wosize),
                            CAML_MEMPROF_SRC_NORMAL);

  return Val_hp(v);
}

CAMLexport value caml_alloc_shr(mlsize_t wosize, tag_t tag)
{
  return alloc_shr(wosize, tag, 0, 0);
}

CAMLexport value caml_alloc_shr_reserved(mlsize_t wosize,
                                         tag_t tag,
                                         reserved_t reserved)
{
  return alloc_shr(wosize, tag, reserved, 0);
}


CAMLexport value caml_alloc_shr_noexc(mlsize_t wosize, tag_t tag) {
  return alloc_shr(wosize, tag, 0, 1);
}

/* Global memory pool.

   The pool is structured as a ring of blocks, where each block's header
   contains two links: to the previous and to the next block. The data
   structure allows for insertions and removals of blocks in constant time,
   given that a pointer to the operated block is provided.

   Initially, the pool contains a single block -- a pivot with no data, the
   guaranteed existence of which makes for a more concise implementation.

   The API functions that operate on the pool receive not pointers to the
   block's header, but rather pointers to the block's "data" field. This
   behaviour is required to maintain compatibility with the interfaces of
   [malloc], [realloc], and [free] family of functions, as well as to hide
   the implementation from the user.
*/

#if !defined(HAVE_MAX_ALIGN_T) && defined(_MSC_VER)
typedef double max_align_t;
#endif

#define MAX(a, b) ((a) > (b) ? (a) : (b))

#if defined(_M_AMD64) || defined(__x86_64__)
#define pool_block_align MAX(alignof(max_align_t), 16 /* for SSE */)
#else
#define pool_block_align alignof(max_align_t)
#endif

struct pool_block {
  struct pool_block *next;
  struct pool_block *prev;
  alignas(pool_block_align) char data[]; /* flexible array member */
};

static struct pool_block *pool = NULL;
static caml_plat_mutex pool_mutex = CAML_PLAT_MUTEX_INITIALIZER;

/* Returns a pointer to the block header, given a pointer to "data" */
static struct pool_block* get_pool_block(caml_stat_block b)
{
  if (b == NULL) {
    return NULL;
  } else {
    return (struct pool_block *)
      (((char *) b) - offsetof(struct pool_block, data));

  }
}

/* Linking a pool block into the ring */
static void link_pool_block(struct pool_block *pb)
{
  caml_plat_lock_blocking(&pool_mutex);
  pb->next = pool->next;
  pb->prev = pool;
  pool->next->prev = pb;
  pool->next = pb;
  caml_plat_unlock(&pool_mutex);
}

/* Unlinking a pool block from the ring */
static void unlink_pool_block(struct pool_block *pb)
{
    caml_plat_lock_blocking(&pool_mutex);
    pb->prev->next = pb->next;
    pb->next->prev = pb->prev;
    caml_plat_unlock(&pool_mutex);
}

CAMLexport void caml_stat_create_pool(void)
{
  if (pool == NULL) {
    pool = malloc(sizeof(struct pool_block));
    if (pool == NULL)
      caml_fatal_out_of_memory ();
    pool->next = pool;
    pool->prev = pool;
  }
}

CAMLexport void caml_stat_destroy_pool(void)
{
  caml_plat_lock_blocking(&pool_mutex);
  if (pool != NULL) {
    pool->prev->next = NULL;
    while (pool != NULL) {
      struct pool_block *next = pool->next;
#ifdef _WIN32
      _aligned_free(pool);
#else
      free(pool);
#endif
      pool = next;
    }
    pool = NULL;
  }
  caml_plat_unlock(&pool_mutex);
}

/* [sz] is a number of bytes */
CAMLexport caml_stat_block caml_stat_alloc_noexc(asize_t sz)
{
  /* Backward compatibility mode */
  if (pool == NULL)
    return malloc(sz);
  else {
    struct pool_block *pb;
#ifdef _WIN32
    pb = _aligned_malloc(sizeof(struct pool_block) + sz, pool_block_align);
#else
    pb = malloc(sizeof(struct pool_block) + sz);
#endif
    if (pb == NULL) return NULL;
    link_pool_block(pb);
    return &(pb->data);
  }
}

/* [sz] is a number of bytes */
CAMLexport caml_stat_block caml_stat_alloc(asize_t sz)
{
  void *result = caml_stat_alloc_noexc(sz);
  /* malloc() may return NULL if size is 0 */
  if ((result == NULL) && (sz != 0))
    caml_fatal_out_of_memory();
  return result;
}

CAMLexport void caml_stat_free(caml_stat_block b)
{
  /* Backward compatibility mode */
  if (pool == NULL)
    free(b);
  else {
    struct pool_block *pb = get_pool_block(b);
    if (pb == NULL) return;
    unlink_pool_block(pb);
#ifdef _WIN32
    _aligned_free(pb);
#else
    free(pb);
#endif
  }
}

/* [sz] is a number of bytes */
CAMLexport caml_stat_block caml_stat_resize_noexc(caml_stat_block b, asize_t sz)
{
  if(b == NULL)
    return caml_stat_alloc_noexc(sz);
  /* Backward compatibility mode */
  if (pool == NULL)
    return realloc(b, sz);
  else {
    struct pool_block *pb = get_pool_block(b);
    struct pool_block *pb_new;
    /* Unlinking the block because it can be freed by realloc
       while other domains access the pool concurrently. */
    unlink_pool_block(pb);
    /* Reallocating */
#ifdef _WIN32
    pb_new = _aligned_realloc(pb, sizeof(struct pool_block) + sz,
                              pool_block_align);
#else
    pb_new = realloc(pb, sizeof(struct pool_block) + sz);
#endif
    if (pb_new == NULL) {
      /* The old block is still there, relinking it */
      link_pool_block(pb);
      return NULL;
    } else {
      link_pool_block(pb_new);
      return &(pb_new->data);
    }
  }
}

/* [sz] is a number of bytes */
CAMLexport caml_stat_block caml_stat_resize(caml_stat_block b, asize_t sz)
{
  void *result = caml_stat_resize_noexc(b, sz);
  if (result == NULL)
    caml_fatal_out_of_memory();
  return result;
}

/* [sz] is a number of bytes */
CAMLexport caml_stat_block caml_stat_calloc_noexc(asize_t num, asize_t sz)
{
  uintnat total;
  if (caml_umul_overflow(sz, num, &total))
    return NULL;
  else {
    caml_stat_block result = caml_stat_alloc_noexc(total);
    if (result != NULL)
      memset(result, 0, total);
    return result;
  }
}

CAMLexport caml_stat_string caml_stat_strdup_noexc(const char *s)
{
  size_t slen = strlen(s);
  caml_stat_block result = caml_stat_alloc_noexc(slen + 1);
  if (result == NULL)
    return NULL;
  memcpy(result, s, slen + 1);
  return result;
}

CAMLexport caml_stat_string caml_stat_strdup(const char *s)
{
  caml_stat_string result = caml_stat_strdup_noexc(s);
  if (result == NULL)
    caml_fatal_out_of_memory();
  return result;
}

CAMLexport caml_stat_string caml_stat_memdup(const char *s, asize_t size,
                                             asize_t *out_size)
{
  CAMLassert(size > 0);
  caml_stat_block result = caml_stat_alloc(size);
  memcpy(result, s, size);
  if (out_size != NULL)
    *out_size = size;
  return result;
}

#ifdef _WIN32

CAMLexport wchar_t * caml_stat_wcsdup_noexc(const wchar_t *s)
{
  size_t slen = wcslen(s);
  wchar_t* result = caml_stat_alloc_noexc((slen + 1)*sizeof(wchar_t));
  if (result == NULL)
    return NULL;
  memcpy(result, s, (slen + 1)*sizeof(wchar_t));
  return result;
}

CAMLexport wchar_t * caml_stat_wcsdup(const wchar_t *s)
{
  wchar_t* result = caml_stat_wcsdup_noexc(s);
  if (result == NULL)
    caml_raise_out_of_memory();
  return result;
}

#endif

CAMLexport caml_stat_string caml_stat_strconcat(int n, ...)
{
  va_list args;
  char *result, *p;
  size_t len = 0;

  va_start(args, n);
  for (int i = 0; i < n; i++) {
    const char *s = va_arg(args, const char*);
    len += strlen(s);
  }
  va_end(args);

  result = caml_stat_alloc(len + 1);

  va_start(args, n);
  p = result;
  for (int i = 0; i < n; i++) {
    const char *s = va_arg(args, const char*);
    size_t l = strlen(s);
    memcpy(p, s, l);
    p += l;
  }
  va_end(args);

  *p = 0;
  return result;
}

#ifdef _WIN32

CAMLexport wchar_t* caml_stat_wcsconcat(int n, ...)
{
  va_list args;
  wchar_t *result, *p;
  size_t len = 0;

  va_start(args, n);
  for (int i = 0; i < n; i++) {
    const wchar_t *s = va_arg(args, const wchar_t*);
    len += wcslen(s);
  }
  va_end(args);

  result = caml_stat_alloc((len + 1)*sizeof(wchar_t));

  va_start(args, n);
  p = result;
  for (int i = 0; i < n; i++) {
    const wchar_t *s = va_arg(args, const wchar_t*);
    size_t l = wcslen(s);
    memcpy(p, s, l*sizeof(wchar_t));
    p += l;
  }
  va_end(args);

  *p = 0;
  return result;
}

#endif

#ifdef WITH_ADDRESS_SANITIZER
/* Provides reasonable default settings for AddressSanitizer.
   Ideally we'd make this a weak symbol so that user programs
   could easily override it at compile time, but unfortunately that
   doesn't work because the AddressSanitizer runtime library itself
   already provides a weak symbol with this name, so there'd be no
   guarantee which would get used if this symbol was also weak.

   Users can still customize the behavior of AddressSanitizer via the
   [ASAN_OPTIONS] environment variable at runtime.

   This definition has no effect when it is in a shared library: a
   program whose runtime is in one does not get these settings (see
   "AddressSanitizer" in HACKING.adoc).
   */
const char *
#if defined(__clang__) && __has_attribute(retain)
__attribute__((used, retain))
#else
__attribute__((used))
#endif
__asan_default_options(void) {
  return "detect_leaks=false,"
         "halt_on_error=false,"
         "detect_stack_use_after_return=false";
}

#endif
