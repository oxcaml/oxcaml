/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*      KC Sivaramakrishnan, Indian Institute of Technology, Madras       */
/*                   Tom Kelly, OCaml Labs Consultancy                    */
/*                Stephen Dolan, University of Cambridge                  */
/*                                                                        */
/*   Copyright 2021 Indian Institute of Technology, Madras                */
/*   Copyright 2021 OCaml Labs Consultancy                                */
/*   Copyright 2019 University of Cambridge                               */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

#ifndef CAML_FIBER_H
#define CAML_FIBER_H

#ifdef CAML_INTERNALS

#include <stdbool.h>
#include "misc.h"
#include "mlvalues.h"
#include "dynamic.h"
#include "gc.h"
#include "roots.h"
#include "platform.h"
#include <stddef.h>
#include <stdint.h>
#include "config.h"

struct stack_info;

/* stack_handler describes the state for using fibers as part of effects */
struct stack_handler {
  value handle_value;
  value handle_exn;
  value handle_effect;
  value handle_tick; /* tick handler callback, or NULL. */
  struct stack_info* parent; /* parent OCaml stack if any */
};

/* stack_info describes the OCaml stack. It is used for:
 *  - storing information about the OCaml stack allowing it to be switched
 *  - accessing the stack_handler for the stack to handle effects
 *  - handling a freelist of OCaml stacks in a stack_cache
 *
 * Members of [stack_info] with similar access patterns are stored in groups of
 * 64 bytes, the minimum cache line size on 64-bit systems, so common,
 * performance-sensitive operations such as perform and resume touch as few
 * cache lines as possible.
 */
struct cached_stack;

struct stack_info {
  /* First group of 64 bytes: members read by [perform] and [resume]. */

  /* Header ([Embedded_cont_hd]) of the continuation embedded at
     [&cont_last_fiber]. */
  header_t cont_header;

  /* Tail of the suspended stack chain as a tagged pointer ([Val_ptr]),
     or [Val_ptr(NULL)] when the stack is running or consumed. */
  value cont_last_fiber;

  /* Saved register buffer for a preemption continuation, or NULL. */
  value* cont_gc_regs;

  union {
    /* While the stack is in use. */
    struct {
#ifdef NATIVE_CODE
      void* sp;            /* stack pointer of the OCaml stack when suspended */
      void* exception_ptr; /* exception pointer of OCaml stack when suspended */
#else
      value* sp;
      value* exception_ptr;
#endif
    };
    /* While the stack is in a stack cache (see [struct cached_stack]). */
    struct {
      /* The major cycle at which the stack was demoted, used to free
         long-unused stacks; only set in the global and extra caches. */
      uintnat cache_stamp;
      struct cached_stack* cache_next; /* the next stack in this cache */
    };
  };
  struct stack_handler* handler; /* effect handling state for the fiber */

  /* NULL for a stack whose data is in ordinary stack memory. For an
     "idle" stack -- one whose data has been copied into a malloced
     buffer while its continuation sits on the major heap (see the
     design comment in fiber.c) -- the [Stack_high] address of the
     guarded stack the data last occupied, used to relocate
     stack-internal pointers when the stack is woken. */
  void* idled_from_high;

  intnat local_sp;

  /* Second group of 64 bytes: members read when switching stacks. */
  void* local_top;
  intnat local_limit;

  /* Thread-local storage. Non-preemptable fibers have [tls_state = Null]
     and preemptable fibers (including domain and thread root fibers) have
     [tls_state = This state]. */
  value tls_state;

  atomic_uintnat dirty_minor_cycle;
  int64_t id;

  /* The current dynamic binding node. Either [Val_null], or a block with three
     fields: dynamic key, bound value, and nullable parent node. */
  value dynamic;

  /* Local allocations.
     Note: [local_arenas] should always be read via [caml_refresh_locals]. */
  struct caml_local_arenas* local_arenas;

  /* Major marking state; bit 0 is 1 while a domain is scanning the
     stack (see [Cont_mark_done] and [Cont_mark_in_progress]). Kept on
     cache line 1 so [DO_RESUME_SWITCH] and [caml_darken] do not pull in
     cache line 2 during major GC marking. */
  atomic_uintnat mark_cycle;

  /* Third group of 64 bytes: members read by allocation and GC. */
  uintnat magic;

  size_t size; /* size in bytes of this stack's memory */

  /* Monotonic GC cycle stamps. Because [cont_header] is immutable,
     each collector phase claims a stack by advancing its own stamp. */

  /* Compaction epoch in which this stack's pointers were last updated. */
  atomic_uintnat compact_cycle;

  /* Minor-collection count in which this stack was last scanned. */
  atomic_uintnat minor_scan_cycle;

  /* Intrusive link for the owning domain's [dirty_suspended_stacks] list. */
  struct stack_info* dirty_next;

  /* Intrusive link for the global lock-free [pending_free_stacks] list. */
  struct stack_info* pending_free_next;

  /* Serializes [caml_scan_stack] and stack idling against opportunistic
     major marking performed by other domains during minor GC. */
  atomic_uintnat scan_lock;

  /* [cache_bucket] is an index into the [Caml_state->stack_cache] array if
   * this size is pooled. If unpooled, it is [-1].
   *
   * Stacks may be unpooled if either the stack size is not 2**N multiple of
   * [caml_fiber_wsz] or the stack is bigger than pooled sizes. */
  int cache_bucket;
  int domain_idx; /* domain that made this fiber */
  bool is_task;

  /* Whether the fiber was allocated by [caml_alloc_stack_preemptible]. */
  bool is_preemptible;

  /* Sharing of local blocks between fibers; see the comment on [struct
     stack_exposure]. */
  struct stack_exposure* exposed; /* innermost exposure of this stack */
  struct stack_use* uses;         /* innermost use by this fiber */

#ifdef STACK_GUARD_PAGES
  /* The base address of ordinary stack region for a non-idled stack or malloced
     buffer for an idled stack. */
  void* base;

  /* The pointer returned by [caml_stat_alloc_noexc] and that we later pass to
     [caml_stat_free]. */
  void* alloc;
#endif
};

/* Sharing local blocks between fibers

   [Stack_ptr.expose v ~f] lets other fibers, on any domain, use the local
   value [v] until it returns. It records a [struct stack_exposure] on the
   locals stack of the calling fiber (the owner). [Stack_ptr.use] records a
   [struct stack_use] on the locals stack of the fiber which uses the value.

   The library which calls these must ensure that:

   - each use returns or raises before its exposure does. A use in a
     continuation which has been dropped never ends.
   - while there are uses, the owner is running or is in a continuation
     which the GC can reach.
   - a fiber only exposes, or stores to, local values which are its own or
     which it is itself using. In particular, being a descendant of the owner
     is not enough.
   - pointers between local blocks go from a region to the same region or an
     enclosing one, where the region of a use is inside that of its exposure.
     (Modes ensure this, except in unsafe code.)

   All blocks on the owner's locals stack which are at least as old as the
   exposure are "exposed", and the GC treats them all as live. So:

   - Only scanning the owner's stack scans its exposed blocks. Scanning a
     fiber which uses them ignores the pointers to them, as it does for any
     other block which is NOT_MARKABLE and not in the fiber's own arenas.
     This finds everything, even a block which the owner can no longer
     reach because a mutation left the user with the only pointer to it.
   - Scanning does not write to the headers of exposed blocks. This matters
     because the owner's continuation can be marked while a fiber on another
     domain uses the blocks.

   A dead block may hold pointers which an earlier GC did not update, so
   scanning makes each dead scannable block unscannable, in case it is
   later exposed.

   A fiber can mutate exposed blocks while the owner is suspended in a
   continuation on the major heap, so these writes need a barrier
   ([caml_modify_local] in memory.c), which does two things:

   - It darkens the old value during marking, as [caml_modify] does. The
     owner's stack may not have been marked yet.
   - If the new value is young, it marks the exposure as dirty. The next
     minor GC scans the blocks of each dirty exposure, as it may not
     otherwise scan the owner's stack. This includes a running owner, as its
     stack joins a suspended continuation if it reperforms an effect.
     (caml_reperform handles that too, by recording the continuation with
     [caml_record_dirty_suspended_stack].) */

/* A use, in an [Abstract_tag] local block. Immutable. */
struct stack_use {
  struct stack_exposure* exposure;
  struct stack_use* outer; /* enclosing use by the same fiber, or NULL */
};

/* An exposure, in a mixed local block of which only [exposed_value] is
   scannable. It describes the exposed blocks without reference to the owner's
   [struct stack_info], which can move, and whose [local_arenas] other fibers
   cannot safely read. Immutable, except for the fields for dirtiness. */
struct stack_exposure {
  value exposed_value;
  struct stack_exposure* outer; /* enclosing exposure of this stack, or NULL */
  struct stack_use* uses;       /* [uses] of the owner; the exposed blocks may
                                   point to the blocks of these exposures */
  intnat depth;                 /* greater than that of any exposure in
                                   [uses] */
  intnat sp;                    /* local_sp of this block, the youngest which
                                   is exposed */
  /* Protected by a global lock, but [dirty] can be read without it. */
  atomic_uintnat dirty;
  struct stack_exposure* dirty_next;
  struct stack_exposure* dirty_prev;
  /* The arenas which hold the exposed blocks: the first [arena_count] of
     the stack. [caml_trim_local_arenas] does not free these. */
  intnat arena_count;
  struct caml_local_arena arenas[];
};

#ifdef STACK_GUARD_PAGES
// The OCaml stack starts after the guard page
#define Stack_base(stk) \
  ((value*)(((char*) (stk)->base) + caml_plat_pagesize))
// We can assume that mmap returns page-aligned addresses.
#define Protected_stack_page(stack) ((char*) (stack)->base)
#else
#define Stack_base(stk) ((value*)(stk + 1))
#endif

#define Stack_threshold_ptr(stk) \
  (Stack_base(stk) + Stack_threshold / sizeof(value))
#define Stack_high(stk) ((value*)stk->handler - Stack_padding_word)
#define Stack_handle_value(stk) (stk)->handler->handle_value
#define Stack_handle_exception(stk) (stk)->handler->handle_exn
#define Stack_handle_effect(stk) (stk)->handler->handle_effect
#define Stack_handle_tick(stk) (stk)->handler->handle_tick
#define Stack_parent(stk) (stk)->handler->parent
#define Stack_is_preemptible(stk) ((stk)->tls_state != Val_null)

/* Stack layout for native code. Stack grows downwards.
 *
 * To prevent every stack from starting at the same offset, guarded stacks are
 * "colored" with a variable amount of padding. See below for details.
 *
 * +------------------------+
 * [ if guard pages:
 * .   (padding for color)  .
 * +------------------------+
 * ]
 * |  struct stack_handler  |
 * +------------------------+ <--- 16-aligned
 * | pad word (amd64-no-fp) |
 * +------------------------+ <--- Stack_high
 * |    caml_runstack /     |
 * |   caml_start_program   |
 * +------------------------+ <--- 16-aligned
 * |                        |
 * .      OCaml frames      . <--- sp
 * |                        |
 * +------------------------+ <--- Stack_threshold
 * |                        |
 * .        Red Zone        .
 * |                        |
 * +------------------------+ <--- Stack_base
 * [ if guard pages:
 * .                        .
 * |    caml_plat_pagesize  |      mprotect()ed
 * .                        .
 * +------------------------+ <--- Protected_stack_page
 * .      (padding)         .
 * .                        .
 * ]
 * |   struct stack_info    |
 * +------------------------+ <--- Caml_state->current_stack
 *
 * Why guarded stacks need coloring:
 *
 * Set-associative caches and TLBs index into sets using low address
 * bits. Without varying the starting offset, corresponding locations share
 * those index bits and map into the same set, evicting each other even when
 * most of the cache or TLB is unused. Varying the starting offset spreads
 * stacks across different sets, improving utilization.
 *
 * This problem is specific to guarded stacks, which place each fiber stack into
 * its own mmap region (typically 8MiB). Because every mapping is at least 4KiB
 * page-aligned, stacks share the same intra-page cache-line bits (bits 6..11
 * with 64B lines). Recent versions of Linux will align mappings of 2MiB or
 * larger to 2MiB boundaries, so consecutive large stacks share their low
 * virtual page bits (bits 12..20) as well. Sharing these low address bits
 * leaves fewer unique bits to select distinct sets, causing L1 conflicts even
 * for smaller stacks and L2/L3 and STLB conflicts for large ones.
 *
 * See [alloc_for_stack] in [fiber.c] for the coloring scheme.
 */

#include "asm_offsets.h"

/* This structure resembles a stack frame, and is used for storing the
 * OCaml return pointer when transitioning from an OCaml stack to a C
 * stack at a C call. When an OCaml stack is reallocated, this linked
 * list is walked to update the OCaml stack pointers. It is also used
 * for DWARF backtraces. */
struct c_stack_link {
#if ABI_reserve > 0
  char reserved[ABI_resrve];
#endif
  /* The reference to the OCaml stack */
  struct stack_info* stack;
  /* OCaml return address */
  void* sp;
  struct c_stack_link* prev;
  char* async_exn_handler;
  /* Padding to keep the whole caml_start_program stack frame,
     including the caller's return address, 16-byte aligned */
  void* padding;
};

/* `gc_regs` and `gc_regs_buckets`.

   When entering certain runtime functions, the OCaml runtime saves
   all registers into a `gc_regs` "bucket", a value array allocated on
   the C heap. This is notably used by the garbage collector to know
   which registers contain local roots.

   `Caml_state->gc_regs` points to the bucket currently in use, or
   NULL if no runtime function saving all registers is currently being
   called.

   `Caml_state->gc_regs_buckets` is a domain-local cache of buckets
   that are not currently in use. It has a linked list structure
   (the first element of each bucket is a pointer to the next
   available bucket or 0). It is guaranteed to be non-empty, to
   contain at least one free bucket, whenever we are running OCaml
   code on the domain. This invariant is maintained by calling
   [caml_maybe_expand_stack] before calling OCaml code from C code,
   which allocates a new bucket if the list is empty.

   When OCaml code needs to save all registers, it pops the next
   bucket from `gc_regs_bucket`. It is pushed back on return.

   When C code passes control to an OCaml callback, the current
   `Caml_state->gc_regs` value is saved to the top of the OCaml stack
   (see the `caml_start_program` logic, which is also used by
   `caml_callback` functions). In general we can thus have several
   buckets storing registers, one for each nested call to runtime
   functions saving all registers, with the currently-active one in
   `Caml_state` and the rest at the beginning of each OCaml stack
   fragment created from C.
*/

/* Overview of the stack switching primitives for effects
 *
 * For an understanding of effect handlers in OCaml please see:
 *  Retrofitting Effect Handlers onto OCaml, KC Sivaramakrishnan, et al.
 *  PLDI 2021
 *
 *  Native code
 *  -----------
 *
 * In native compilation the stack switching primitives
 * Pwith_stack/Pwith_stack_preemptible, Pperform, Preperform, Pcontinue,
 * Pdiscontinue and Pdiscontinue_with_backtrace make use of
 * corresponding functions implemented in the assembly files for an architecture
 * (such as runtime/amd64.S).
 *
 * A continuation object represents a suspended OCaml stack. It contains
 * the stack pointer tagged as an integer to avoid being followed by the GC.
 * In the code the tagged pointer can be referred to as a 'fiber':
 *     fiber := Val_ptr(stack)
 *
 * caml_runstack new_stack function argument
 *  caml_runstack launches a function (with an argument) in a new OCaml
 *  stack. It switches execution from the parent OCaml stack to the fresh
 *  stack and installs an exception handler. On return the new OCaml stack
 *  is freed, the stack is restored to the parent OCaml stack and the
 *  handle_value/handle_exn function is executed on the parent OCaml stack.
 *  The Pwith_stack primitive is compiled to caml_runstack, with the first
 *  argument being the result of caml_alloc_stack.
 *
 * caml_perform effect continuation
 *  caml_perform captures the current OCaml stack in the continuation object
 *  provided and raises the effect by switching to the parent OCaml stack and
 *  then executing the handle_effect function. Should there be no parent OCaml
 *  stack then the Effect.Unhandled exception is raised.
 *
 * caml_reperform effect continuation last_fiber
 *  caml_reperform is used to walk up the parent OCaml stacks to execute the
 *  next effect handler installed in the chain. This function is implemented
 *  by setting up the required registers then jumping into caml_perform which
 *  does the switch to the parent and execution of the handle_effect function.
 *
 * caml_continue continuation value
 * caml_discontinue continuation exn
 * caml_discontinue_with_backtrace continuation exn backtrace
 *  These three functions all resume execution of continuation by making the
 *  current stack the parent of the new_fiber and then switching to the stack
 *  for new_fiber. They differ in what is then done on the new stack:
 *  caml_continue returns value (to the perform site), caml_discontinue raises
 *  exn, and caml_discontinue_with_backtrace reraises exn with the provided
 *  backtrace. Care is taken to check if the continuation has already been
 *  resumed and so its stack null.
 *
 *
 *  Bytecode
 *  --------
 *
 * In bytecode compilation the primitives are mapped to effect instructions and
 * some changes are made to the bytecode interpreter on every function return
 * and exception raise. In particular:
 *
 *  Pwith_stack -> WITH_STACK
 *   WITH_STACK allocates a new stack (with provided effect, return, and
 *   exception handlers) and calls a provided function with a provided argument
 *   as the first function on that stack.
 *
 *  Pcontinue -> CONTINUE (& CONTINUETERM if a tail call)
 *  Pdiscontinue -> DISCONTINUE (& DISCONTINUETERM if a tail call)
 *  Pdiscontinue_with_backtrace -> DISCONTINUE_WITH_BACKTRACE
 *                                 (& DISCONTINUE_WITH_BACKTRACETERM if a tail
 *                                 call)
 *   These instructions check that the continuation has not already been
 *   resumed. The stacks are then switched with the old stack becoming the
 *   parent of the new stack. Care is taken to setup the exception handler for
 *   the new stack. Execution then continues on the new OCaml stack: CONTINUE
 *   returns the value, DISCONTINUE raises the exception, and
 *   DISCONTINUE_WITH_BACKTRACE restores the backtrace and reraises the
 *   exception.
 *
 *  Pperform -> PERFORM
 *   PERFORM captures the current stack in a continuation object it allocates.
 *   The parent stack is then switched to and the handle_effect function for
 *   the parent stack is executed. If no parent stack exists then the
 *   Effect.Unhandled exception is raised.
 *
 *  Preperform -> REPERFORMTERM
 *   REPERFORMTERM is used to walk up the parent OCaml stacks to execute the
 *   next effect handler installed in the chain. The instruction takes care to
 *   switch back to the continuation stack to raise the Effect.Unhandled
 *   exception in in the case no parent is left. Otherwise the instruction
 *   switches to the parent stack and executes the handle_effect function for
 *   that parent stack.
 *
 *  Special return handling:
 *   There is special handling on every function return (see do_return of
 *   interp.c). This handling allows the completion of a child stack to be
 *   detected. On completion of a child stack, the child stack is freed and
 *   control returns to the parent stack to execute the handle_value function.
 *
 *  Special exception handling:
 *   When an exception is raised (see raise_notrace of interp.c), the trap
 *   offset is checked. If there are no more exceptions in this stack and a
 *   parent stack exists, then the child stack is freed and the
 *   handle_exception function is executed on the parent stack.
 */

/* The table of global identifiers. Val_unit initially and replaced with a block
   during bytecode startup. */
extern value caml_global_data;

#define Trap_pc(tp) (((code_t *)(tp))[0])
#define Trap_link(tp) ((tp)[1])

/* type tick_outcome in stdlib/effect.ml */
enum tick_outcome {
  TICK_RESULT_PREEMPT = 0,
  TICK_RESULT_CONTINUE = 1
};

/* A stack in one of the stack caches, which has no execution state: only
   its geometry, [magic] and the cache arm of the union in [struct
   stack_info] are live, and the stack data itself is dead (and may have
   been reclaimed by the OS). A distinct type, so that a cached stack
   cannot be passed where a runnable one is expected; it is the same
   object, as a structure and its first member share an address (C11
   6.7.2.1). */
struct cached_stack {
  struct stack_info stack;
};

struct stack_cache {
  _Atomic(struct cached_stack*) head;
  _Atomic(uintnat) len;
};

struct stack_cache* caml_alloc_stack_caches(void);
void caml_enable_stack_caches(struct stack_cache*);
void caml_disable_stack_caches(struct stack_cache*);
void caml_free_stack_caches(struct stack_cache*);

#ifdef STACK_GUARD_PAGES
/* Idle the stacks of continuation [cont], which is being promoted by
   the current minor collection: copy them into malloced buffers,
   recycling their guarded stacks and updating the continuation's
   fiber fields. Returns the new head of the stack chain, for the
   caller to scan. Stacks can only move inside a stop-the-world
   section, when nothing can be running on them. */
struct stack_info* caml_cont_idle_stacks_from_stw(value cont);

/* Demote guarded stacks from the current domain's local caches to the
   global cache.  Called by each domain at the start of a minor
   collection. */
void caml_stack_cache_flush_from_stw(void);

/* Unmap all globally-cached guarded stacks. Called during
   compaction. */
void caml_stack_cache_compact_from_stw_single(void);

/* Unmap excess cached stacks, and global-cache stacks unused for a
   whole major cycle. Called at the end of each major cycle. */
void caml_stack_cache_trim_from_stw_single(void);
#endif

/* Per-domain stack stats, reported at process exit: the owning domain
   is the only writer, so updates are cheap. */
struct caml_stack_stats {
  atomic_uintnat created;
  atomic_uintnat freed;
  /* The local arenas of stacks (see memory.c). A domain counts the
     arenas which it creates and the arenas which it frees; it can free
     an arena which another domain created. */
  atomic_uintnat arenas_created;
  atomic_uintnat arenas_created_bytes;
  atomic_uintnat arenas_freed;
  atomic_uintnat arenas_freed_bytes;
  atomic_uintnat arenas_released_bytes; /* returned to the OS */
  /* The remaining counters are only used with STACK_GUARD_PAGES. */
  atomic_uintnat idled;
  atomic_uintnat idled_bytes;
  atomic_uintnat woken;
  atomic_uintnat woken_bytes;
  atomic_uintnat demoted;
  atomic_uintnat hits_local;    /* stack-cache hits at each level */
  atomic_uintnat hits_global;
  atomic_uintnat hits_extra;
  uintnat pad[1]; /* Pad to whole cache line */
};
extern struct caml_stack_stats caml_domain_stack_stats[];

/* The current domain's statistics counter [field]. */
#define Stack_stat(field) (&caml_domain_stack_stats[Caml_state->id].field)

/* Report the stack counters via CAML_GC_MESSAGE (STATS category). */
void caml_stack_stats_print(void);

CAMLextern struct stack_info* caml_alloc_main_stack (uintnat init_wsize);

void caml_scan_stack(
  scanning_action f, scanning_action_flags fflags, void* fdata,
  struct stack_info* stack, value* v_gc_regs);

value caml_alloc_stack(value hval, value hexn, value heff);
value caml_alloc_stack_preemptible(value hval, value hexn, value heff, value htick);

/* try to grow the stack until at least required_size words are available.
   returns nonzero on success */
CAMLextern int caml_try_realloc_stack (asize_t required_wsize);

/* Flushes cached fiber state (currently dynamic bindings and TLS state).
   Should be called after every fiber switch. */
CAMLextern void caml_fiber_switched(void);

/* Parameters settable with OCAMLRUNPARAM */
extern uintnat caml_init_main_stack_wsz;   /* Xmain_stack_size= */
extern uintnat caml_init_thread_stack_wsz; /* Xthread_stack_size= */
extern uintnat caml_init_fiber_stack_wsz;  /* Xfiber_stack_size= */
extern uintnat caml_cache_stacks_per_class;/* Xcache_stacks_per_class= */
extern uintnat caml_max_guarded_stacks;    /* Xmax_guarded_stacks= */
extern uintnat caml_idle_stacks;           /* Xidle_stacks= */

#define STACK_SIZE_MAIN   0
#define STACK_SIZE_THREAD 1
#define STACK_SIZE_FIBER  2

CAMLextern uintnat caml_get_init_stack_wsize(int context);

void caml_change_max_stack_size (uintnat new_max_wsize);
void caml_maybe_expand_stack(void);
CAMLextern void caml_free_stack(struct stack_info* stk);

/* End exposures and uses of [stack] until [exposed] and [uses] are the
   innermost. */
void caml_unwind_exposures(struct stack_info* stack,
                           struct stack_exposure* exposed,
                           struct stack_use* uses);

/* Whether [v] is a local block of another fiber which this fiber, or one of
   its ancestors, is using. */
int caml_is_exposed_to_fiber(value v);

/* Mark as dirty the exposure of [v] which this fiber is using, if any. */
void caml_dirty_exposure(value v);

/* Scan the blocks of all dirty exposures, and make them clean. Called in
   parallel by the domains in a minor GC. */
void caml_scan_dirty_exposures(scanning_action f, void* fdata);

/* Walk the parent chain of a running [stack] to find the nearest TLS. */
struct stack_info* caml_tls_find_owner(struct stack_info* stack);

/* Set [Caml_state->tls_state] to the nearest TLS. Typically called via
   [caml_fiber_switched] upon switching fibers. */
CAMLextern void caml_tls_update_cache(void);

/* gc_regs_buckets is allocated on-demand by [maybe_expand_stack]. */
CAMLextern void caml_free_gc_regs_buckets(value *gc_regs_buckets);

#ifdef NATIVE_CODE
void caml_get_stack_sp_pc (struct stack_info* stack,
                           char** sp /* out */, uintnat* pc /* out */);
void
caml_rewrite_exception_stack(struct stack_info *old_stack,
                             value** exn_ptr, value** async_exn_ptr,
                             struct stack_info *new_stack);
#endif

/* Fields of an embedded continuation at the start of [struct stack_info].
   Assembly ports define the same names as byte offsets. [Cont_last_fiber]
   holds the chain's tail as a tagged pointer ([Val_ptr]), or [Val_ptr(NULL)]
   once consumed; [Stack_of_embedded_cont] recovers the head. [Cont_gc_regs]
   holds the suspended register buffer for preemptions, and 0 otherwise. */
#define Cont_last_fiber(cont) Field(cont, 0)
#define Cont_gc_regs(cont)    Field(cont, 1)

#define Is_embedded_cont(v) (Hd_val(v) == Embedded_cont_hd)

/* Bit-packed [mark_cycle] states for major cycle [cycle]: bit 0 is 0
   when marking of the stack has completed and 1 while a domain is
   actively scanning it. */
#define Cont_mark_done(cycle)        ((uintnat)(cycle) << 1)
#define Cont_mark_in_progress(cycle) (Cont_mark_done(cycle) | 1)
#define Stack_of_embedded_cont(cont) \
  ((struct stack_info *)((char *)(cont) - offsetof(struct stack_info, cont_last_fiber)))
#define Embedded_cont_of_stack(stk) ((value)&(stk)->cont_last_fiber)

void caml_sweep_stacks_from_stw(void);

Caml_inline void caml_stack_scan_lock(struct stack_info* stk)
{
  SPIN_WAIT {
    if (!atomic_exchange_explicit(&stk->scan_lock, 1,
                                  memory_order_acquire)) {
      break;
    }
  }
}

Caml_inline void caml_stack_scan_unlock(struct stack_info* stk)
{
  atomic_store_explicit(&stk->scan_lock, 0, memory_order_release);
}

/* Consume a continuation, returning Val_ptr(stack)

   Once a continuation object has been made visible to the GC, it *must* be
   resumed exactly once by calling this function, and must not be resumed any
   other way (eg by reading the stack out directly).

   The stacks of the result are ready to run: if the continuation had
   been idled (see fiber.c), its stacks are woken onto fresh guarded
   stacks by this call. (Equivalent to [caml_continuation_take_noexc]
   followed by waking.)
 */
value caml_continuation_use_noexc (value cont);
value caml_continuation_use (value cont);

/* Take the stack chain out of a continuation without waking idle
   stacks. Not an accessor: like [caml_continuation_use_noexc], this
   consumes the continuation. The result may not be run, only
   inspected or updated, and must be given back with
   [caml_continuation_replace]. */
value caml_continuation_take_noexc (value cont);

/* Wake the stacks of an idled continuation in place, leaving them
   captured in [cont]: used by caml_reperform (amd64.S), whose raw
   last-fiber argument went stale when a minor collection idled [cont]
   mid-perform; the assembly reloads it from [cont] afterwards. Returns 0,
   leaving [cont] as it was, if the stacks could not be obtained (or if
   [cont] has already been taken): the caller must then raise through
   [caml_raise_resume_failure] rather than use the stale last fiber.
   Cannot raise; does not allocate on the OCaml heap. */
intnat caml_cont_wake_stacks (value cont);

/* Replace the stack of a continuation that was previously removed
   with caml_continuation_use. The GC must not be allowed to run
   between continuation_use and continuation_replace.
   Used for cloning continuations and continuation backtraces. */
void caml_continuation_replace(value cont, struct stack_info* stack);

/* Returns 1 if the given continuation has a gc_regs, marking it as a
   preemption */
bool caml_continuation_is_preemption(value cont);

/* If the given continuation is a preeempted continuation, returns a pointer to
   its [gc_regs] struct, or NULL otherwise */
value* caml_continuation_gc_regs(value cont);

caml_result caml_tick_fiber_res(struct stack_info* stack);

CAMLnoret CAMLextern void caml_raise_continuation_already_resumed (void);

/* Raise the exception for a resume that found no stack: [Out_of_fibers]
   if waking the continuation ran out of guarded stacks, and
   [Continuation_already_resumed] otherwise. The resume paths in the
   assembly raise through here. */
CAMLnoret CAMLextern void caml_raise_resume_failure (void);

CAMLnoret CAMLextern void caml_raise_unhandled_effect (value effect);

value caml_make_unhandled_effect_exn (value effect);

#endif /* CAML_INTERNALS */

#endif /* CAML_FIBER_H */
