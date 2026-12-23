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

#define CAML_INTERNALS

#include "caml/config.h"
#include <stddef.h>
#include <string.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdio.h>
#ifdef HAS_UNISTD
#include <unistd.h>
#endif
#include <assert.h>
#include "caml/alloc.h"
#include "caml/callback.h"
#include "caml/codefrag.h"
#include "caml/domain.h"
#include "caml/fail.h"
#include "caml/fiber.h"
#include "caml/dynamic.h"
#include "caml/gc_ctrl.h"
#include "caml/platform.h"
#include "caml/misc.h"
#include "caml/major_gc.h"
#include "caml/minor_gc.h"
#include "caml/memory.h"
#include "caml/obj.h"
#include "caml/runtime_events.h"
#include "caml/startup_aux.h"
#include "caml/shared_heap.h"
#ifdef NATIVE_CODE
#include "caml/stack.h"
#include "caml/frame_descriptors.h"
#endif
#if defined(USE_MMAP_MAP_STACK) || !defined(STACK_CHECKS_ENABLED)
#include <sys/mman.h>
#endif
#ifdef __linux__
/* for gettid */
#include <sys/syscall.h>
#endif

/* Check the hand-maintained offsets in caml/asm_offsets.h against the
   real structure layouts. */
#define CHECK_ASM_OFFSET(name, expr) \
  _Static_assert((name) == (expr), \
                 #name " in caml/asm_offsets.h disagrees with " #expr)

CHECK_ASM_OFFSET(Stack_cont_last_fiber_offset,
                 offsetof(struct stack_info, cont_last_fiber));
CHECK_ASM_OFFSET(Stack_sp_offset, offsetof(struct stack_info, sp));
CHECK_ASM_OFFSET(Stack_exception_offset,
                 offsetof(struct stack_info, exception_ptr));
CHECK_ASM_OFFSET(Stack_handler_offset, offsetof(struct stack_info, handler));
CHECK_ASM_OFFSET(Stack_handler_from_cont_offset,
                 offsetof(struct stack_info, handler) - 1);
CHECK_ASM_OFFSET(Stack_id_offset, offsetof(struct stack_info, id));
CHECK_ASM_OFFSET(Stack_local_sp_offset,
                 offsetof(struct stack_info, local_sp));
CHECK_ASM_OFFSET(Stack_local_top_offset,
                 offsetof(struct stack_info, local_top));
CHECK_ASM_OFFSET(Stack_local_limit_offset,
                 offsetof(struct stack_info, local_limit));
CHECK_ASM_OFFSET(Stack_tls_state_offset,
                 offsetof(struct stack_info, tls_state));
CHECK_ASM_OFFSET(Stack_idled_from_high_offset,
                 offsetof(struct stack_info, idled_from_high));
CHECK_ASM_OFFSET(Stack_dirty_minor_cycle_offset,
                 offsetof(struct stack_info, dirty_minor_cycle));
CHECK_ASM_OFFSET(Stack_mark_cycle_offset,
                 offsetof(struct stack_info, mark_cycle));
CHECK_ASM_OFFSET(Handler_value_offset,
                 offsetof(struct stack_handler, handle_value));
CHECK_ASM_OFFSET(Handler_exception_offset,
                 offsetof(struct stack_handler, handle_exn));
CHECK_ASM_OFFSET(Handler_effect_offset,
                 offsetof(struct stack_handler, handle_effect));
CHECK_ASM_OFFSET(Handler_parent_offset,
                 offsetof(struct stack_handler, parent));
CHECK_ASM_OFFSET(Dynamic_cache, offsetof(dynamic_cache_s, tbl));
CHECK_ASM_OFFSET(Dynamic_binding_size, sizeof(dynamic_binding_s));
CHECK_ASM_OFFSET(Dynamic_binding_var, offsetof(dynamic_binding_s, dyn));
CHECK_ASM_OFFSET(Dynamic_cache_entries, DYNAMIC_CACHE_SIZE);
CHECK_ASM_OFFSET(Cstack_stack_offset,
                 offsetof(struct c_stack_link, stack));
CHECK_ASM_OFFSET(Cstack_sp_offset, offsetof(struct c_stack_link, sp));
CHECK_ASM_OFFSET(Cstack_prev_offset, offsetof(struct c_stack_link, prev));
CHECK_ASM_OFFSET(Cstack_async_exn_handler_offset,
                 offsetof(struct c_stack_link, async_exn_handler));
CHECK_ASM_OFFSET(SIZEOF_C_STACK_LINK, sizeof(struct c_stack_link));

#ifdef TARGET_amd64
static_assert(offsetof(struct stack_info, local_top) == Cache_line_bsize,
              "local_top starts the second cache line of stack_info");
static_assert(offsetof(struct stack_info, magic) == Cache_line_bsize*2,
              "magic starts the third cache line of stack_info");
#endif

#ifdef DEBUG
#define fiber_debug_log(...) caml_gc_log(__VA_ARGS__)
#else
#define fiber_debug_log(...)
#endif

static_assert(sizeof(struct stack_info) == Stack_ctx_words * sizeof(value), "");

static _Atomic int64_t fiber_id_global = 0;
static CAMLthread_local int64_t fiber_id_local = 0;

#define NUM_STACK_SIZE_CLASSES 5

/* Ceiling on pushes to a local stack cache (per size class), doubling
   as the disabled-cache bias (see [caml_disable_stack_caches]). */
#define MAX_STACK_CACHE_LIMIT  4096

/* Parameters settable with OCAMLRUNPARAM */
uintnat caml_init_main_stack_wsz = 0;   /* Xmain_stack_size= */
uintnat caml_init_thread_stack_wsz = 0; /* Xthread_stack_size= */
uintnat caml_init_fiber_stack_wsz = 0;  /* Xfiber_stack_size= */

uintnat caml_nohugepage_stacks = 1;

uintnat caml_cache_stacks_per_class = /* Xcache_stacks_per_class */
#if defined(USE_MMAP_MAP_STACK) || defined(STACK_GUARD_PAGES)
  1
#else
  128
#endif
  ;

/* Soft upper bound on the number of guarded stacks in existence (see the
   design comment below); only meaningful with STACK_GUARD_PAGES. */
uintnat caml_max_guarded_stacks = 1024; /* Xmax_guarded_stacks */

/* Set nonzero to enable stack idling (see the design comment below).
   Off by default while the feature is rolled out: promoted
   continuations then keep their guarded stacks. */
uintnat caml_idle_stacks = 0; /* Xidle_stacks */

/* Ensure 16-byte alignment of [struct stack_handler*]. */
#define Stack_handler_alignment 16

#ifdef STACK_GUARD_PAGES
#define Stack_base_trailer_bsize \
  round_up_p2(sizeof(struct stack_handler), Stack_handler_alignment)

/* Maximum number of page colors for hugepage-aligned guarded stacks.
   127 is prime and therefore coprime to every power-of-2 line-color
   count (e.g. 32 on 4KiB page / 64B cache-line systems, 16 on 4KiB
   page / 128B cache-line systems) and decorrelates page and
   cache-line offsets across architectures.  To avoid waste, we cap
   the padding at 1/4 of a hugepage and 1/16 of the stack size so
   smaller stacks keep almost all of their usable depth. */
#define Stack_max_page_colors 127

static uintnat stack_max_color_pages(size_t stack_bsize)
{
  if (caml_plat_hugepagesize <= 4 * caml_plat_pagesize)
    return 0;
  uintnat max_pages = caml_plat_hugepagesize / (4 * caml_plat_pagesize);
  uintnat cap_by_size = stack_bsize / (16 * caml_plat_pagesize);
  if (max_pages > Stack_max_page_colors) max_pages = Stack_max_page_colors;
  if (max_pages > cap_by_size) max_pages = cap_by_size;
  return max_pages;
}
#endif

uintnat caml_get_init_stack_wsize (int context)
{
  uintnat init_stack_wsize = 0;

#ifdef STACK_GUARD_PAGES
  switch(context) {
  case STACK_SIZE_MAIN:   init_stack_wsize = caml_init_main_stack_wsz; break;
  case STACK_SIZE_THREAD: init_stack_wsize = caml_init_thread_stack_wsz; break;
  case STACK_SIZE_FIBER:  init_stack_wsize = caml_init_fiber_stack_wsz; break;
  default: caml_fatal_error("caml_get_init_stack_wsize: invalid context");
  }
#else
  switch(context) {
  case STACK_SIZE_MAIN:
  case STACK_SIZE_THREAD: init_stack_wsize = Wsize_bsize(Stack_init_bsize); break;
  case STACK_SIZE_FIBER:  init_stack_wsize = Wsize_bsize(Stack_threshold * 2); break;
  default: caml_fatal_error("caml_get_init_stack_wsize: invalid context");
  }
#endif

  uintnat stack_wsize = 0;
  if (init_stack_wsize < caml_max_stack_wsize)
    stack_wsize = init_stack_wsize;
  else
    stack_wsize = caml_max_stack_wsize;

  /* If we are requesting a large stack (more than a hugepage), then
     we'd like the total allocation size to be a multiple of the huge
     page size. However, the stack guard pages, headers, etc. have
     some overhead, so we want the requested stack size to be a bit
     less than a multiple of the hugepage size */
  if (caml_plat_hugepagesize > 0
      && stack_wsize > Wsize_bsize(caml_plat_hugepagesize)) {
    /* round down to multiple of hugepage size */
    stack_wsize &= ~(Wsize_bsize(caml_plat_hugepagesize) - 1);
#ifdef STACK_GUARD_PAGES
    /* 3 pages cover the guard page, the trailer, and up to half a page
       of line-color padding; reserve additional pages for page-color
       padding so mapping sizes remain uniform. */
    uintnat color_pages = stack_max_color_pages(Bsize_wsize(stack_wsize));
    stack_wsize -= (3 + color_pages) * Wsize_bsize(caml_plat_pagesize);
#else
    /* 3 pages is enough to cover the overhead */
    stack_wsize -= 3 * Wsize_bsize(caml_plat_pagesize);
#endif
  }

  return stack_wsize;
}

void caml_change_max_stack_size (uintnat new_max_wsize)
{
  struct stack_info *current_stack = Caml_state->current_stack;
  asize_t wsize = Stack_high(current_stack) - (value*)current_stack->sp
                 + Stack_threshold / sizeof (value);

  if (new_max_wsize < wsize) new_max_wsize = wsize;
  if (new_max_wsize != caml_max_stack_wsize){
    CAML_GC_MESSAGE(STACKS,
                    "Changing stack limit to %"
                    ARCH_INTNAT_PRINTF_FORMAT "uk bytes\n",
                    Bsize_wsize(new_max_wsize) / 1024);
  }
  caml_max_stack_wsize = new_max_wsize;
}

/* Round up to a power of 2 */
static uintnat round_up_p2(uintnat x, uintnat p2)
{
  CAMLassert (Is_power_of_2(p2));
  return (x + p2 - 1) & ~(p2 - 1);
}

/* Allocate a stack with at least the specified number of words.
   The [handler] field of the result is initialised (so Stack_high(...)) is
   well-defined), but other fields are uninitialised */
Caml_inline struct stack_info* alloc_for_stack (mlsize_t wosize, int64_t id)
{
  /* Ensure we have room to offset Stack_high. */
  wosize += Stack_padding_word;

#ifdef USE_MMAP_MAP_STACK
  size_t len = sizeof(struct stack_info) +
               sizeof(value) * wosize +
               8 + /* For 16-byte aligning handler */
               sizeof(struct stack_handler);
  struct stack_info* si;
  si = mmap(NULL, len, PROT_WRITE | PROT_READ,
             MAP_ANONYMOUS | MAP_PRIVATE | MAP_STACK, -1, 0);
  if (si == MAP_FAILED)
    return NULL;

  si->size = len;

  si->handler =
    (struct stack_handler*)
    round_up_p2((uintnat)si + sizeof(struct stack_info)
      + sizeof(value) * wosize, Stack_handler_alignment);

  return si;
#elif defined(STACK_GUARD_PAGES)
  /* (We use the following strategy only in native code, because bytecode
   * has its own way of dealing with stack checks.)
   *
   * We want to detect a stack overflow by triggering a segfault when a
   * given part of the memory is accessed; in order to do so, we protect
   * a page near the end of the stack to make it unreadable/unwritable.
   * A signal handler for segfault will be installed, that will check if
   * the invalid address is in the range we protect, and will raise a stack
   * overflow exception accordingly.
   */
  size_t page_size = caml_plat_pagesize;
  size_t stack_bsize = Bsize_wsize(wosize);
  uintnat base_trailer = Stack_base_trailer_bsize;

  /* Compute the mapping length without coloring so every mapping in a
     stack_cache size class has the exact same length (required by
     [stack_wake]).  We need one more page for the guard page;
     [struct stack_info] is allocated separately so embedded
     continuations remain at a stable address if the mapping is
     released during stack idling. */
  size_t min_len = stack_bsize + base_trailer + page_size;
  size_t len = caml_mem_round_up_mapping_size(min_len);
  size_t padding = len - min_len;

  /* Apply a "coloring" to the top of the stack to spread it across
     different sets in the L1D, L2, and L3 caches and the STLB. The
     color has two components 1) a cache-line offset within the top page
     and, for large mappings only 2) a page offset. For large mappings,
     we avoid faulting the pages above [stack->handler] so they do not
     contribute to RSS. Both offsets stay within [padding] so [len]
     never depends on the color. */
  static atomic_uintnat stack_color_seq = 0;
  uintnat color_id =
    atomic_fetch_add_explicit(&stack_color_seq, 1, memory_order_relaxed);

  uintnat page_color = 0;
  if (caml_plat_hugepagesize > 4 * caml_plat_pagesize
      && len >= (size_t)caml_plat_hugepagesize) {
    uintnat max_page_colors = stack_max_color_pages(len);
    size_t page_padding = padding > page_size / 2 ? padding - page_size / 2 : 0;
    uintnat avail_page_colors = page_padding / page_size + 1;
    if (max_page_colors > avail_page_colors)
      max_page_colors = avail_page_colors;
    if (max_page_colors > 1) {
      page_color = (color_id % max_page_colors) * page_size;
      padding -= page_color;
    }
  }

  size_t line_padding = padding < page_size / 2 ? padding : page_size / 2;
  uintnat max_line_colors = line_padding / Cache_line_bsize + 1;
  uintnat half_page_lines = (page_size / 2) / Cache_line_bsize;
  if (max_line_colors > half_page_lines) max_line_colors = half_page_lines;
  uintnat line_color =
    max_line_colors > 1
      ? (color_id % max_line_colors) * Cache_line_bsize
      : 0;

  uintnat trailer_size = base_trailer + line_color + page_color;

  void* alloc =
    caml_stat_alloc_noexc(sizeof(struct stack_info) + Cache_line_bsize - 1);
  if (alloc == NULL) {
    return NULL;
  }

  struct stack_info* stack =
    (struct stack_info*)round_up_p2((uintnat)alloc, Cache_line_bsize);
  CAMLassert((uintptr_t)stack % Cache_line_bsize == 0);

  stack->alloc = alloc;

  // Mapping layout (higher addresses are at the top):
  //
  // -------------------- <- [stack->base] + [stack->size]
  // padding for color (page_color + line_color)
  // --------------------
  // struct stack_handler
  // -------------------- <- [stack->handler], 16-aligned
  // pad word (amd64-no-fp)
  // -------------------- <- Stack_high
  // the stack itself
  // -------------------- <- Stack_base, page-aligned
  // guard page
  // -------------------- <- [stack->base], page-aligned

  /* These mappings should never use HugeTLB pages, due to the guard page */
  void* mapping = caml_mem_map(len, CAML_MAP_NO_HUGETLB, NULL);
  if (mapping == NULL) {
    caml_stat_free(stack->alloc);
    return NULL;
  }
#ifdef __linux__
  /* On Linux, (optionally) disable *any* hugepage usage for stacks.
     (Huge pages are not as beneficial for stacks, because you use the same few
     kb over and over again, but can have a significant RAM cost) */
  if (caml_nohugepage_stacks) madvise(mapping, len, MADV_NOHUGEPAGE);
#endif
  // mmap is always expected to return a page-aligned value.
  CAMLassert((uintnat)mapping % page_size == 0);

  stack->base = mapping;

  /* The compiler probes large frames at [Stack_guard_stride]-byte strides; a
     guard page at least that big can never be stepped over. */
  CAMLassert(page_size >= Stack_guard_stride);
  if (mprotect(Protected_stack_page(stack), page_size, PROT_NONE)) {
    caml_mem_unmap(mapping, len);
    caml_stat_free(stack->alloc);
    return NULL;
  }

#ifdef DEBUG /* Avoid unnecessary syscalls in release builds */
#ifdef __linux__
  /* On Linux, give names to the various mappings */
  caml_mem_name_map(Protected_stack_page(stack), page_size,
                    "guard page for stack (original fiber id %ld, tid %ld)",
                    id, (long)syscall(SYS_gettid));

  caml_mem_name_map(Stack_base(stack), len - page_size,
                    "stack (original fiber id %ld, tid %ld)",
                    id, (long)syscall(SYS_gettid));
#endif /* __linux__ */
#endif /* DEBUG */

  // Assert that the guard page does not impinge on the actual stack area.
  CAMLassert((char*) mapping + len - (trailer_size + Bsize_wsize(wosize))
    >= Protected_stack_page(stack) + page_size);

  stack->size = len;
  stack->handler = (struct stack_handler*)((char*)mapping + len - trailer_size);
  CAMLassert(((uintnat) stack->handler) % Stack_handler_alignment == 0);

  return stack;
#else
  size_t len = sizeof(struct stack_info)+
               sizeof(value) * wosize +
               8 + /* For 16-byte aligning handler */
               sizeof(struct stack_handler);
  struct stack_info* stack = caml_stat_alloc_noexc(len);
  if (stack == NULL) return NULL;
  stack->size = len;
  stack->handler =
    (struct stack_handler*)
    round_up_p2((uintnat)stack + sizeof(struct stack_info) +
      sizeof(value) * wosize, Stack_handler_alignment);
  return stack;
#endif /* USE_MMAP_MAP_STACK, STACK_GUARD_PAGES */
}

/* Returns the index into the [Caml_state->stack_cache] array if this size is
 * pooled. If unpooled, it is [-1].
 *
 * Stacks may be unpooled if either the stack size is not 2**N multiple of
 * [caml_fiber_wsz] or the stack is bigger than pooled sizes. */
Caml_inline int stack_cache_bucket (mlsize_t wosize) {
  mlsize_t size_bucket_wsz = caml_fiber_wsz;
  int bucket=0;

  while (bucket < NUM_STACK_SIZE_CLASSES) {
    if (wosize == size_bucket_wsz)
      return bucket;
    ++bucket;
    size_bucket_wsz += size_bucket_wsz;
  }
  return -1;
}

#ifdef STACK_GUARD_PAGES

/**** Guarded and idle stacks (STACK_GUARD_PAGES only) ****

   Without stack checks, every stack in use is "guarded": a fixed-size
   mapping with a guard page. These stacks never grow
   ([caml_try_realloc_stack] is a stub): by default the same ~8 MiB for
   main, thread and fiber stacks alike, so in practice every stack
   lives in the first stack-cache size class. A guarded stack consumes
   address space and two kernel mappings (the guard page splits the
   mapping in two), and mappings are scarce (vm.max_map_count defaults
   to 65530).

   To allow large numbers of fibers, and therefore large numbers of
   stacks, we have "idle" stacks. A stack which can't currently run is
   "idled" - copied into a malloc'ed block - so that the guarded stack
   can be used for some other fiber.

   - Running stacks (the current stack of some thread and its ancestors)
     and newly suspended stacks are guarded.
   - At minor GC, suspended stacks in [dirty_suspended_stacks] are
     "idled": their data is copied into malloced buffers and their
     guarded stacks are recycled. Pointers into the interior of the
     stack are left unrelocated, because nothing follows them while
     the continuation is suspended.
   - When such a continuation is resumed, [caml_continuation_use_noexc]
     "wakes" each stack: copies it onto a fresh guarded stack and
     relocates those pointers (the exception-handler and frame-pointer
     chains) by the distance the data has moved.
   - When reperforming an effect, it's possible for a minor collection
     to idle the continuation mid-perform; caml_reperform has to
     detect this and wake the stacks if necessary.

   When allocating a guarded stack, if the total number of guarded
   stacks reaches [caml_max_guarded_stacks] (Xmax_guarded_stacks), a
   minor collection is requested. The allocation still
   succeeds. These minor-GC requests back off geometrically (see
   [minor_gc_request_hysteresis]) so that a large population of live
   stacks does not force a collection per allocation.

   Guarded stacks are cached on three levels: domain/global/extra.

   - Newly-freed ones go to the owning domain's cache
     [Caml_state->stack_caches]: one lock-free list per size class,
     pushed by any domain, popped by the owner.
   - At the start of each minor collection every domain flushes its
     own cache to the global cache.
   - If the global cache reaches [caml_max_guarded_stacks]
     (Xmax_guarded_stacks), additional cached stacks go to an "extra"
     cache whose use requests a minor collection.

   At the end of each major cycle, stacks in the extra cache are
   returned to the OS, as are stacks in the global cache if they
   haven't been used for a whole major cycle. During compaction all
   stacks in the global and extra cache are returned to the OS. The
   global and extra caches are shared by all domains, so they are
   multiple-consumer, protected by [stack_cache_global_lock].

   This whole mechanism is off unless Xidle_stacks=1 is given; without
   it every stack stays guarded for life.

   This relies on these invariants:

   - [c_stack_link] and [async_exn_handler] never point into a stack
     when it is idled (effects cannot cross the C boundary).
   - Nothing runs on an idle stack.
   */

/* This code runs on amd64 and arm64: configure forces stack checks on
   everywhere else. A port needs, in the architecture's assembly:
   - a reload of [Cont_last_fiber] after the call to
     [caml_continuation_use_noexc] in DO_RESUME_SWITCH (waking moves
     the stacks, invalidating an earlier load);
   - the idled-chain check in caml_reperform (its raw last-fiber
     argument goes stale when a minor collection idles the continuation
     mid-perform: see [caml_cont_wake_stacks]);
   - a saved frame pointer at [Stack_sp] of a suspended stack, where
     the frame-pointer chain walk in [stack_wake] starts (both ports'
     SWITCH_OCAML_STACKS put one there);
   - agreement of UPDATE_BASE_POINTER's handler-relative offset of the
     oldest saved frame pointer with [continuation_wake_stacks] (both
     ports use handler - 48). */
#if !defined(TARGET_amd64) && !defined(TARGET_arm64)
#error "Guarded-stack idling is not ported to this architecture."
#endif

/* The global and extra caches; both protected by [stack_cache_global_lock].
   [len] fields are only accessed under the lock. */
static struct stack_cache stack_cache_global[NUM_STACK_SIZE_CLASSES];
static struct stack_cache stack_cache_extra[NUM_STACK_SIZE_CLASSES];
static caml_plat_mutex stack_cache_global_lock = CAML_PLAT_MUTEX_INITIALIZER;

/* Pop a stack of size class [bucket] from cache [c], or return NULL.
   Must be called with [stack_cache_global_lock] held. */
static struct cached_stack* cache_pop_with_lock(struct stack_cache* c)
{
  struct cached_stack* stk = atomic_load_relaxed(&c->head);
  if (stk == NULL) return NULL;
  atomic_store_relaxed(&c->head, stk->stack.cache_next);
  atomic_store_relaxed(&c->len, atomic_load_relaxed(&c->len) - 1);
  return stk;
}

/* Push [stk] onto cache [c].
   Must be called with [stack_cache_global_lock] held. */
static void cache_push_with_lock(struct stack_cache* c,
                                 struct cached_stack* stk)
{
  stk->stack.cache_next = atomic_load_relaxed(&c->head);
  atomic_store_relaxed(&c->head, stk);
  atomic_store_relaxed(&c->len, atomic_load_relaxed(&c->len) + 1);
}

#endif /* STACK_GUARD_PAGES */

/* Move between the runnable and cached views of a stack, at the cache
   boundaries ([stack_release_memory], the cache pops, and freeing from
   a cache). */
Caml_inline struct cached_stack* cached_of_stack(struct stack_info* stack)
{
  return (struct cached_stack*)stack;
}

Caml_inline struct stack_info* stack_of_cached(struct cached_stack* cached)
{
  return &cached->stack;
}

/* Count and peak of live stacks. Used to drive GC, so not a
 * per-domain stat. */
static atomic_uintnat stack_count = 0;
static atomic_uintnat stack_count_peak = 0;

/* Lock-free singly-linked list of stacks whose memory/header reclamation is
   deferred until [caml_sweep_stacks_from_stw]. */
static _Atomic(struct stack_info*) pending_free_stacks = NULL;

static void pending_free_push(struct stack_info* stack)
{
  struct stack_info* head = atomic_load_relaxed(&pending_free_stacks);
  do {
    stack->pending_free_next = head;
  } while (!atomic_compare_exchange_weak_explicit(
              &pending_free_stacks, &head, stack,
              memory_order_release, memory_order_relaxed));
}

/* Per-domain stack stats (see fiber.h). */
static_assert(sizeof(struct caml_stack_stats) % 64 == 0, "");
struct caml_stack_stats caml_domain_stack_stats[Max_domains_max];

/* Totals of the per-domain slots, in a local (so plainly-read)
   struct; racily stale, which is fine for reporting. */
static struct caml_stack_stats stack_stats_sum(void)
{
  struct caml_stack_stats t = { 0, };
  for (int i = 0; i < caml_params->max_domains; i++) {
    struct caml_stack_stats* s = &caml_domain_stack_stats[i];
    /* [t] is local, so these relaxed accesses are just arithmetic. */
#define Add(field) \
    atomic_store_relaxed(&t.field, atomic_load_relaxed(&t.field) \
                                   + atomic_load_relaxed(&s->field))
    Add(created);
    Add(freed);
    Add(arenas_created);
    Add(arenas_created_bytes);
    Add(arenas_freed);
    Add(arenas_freed_bytes);
    Add(arenas_released_bytes);
    Add(idled);
    Add(idled_bytes);
    Add(woken);
    Add(woken_bytes);
    Add(demoted);
    Add(hits_local);
    Add(hits_global);
    Add(hits_extra);
#undef Add
  }
  return t;
}

#ifdef STACK_GUARD_PAGES
/* The baseline from which [minor_gc_request_hysteresis] measures
   regrowth of the guarded-stack population: the population at the last
   request or minor collection, whichever was later. */
static atomic_uintnat stack_gc_request_baseline = 0;

/* As [caml_minor_gc_request], with geometric hysteresis: only request once
   the population has grown 50% beyond the last request (collections
   evidently were not reclaiming stacks, so most must be live). A
   shrinking population re-arms the threshold. Racing domains just skip
   or duplicate a request, so relaxed loads suffice. */
static void minor_gc_request_hysteresis(void)
{
  if (!caml_idle_stacks) return; /* a collection would not idle stacks */
  uintnat count = atomic_load_relaxed(&stack_count);
  uintnat prev = atomic_load_relaxed(&stack_gc_request_baseline);
  for (;;) {
    if (count < prev) {
      /* Shrunk: follow it down without requesting. */
      if (atomic_compare_exchange_weak(&stack_gc_request_baseline,
                                       &prev, count))
        return;
    } else if (count - prev >= prev / 2) {
      if (atomic_compare_exchange_weak(&stack_gc_request_baseline,
                                       &prev, count)) {
        caml_minor_gc_request();
        return;
      }
    } else {
      return;
    }
  }
}
#endif /* STACK_GUARD_PAGES */

/* Allocate a stack that the local cache could not supply: from the global
   caches when possible, otherwise a fresh one. Returns NULL on allocation
   failure. The result's [cache_bucket] is set. */
static struct stack_info*
stack_alloc_uncached(mlsize_t wosize, int cache_bucket, int64_t id)
{
  struct stack_info* stack;
#ifdef STACK_GUARD_PAGES
  if (cache_bucket != -1) {
    struct cached_stack* cached;
    caml_plat_lock_blocking(&stack_cache_global_lock);
    cached = cache_pop_with_lock(&stack_cache_global[cache_bucket]);
    if (cached != NULL) {
      caml_atomic_counter_incr(Stack_stat(hits_global));
    } else {
      cached = cache_pop_with_lock(&stack_cache_extra[cache_bucket]);
      if (cached != NULL) {
        /* Dipping into the reserve. */
        caml_atomic_counter_incr(Stack_stat(hits_extra));
        minor_gc_request_hysteresis();
      }
    }
    caml_plat_unlock(&stack_cache_global_lock);
    if (cached != NULL) return stack_of_cached(cached);
  }
  if (atomic_load_relaxed(&stack_count) >= caml_max_guarded_stacks) {
    /* The bound is soft: GC at the next safe point, but do allocate. */
    minor_gc_request_hysteresis();
  }
#endif
  stack = alloc_for_stack(wosize, id);
  if (stack == NULL) return NULL;
  caml_atomic_counter_incr(Stack_stat(created));
  uintnat count = caml_atomic_counter_incr(&stack_count);
  uintnat peak = atomic_load_relaxed(&stack_count_peak);
  while (count > peak &&
         !atomic_compare_exchange_weak(&stack_count_peak, &peak, count)) {
  }
  CAML_EV_COUNTER(EV_C_STACK_CREATED, stack->size);
  stack->cache_bucket = cache_bucket;
  stack->cont_header = Embedded_cont_hd;
  stack->cont_last_fiber = Val_ptr(NULL);
  stack->cont_gc_regs = NULL;
  atomic_store_relaxed(&stack->scan_lock, 0);
  atomic_store_relaxed(&stack->mark_cycle, 0);
  atomic_store_relaxed(&stack->compact_cycle, 0);
  atomic_store_relaxed(&stack->dirty_minor_cycle, 0);
  atomic_store_relaxed(&stack->minor_scan_cycle, 0);
  stack->dirty_next = NULL;
  stack->pending_free_next = NULL;
  return stack;
}

static struct stack_info*
alloc_size_class_stack_noexc(mlsize_t wosize, int cache_bucket, value hval,
                             value hexn, value heff, value htick,
                             bool preemptible, int64_t id)
{
  struct stack_info* stack;
  struct stack_cache* caches = Caml_state->stack_caches;

  static_assert(sizeof(struct stack_info) % sizeof(value) == 0, "");
  static_assert(sizeof(struct stack_handler) % sizeof(value) == 0, "");

  CAMLassert(caches != NULL);

  if (cache_bucket != -1) {
    struct stack_cache* cache = &caches[cache_bucket];
    bool alloc = false;
    do {
      /* Acquire pairs with the CAS used to push to [head] (see
         [stack_release_memory]). Other domains may push to this cache, but
         only the owner pops. */
      struct cached_stack* cached = atomic_load_acquire(&cache->head);
      if (cached) {
        struct cached_stack* top = cached->stack.cache_next;
        alloc = atomic_compare_exchange_weak(&cache->head, &cached, top);
        if(alloc) {
          stack = stack_of_cached(cached);
          cache->len -= 1;
#ifdef STACK_GUARD_PAGES
          caml_atomic_counter_incr(Stack_stat(hits_local));
#endif
        }
      } else {
        stack = stack_alloc_uncached(wosize, cache_bucket, id);
        if(stack == NULL) {
          return NULL;
        }
        alloc = true;
      }
    } while(!alloc);

    CAMLassert(stack->cache_bucket == stack_cache_bucket(wosize));
  } else {
    /* couldn't get a cached stack, so have to create one */
    stack = stack_alloc_uncached(wosize, cache_bucket, id);
    if (stack == NULL) {
      return NULL;
    }
  }

  struct stack_handler* hand = stack->handler;
  hand->handle_value = hval;
  hand->handle_exn = hexn;
  hand->handle_effect = heff;
  hand->handle_tick = htick;
  hand->parent = NULL;
  stack->sp = Stack_high(stack);
  stack->exception_ptr = NULL;
  stack->idled_from_high = NULL;
  stack->id = id;
  stack->domain_idx = Caml_state->id;
  stack->local_arenas = NULL;
  stack->local_sp = 0;
  stack->local_top = NULL;
  stack->local_limit = 0;
  stack->dynamic = Val_null;
  stack->is_task = false;
  /* Preemptible fibers own TLS state; see fiber.h. */
  stack->tls_state = preemptible ? Atom(0) : Val_null;
  stack->exposed = NULL;
  stack->uses = NULL;
  stack->cont_header = Embedded_cont_hd;
  stack->cont_last_fiber = Val_ptr(NULL);
  stack->cont_gc_regs = NULL;
  /* Match [caml_allocation_status]: stacks allocated or reused while major
     marking has started are born marked in the current cycle, so weak arrays,
     ephemerons, and finalisers cannot treat a live embedded continuation as
     unmarked when the cycle enters [Phase_sweep_ephe]. */
  atomic_store_relaxed(
    &stack->mark_cycle,
    caml_marking_started()
      ? Cont_mark_done(caml_major_cycles_completed + 1)
      : 0);
#ifdef DEBUG
  stack->magic = 42;
#endif
  /* Due to stack alignment performed above, the actual stack size may be
   * larger than requested. */
  CAMLassert(Stack_high(stack) - Stack_base(stack) >= wosize);
  return stack;

}

static int64_t new_fiber_id(void)
{
  enum { Fiber_id_chunk = 1024 };
  if (fiber_id_local % Fiber_id_chunk == 0)
    fiber_id_local = atomic_fetch_add(&fiber_id_global, Fiber_id_chunk);
  return fiber_id_local++;
}

#ifdef NATIVE_CODE

value caml_alloc_stack (value hval, value hexn, value heff) {
  const int64_t id = new_fiber_id();
  struct stack_info *stack =
      alloc_size_class_stack_noexc(caml_fiber_wsz, 0 /* first bucket */, hval,
                                   hexn, heff, /*htick=*/Val_null, false, id);

  if (!stack)
#if defined(USE_MMAP_MAP_STACK) || defined(STACK_GUARD_PAGES)
    caml_raise_out_of_fibers();
#else
    caml_raise_out_of_memory();
#endif

  fiber_debug_log ("Allocate stack=%p of %" ARCH_INTNAT_PRINTF_FORMAT
                     "u words", stack, caml_fiber_wsz);

  return Val_ptr(stack);
}

value caml_alloc_stack_preemptible(value hval, value hexn, value heff,
                                        value htick) {
  const int64_t id = new_fiber_id();
  struct stack_info* stack =
    alloc_size_class_stack_noexc(caml_fiber_wsz, 0 /* first bucket */,
                                 hval, hexn, heff, htick, true, id);

  if (!stack)
#if defined(USE_MMAP_MAP_STACK) || defined(STACK_GUARD_PAGES)
    caml_raise_out_of_fibers();
#else
    caml_raise_out_of_memory();
#endif

  fiber_debug_log ("Allocate stack=%p of %" ARCH_INTNAT_PRINTF_FORMAT
                     "u words", stack, caml_fiber_wsz);

  return Val_ptr(stack);
}

void caml_get_stack_sp_pc (struct stack_info* stack,
                           char** sp /* out */, uintnat* pc /* out */)
{
  char* p = (char*)stack->sp;
  p = First_frame(p);
  *pc = Saved_return_address(p); /* ret addr */
  *sp = p;                       /* pointer to first frame */
}


/* Returns the arena number of a block,
   or -1 if it is not in any local arena */
static int get_local_ix(caml_local_arenas* loc, value v)
{
  int i;
  CAMLassert(Is_block(v));
  /* Search local arenas, starting from the largest (last) */
  for (i = 0; i < loc->count; i++) {
    struct caml_local_arena arena = loc->arenas[i];
    if (arena.base <= (char*)v && (char*)v < arena.base + arena.length)
      return i;
  }
  return -1;
}


/* If it visits an unmarked local block which is not exposed,
      returns the index of the containing arena
   Otherwise returns -1.
   Temporarily marks local blocks with colors.GARBAGE
    (which is not otherwise the color of reachable blocks) */
static int visit(scanning_action f, void* fdata,
                 struct caml_local_arenas* locals, intnat exposed_sp,
                 struct global_heap_state colors,
                 value* p)
{
  value v = *p, vblock = v;
  header_t hd;
  int ix;
  if (!Is_block(v))
    return -1;

  if (Is_young(v)) {
    f(fdata, v, p);
    return -1;
  }

  /* major or local or external */

  hd = Hd_val(vblock);
  if (Tag_hd(hd) == Infix_tag) {
    vblock -= Infix_offset_val(v);
    hd = Hd_val(vblock);
  }

  if (Color_hd(hd) == colors.GARBAGE) {
    /* Local, marked */
    return -1;
  } else if (Color_hd(hd) == NOT_MARKABLE) {
    if (hd == Embedded_cont_hd) {
      f(fdata, v, p);
      return -1;
    }
    /* Local (unmarked) or external */

    if (locals == NULL)
      /* external */
      return -1;

    ix = get_local_ix(locals, vblock);

    if (ix != -1) {
      struct caml_local_arena arena = locals->arenas[ix];
      if ((char*)Hp_val(vblock) - (arena.base + arena.length) >= exposed_sp)
        /* Exposed blocks are live anyway, and must not be marked */
        return -1;

      /* Mark this unmarked local */
      *Hp_val(vblock) = With_status_hd(hd, colors.GARBAGE);
    }

    return ix;
  } else {
    /* Major heap */
    f(fdata, v, p);
    return -1;
  }
}

#ifdef DEBUG
/* Fill the free space of [arena] below [sp] (a non-positive byte
   offset from the top of the arena) with Debug_free_local.  Fill at
   most MAX_LOCAL_DEBUG_FILL_WORDS words, so that scanning a large,
   mostly-empty arena stays cheap. */
#define MAX_LOCAL_DEBUG_FILL_WORDS ((intnat)1 << 17)
static void fill_arena_free_space(struct caml_local_arena arena, intnat sp)
{
  header_t* end = (header_t*)(arena.base + arena.length + sp);
  header_t* start = (header_t*)arena.base;
  if (end - start > MAX_LOCAL_DEBUG_FILL_WORDS)
    start = end - MAX_LOCAL_DEBUG_FILL_WORDS;
  for (header_t *hp = start; hp < end; hp++)
    *hp = Debug_free_local;
}
#endif

/* The [local_sp] of the youngest exposed block of [stack] */
Caml_inline intnat stack_exposed_sp(struct stack_info* stack)
{
  return stack->exposed == NULL ? 0 : stack->exposed->sp;
}

/* Scan all blocks exposed by [e]. Other domains may be using the blocks, and
   in a minor GC another domain may be scanning them too. */
CAMLno_tsan /* May race with mutations, like [volatile_load_uninstrumented] */
static void scan_exposed_blocks(scanning_action f, void* fdata,
                                struct stack_exposure* e)
{
  int arena_ix = e->arena_count - 1;
  struct caml_local_arena arena = e->arenas[arena_ix];
  intnat sp = e->sp;

  while (sp < 0) {
    header_t* hp = (header_t*)(arena.base + arena.length + sp), hd = *hp;

    if (hd == Local_uninit_hd) {
      CAMLassert(arena_ix > 0);
      arena = e->arenas[--arena_ix];
      continue;
    }
    CAMLassert(Color_hd(hd) == NOT_MARKABLE);
    if (Scannable_hd(hd)) {
      mlsize_t i = 0, scannable_wosize = Scannable_wosize_hd(hd);
      if (Tag_hd(hd) == Closure_tag)
        i = Start_env_closinfo(Closinfo_val(Val_hp(hp)));
      for (; i < scannable_wosize; i++) {
        volatile value* p = Op_val(Val_hp(hp)) + i;
        value v = *p;
        if (!Is_block(v)) continue;
        if (!Is_young(v)) {
          value vblock = v;
          if (Tag_val(vblock) == Infix_tag) vblock -= Infix_offset_val(vblock);
          /* Continuations are NOT_MARKABLE, but must be scanned */
          if (Has_status_val(vblock, NOT_MARKABLE) && !Is_embedded_cont(vblock))
            continue;
        }
        f(fdata, v, p);
      }
    }
    sp += Bhsize_hd(hd);
  }
}

static void scan_local_allocations(scanning_action f, void* fdata,
                                   caml_local_arenas* loc, uintnat local_sp,
                                   struct stack_exposure* exposed)
{
  const intnat exposed_sp = exposed == NULL ? 0 : exposed->sp;
  int arena_ix;
  intnat sp;
  struct caml_local_arena arena;
  /* does not change during scanning */
  struct global_heap_state colors = caml_global_heap_state;

  if (loc == NULL) return;
  CAMLassert(loc->count > 0);
  sp = local_sp;
  arena_ix = loc->count - 1;
  arena = loc->arenas[arena_ix];
#ifdef DEBUG
  fill_arena_free_space(arena, sp);
#endif

  while (sp < exposed_sp) {
    header_t* hp = (header_t*)(arena.base + arena.length + sp), hd = *hp;
    intnat i;

    if (hd == Local_uninit_hd) {
      CAMLassert(arena_ix > 0);
      arena = loc->arenas[--arena_ix];
#ifdef DEBUG
      fill_arena_free_space(arena, sp);
#endif
      continue;
    }
    CAMLassert(Color_hd(hd) == NOT_MARKABLE ||
               Color_hd(hd) == colors.GARBAGE);
    if (Color_hd(hd) == NOT_MARKABLE) {
      /* Local allocation, not marked */
#ifdef DEBUG
      /* Unscannable blocks may still be referenced by unmanaged pointers.
         Scannable blocks can be overwritten in full, even if mixed. */
      if (Scannable_hd(hd)) {
        for (i = 0; i < Wosize_hd(hd); i++)
          Field(Val_hp(hp), i) = Debug_free_local;
      }
#endif
      /* If this block is later exposed then we would scan it, but by then
         its pointers may be stale. */
      if (Scannable_hd(hd))
        *hp = (hd & ~(header_t)0xff) | Abstract_tag;
      sp += Bhsize_hd(hd);
      continue;
    }
    /* reset mark */
    hd = With_status_hd(hd, NOT_MARKABLE);
    *hp = hd;
    CAMLassert(Tag_hd(hd) != Infix_tag);  /* start of object, no infix */
    CAMLassert(Tag_hd(hd) != Cont_tag);   /* no local continuations */
    if (!Scannable_hd(hd)) {
      sp += Bhsize_hd(hd);
      continue;
    }
    i = 0;
    if (Tag_hd(hd) == Closure_tag)
      i = Start_env_closinfo(Closinfo_val(Val_hp(hp)));

    mlsize_t scannable_wosize = Scannable_wosize_hd(hd);

    for (; i < scannable_wosize; i++) {
      value *p = Op_val(Val_hp(hp)) + i;
      int marked_ix = visit(f, fdata, loc, exposed_sp, colors, p);
      if (marked_ix != -1) {
        struct caml_local_arena a = loc->arenas[marked_ix];
        intnat newsp = (char*)*p - (a.base + a.length);
        if (sp <= newsp) {
          /* forwards pointer, common case */
          CAMLassert(marked_ix <= arena_ix);
        } else {
          /* If backwards pointers are ever supported (e.g. local recursive
             values), then this should reset sp and iterate to a fixpoint */
          CAMLassert(marked_ix >= arena_ix);
          caml_fatal_error("backwards local pointer");
        }
      }
    }
    sp += Bhsize_hd(hd);
  }

  if (exposed != NULL) scan_exposed_blocks(f, fdata, exposed);
}


Caml_inline void scan_stack_frames(
  scanning_action f, scanning_action_flags fflags, void* fdata,
  struct stack_info* stack, value* gc_regs,
  struct caml_local_arenas* locals)
{
  const intnat exposed_sp = stack_exposed_sp(stack);
  char * sp;
  uintnat retaddr;
  value * regs;
  frame_descr * d;
  value *root;
  caml_frame_descrs *fds = caml_get_frame_descrs();
  /* does not change during marking */
  struct global_heap_state colors = caml_global_heap_state;

  sp = (char*)stack->sp;
  regs = gc_regs;

next_chunk:
  if (sp == (char*)Stack_high(stack)) return;
  sp = First_frame(sp);
  retaddr = Saved_return_address(sp);

  while(1) {
    d = caml_find_frame_descr(fds, retaddr);
    CAMLassert(d);
    if (!frame_return_to_C(d)) {
      /* Scan the roots in this frame */
      if (frame_is_short(d)) {
        /* Short descriptor: live registers come from the hot-register
         * bitmap, live stack slots from the frame's slot bitmap. */
        struct frame_descr_decoded dec;
        caml_decode_frame_descr(d, &dec);
        if (dec.has_allocs) {
          unsigned char bitmap = dec.short_reg_bitmap;
          for (int i = 0; bitmap; i++, bitmap >>= 1) {
            if (bitmap & 1) {
              root = regs + caml_frame_hot_regs[i];
              visit (f, fdata, locals, exposed_sp, colors, root);
            }
          }
        }
        /* Live stack slots: a bitmap of the frame. */
        for (uint32_t byte = 0; byte < dec.short_live_bytes; byte++) {
          unsigned char bits = dec.short_live[byte];
          for (int i = 0; bits != 0; i++, bits >>= 1) {
            if (bits & 1) {
              root = (value *)(sp + ((uintnat)byte * 8 + i) * sizeof(value));
              visit (f, fdata, locals, exposed_sp, colors, root);
            }
          }
        }
      } else if (frame_is_long(d)) {
        const unsigned char *p = d + Frame_long_live_ofs;
        uint32_t n = caml_read_unaligned_uint32(d + Frame_long_num_live_ofs);
        for (; n > 0; n--, p += sizeof(uint32_t)) {
          uint32_t ofs = caml_read_unaligned_uint32(p);
          if (ofs & 1) {
            root = regs + (ofs >> 1);
          } else {
            root = (value *)(sp + ofs);
          }
          visit (f, fdata, locals, exposed_sp, colors, root);
        }
      } else {
        const unsigned char *p = d + Frame_live_ofs;
        uint16_t n = caml_read_unaligned_uint16(d + Frame_num_live_ofs);
        for (; n > 0; n--, p += sizeof(uint16_t)) {
          uint16_t ofs = caml_read_unaligned_uint16(p);
          if (ofs & 1) {
            root = regs + (ofs >> 1);
          } else {
            root = (value *)(sp + ofs);
          }
          visit (f, fdata, locals, exposed_sp, colors, root);
        }
      }
      /* Move to next frame */
      sp += frame_size(d);
      retaddr = Saved_return_address(sp);
      /* XXX KC: disabled already scanned optimization. */
    } else {
      /* This marks the top of an ML stack chunk. Move sp to the previous
       * stack chunk.  */
      regs = Saved_gc_regs(sp); /* update gc_regs */
      sp += Stack_header_size;  /* skip trap frame, gc_regs, DWARF pointer */
      goto next_chunk;
    }
  }
}

void caml_scan_stack(
  scanning_action f, scanning_action_flags fflags, void* fdata,
  struct stack_info* stack, value* gc_regs)
{
  while (stack != NULL) {
    caml_local_arenas* locals = caml_refresh_locals(stack);

    scan_stack_frames(f, fflags, fdata, stack, gc_regs, locals);

    /* Scan dynamic bindings */
    f(fdata, stack->dynamic, &stack->dynamic);

    f(fdata, Stack_handle_value(stack), &Stack_handle_value(stack));
    f(fdata, Stack_handle_exception(stack), &Stack_handle_exception(stack));
    f(fdata, Stack_handle_effect(stack), &Stack_handle_effect(stack));
    f(fdata, Stack_handle_tick(stack), &Stack_handle_tick(stack));
    f(fdata, stack->tls_state, &stack->tls_state);

    scan_local_allocations(f, fdata, locals, stack->local_sp, stack->exposed);
    if (fflags & SCANNING_TRIM_LOCAL_ARENAS)
      caml_trim_local_arenas(stack);

    stack = Stack_parent(stack);
  }
}

void caml_ensure_gc_regs(void)
{
  CAMLnoalloc;
  if (Caml_state->gc_regs_buckets == NULL) {
    /* Ensure there is at least one gc_regs bucket available before
       running any OCaml code. See fiber.h for documentation. */
    value* bucket = caml_stat_alloc(sizeof(value) * Wosize_gc_regs);
    bucket[0] = 0; /* no next bucket */
    Caml_state->gc_regs_buckets = bucket;
  }
}

void caml_maybe_expand_stack (void)
{
  struct stack_info* stk = Caml_state->current_stack;
  uintnat stack_available =
    (value*)stk->sp - Stack_base(stk);
  uintnat stack_needed =
    Stack_threshold / sizeof(value)
    /* for words pushed by caml_start_program */
    + 8 + Stack_padding_word;

  if (stack_available < stack_needed) {
    if (!caml_try_realloc_stack (stack_needed)) {
      caml_raise_stack_overflow();
    }
  }

  caml_ensure_gc_regs();
}

#else /* End NATIVE_CODE, begin BYTE_CODE */

value caml_global_data = Val_unit;

CAMLprim value caml_alloc_stack(value hval, value hexn, value heff)
{
  value* sp;
  const int64_t id = new_fiber_id();
  struct stack_info *stack =
      alloc_size_class_stack_noexc(caml_fiber_wsz, 0 /* first bucket */, hval,
                                   hexn, heff, /*htick=*/Val_null, false, id);

  if (!stack)
#if defined(USE_MMAP_MAP_STACK) || defined(STACK_GUARD_PAGES)
    caml_raise_out_of_fibers();
#else
    caml_raise_out_of_memory();
#endif

  sp = Stack_high(stack);
  sp -= 1;
  sp[0] = Val_long(1);

  stack->sp = sp;

  return Val_ptr(stack);
}

CAMLprim value caml_alloc_stack_preemptible(value hval, value hexn,
                                            value heff, value htick)
{
  value* sp;
  const int64_t id = new_fiber_id();
  struct stack_info* stack =
    alloc_size_class_stack_noexc(caml_fiber_wsz, 0 /* first bucket */,
                                 hval, hexn, heff, htick, true, id);

  if (!stack)
#if defined(USE_MMAP_MAP_STACK) || defined(STACK_GUARD_PAGES)
    caml_raise_out_of_fibers();
#else
    caml_raise_out_of_memory();
#endif

  sp = Stack_high(stack);
  sp -= 1;
  sp[0] = Val_long(1);

  stack->sp = sp;

  return Val_ptr(stack);
}

CAMLprim value caml_ensure_stack_capacity(value required_space)
{
  asize_t req = Long_val(required_space);
  if (Caml_state->current_stack->sp - req <
      Stack_base(Caml_state->current_stack))
    if (!caml_try_realloc_stack(req))
      caml_raise_stack_overflow();
  return Val_unit;
}

/*
  Root scanning.

  Used by the GC to find roots on the stacks of running or runnable fibers.
*/

/* Code pointers are stored on the bytecode stack as naked pointers.
   We must avoid passing them to the scanning action,
   unless we know that it is a no-op outside young values
   (so it will safely ignore code pointers). */
 Caml_inline int is_scannable(scanning_action_flags flags, value v) {
  return
      (flags & SCANNING_ONLY_YOUNG_VALUES)
      || (Is_block(v) && caml_find_code_fragment_by_pc((char *) v) == NULL);
}

void caml_scan_stack(
  scanning_action f, scanning_action_flags fflags, void* fdata,
  struct stack_info* stack, value* v_gc_regs)
{
  value *low, *high;

  while (stack != NULL) {
    CAMLassert(stack->magic == 42);

    high = Stack_high(stack);
    low = stack->sp;
    for (value *sp = low; sp < high; sp++) {
      value v = *sp;
      if (is_scannable(fflags, v)) {
        f(fdata, v, sp);
      }
    }

    /* Scan dynamic bindings */
    if (is_scannable(fflags, stack->dynamic))
      f(fdata, stack->dynamic, &stack->dynamic);

    if (is_scannable(fflags, Stack_handle_value(stack)))
      f(fdata, Stack_handle_value(stack), &Stack_handle_value(stack));
    if (is_scannable(fflags, Stack_handle_exception(stack)))
      f(fdata, Stack_handle_exception(stack), &Stack_handle_exception(stack));
    if (is_scannable(fflags, Stack_handle_effect(stack)))
      f(fdata, Stack_handle_effect(stack), &Stack_handle_effect(stack));
    if (is_scannable(fflags, Stack_handle_tick(stack)))
      f(fdata, Stack_handle_tick(stack), &Stack_handle_tick(stack));
    if (is_scannable(fflags, stack->tls_state))
      f(fdata, stack->tls_state, &stack->tls_state);

    stack = Stack_parent(stack);
  }
}

#endif /* end BYTE_CODE */

CAMLexport void caml_do_local_roots (
  scanning_action f, scanning_action_flags fflags, void* fdata,
  struct caml__roots_block *local_roots,
  struct stack_info *current_stack,
  value * v_gc_regs,
  dynamic_cache_t dynamic_bindings,
  value * tls_state,
  struct c_stack_link* c_stack)
{
#ifdef NATIVE_CODE
  caml_local_arenas* locals = caml_refresh_locals(current_stack);
  intnat exposed_sp = stack_exposed_sp(current_stack);
#endif

  caml_dynamic_cache_scan_roots(dynamic_bindings, f, fflags, fdata);
  if (tls_state != NULL) f(fdata, *tls_state, tls_state);

  for (struct caml__roots_block *lr = local_roots; lr != NULL; lr = lr->next) {
#ifdef NATIVE_CODE
    /* c_stack marks the boundary between C stack segments. Distinct C stack
       segments may have distinct ML fiber stacks, so when we change stack
       segment we need to find the appropriate local arenas. */
    while (c_stack != NULL && (uintnat)c_stack < (uintnat)lr) {
      c_stack = c_stack->prev;
      if (c_stack != NULL) {
        locals = caml_refresh_locals(c_stack->stack);
        exposed_sp = stack_exposed_sp(c_stack->stack);
      }
    }
#endif
    for (int i = 0; i < lr->ntables; i++){
      for (int j = 0; j < lr->nitems; j++){
        value *sp = &(lr->tables[i][j]);
        if (*sp != 0) {
#ifdef NATIVE_CODE
          visit (f, fdata, locals, exposed_sp, caml_global_heap_state, sp);
#else
          f (fdata, *sp, sp);
#endif
        }
      }
    }
  }
  caml_scan_stack(f, fflags, fdata, current_stack, v_gc_regs);
  if (f == &caml_darken) {
    /* Every active stack on this domain or systhread was just scanned during
       root marking. Stamp [mark_cycle] so that if any active fiber suspends
       later in this major cycle, its embedded continuation is already marked
       for weak arrays, ephemerons, finalisers, and subsequent [caml_darken]. */
    uintnat done = Cont_mark_done(caml_major_cycles_completed + 1);
    for (struct stack_info *s = current_stack; s != NULL; s = Stack_parent(s)) {
      atomic_store_release(&s->mark_cycle, done);
    }
  }
#ifndef NATIVE_CODE
  CAMLassert(current_stack->local_arenas == NULL);
#endif
}


/*
  Stack management.

  Used by the interpreter to allocate stack space.
*/

#ifdef NATIVE_CODE
/* Update absolute exception pointers for new stack*/
void caml_rewrite_exception_stack(struct stack_info *old_stack,
                                  value** exn_ptr, value** async_exn_ptr,
                                  struct stack_info *new_stack)
{
  fiber_debug_log("Old [%p, %p]", Stack_base(old_stack), Stack_high(old_stack));
  fiber_debug_log("New [%p, %p]", Stack_base(new_stack), Stack_high(new_stack));
  if(exn_ptr) {
    CAMLassert(async_exn_ptr != NULL);

    fiber_debug_log ("*exn_ptr=%p", *exn_ptr);
    fiber_debug_log ("*async_exn_ptr=%p", *async_exn_ptr);

    while (Stack_base(old_stack) < *exn_ptr &&
           *exn_ptr <= Stack_high(old_stack)) {
      int must_update_async_exn_ptr = *exn_ptr == *async_exn_ptr;
#ifdef DEBUG
      value* old_val = *exn_ptr;
#endif
      *exn_ptr = Stack_high(new_stack) - (Stack_high(old_stack) - *exn_ptr);

      if (must_update_async_exn_ptr) *async_exn_ptr = *exn_ptr;
      fiber_debug_log ("must_update_async_exn_ptr=%d",
        must_update_async_exn_ptr);

      fiber_debug_log ("Rewriting %p to %p", old_val, *exn_ptr);

      CAMLassert(Stack_base(new_stack) < *exn_ptr);
      CAMLassert((value*)*exn_ptr <= Stack_high(new_stack));

      exn_ptr = (value**)*exn_ptr;
    }
    fiber_debug_log ("finished with *exn_ptr=%p", *exn_ptr);
  } else {
    fiber_debug_log ("exn_ptr is null");
    CAMLassert(async_exn_ptr == NULL);
  }
}
#endif

int caml_try_realloc_stack(asize_t required_space)
{
#if defined(USE_MMAP_MAP_STACK) || defined(STACK_GUARD_PAGES)
  (void) required_space;
  return 0;
#else
  struct stack_info *old_stack, *new_stack;
  asize_t wsize;
  int stack_used;
  CAMLnoalloc;

  old_stack = Caml_state->current_stack;
  stack_used = Stack_high(old_stack) - (value*)old_stack->sp;
  wsize = Stack_high(old_stack) - Stack_base(old_stack);
  uintnat max_stack_wsize = caml_max_stack_wsize;
  wsize = wsize & (~1); // zero alignment bit
  do {
    if (wsize >= max_stack_wsize) return 0;
    wsize *= 2;
  } while (wsize < stack_used + required_space);

  if (wsize > 4096 / sizeof(value)) {
    CAML_GC_MESSAGE(STACKS,
                    "Growing stack to %"
                    ARCH_INTNAT_PRINTF_FORMAT "uk bytes\n",
                    Bsize_wsize(wsize) / 1024);
  } else {
    CAML_GC_MESSAGE(STACKS,
                    "Growing stack to %"
                    ARCH_INTNAT_PRINTF_FORMAT "u bytes\n",
                    Bsize_wsize(wsize));
  }

  new_stack = alloc_size_class_stack_noexc(wsize, stack_cache_bucket(wsize),
                                           Stack_handle_value(old_stack),
                                           Stack_handle_exception(old_stack),
                                           Stack_handle_effect(old_stack),
                                           Stack_handle_tick(old_stack),
                                           Stack_is_preemptible(old_stack),
                                           old_stack->id);

  if (!new_stack) return 0;
  memcpy(Stack_high(new_stack) - stack_used,
         Stack_high(old_stack) - stack_used,
         stack_used * sizeof(value));
  new_stack->sp = Stack_high(new_stack) - stack_used;
  Stack_parent(new_stack) = Stack_parent(old_stack);

  new_stack->local_arenas = caml_refresh_locals(old_stack);
  new_stack->local_sp = old_stack->local_sp;
  new_stack->local_top = old_stack->local_top;
  new_stack->local_limit = old_stack->local_limit;
  new_stack->dynamic = old_stack->dynamic;
  new_stack->is_task = old_stack->is_task;
  new_stack->tls_state = old_stack->tls_state;
  new_stack->exposed = old_stack->exposed;
  new_stack->uses = old_stack->uses;

  // Detach locals stack, dynamic bindings, and TLS state from old_stack
  old_stack->local_arenas = NULL;
  old_stack->local_sp = 0;
  old_stack->local_top = NULL;
  old_stack->local_limit = 0;
  old_stack->dynamic = Val_null;
  old_stack->is_task = false;
  old_stack->tls_state = Val_null;
  old_stack->exposed = NULL;
  old_stack->uses = NULL;

#ifdef NATIVE_CODE
  /* There's no need to do another pass rewriting from
     Caml_state->async_exn_handler because every asynchronous exception trap
     frame is also a normal exception trap frame.  However
     Caml_state->async_exn_handler itself must be updated. */
  caml_rewrite_exception_stack(old_stack, (value**)&Caml_state->exn_handler,
                               (value**) &Caml_state->async_exn_handler,
                               new_stack);
#endif

  /* Update stack pointers in Caml_state->c_stack. It is possible to have
   * multiple c_stack_links to point to the same stack since callbacks are run
   * on existing stacks. */
  {
    for (struct c_stack_link *link = Caml_state->c_stack;
         link != NULL;
         link = link->prev) {
      if (link->stack == old_stack) {
        ptrdiff_t delta =
          (char*)Stack_high(new_stack) - (char*)Stack_high(old_stack);
#ifdef WITH_FRAME_POINTERS
        struct stack_frame {
          struct stack_frame* prev;
          void* retaddr;
        };

        /* Frame pointer is pushed just below the c_stack_link.
           This is somewhat tricky to guarantee when there are stack
           arguments to C calls: see caml_c_call_copy_stack_args */
        struct stack_frame* fp = ((struct stack_frame*)link) - 1;
        CAMLassert(fp->prev == link->sp);

        /* Rewrite OCaml frame pointers above this C frame */
        while (Stack_base(old_stack) <= (value*)fp->prev &&
               (value*)fp->prev < Stack_high(old_stack)) {
          fp->prev = (struct stack_frame*)((char*)fp->prev + delta);
          fp = fp->prev;
        }
#endif
        link->stack = new_stack;
        link->sp = (char*)link->sp + delta;
      }
      if (link->async_exn_handler >= (char*) Stack_base(old_stack)
          && link->async_exn_handler < (char*) Stack_high(old_stack)) {
        /* The asynchronous exception trap frame pointed to by the current
           c_stack_link lies on the OCaml stack being reallocated.  Repoint the
           trap frame to the new stack. */
        fiber_debug_log("Rewriting link->async_exn_handler %p...",
          link->async_exn_handler);
        link->async_exn_handler +=
          (char*) Stack_high(new_stack) - (char*) Stack_high(old_stack);
        fiber_debug_log("...to %p", link->async_exn_handler);
      } else {
        fiber_debug_log("Not touching link->async_exn_handler %p",
          link->async_exn_handler);
      }
    }
  }

  caml_free_stack(old_stack);
  Caml_state->current_stack = new_stack;
  return 1;
#endif
}

struct stack_info* caml_alloc_main_stack (uintnat init_wsize)
{
  const int64_t id = new_fiber_id();
  return alloc_size_class_stack_noexc(init_wsize,
                                      stack_cache_bucket(init_wsize),
                                      Val_unit, Val_unit, Val_unit,
                                      /*htick=*/Val_null, true, id);
}

#ifdef STACK_GUARD_PAGES
static void unmap_stack_with_guard_pages(struct stack_info* stack)
{
  caml_atomic_counter_incr(Stack_stat(freed));
  (void)caml_atomic_counter_decr(&stack_count);
  CAML_EV_COUNTER(EV_C_STACK_FREED, stack->size);
#ifdef WITH_ADDRESS_SANITIZER
  /* Under AddressSanitizer, [caml_mem_map] uses [aligned_alloc] and
     [caml_mem_unmap] calls [free], which writes to the start of the
     allocation. Restore write access to the guard page at [stack->base]
     before freeing it. */
  mprotect(Protected_stack_page(stack), caml_plat_pagesize,
           PROT_READ | PROT_WRITE);
#endif
  caml_mem_unmap(stack->base, stack->size);
  stack->base = NULL;
}
#endif

/* Release a stack's storage and header after it has been detached from
   [pending_free_stacks] during [caml_sweep_stacks_from_stw]. */
static void free_stack_memory_unlinked(struct stack_info* stack)
{
#ifdef STACK_GUARD_PAGES
  if (stack->idled_from_high != NULL) {
    caml_stat_free(stack->base);
    stack->base = NULL;
    stack->idled_from_high = NULL;
  } else if (stack->base != NULL) {
    unmap_stack_with_guard_pages(stack);
  }
  caml_stat_free(stack->alloc);
#else
  caml_atomic_counter_incr(Stack_stat(freed));
  (void)caml_atomic_counter_decr(&stack_count);
  CAML_EV_COUNTER(EV_C_STACK_FREED, stack->size);
#if defined(DEBUG) && defined(STACK_CHECKS_ENABLED)
  memset(stack, 0x42, (char*)stack->handler - (char*)stack);
#endif
#if defined(USE_MMAP_MAP_STACK)
  munmap(stack, stack->size);
#else
  caml_stat_free(stack);
#endif
#endif
}

static void free_stack_memory_or_defer(struct stack_info* stack)
{
#ifdef STACK_GUARD_PAGES
  /* Release the mapping immediately: [stack] is no longer live or
     cached. Only the small [struct stack_info] header is deferred until
     [caml_sweep_stacks_from_stw] so concurrent markers and dirty-stack scans
     never dereference freed memory. */
  if (stack->idled_from_high == NULL && stack->base != NULL) {
    unmap_stack_with_guard_pages(stack);
  }
#endif
  /* Defer freeing [stack] until [caml_sweep_stacks_from_stw] so concurrent
     marking and minor GC dirty-stack scans never touch freed memory. */
  pending_free_push(stack);
}

void caml_sweep_stacks_from_stw(void)
{
  /* [caml_major_cycles_completed] was just incremented, so [completed_done] is
     now the mark stamp of the cycle that just finished. We free a pending
     stack only if nothing marked it in the finished cycle and it is not in a
     current dirty-stack buffer. */
  uintnat completed_done = Cont_mark_done(caml_major_cycles_completed);
  uintnat current = atomic_load_relaxed(&caml_minor_cycles_started);
  struct stack_info* stk =
    atomic_exchange_explicit(&pending_free_stacks, NULL, memory_order_acquire);
  struct stack_info* keep = NULL;
  while (stk != NULL) {
    struct stack_info* next = stk->pending_free_next;
    if (atomic_load_relaxed(&stk->mark_cycle) != completed_done &&
        atomic_load_relaxed(&stk->dirty_minor_cycle) != current) {
      free_stack_memory_unlinked(stk);
    } else {
      stk->pending_free_next = keep;
      keep = stk;
    }
    stk = next;
  }
  while (keep != NULL) {
    struct stack_info* next = keep->pending_free_next;
    pending_free_push(keep);
    keep = next;
  }
}

struct stack_cache* caml_alloc_stack_caches(void)
{
  int i;

  struct stack_cache* stack_caches =
    (struct stack_cache*)
    caml_stat_alloc_noexc(sizeof(struct stack_cache) * NUM_STACK_SIZE_CLASSES);

  if (stack_caches == NULL)
    return NULL;

  for(i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    stack_caches[i].head = NULL;
    stack_caches[i].len = MAX_STACK_CACHE_LIMIT;
  }

  return stack_caches;
}

void caml_free_stack_caches(struct stack_cache* caches)
{
  for (int i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    while (caches[i].head != NULL) {
      struct cached_stack* stk = caches[i].head;
      caches[i].head = stk->stack.cache_next;
      free_stack_memory_or_defer(stack_of_cached(stk));
    }
  }
  caml_stat_free(caches);
}

#ifndef STACK_GUARD_PAGES
// Must not be greater than MAX_STACK_CACHE_LIMIT
static uintnat caml_stack_cache_limit(int domain_idx)
{
  // It's common to use the initial domain to distribute fibers to a pool of
  // worker domains, so we let it cache at least one fiber per running domain.
  if(domain_idx == 0) {
    uintnat n = atomic_load_relaxed(&caml_num_domains_running);
    return n < caml_cache_stacks_per_class ? caml_cache_stacks_per_class : n;
  }
  return caml_cache_stacks_per_class;
}
#endif /* !STACK_GUARD_PAGES */

void caml_enable_stack_caches(struct stack_cache* caches)
{
  CAMLassert(caches != NULL);

  for(int i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    struct stack_cache* cache = &caches[i];

    CAMLassert(cache->head == NULL);
    CAMLassert(cache->len >= MAX_STACK_CACHE_LIMIT);

    // Allow other domains to start pushing stacks
    cache->len -= MAX_STACK_CACHE_LIMIT;
  }
}

void caml_disable_stack_caches(struct stack_cache* caches)
{
  CAMLassert(caches != NULL);

  for(int i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    struct stack_cache* cache = &caches[i];

    // Stop other domains from pushing stacks
    cache->len += MAX_STACK_CACHE_LIMIT;

    while (cache->len > MAX_STACK_CACHE_LIMIT) {
      struct cached_stack* top = cache->head;

      // len includes domains with pending pushes, so we may reach the end of
      // the cache. If so, spin until the pushes resolve.
      if(top == NULL) {
        cpu_relax();
        continue;
      }

      struct cached_stack* next = top->stack.cache_next;
      if(atomic_compare_exchange_weak(&cache->head, &top, next)) {
        cache->len -= 1;
        free_stack_memory_or_defer(stack_of_cached(top));
      }
    }

    CAMLassert(cache->head == NULL);
    CAMLassert(cache->len >= MAX_STACK_CACHE_LIMIT);
  }
}

/* Return the mapping (or other stack memory) of [stack] to its owner's
   local cache, or free it. The fiber state held on the stack (local
   allocations, dynamic bindings) must already have been freed or moved. */
static void stack_release_memory(struct stack_info* stack)
{
  // If this fiber was allocated by a domain at index [domain_idx], the stack
  // cache at that index has been initialized and will never be freed.
  struct stack_cache* caches = caml_get_stack_caches(stack->domain_idx);
  int cache_bucket = stack->cache_bucket;

  CAMLassert(stack->magic == 42);
  CAMLassert(caches != NULL);

  stack->tls_state = Val_null;

  if (cache_bucket != -1) {
#if defined(DEBUG) && defined(STACK_CHECKS_ENABLED)
    memset(Stack_base(stack), 0x42,
          (Stack_high(stack)-Stack_base(stack))*sizeof(value));
#endif
    struct stack_cache* cache = &caches[cache_bucket];
#ifdef STACK_GUARD_PAGES
    /* Local caches are flushed at each minor collection and the mapped
       population is bounded by [caml_max_guarded_stacks], so no per-class
       limit applies (short of the enable/disable protocol ceiling). */
    uintnat limit = MAX_STACK_CACHE_LIMIT;
#else
    uintnat limit = caml_stack_cache_limit(stack->domain_idx);
#endif
    uintnat len = atomic_fetch_add(&cache->len, 1);
    if (len >= limit) {
      // The cache may have fewer than [len] stacks, but we know other domains
      // have committed to pushing stacks up to [limit].
      cache->len -= 1;
      free_stack_memory_or_defer(stack);
    } else {
      struct cached_stack* cached = cached_of_stack(stack);
      bool freed = false;
      do {
        struct cached_stack* top = cache->head;
        cached->stack.cache_next = top;
        freed = atomic_compare_exchange_weak(&cache->head, &top, cached);
      } while(!freed);
    }
  } else {
    free_stack_memory_or_defer(stack);
  }
}

struct stack_info* caml_tls_find_owner(struct stack_info* stack)
{
  while (stack->tls_state == Val_null) {
    stack = Stack_parent(stack);
    CAMLassert(stack != NULL);
  }
  return stack;
}

void caml_tls_update_cache(void)
{
  Caml_state->tls_state =
    caml_tls_find_owner(Caml_state->current_stack)->tls_state;
}

void caml_fiber_switched(void)
{
  caml_dynamic_cache_flush(Caml_state->dynamic_bindings);
  caml_tls_update_cache();
}

/**** Sharing local blocks between fibers (see caml/fiber.h) ****/

/* The dirty exposures, linked by [dirty_next] and [dirty_prev]. */
static caml_plat_mutex dirty_exposures_lock = CAML_PLAT_MUTEX_INITIALIZER;
static _Atomic(struct stack_exposure*) dirty_exposures = NULL;

/* Must be called with [dirty_exposures_lock] held. */
static void exposure_unlink_with_lock(struct stack_exposure* e)
{
  if (e->dirty_prev == NULL)
    atomic_store_relaxed(&dirty_exposures, e->dirty_next);
  else
    e->dirty_prev->dirty_next = e->dirty_next;
  if (e->dirty_next != NULL) e->dirty_next->dirty_prev = e->dirty_prev;
  atomic_store_relaxed(&e->dirty, 0);
}

void caml_unwind_exposures(struct stack_info* stack,
                           struct stack_exposure* exposed,
                           struct stack_use* uses)
{
  while (stack->exposed != exposed) {
    struct stack_exposure* e = stack->exposed;
    CAMLassert(e != NULL);
    stack->exposed = e->outer;
    /* No one else can be using [e] now, so [dirty] can only be cleared by a
       minor GC. */
    if (atomic_load_acquire(&e->dirty)) {
      caml_plat_lock_blocking(&dirty_exposures_lock);
      exposure_unlink_with_lock(e);
      caml_plat_unlock(&dirty_exposures_lock);
    }
  }
  stack->uses = uses;
}

static int exposure_contains(struct stack_exposure* e, value v)
{
  for (int i = e->arena_count - 1; i >= 0; i--) {
    struct caml_local_arena arena = e->arenas[i];
    char* top = arena.base + arena.length;
    char* start = i == e->arena_count - 1 ? top + e->sp : arena.base;
    if (start <= (char*)v && (char*)v < top) return 1;
  }
  return 0;
}

/* A set of exposures which are yet to be searched. */
#define PENDING_INIT_CAPACITY 16
struct pending_exposures {
  int count;
  int capacity;
  struct stack_exposure** elts; /* [init], or allocated if it was too small */
  struct stack_exposure* init[PENDING_INIT_CAPACITY];
};

static void pending_add_uses(struct pending_exposures* p,
                             struct stack_use* uses)
{
  for (; uses != NULL; uses = uses->outer) {
    int i = 0;
    while (i < p->count && p->elts[i] != uses->exposure) i++;
    if (i < p->count) continue;
    if (p->count == p->capacity) {
      size_t bsize = p->capacity * sizeof(p->elts[0]);
      struct stack_exposure** elts =
        caml_stat_resize_noexc(p->elts == p->init ? NULL : p->elts, 2 * bsize);
      if (elts == NULL)
        caml_fatal_error("out of memory searching for a shared local block");
      if (p->elts == p->init) memcpy(elts, p->init, bsize);
      p->elts = elts;
      p->capacity *= 2;
    }
    p->elts[p->count++] = uses->exposure;
  }
}

/* The exposure of [v] which the current fiber or one of its ancestors is
   using, perhaps via other exposures, or NULL. */
static struct stack_exposure* find_exposure_to_fiber(value v)
{
  struct stack_exposure* found = NULL;
  struct pending_exposures p;
  p.count = 0;
  p.capacity = PENDING_INIT_CAPACITY;
  p.elts = p.init;

  for (struct stack_info* stack = Caml_state->current_stack;
       stack != NULL;
       stack = Stack_parent(stack))
    pending_add_uses(&p, stack->uses);

  while (p.count > 0) {
    /* Search the deepest first, so that we never add one again after we have
       searched it: that would take exponential time. */
    int deepest = 0;
    for (int i = 1; i < p.count; i++)
      if (p.elts[i]->depth > p.elts[deepest]->depth) deepest = i;
    struct stack_exposure* e = p.elts[deepest];
    p.elts[deepest] = p.elts[--p.count];
    if (exposure_contains(e, v)) {
      found = e;
      break;
    }
    pending_add_uses(&p, e->uses);
  }

  if (p.elts != p.init) caml_stat_free(p.elts);
  return found;
}

int caml_is_exposed_to_fiber(value v)
{
  return find_exposure_to_fiber(v) != NULL;
}

void caml_dirty_exposure(value v)
{
  struct stack_exposure* e = find_exposure_to_fiber(v);
  if (e == NULL || atomic_load_relaxed(&e->dirty)) return;

  caml_plat_lock_blocking(&dirty_exposures_lock);
  if (!atomic_load_relaxed(&e->dirty)) {
    struct stack_exposure* next = atomic_load_relaxed(&dirty_exposures);
    e->dirty_prev = NULL;
    e->dirty_next = next;
    if (next != NULL) next->dirty_prev = e;
    atomic_store_relaxed(&dirty_exposures, e);
    atomic_store_release(&e->dirty, 1);
  }
  caml_plat_unlock(&dirty_exposures_lock);
}

void caml_scan_dirty_exposures(scanning_action f, void* fdata)
{
#ifdef NATIVE_CODE
  while (atomic_load_relaxed(&dirty_exposures) != NULL) {
    caml_plat_lock_blocking(&dirty_exposures_lock);
    struct stack_exposure* e = atomic_load_relaxed(&dirty_exposures);
    if (e != NULL) exposure_unlink_with_lock(e);
    caml_plat_unlock(&dirty_exposures_lock);
    if (e != NULL) scan_exposed_blocks(f, fdata, e);
  }
#endif
}

/* The primitives of [Stack_ptr]. A [Stack_ptr.t] is the address of the
   exposure, tagged so that the GC ignores it. If there are no locals stacks
   then it is instead the value itself. */

#if defined(NATIVE_CODE) && defined(STACK_ALLOCATION)

CAMLprim value caml_stack_ptr_expose(value v)
{
  CAMLnoalloc;
  struct stack_info* stack = Caml_state->current_stack;
  /* This allocation can add an arena, so allow for one more. */
  int max_arenas =
    1 + (stack->local_arenas == NULL ? 0 : stack->local_arenas->count);
  value block =
    caml_alloc_local_reserved(
      Wsize_bsize(sizeof(struct stack_exposure)
                  + max_arenas * sizeof(struct caml_local_arena)),
      0, Reserved_mixed_block_scannable_wosize_native(1));
  struct stack_exposure* e = (struct stack_exposure*)block;
  caml_local_arenas* locals = stack->local_arenas;

  e->exposed_value = v;
  e->outer = stack->exposed;
  e->uses = stack->uses;
  e->depth = 0;
  for (struct stack_use* use = stack->uses; use != NULL; use = use->outer)
    if (e->depth <= use->exposure->depth) e->depth = use->exposure->depth + 1;
  e->sp = Caml_state->local_sp;
  atomic_store_relaxed(&e->dirty, 0);
  e->dirty_next = NULL;
  e->dirty_prev = NULL;
  e->arena_count = locals->count;
  CAMLassert(e->arena_count <= max_arenas);
  for (int i = 0; i < locals->count; i++) e->arenas[i] = locals->arenas[i];

  stack->exposed = e;
  return Val_ptr(e);
}

CAMLprim value caml_stack_ptr_unexpose(value ptr)
{
  CAMLnoalloc;
  struct stack_info* stack = Caml_state->current_stack;
  struct stack_exposure* e = Ptr_val(ptr);
  CAMLassert(stack->exposed == e);
  caml_unwind_exposures(stack, e->outer, e->uses);
  return Val_unit;
}

CAMLprim value caml_stack_ptr_use(value ptr)
{
  CAMLnoalloc;
  struct stack_info* stack = Caml_state->current_stack;
  value block =
    caml_alloc_local(Wsize_bsize(sizeof(struct stack_use)), Abstract_tag);
  struct stack_use* use = (struct stack_use*)block;
  use->exposure = Ptr_val(ptr);
  use->outer = stack->uses;
  stack->uses = use;
  return use->exposure->exposed_value;
}

CAMLprim value caml_stack_ptr_unuse(value unit)
{
  CAMLnoalloc;
  struct stack_info* stack = Caml_state->current_stack;
  CAMLassert(stack->uses != NULL);
  stack->uses = stack->uses->outer;
  return Val_unit;
}

#else

CAMLprim value caml_stack_ptr_expose(value v) { return v; }
CAMLprim value caml_stack_ptr_unexpose(value ptr) { return Val_unit; }
CAMLprim value caml_stack_ptr_use(value ptr) { return ptr; }
CAMLprim value caml_stack_ptr_unuse(value unit) { return Val_unit; }

#endif

void caml_free_stack (struct stack_info* stack)
{
  CAMLnoalloc;

  /* An async exn may free a stack with exposures. */
  caml_unwind_exposures(stack, NULL, NULL);

#ifdef STACK_GUARD_PAGES
  CAMLassert(stack->idled_from_high == NULL);
#endif

  // Don't need to update local_sp since this is no longer the current stack.
  caml_local_arenas* locals = stack->local_arenas;
  if (locals != NULL) {
    int count = locals->count;
    uintnat bsize = caml_free_local_arenas(locals);
    CAML_GC_MESSAGE(LOCALS,
                    "Fiber %"ARCH_INT64_PRINTF_FORMAT"d: freed %d local "
                    "arenas, %"ARCH_INTNAT_PRINTF_FORMAT"u bytes.\n",
                    (ARCH_INT64_TYPE)stack->id, count, bsize);
  }

  stack_release_memory(stack);
}

void caml_free_gc_regs_buckets(value *gc_regs_buckets)
{
  while (gc_regs_buckets != NULL) {
    value *next = (value*)gc_regs_buckets[0];
    caml_stat_free(gc_regs_buckets);
    gc_regs_buckets = next;
  }
}

#ifdef STACK_GUARD_PAGES

/**** Idling and waking stacks ****/

/* Idle guarded stack [stack]: copy its data into a malloced buffer,
   release its mapping, and store a pointer to the buffer in its place.
   The exception and frame-pointer chains are left pointing into the old
   guarded stack, to be relocated from [idled_from_high] when the stack
   is woken. Cannot raise: aborts on allocation failure, as the caller
   (the minor GC) cannot recover. */
static void stack_idle(struct stack_info* stack)
{
  /* The data from [sp] to the handler (including any padding word) and
     the handler itself are contiguous: copy them together. */
  size_t data_bytes = (char*)stack->handler - (char*)stack->sp;
  /* Lay the copy out with the handler 16-aligned, as on a mapped stack. */
  size_t handler_off = round_up_p2(data_bytes, 16);

  CAMLassert(stack->idled_from_high == NULL);
  CAMLassert(stack->base != NULL);
  CAMLassert(stack->magic == 42);

  void* idle =
    caml_stat_alloc_noexc(handler_off + sizeof(struct stack_handler));
  if (idle == NULL)
    caml_fatal_error("out of memory idling a fiber stack");

  void* alloc =
    caml_stat_alloc_noexc(sizeof(struct stack_info) + Cache_line_bsize - 1);
  if (alloc == NULL)
    caml_fatal_error("out of memory idling a fiber stack");

  struct stack_info* info =
    (struct stack_info*)round_up_p2((uintnat)alloc, Cache_line_bsize);
  CAMLassert((uintptr_t)info % Cache_line_bsize == 0);

  char* idle_sp = (char*)idle + handler_off - data_bytes;
  struct stack_handler* idle_handler =
    (struct stack_handler*)((char*)idle + handler_off);
  memcpy(idle_sp, stack->sp, data_bytes + sizeof(struct stack_handler));

  memset(info, 0, sizeof(*info));
  info->alloc = alloc;
  info->base = stack->base;
  info->size = stack->size;
  info->handler = stack->handler;
  info->cache_bucket = stack->cache_bucket;
  info->domain_idx = stack->domain_idx;
  info->magic = 42;
  info->cont_header = Embedded_cont_hd;
  info->cont_last_fiber = Val_ptr(NULL);
  info->tls_state = Val_null;
  info->dynamic = Val_null;

  stack->idled_from_high = Stack_high(stack);
  stack->base = idle;
  stack->sp = idle_sp;
  stack->handler = idle_handler;

  stack_release_memory(info);

  caml_atomic_counter_incr(Stack_stat(idled));
  atomic_fetch_add(Stack_stat(idled_bytes),
                   data_bytes + sizeof(struct stack_handler));
  CAML_EV_COUNTER(EV_C_STACK_IDLED,
                  data_bytes + sizeof(struct stack_handler));
}

/* Where the data of a woken stack moved: from the guarded stack spanning
   [old_low, old_high) to one [delta] bytes away. */
struct stack_reloc {
  char* old_low;
  char* old_high;
  ptrdiff_t delta;
};

/* Acquire a guarded stack for each stack of the idle chain starting at
   [idle], linked in the same order with [Stack_parent], and return the
   head of that chain. Returns NULL, having released any stacks already
   acquired, if one could not be obtained; nothing has been woken in
   that case. */
static struct stack_info* wake_acquire_stacks(struct stack_info* idle)
{
  struct stack_info* head = NULL;
  struct stack_info* prev = NULL;

  while (idle != NULL) {
    int bucket = idle->cache_bucket;

    CAMLassert(idle->idled_from_high != NULL);
    CAMLassert(idle->magic == 42);
    /* Only fibers are ever captured in continuations, and fibers are
       always of the first (smallest) pooled size class. */
    CAMLassert(bucket >= 0 && bucket < NUM_STACK_SIZE_CLASSES);

    struct stack_info* stack =
      alloc_size_class_stack_noexc(caml_fiber_wsz << bucket, bucket, Val_unit,
                                   Val_unit, Val_unit, Val_null,
                                   Stack_is_preemptible(idle), idle->id);
    if (stack == NULL) {
      /* [alloc_size_class_stack_noexc] leaves the last link NULL. */
      while (head != NULL) {
        struct stack_info* next = Stack_parent(head);
        stack_release_memory(head);
        head = next;
      }
      return NULL;
    }
    if (prev == NULL)
      head = stack;
    else
      Stack_parent(prev) = stack;
    prev = stack;
    idle = Stack_parent(idle);
  }
  return head;
}

/* The inverse of [stack_idle]: copy [idle]'s data onto [donor]'s
   mapping, reassign [idle] to that mapping, relocate its stack-internal
   pointers, and free the malloced buffer and [donor]. Fills [*reloc]
   with the data's movement, for the relocation of any cross-stack links
   into this stack. Cannot fail: the stack it needs has already been
   acquired. */
static void stack_wake(struct stack_info* idle, struct stack_info* donor,
                       struct stack_reloc* reloc)
{
  CAMLassert(idle->idled_from_high != NULL);
  CAMLassert(donor->idled_from_high == NULL);
  CAMLassert(donor->base != NULL);
  CAMLassert(idle->magic == 42);

  size_t data_bytes = (char*)idle->handler - (char*)idle->sp;
  /* Every mapping in the same size class has the same [size], so if
     [donor] has more color padding than the mapping [idle] was idled
     from, dropping the donor's color padding guarantees the copy fits. */
  CAMLassert(donor->size == idle->size);
  if ((size_t)((char*)donor->handler - (char*)Stack_base(donor)) < data_bytes) {
    donor->handler =
      (struct stack_handler*)((char*)donor->base + donor->size
                              - Stack_base_trailer_bsize);
  }
  char* new_sp = (char*)donor->handler - data_bytes;
  CAMLassert(new_sp >= (char*)Stack_base(donor));
  memcpy(new_sp, idle->sp, data_bytes + sizeof(struct stack_handler));

  void* old_base = idle->base;
  char* old_high = (char*)idle->idled_from_high;
  char* old_low = old_high - ((char*)Stack_high(idle) - (char*)idle->sp);

  idle->base = donor->base;
  idle->size = donor->size;
  idle->handler = donor->handler;
  idle->cache_bucket = donor->cache_bucket;
  idle->domain_idx = donor->domain_idx;
  idle->sp = new_sp;
  idle->idled_from_high = NULL;

  /* Detach the mapping from [donor] before defer-freeing its header. */
  donor->base = NULL;
  free_stack_memory_or_defer(donor);

  /* Relocate the exception chain and (under WITH_FRAME_POINTERS) the
     frame-pointer chain by the distance the stack data has moved since
     it was idled. Both chains climb the stack, reaching non-stack
     memory (NULL, or the eventual resumer's stack) at their final link. */
  ptrdiff_t delta = (char*)Stack_high(idle) - old_high;
  reloc->old_low = old_low;
  reloc->old_high = old_high;
  reloc->delta = delta;

  /* A zero [delta] means the stack woke onto the very mapping it was
     idled from (common when a lone fiber idles and wakes repeatedly:
     its wake pops the mapping its idling pushed), so every
     stack-internal pointer is already correct. */
  if (delta != 0) {
    /* Relocate chain of exception handler pointers */
    char** p = (char**)&idle->exception_ptr;
    while (old_low <= *p && *p < old_high) {
      *p = *p + delta;
      p = (char**)*p;
    }
#ifdef WITH_FRAME_POINTERS
    /* Relocate chain of frame pointers, starting at [sp] with the frame
       pointer pushed when the stack was suspended (by
       SWITCH_OCAML_STACKS). The chain's last link is rewritten by
       UPDATE_BASE_POINTER when the stack is resumed. */
    p = (char**)idle->sp;
    while (old_low <= *p && *p < old_high) {
      *p = *p + delta;
      p = (char**)*p;
    }
#endif
  }

  caml_atomic_counter_incr(Stack_stat(woken));
  atomic_fetch_add(Stack_stat(woken_bytes),
                   data_bytes + sizeof(struct stack_handler));
  CAML_EV_COUNTER(EV_C_STACK_WOKEN,
                  data_bytes + sizeof(struct stack_handler));
  caml_stat_free(old_base);
}

struct stack_info* caml_cont_idle_stacks_from_stw(value cont)
{
  struct stack_info* head = Stack_of_embedded_cont(cont);

  CAMLassert(Is_block(cont) && Tag_val(cont) == Cont_tag);
  CAMLassert(Ptr_val(Cont_last_fiber(cont)) != NULL);

  if (!caml_idle_stacks) return head;

  for (struct stack_info* s = head; s != NULL; s = Stack_parent(s)) {
    if (s->idled_from_high == NULL) {
      stack_idle(s);
    }
  }
  return head;
}

/* Set when [continuation_wake_stacks] cannot obtain the guarded
   stacks a chain needs, and consumed by [caml_raise_resume_failure]:
   resuming such a continuation must raise [Out_of_fibers], not
   [Continuation_already_resumed]. Thread-local, as it is set and
   consumed by the same thread with no stack switch in between. */
static CAMLthread_local bool wake_failed = false;

/* Wake the stack chain headed by [head], whose tail is [last]. The
   caller owns the taken continuation. Wakes each link in place and
   returns [Val_ptr(last)]. */
static value continuation_wake_stacks(struct stack_info* head,
                                      struct stack_info* last)
{
  struct stack_info* idle = head;
  struct stack_info* prev = NULL;
  CAMLnoalloc;

  CAMLassert(idle != NULL && last != NULL);

  /* Acquire a stack for every link before waking any of them, so that
     running out cannot leave the chain partly woken. */
  struct stack_info* donor = wake_acquire_stacks(idle);
  if (donor == NULL) {
    /* Nothing has been woken, so put the chain back as it was and let the
       resume path raise. */
    caml_continuation_replace(Embedded_cont_of_stack(head), last);
    wake_failed = true;
    return Val_ptr(NULL);
  }
  while (idle != NULL) {
    struct stack_info* next = Stack_parent(idle);
    struct stack_info* next_donor = Stack_parent(donor);
    struct stack_reloc reloc;
    stack_wake(idle, donor, &reloc);
    if (prev != NULL) {
      Stack_parent(prev) = idle;
#ifdef WITH_FRAME_POINTERS
      /* The oldest frame pointer saved on [prev] (pushed by the first
         function run on it, under caml_runstack) points into this, its
         parent, stack: relocate it too. The corresponding link of the
         chain's last fiber is instead overwritten by UPDATE_BASE_POINTER
         when the chain is resumed. The offset is as in
         UPDATE_BASE_POINTER (amd64.S and arm64.S agree on it). */
      char** slot = (char**)((char*)prev->handler - 48);
      if (reloc.delta != 0 &&
          reloc.old_low <= *slot && *slot < reloc.old_high)
        *slot = *slot + reloc.delta;
#endif
    }
    prev = idle;
    idle = next;
    donor = next_donor;
  }
  CAMLassert(prev == last);
  return Val_ptr(prev);
}

void caml_stack_cache_flush_from_stw(void)
{
  struct stack_cache* caches = Caml_state->stack_caches;
  struct cached_stack* flushing[NUM_STACK_SIZE_CLASSES];
  uintnat cached = 0;
  uintnat demoted = 0;

  /* Re-arm the GC-request threshold: regrowth is measured from the
     population at the last collection, so a population that shrinks
     and regrows requests again at the bound (see
     [minor_gc_request_hysteresis]). Racing domains store
     near-identical values; any will do. */
  atomic_store_relaxed(&stack_gc_request_baseline,
                       atomic_load_relaxed(&stack_count));

  /* Detach the local lists and do madvise calls without the lock
     (all domains come here at once, so may contend for the lock). */
  for (int i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    struct cached_stack* stk = atomic_exchange(&caches[i].head, NULL);
    uintnat n = 0;
    flushing[i] = stk;
    while (stk != NULL) {
#ifdef MADV_FREE
      /* Let the OS know we don't care about anything above the guard page. */
      struct stack_info* stack = stack_of_cached(stk);
      char* data = (char*)Stack_base(stack);
      (void)madvise(data, ((char*)stack->base + stack->size) - data,
                    MADV_FREE);
#endif
      stk->stack.cache_stamp = caml_major_cycles_completed;
      ++ n;
      stk = stk->stack.cache_next;
    }
    atomic_fetch_sub(&caches[i].len, n);
    demoted += n;
  }

  /* Now with the lock: total the global cache, then push each stack
     there (up to the bound) or onto the extra cache. Contention is
     possible here but this loop should be quick. */
  caml_plat_lock_blocking(&stack_cache_global_lock);
  for (int i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    cached += atomic_load_relaxed(&stack_cache_global[i].len);
  }
  for (int i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    struct cached_stack* stk = flushing[i];
    while (stk != NULL) {
      struct cached_stack* next = stk->stack.cache_next;
      if (cached < caml_max_guarded_stacks) {
        cache_push_with_lock(&stack_cache_global[i], stk);
        ++ cached;
      } else {
        cache_push_with_lock(&stack_cache_extra[i], stk);
      }
      stk = next;
    }
  }
  caml_plat_unlock(&stack_cache_global_lock);
  atomic_fetch_add(Stack_stat(demoted), demoted);
  if (demoted > 0) {
    CAML_GC_MESSAGE(STACKS,
                    "Demoted %" ARCH_INTNAT_PRINTF_FORMAT "u guarded "
                    "stacks to the global cache.\n", demoted);
  }
}

/* Free cached stacks that are unlikely to be needed: everything on
   the extra cache, and any global-cache stack that has sat there for
   a whole major cycle. Called by one domain at the end of each major
   cycle. */
void caml_stack_cache_trim_from_stw_single(void)
{
  uintnat freed = 0;
  /* [caml_major_cycles_completed] has already been advanced for the
     cycle now ending, so a stack demoted during that cycle carries a
     stamp one less than [current], and older stamps have gone a full
     cycle unused. */
  uintnat current = caml_major_cycles_completed;

  caml_plat_lock_blocking(&stack_cache_global_lock);
  for (int i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    struct cached_stack* stk =
      atomic_exchange(&stack_cache_extra[i].head, NULL);
    while (stk != NULL) {
      struct cached_stack* next = stk->stack.cache_next;
      atomic_store_relaxed(&stack_cache_extra[i].len,
                           atomic_load_relaxed(&stack_cache_extra[i].len) - 1);
      free_stack_memory_or_defer(stack_of_cached(stk));
      ++ freed;
      stk = next;
    }
    struct cached_stack* keep = NULL;
    stk = atomic_exchange(&stack_cache_global[i].head, NULL);
    while (stk != NULL) {
      struct cached_stack* next = stk->stack.cache_next;
      if (stk->stack.cache_stamp + 1 < current) {
        atomic_store_relaxed(
          &stack_cache_global[i].len,
          atomic_load_relaxed(&stack_cache_global[i].len) - 1);
        free_stack_memory_or_defer(stack_of_cached(stk));
        ++ freed;
      } else {
        stk->stack.cache_next = keep;
        keep = stk;
      }
      stk = next;
    }
    atomic_store_relaxed(&stack_cache_global[i].head, keep);
  }
  caml_plat_unlock(&stack_cache_global_lock);
  if (freed > 0) {
    CAML_GC_MESSAGE(STACKS,
                    "Freed %" ARCH_INTNAT_PRINTF_FORMAT "u cached stacks "
                    "unused for a major cycle.\n", freed);
  }
}

void caml_stack_cache_compact_from_stw_single(void)
{
  uintnat freed = 0;

  caml_plat_lock_blocking(&stack_cache_global_lock);
  for (int i = 0; i < NUM_STACK_SIZE_CLASSES; i++) {
    struct stack_cache* cs[2] =
      { &stack_cache_global[i], &stack_cache_extra[i] };
    for (int j = 0; j < 2; j++) {
      struct cached_stack* stk = atomic_exchange(&cs[j]->head, NULL);
      while (stk != NULL) {
        struct cached_stack* next = stk->stack.cache_next;
        atomic_store_relaxed(&cs[j]->len,
                             atomic_load_relaxed(&cs[j]->len) - 1);
        free_stack_memory_or_defer(stack_of_cached(stk));
        ++ freed;
        stk = next;
      }
    }
  }
  caml_plat_unlock(&stack_cache_global_lock);
  struct caml_stack_stats t = stack_stats_sum();
  CAML_GC_MESSAGE(STACKS,
                  "Freed %" ARCH_INTNAT_PRINTF_FORMAT "u cached stack "
                  "mappings (lifetime: %" ARCH_INTNAT_PRINTF_FORMAT
                  "u created, %" ARCH_INTNAT_PRINTF_FORMAT "u idled, %"
                  ARCH_INTNAT_PRINTF_FORMAT "u woken).\n",
                  freed, t.created, t.idled, t.woken);
  CAML_GC_MESSAGE(STACKS,
                  "Stack cache hits: %" ARCH_INTNAT_PRINTF_FORMAT
                  "u local, %" ARCH_INTNAT_PRINTF_FORMAT "u global, %"
                  ARCH_INTNAT_PRINTF_FORMAT "u extra; KiB copied: %"
                  ARCH_INTNAT_PRINTF_FORMAT "u idling, %"
                  ARCH_INTNAT_PRINTF_FORMAT "u waking.\n",
                  t.hits_local, t.hits_global, t.hits_extra,
                  t.idled_bytes / 1024, t.woken_bytes / 1024);
}

#endif /* STACK_GUARD_PAGES */

/* Report the stack counters */
void caml_stack_stats_print(void)
{
#define F_U "%"ARCH_INTNAT_PRINTF_FORMAT"u"
  struct caml_stack_stats t = stack_stats_sum();
  CAML_GC_MESSAGE(STATS,
                  "Stacks: "F_U" created, "F_U" freed, "
                  F_U" live, "F_U" peak.\n",
                  t.created, t.freed,
                  atomic_load_relaxed(&stack_count),
                  atomic_load_relaxed(&stack_count_peak));
#ifdef STACK_GUARD_PAGES
  CAML_GC_MESSAGE(STATS,
                  "  "F_U" idled ("F_U" KiB), "
                  F_U" woken ("F_U" KiB), "
                  F_U" demoted.\n",
                  t.idled, t.idled_bytes / 1024,
                  t.woken, t.woken_bytes / 1024, t.demoted);
  CAML_GC_MESSAGE(STATS,
                  "  Cache hits: "F_U" local, "F_U" global, "F_U" extra\n",
                  t.hits_local, t.hits_global, t.hits_extra);
#endif
  CAML_GC_MESSAGE(STATS,
                  "Local arenas: "F_U" created, "F_U" freed, "F_U" live "
                  "("F_U" bytes); "F_U" bytes returned to the operating "
                  "system.\n",
                  t.arenas_created, t.arenas_freed,
                  t.arenas_created - t.arenas_freed,
                  t.arenas_created_bytes - t.arenas_freed_bytes,
                  t.arenas_released_bytes);
}

static struct stack_info* stack_of_cont(value cont)
{
  CAMLassert(Is_block(cont) && Is_embedded_cont(cont));
  return Stack_of_embedded_cont(cont);
}

/* Take the stack chain out of [head]'s embedded continuation without
   mapping it. */
static value continuation_take(struct stack_info* head)
{
  value v;
  value null_stk = Val_ptr(NULL);
  CAMLnoalloc;

  CAMLassert(head != NULL);
  CAMLassert(head->cont_header == Embedded_cont_hd);
  fiber_debug_log("cont: head=%p", (void*)head);

  /* Synchronize with any other domain that may be marking this
     continuation. */
  if (caml_marking_started())
    caml_darken_cont(Embedded_cont_of_stack(head));

  v = head->cont_last_fiber;

  if (caml_domain_alone()) {
    head->cont_last_fiber = null_stk;
    return v;
  }

  if (atomic_compare_exchange_strong(
        (atomic_value*)&head->cont_last_fiber, &v, null_stk)) {
    return v;
  } else {
    return null_stk;
  }
}

/* Consume [cont] and wake any idled stacks in place. Returns the tagged
   tail stack ([Val_ptr(last_fiber)]), or [Val_ptr(NULL)] if [cont] was
   already consumed or waking failed. */
CAMLprim value caml_continuation_use_noexc (value cont)
{
  struct stack_info* head = stack_of_cont(cont);
  value v = continuation_take(head);
#ifdef STACK_GUARD_PAGES
  struct stack_info* last = Ptr_val(v);
  if (last != NULL && head->idled_from_high != NULL)
    v = continuation_wake_stacks(head, last);
#endif
  return v;
}

value caml_continuation_take_noexc (value cont)
{
  return continuation_take(stack_of_cont(cont));
}

CAMLprim value caml_continuation_use (value cont)
{
  value v = caml_continuation_use_noexc(cont);
  if (v == Val_ptr(NULL))
    caml_raise_resume_failure();
  return v;
}

intnat caml_cont_wake_stacks (value cont)
{
  value stk = caml_continuation_use_noexc(cont);
  if (Ptr_val(stk) == NULL) return 0;
  caml_continuation_replace(cont, Ptr_val(stk));
  return 1;
}

/* Ensure [cont]'s stack chain is mapped before resuming it through the
   [Stdlib.Effect] shim. Returns [Val_false] (leaving [cont] intact with
   [wake_failed] cleared) if waking failed with out-of-fibers. */
CAMLprim value caml_continuation_wake_noexc (value cont)
{
  CAMLnoalloc;
#ifdef STACK_GUARD_PAGES
  struct stack_info* head = stack_of_cont(cont);
  if (Ptr_val(head->cont_last_fiber) != NULL && head->idled_from_high != NULL) {
    if (!caml_cont_wake_stacks(cont)) {
      wake_failed = false;
      return Val_false;
    }
  }
#else
  (void)cont;
#endif
  return Val_true;
}

bool caml_continuation_is_preemption(value cont) {
  return stack_of_cont(cont)->cont_gc_regs != NULL;
}

value* caml_continuation_gc_regs(value cont) {
  return stack_of_cont(cont)->cont_gc_regs;
}

void caml_continuation_replace(value cont, struct stack_info* stk)
{
  struct stack_info* head = stack_of_cont(cont);
  value n = Val_ptr(NULL);
  int b = atomic_compare_exchange_strong(
            (atomic_value*)&head->cont_last_fiber, &n, Val_ptr(stk));
  CAMLassert(b);
  (void)b; /* squash unused warning */
}

static void check_preemptable(struct stack_info* stk, value htick)
{
  if (htick != Val_null && !Stack_is_preemptible(stk))
    caml_fatal_error("cannot add a tick handler to a non-preemptible fiber");
}

CAMLprim value caml_continuation_update_handler_noexc
  (value cont, value hval, value hexn, value heff, value htick)
{
  /* Note: this can be noalloc because, despite participating in marking (by
     potentially calling [caml_darken_cont], through
     [caml_continuation_use_noexc]), it can't actually enter the GC */
  CAMLnoalloc;
  value stack;
  struct stack_info* stk;

  stack = caml_continuation_take_noexc (cont);
  stk = Ptr_val(stack);
  if (stk == NULL) {
    /* The continuation has already been taken */
    return cont;
  }
  check_preemptable(stk, htick);
  Stack_handle_value(stk) = hval;
  Stack_handle_exception(stk) = hexn;
  Stack_handle_effect(stk) = heff;
  Stack_handle_tick(stk) = htick;
  caml_record_dirty_suspended_stack(Stack_of_embedded_cont(cont));
  caml_continuation_replace(cont, stk);

  return cont;
}

/* Update only the tick handler of a continuation, leaving all other handlers
   unchanged */
CAMLprim value caml_continuation_update_tick_handler_noexc
  (value cont, value htick)
{
  /* Note: this can be noalloc because, despite participating in marking (by
     potentially calling [caml_darken_cont], through
     [caml_continuation_use_noexc]), it can't actually enter the GC */
  CAMLnoalloc;
  value stack;
  struct stack_info *stk;

  stack = caml_continuation_take_noexc (cont);
  stk = Ptr_val(stack);
  if (stk == NULL) {
    /* The continuation has already been taken */
    return cont;
  }
  check_preemptable(stk, htick);
  Stack_handle_tick(stk) = htick;
  caml_record_dirty_suspended_stack(Stack_of_embedded_cont(cont));
  caml_continuation_replace(cont, stk);

  return cont;
}

static const value * _Atomic caml_unhandled_effect_exn = NULL;
static const value * _Atomic caml_continuation_already_resumed_exn = NULL;

static const value * cache_named_exception(const value * _Atomic * cache,
                                           const char * name)
{
  const value * exn;
  exn = atomic_load_acquire(cache);
  if (exn == NULL) {
    exn = caml_named_value(name);
    if (exn == NULL) {
      fprintf(stderr, "Fatal error: exception %s\n", name);
      exit(2);
    }
    atomic_store_release(cache, exn);
  }
  return exn;
}

CAMLexport void caml_raise_resume_failure(void)
{
#ifdef STACK_GUARD_PAGES
  if (wake_failed) {
    wake_failed = false;
    caml_raise_out_of_fibers();
  }
#endif
  caml_raise_continuation_already_resumed();
}

CAMLexport void caml_raise_continuation_already_resumed(void)
{
  const value * exn =
    cache_named_exception(&caml_continuation_already_resumed_exn,
                          "Effect.Continuation_already_resumed");
  caml_raise(*exn);
}

value caml_make_unhandled_effect_exn (value effect)
{
  CAMLparam1(effect);
  value res;
  const value * exn =
    cache_named_exception(&caml_unhandled_effect_exn, "Effect.Unhandled");
  res = caml_alloc_small(2,0);
  Field(res, 0) = *exn;
  Field(res, 1) = effect;
  CAMLreturn(res);
}

CAMLexport void caml_raise_unhandled_effect (value effect)
{
  caml_raise(caml_make_unhandled_effect_exn(effect));
}

static const value * _Atomic caml_preemption_effect = NULL;

/* Pre-cache the Stdlib.Effect.t value for preemption, storing it in a global
   value */
static void caml_cache_preemption_effect(void) {
  if (atomic_load_acquire(&caml_preemption_effect) != NULL) {
    /* Already cached; nothing to do. */
    return;
  }
  const value *eff = caml_named_value("Effect.Preemption");
  if (eff == NULL) {
    fprintf(stderr, "Fatal error: effect Effect.Preemption not found\n");
    exit(2);
  }
  atomic_store_release(&caml_preemption_effect, eff);
}

/* Look up the Stdlib.Effect.t value for a preemption effect. Must be called
   after [caml_cache_preemption_effect] */
CAMLexport value caml_get_preemption_effect(void) {
  CAMLnoalloc;
  const value *eff = atomic_load_acquire(&caml_preemption_effect);
  CAMLassert(eff);
  return *eff;
}


/* Call the tick handler for each running fiber *in reverse order*, stopping as
   soon as one preempts

   Returns Result_value(Val_true) if a preemption occurred,
   Result_value(Val_false) if one did not, or a Result_exception
   result if any of the callbacks raised an exception.
*/
caml_result caml_tick_fiber_res(struct stack_info *stack) {
  caml_result res;
  /* The tick handlers below run as callbacks on the current stack: if one
     grows it, [caml_try_realloc_stack] frees its [stack_info]. Only the
     current stack can move, so reload it after running the parents'
     handlers. */
  int is_current = stack == Caml_state->current_stack;

  if (Stack_parent(stack)) {
    res = caml_tick_fiber_res(Stack_parent(stack));
    if (caml_result_is_exception(res) || res.data == Val_true) {
      return res;
    }
    if (is_current) {
      stack = Caml_state->current_stack;
    }
  }

  if (Stack_handle_tick(stack) != Val_null) {
    res = caml_callback_res(Stack_handle_tick(stack), Val_unit);
    if (caml_result_is_exception(res)) {
      return res;
    }

    switch (Long_val(res.data)) {
    case TICK_RESULT_PREEMPT:
      /* Pre-cache the preemption effect for [caml_get_preemption_effect],
         which runs during [caml_preempt]. [caml_named_value] may release the
         runtime lock, which is unsafe while preempting because another
         systhread could run and trigger a GC. */
      caml_cache_preemption_effect();
      return Result_value(Val_true);
    case TICK_RESULT_CONTINUE:
      break;
    default: {
      value exn =
        caml_exception_failure_value(caml_copy_string(
          "caml_tick_fiber: tick_handler returned invalid result"));
      return Result_exception(exn);
    }
    }
  }

  return Result_value(Val_false);
}
