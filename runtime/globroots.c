/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*            Xavier Leroy, projet Cristal, INRIA Rocquencourt            */
/*                                                                        */
/*   Copyright 2001 Institut National de Recherche en Informatique et     */
/*     en Automatique.                                                    */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

#define CAML_INTERNALS

/* Registration of global memory roots */

#include "caml/mlvalues.h"
#include "caml/memory.h"
#include "caml/platform.h"
#include "caml/roots.h"
#include "caml/globroots.h"
#include "caml/skiplist.h"
#include "caml/stack.h"
#include "caml/callback.h"
#include "caml/fail.h"

/* This mutex must be locked with [caml_plat_lock_blocking] from the
   mutator, because caml_{register,remove}_{generational_}roots can be
   called in places where the domain lock is not safe to be
   released. */
static caml_plat_mutex roots_mutex = CAML_PLAT_MUTEX_INITIALIZER;

/* Greater than zero when the current thread is scanning the roots */
static CAMLthread_local int iterating_roots = 0;

enum { ROOT_PRESENT = 0, ROOT_DELETED = 1 };

/* The three global root lists.
   Each is represented by a skip list with the key being the address
   of the root.
   The associated data is usually ROOT_PRESENT, but is changed to
   ROOT_DELETED if a root is deleted while iteration in progress.
   Such entries are removed during the current or next iteration */

struct skiplist caml_global_roots = SKIPLIST_STATIC_INITIALIZER;
                  /* mutable roots, don't know whether old or young */
struct skiplist caml_global_roots_young = SKIPLIST_STATIC_INITIALIZER;
                  /* generational roots pointing to minor or major heap */
struct skiplist caml_global_roots_old = SKIPLIST_STATIC_INITIALIZER;
                  /* generational roots pointing to major heap */

/* The invariant of the generational roots is the following:
   - If the global root contains a pointer to the minor heap, then the root is
     in [caml_global_roots_young];
   - If the global root contains a pointer to the major heap, then the root is
     in [caml_global_roots_old] or in [caml_global_roots_young];
   - Otherwise (the root contains a pointer outside of the heap or an integer),
     then neither [caml_global_roots_young] nor [caml_global_roots_old] contain
     it. */

/* Insertion and deletion */

Caml_inline void caml_insert_global_root(struct skiplist * list, value * r)
{
  caml_plat_lock_blocking(&roots_mutex);
  caml_skiplist_insert(list, (uintnat) r, ROOT_PRESENT);
  caml_plat_unlock(&roots_mutex);
}

Caml_inline void caml_delete_global_root(struct skiplist * list, value * r)
{
  if (iterating_roots > 0) {
    /* We hold the roots_mutex because we are iterating */
    uintnat* p = caml_skiplist_find_ptr(list, (uintnat) r);
    if (p != NULL) {
      *p = ROOT_DELETED;
    }
  } else {
    caml_plat_lock_blocking(&roots_mutex);
    caml_skiplist_remove(list, (uintnat) r);
    caml_plat_unlock(&roots_mutex);
  }
}

/* Register a global C root of the mutable kind */

CAMLexport void caml_register_global_root(value *r)
{
  CAMLassert (((intnat) r & 3) == 0);  /* compact.c demands this (for now) */
  caml_insert_global_root(&caml_global_roots, r);
}

/* Un-register a global C root of the mutable kind */

CAMLexport void caml_remove_global_root(value *r)
{
  caml_delete_global_root(&caml_global_roots, r);
}

enum gc_root_class {
  YOUNG,
  OLD,
  UNTRACKED
};

static enum gc_root_class classify_gc_root(value v)
{
  if(!Is_block(v)) return UNTRACKED;
  if(Is_young(v)) return YOUNG;
  return OLD;
}

/* Register a global C root of the generational kind */

CAMLexport void caml_register_generational_global_root(value *r)
{
  Caml_check_caml_state();
  CAMLassert (((intnat) r & 3) == 0);  /* compact.c demands this (for now) */

  switch(classify_gc_root(*r)) {
    case YOUNG:
      caml_insert_global_root(&caml_global_roots_young, r);
      break;
    case OLD:
      caml_insert_global_root(&caml_global_roots_old, r);
      break;
    case UNTRACKED: break;
  }
}

/* Un-register a global C root of the generational kind */

CAMLexport void caml_remove_generational_global_root(value *r)
{
  switch(classify_gc_root(*r)) {
    case OLD:
      caml_delete_global_root(&caml_global_roots_old, r);
      /* Fallthrough: the root can be in the young list while actually
         being in the major heap. */
      fallthrough;
    case YOUNG:
      caml_delete_global_root(&caml_global_roots_young, r);
      break;
    case UNTRACKED: break;
  }
}

/* Modify the value of a global C root of the generational kind */

CAMLexport void caml_modify_generational_global_root(value *r, value newval)
{
  enum gc_root_class c;
  /* See PRs #4704, #607 and #8656 */
  switch(classify_gc_root(newval)) {
    case YOUNG:
      c = classify_gc_root(*r);
      if(c == OLD)
        caml_delete_global_root(&caml_global_roots_old, r);
      if(c != YOUNG)
        caml_insert_global_root(&caml_global_roots_young, r);
      break;

    case OLD:
      /* If the old class is YOUNG, then we do not need to do
         anything: It is OK to have a root in roots_young that
         suddenly points to the old generation -- the next minor GC
         will take care of that. */
      if(classify_gc_root(*r) == UNTRACKED)
        caml_insert_global_root(&caml_global_roots_old, r);
      break;

    case UNTRACKED:
      caml_remove_generational_global_root(r);
      break;
  }

  *r = newval;
}

#ifdef NATIVE_CODE

/* protected by roots_mutex */
static struct skiplist caml_dyn_globals = SKIPLIST_STATIC_INITIALIZER;

static void caml_register_dyn_global(void *v) {
  if (caml_skiplist_find_ptr(&caml_dyn_globals, (uintnat) v) != NULL) {
    const value *exn = caml_named_value("Register_dyn_global_duplicate");
    if (exn == NULL) {
      fprintf(stderr,
        "[ocaml] attempt to add duplicate in caml_dyn_globals: %p\n", v);
      abort();
    }
    caml_plat_unlock(&roots_mutex);
    caml_raise(*exn);
  }

  caml_skiplist_insert(&caml_dyn_globals, (uintnat) v, 0);
}

void caml_register_dyn_globals(void **globals, int nglobals) {
  caml_plat_lock_blocking(&roots_mutex);
  for (int i = 0; i < nglobals; i++)
    caml_register_dyn_global(globals[i]);
  caml_plat_unlock(&roots_mutex);
}

/* Logic to determine at which index within a global root to start and stop
   scanning.  [*glob_block], [*start], and [*stop] may be updated by this
   function. */
static void compute_index_for_global_root_scan(value* glob_block, int* start,
                                               int* stop)
{
  *start = 0;

  CAMLassert (Is_block(*glob_block));

  if (Scannable_val(*glob_block)) {
    if (Tag_val(*glob_block) == Infix_tag)
      *glob_block -= Infix_offset_val(*glob_block);

    if (Tag_val(*glob_block) == Closure_tag) {
      *start = Start_env_closinfo(Closinfo_val(*glob_block));
      *stop = Wosize_val(*glob_block);
    }
    else {
      *stop = Scannable_wosize_val(*glob_block);
    }
  }
  else {
    /* Set the index such that none of the block's fields will be scanned. */
    *stop = 0;
  }
}

/* The static data of the program: the global roots of the units which
   are linked statically. */
static void scan_static_globals(scanning_action f, void* fdata)
{
  for (int i = 0; caml_globals[i] != 0; i++) {
    for(value *glob = caml_globals[i]; *glob != 0; glob++) {
      value glob_block = *glob;
      int start, stop;
      compute_index_for_global_root_scan(&glob_block, &start, &stop);
      for (int j = start; j < stop; j++) {
        f(fdata, Field(glob_block, j), &Field(glob_block, j));
      }
    }
  }
}

/* Dynamic global roots (natdynlink and manual module init) */
static void scan_dyn_globals(scanning_action f, void* fdata)
{
  caml_plat_lock_blocking(&roots_mutex);
  int start, stop;
  FOREACH_SKIPLIST_ELEMENT(e, &caml_dyn_globals, {
    for(value *glob = (value *) (e->key); *glob != 0; glob++) {
      value glob_block = *glob;
      compute_index_for_global_root_scan(&glob_block, &start, &stop);
      for (int j = start; j < stop; j++) {
        f(fdata, Field(glob_block, j), &Field(glob_block, j));
      }
    }
  })
  caml_plat_unlock(&roots_mutex);
}

#endif

/* Iterate a GC scanning action over a global root list */
Caml_inline void caml_iterate_global_roots(scanning_action f,
                                           struct skiplist * rootlist,
                                           void* fdata)
{
  CAMLassert(iterating_roots > 0);
  FOREACH_SKIPLIST_ELEMENT(e, rootlist, {
      if (e->data == ROOT_DELETED) {
        caml_skiplist_remove(rootlist, e->key);
      } else {
        value * r = (value *) (e->key);
        f(fdata, *r, r);
      }
    })
}

/* Scan the global roots which C code registered */
static void scan_registered_global_roots(scanning_action f, void* fdata)
{
  caml_plat_lock_blocking(&roots_mutex);
  iterating_roots ++;
  caml_iterate_global_roots(f, &caml_global_roots, fdata);
  caml_iterate_global_roots(f, &caml_global_roots_young, fdata);
  caml_iterate_global_roots(f, &caml_global_roots_old, fdata);
  iterating_roots --;
  caml_plat_unlock(&roots_mutex);
}

/* Scan all global roots */
void caml_scan_global_roots(scanning_action f, void* fdata) {
  scan_registered_global_roots(f, fdata);
#ifdef NATIVE_CODE
  scan_static_globals(f, fdata);
  scan_dyn_globals(f, fdata);
#endif
}

/* Incremental scanning of static data by the major GC.

   The major GC marks from a snapshot of the heap, taken when marking
   starts, with the minor heaps empty. A root which the mutator can
   change without a write barrier (a stack, a register, a root which
   C code registered) has to be scanned at that moment, with all
   domains stopped.

   The static data of the program is different. Its fields are only
   ever written by [caml_initialize], which never overwrites a pointer,
   or by [caml_modify], whose write barrier darkens the value it
   overwrites, whenever marking has started and the block it writes to
   is not young. Static data is not young. So a field of static data
   which has not been scanned yet cannot lose the value that it had in
   the snapshot without that value being darkened: static data behaves
   like a block of the major heap which is always reachable, and which
   stays on the mark stack until it has been scanned.

   So the major GC does not have to scan static data when it takes the
   snapshot. It scans it afterwards, a bounded amount at a time, as
   marking work in major slices: see [mark] in major_gc.c. Marking
   cannot finish until all of it has been scanned.

   OCaml 4 did the same (see [caml_darken_all_roots_slice] there).

   Dynamic global roots are few, and are still scanned at the
   snapshot. */

/* GC tweak: zero to scan static data at the snapshot instead. Read once
   for each major cycle. */
uintnat caml_incremental_global_roots = 1;

/* Nonzero while some static data has still to be claimed for scanning
   in the current major cycle. */
static atomic_uintnat static_roots_pending = 0;

#ifdef NATIVE_CODE

/* The most root blocks, and the most fields, that one call to
   [caml_scan_some_global_roots] claims. These bound the time for which
   it holds [static_roots_mutex], and the time it then takes to scan. */
#define STATIC_ROOTS_CLAIM_BLOCKS 128
#define STATIC_ROOTS_CLAIM_FIELDS 1024

static caml_plat_mutex static_roots_mutex = CAML_PLAT_MUTEX_INITIALIZER;

/* Where the scan of static data has reached. Protected by
   [static_roots_mutex], except in [caml_global_roots_start_marking],
   which runs when all domains are stopped. */
static struct {
  int unit;        /* index in [caml_globals] */
  value *glob;     /* next entry of [caml_globals[unit]], or NULL if we
                      have not started this unit */
  int field;       /* next field of the block [*glob] to scan, or -1 if
                      we have not started this block */
  uintnat blocks;  /* root blocks claimed so far in this cycle */
  uintnat fields;  /* fields claimed so far in this cycle */
} static_roots_cursor;

#endif /* NATIVE_CODE */

/* Called at the start of marking, when all domains are stopped and
   before any of them scans roots. */
void caml_global_roots_start_marking(void)
{
#ifdef NATIVE_CODE
  CAMLassert(atomic_load_relaxed(&static_roots_pending) == 0);
  static_roots_cursor.unit = 0;
  static_roots_cursor.glob = NULL;
  static_roots_cursor.field = -1;
  static_roots_cursor.blocks = 0;
  static_roots_cursor.fields = 0;
  atomic_store_release(&static_roots_pending,
                       caml_incremental_global_roots != 0);
#endif
}

/* Scan, at the start of marking, the global roots which will not be
   scanned incrementally. All domains are stopped. One domain calls
   this, after [caml_global_roots_start_marking]. */
void caml_scan_global_roots_start_marking(scanning_action f, void* fdata)
{
  scan_registered_global_roots(f, fdata);
#ifdef NATIVE_CODE
  if (!atomic_load_acquire(&static_roots_pending))
    scan_static_globals(f, fdata);
  scan_dyn_globals(f, fdata);
#endif
}

/* Whether some static data has still to be claimed for scanning in the
   current major cycle. Marking is not complete while this is true. A
   domain which has claimed some static data has not finished marking
   until it has scanned that data. */
bool caml_global_roots_pending(void)
{
  return atomic_load_acquire(&static_roots_pending) != 0;
}

/* Claim some of the static data which has not been scanned in this
   major cycle, and scan it with [f]. Scans at most [max_work] fields
   (and at least one, if there are any), and no more than a fixed limit.
   Returns the amount of work done: the number of root blocks visited
   plus the number of fields scanned. That is zero only if no static
   data was left to claim. Several domains may call this at once. */
intnat caml_scan_some_global_roots(scanning_action f, void* fdata,
                                   intnat max_work)
{
#ifdef NATIVE_CODE
  struct { value block; int start; int stop; }
    claimed[STATIC_ROOTS_CLAIM_BLOCKS];
  int n_claimed = 0;
  intnat blocks = 0, fields = 0;

  if (!atomic_load_acquire(&static_roots_pending)) return 0;
  if (max_work > STATIC_ROOTS_CLAIM_FIELDS)
    max_work = STATIC_ROOTS_CLAIM_FIELDS;
  if (max_work < 1) max_work = 1;

  caml_plat_lock_blocking(&static_roots_mutex);
  if (atomic_load_relaxed(&static_roots_pending)) {
    int unit = static_roots_cursor.unit;
    value *glob = static_roots_cursor.glob;
    int field = static_roots_cursor.field;

    while (blocks < STATIC_ROOTS_CLAIM_BLOCKS && fields < max_work) {
      if (glob == NULL) {
        glob = caml_globals[unit];
        if (glob == NULL) {
          /* That was the last unit: everything has been claimed. */
          CAML_GC_MESSAGE(MAJOR,
                          "Claimed all static data for marking: "
                          "%"ARCH_INTNAT_PRINTF_FORMAT"u blocks, "
                          "%"ARCH_INTNAT_PRINTF_FORMAT"u fields\n",
                          static_roots_cursor.blocks + blocks,
                          static_roots_cursor.fields + fields);
          atomic_store_release(&static_roots_pending, 0);
          break;
        }
      }
      if (*glob == 0) {
        /* End of this unit */
        unit++;
        glob = NULL;
        continue;
      }
      value glob_block = *glob;
      int start, stop;
      compute_index_for_global_root_scan(&glob_block, &start, &stop);
      if (field > start) start = field; /* resume a large block */
      if (stop - start > max_work - fields) {
        /* Claim only part of this block, and resume it next time. */
        stop = start + (int)(max_work - fields);
        field = stop;
      } else {
        field = -1;
        glob++;
        blocks++;
      }
      if (stop > start) {
        claimed[n_claimed].block = glob_block;
        claimed[n_claimed].start = start;
        claimed[n_claimed].stop = stop;
        n_claimed++;
        fields += stop - start;
      }
    }
    static_roots_cursor.unit = unit;
    static_roots_cursor.glob = glob;
    static_roots_cursor.field = field;
    static_roots_cursor.blocks += blocks;
    static_roots_cursor.fields += fields;
  }
  caml_plat_unlock(&static_roots_mutex);

  for (int i = 0; i < n_claimed; i++) {
    value glob_block = claimed[i].block;
    for (int j = claimed[i].start; j < claimed[i].stop; j++) {
      f(fdata, Field(glob_block, j), &Field(glob_block, j));
    }
  }
  return blocks + fields;
#else
  return 0;
#endif
}

/* Scan global roots for a minor collection */
void caml_scan_global_young_roots(scanning_action f, void* fdata)
{
  caml_plat_lock_blocking(&roots_mutex);
  iterating_roots ++;

  caml_iterate_global_roots(f, &caml_global_roots, fdata);
  caml_iterate_global_roots(f, &caml_global_roots_young, fdata);

  /* Move young roots to old roots */
  FOREACH_SKIPLIST_ELEMENT(e, &caml_global_roots_young, {
      value * r = (value *) (e->key);
      caml_skiplist_insert(&caml_global_roots_old, (uintnat) r, 0);
    });
  caml_skiplist_empty(&caml_global_roots_young);

  iterating_roots --;
  caml_plat_unlock(&roots_mutex);
}
