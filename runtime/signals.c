/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*          Xavier Leroy and Damien Doligez, INRIA Rocquencourt           */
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

/* Signal handling, code common to the bytecode and native systems */

#include <signal.h>
#include <fcntl.h>
#include <errno.h>
#include <stdbool.h>
#ifndef _WIN32
#include <unistd.h>
#endif
#include "caml/config.h"
#ifdef USE_MMAP_MAP_STACK
#include <sys/mman.h>
#endif
#include "caml/alloc.h"
#include "caml/callback.h"
#include "caml/domain.h"
#include "caml/fail.h"
#include "caml/memory.h"
#include "caml/misc.h"
#include "caml/mlvalues.h"
#include "caml/platform.h"
#include "caml/signals.h"
#include "caml/sys.h"
#include "caml/memprof.h"
#include "caml/finalise.h"
#ifdef __linux__
#include <sys/auxv.h>
#include <linux/auxvec.h>
#include <sys/eventfd.h>
#endif

/* The set of pending signals (received but not yet processed).
   It is represented as a bit vector.
   Valid signal numbers range from 1 to NSIG - 1 included.
   (This is checked when we install a signal handler.)
   Signal 1 is the least significant bit of caml_pending_signals[0]. */

CAMLexport atomic_uintnat caml_pending_signals[NSIG_WORDS];

static caml_plat_mutex signal_install_mutex = CAML_PLAT_MUTEX_INITIALIZER;

/* Only used in signals_nat.c, but defined here to avoid link errors
   on bytecode builds */
uintnat caml_enable_segv_handler = 1;

/* Allow user programs to use the self-pipe trick (i.e. have a pipe/eventfd
   that becomes readable when a signal is pending, to wake event loops) */
static struct {
  _Atomic int read_fd;
  _Atomic int write_fd;
  /* [marked] is set after writing, and cleared before draining, so that
     whenever the pipe holds an undrained byte, that byte's signal is
     visible to a subsequent pending-signals scan or [marked] is set */
  _Atomic int marked;
  caml_plat_mutex setup_mutex;
} caml_selfpipe = { -1, -1, 0, CAML_PLAT_MUTEX_INITIALIZER };

static void mark_selfpipe(void)
{
  /* must be async-signal-safe */
#ifndef _WIN32
  int fd = caml_selfpipe.write_fd;
  if (fd < 0) return;
  int saved_errno = errno;
  uint64_t one = 1;
#ifdef __linux__
  if (write(fd, &one, sizeof one) < 0) { /* eventfd full: still readable */ }
#else
  if (write(fd, &one, 1) < 0) { /* pipe full: still readable */ }
#endif
  caml_selfpipe.marked = 1;
  errno = saved_errno;
#endif
}

static void clear_selfpipe(void)
{
#ifndef _WIN32
  if (!caml_selfpipe.marked) return;
  caml_selfpipe.marked = 0;
  int fd = caml_selfpipe.read_fd;
  uint64_t buf[8];
  while (read(fd, buf, sizeof buf) > 0);
#endif
}

/* Mark the fd if any signal is pending, even one masked in this thread
   (it may be handled by another thread watching the fd) */
static void mark_selfpipe_if_pending(void)
{
  if (caml_selfpipe.write_fd < 0) return;
  for (int i = 0; i < NSIG_WORDS; i++) {
    if (atomic_load_relaxed(&caml_pending_signals[i])) {
      mark_selfpipe();
      return;
    }
  }
}

CAMLprim value caml_get_signal_pending_fd(value unused)
{
#ifdef _WIN32
  caml_invalid_argument("caml_get_signal_pending_fd: not supported");
#else
  int fd = caml_selfpipe.read_fd;
  if (fd >= 0) return Val_int(fd);

  caml_plat_lock_non_blocking(&caml_selfpipe.setup_mutex);
  fd = caml_selfpipe.read_fd;
  if (fd < 0) {
#ifdef __linux__
    fd = eventfd(0, EFD_CLOEXEC | EFD_NONBLOCK);
    if (fd >= 0) {
      caml_selfpipe.write_fd = fd;
      caml_selfpipe.read_fd = fd;
    }
#else
    int pipefds[2];
    if (pipe(pipefds) == 0) {
      for (int i = 0; i < 2; i++) {
        fcntl(pipefds[i], F_SETFD, FD_CLOEXEC);
        fcntl(pipefds[i], F_SETFL, O_NONBLOCK);
      }
      caml_selfpipe.write_fd = pipefds[1];
      fd = pipefds[0];
      caml_selfpipe.read_fd = fd;
    }
#endif
  }
  caml_plat_unlock(&caml_selfpipe.setup_mutex);

  if (fd < 0) caml_sys_error(NO_ARG);
  mark_selfpipe_if_pending();
  return Val_int(fd);
#endif
}

/* Check whether there is an unblocked pending signal.
   This is relatively expensive, so only call it once we're sure there's
   at least one pending signal. */
#ifdef POSIX_SIGNALS
static bool check_pending_unblocked_signals(void)
{
  sigset_t set;
  pthread_sigmask(/* dummy */ SIG_BLOCK, NULL, &set);
  for (int i = 0; i < NSIG_WORDS; i++) {
    uintnat curr = atomic_load_relaxed(&caml_pending_signals[i]);
    if (curr == 0) continue;
    /* Scan curr for bits set */
    for (int j = 0; j < BITS_PER_WORD; j++) {
      uintnat mask = (uintnat)1 << j;
      int signo = i * BITS_PER_WORD + j + 1;
      if ((curr & mask) != 0 && !sigismember(&set, signo))
        return true;
    }
  }
  return false;
}
#endif

CAMLexport int caml_check_pending_signals(void)
{
  bool pending = false;
  for (int i = 0; i < NSIG_WORDS; i++) {
    if (atomic_load_relaxed(&caml_pending_signals[i]))
      pending = true;
  }
#ifdef POSIX_SIGNALS
  if (pending) {
    /* Do a more expensive check to see whether these signals are
       actually pending handling or are currently blocked */
    pending = check_pending_unblocked_signals();
  }
#endif
  return (int)pending;
}

/* Execute all pending signals */

CAMLexport caml_result caml_process_pending_signals_res(void)
{
  int signo;
  uintnat curr, mask ;
#ifdef POSIX_SIGNALS
  sigset_t set;
#endif

  /* Drain before checking: a signal arriving later re-marks the fd */
  clear_selfpipe();

  /* Check that there is indeed a pending signal before issuing the
      syscall in [pthread_sigmask]. */
  if (!caml_check_pending_signals())
    goto out;

#ifdef POSIX_SIGNALS
  pthread_sigmask(/* dummy */ SIG_BLOCK, NULL, &set);
#endif

  for (int i = 0; i < NSIG_WORDS; i++) {
    curr = atomic_load_relaxed(&caml_pending_signals[i]);
    if (curr == 0) goto next_word;
    /* Scan curr for bits set */
    for (int j = 0; j < BITS_PER_WORD; j++) {
      mask = (uintnat)1 << j;
      if ((curr & mask) == 0) goto next_bit;
      signo = i * BITS_PER_WORD + j + 1;
#ifdef POSIX_SIGNALS
      if (sigismember(&set, signo)) goto next_bit;
#endif
      while (! atomic_compare_exchange_strong(&caml_pending_signals[i],
                                              &curr, curr & ~mask)) {
        /* curr was refreshed, test it again */
        if (curr == 0) goto next_word;
        if ((curr & mask) == 0) goto next_bit;
      }
      caml_result result = caml_execute_signal_res(signo);
      if (caml_result_is_exception(result)) return result;
      /* curr probably changed during the evaluation of the signal handler;
         refresh it from memory */
      curr = atomic_load_relaxed(&caml_pending_signals[i]);
      if (curr == 0) goto next_word;
    next_bit: /* skip */;
    }
  next_word: /* skip */;
  }
out:
  /* Signals may remain pending, e.g. masked in this thread; keep the fd
     readable for other threads. (The exception returns above need no
     re-mark: they leave the interrupt armed, so another pass ends here.) */
  mark_selfpipe_if_pending();
  return Result_unit;
}

/* Record the delivery of a signal, and arrange for it to be processed
   as soon as possible, by playing with the allocation limit,
   processed in caml_alloc_small_dispatch. */
CAMLexport void caml_record_signal(int signal_number)
{
  unsigned int i;
  if (signal_number <= 0 || signal_number >= NSIG) return;
  i = signal_number - 1;
  atomic_fetch_or(&caml_pending_signals[i / BITS_PER_WORD],
                  (uintnat)1 << (i % BITS_PER_WORD));
  mark_selfpipe();
  /* We interrupt all domains when a signal arrives. Signals (SIGINT,
     SIGALRM...) arrive infrequently-enough that this is affordable.
     This is a strategy that makes as little assumptions as possible
     about signal-safety, threads, and domains.

     * In mixed C/OCaml applications there is no guarantee that the
       POSIX signal handler runs in an OCaml thread, so Caml_state might
       be unavailable.

     * While C11 mandates that atomic thread-local variables are
       async-signal-safe for reading, gcc does not conform and can
       allocate in corner cases involving dynamic linking. It is also
       unclear whether the OSX implementation conforms, but this might
       be a theoretical concern only.

     * The thread executing a POSIX signal handler is not necessarily
       the most ready to execute the corresponding OCaml signal handler.
       Examples:
       - Ctrl-C in the toplevel when domain 0 is stuck inside [Domain.join].
       - a thread that has just spawned, before the appropriate mask is set.
  */
  caml_interrupt_all_signal_safe();
}

/* Management of blocking sections. */

static void caml_enter_blocking_section_default(void)
{
}

static void caml_leave_blocking_section_default(void)
{
}

CAMLexport void (*caml_enter_blocking_section_hook)(void) =
   caml_enter_blocking_section_default;
CAMLexport void (*caml_leave_blocking_section_hook)(void) =
   caml_leave_blocking_section_default;

static int check_pending_actions(caml_domain_state * dom_st);

CAMLexport void caml_enter_blocking_section_no_pending(void)
{
  caml_enter_blocking_section_hook ();
  caml_bt_exit_ocaml();
  caml_release_domain_lock();
}

CAMLexport void caml_enter_blocking_section(void)
{
  if (Caml_state->in_minor_collection)
    caml_fatal_error("caml_enter_blocking_section from inside minor GC");

  /* Execute pending signal handlers until there are no more remaining.
     We check [action_pending] as it's faster than the signals check. */
  while (Caml_check_gc_interrupt(Caml_state)
    || (Caml_state->action_pending && caml_check_pending_signals())) {
    /* First reset young_limit, and set action_pending in case there
       are further async callbacks pending beyond OCaml signal
       handlers. */
    caml_handle_gc_interrupt();
    caml_get_value_or_raise_async(caml_process_pending_signals_res(), "");
  }

  /* Drop the systhreads lock */
  caml_enter_blocking_section_no_pending ();
  /* Any pending actions that happen at this point onwards can be handled by
     another thread, or by this thread upon leaving the blocking section. */
}

CAMLexport void caml_leave_blocking_section(void)
{
  int saved_errno;
  /* Save the value of errno (PR#5982). */
  saved_errno = errno;

  caml_acquire_domain_lock();
  caml_bt_enter_ocaml();
  caml_leave_blocking_section_hook ();
  Caml_check_caml_state();

  /* Some other thread may have switched [Caml_state->action_pending]
     to 0 even though there are still pending actions, e.g. a signal
     masked in the other thread.

     Another case where this is necessary (even in a single threaded
     setting) is when the blocking section unmasks a pending signal:
     If the signal is pending and masked but signals have already been
     examined by [caml_process_pending_actions], then
     [Caml_state->action_pending] is 0 but the signal needs to be
     handled at this point.

     So we force the examination of signals as soon as possible.
  */
  if (caml_check_pending_signals())
    caml_set_action_pending(Caml_state);

  errno = saved_errno;
}

static value caml_signal_handlers;

void caml_init_signal_handling(void) {
  caml_signal_handlers = caml_alloc_shr(NSIG, 0);
  for (mlsize_t i = 0; i < NSIG; i++)
    Field(caml_signal_handlers, i) = Val_unit;
  caml_register_generational_global_root(&caml_signal_handlers);
}

/* Execute a signal handler immediately */

caml_result caml_execute_signal_res(int signal_number)
{
#ifdef POSIX_SIGNALS
  sigset_t nsigs, sigs;
  /* Block the signal before executing the handler, and record in sigs
     the original signal mask */
  sigemptyset(&nsigs);
  sigaddset(&nsigs, signal_number);
  pthread_sigmask(SIG_BLOCK, &nsigs, &sigs);
#endif
  value handler = Field(caml_signal_handlers, signal_number);
  value signum = Val_int(caml_rev_convert_signal_number(signal_number));
  caml_result res = caml_callback_res(handler, signum);
#ifdef POSIX_SIGNALS
  /* Restore the original signal mask */
  pthread_sigmask(SIG_SETMASK, &sigs, NULL);
#endif
  return res;
}

/* Arrange for a garbage collection to be performed as soon as possible */

void caml_request_major_slice (int global)
{
  if (global){
    Caml_state->requested_global_major_slice = 1;
  }else{
    Caml_state->requested_major_slice = 1;
  }
  /* Beginning the mark phase requires emptying the minor heap */
  if (atomic_load_relaxed(&caml_gc_mark_phase_requested))
    Caml_state->requested_minor_gc = 1;
  caml_interrupt_self();
}

void caml_request_minor_gc (void)
{
  Caml_state->requested_minor_gc = 1;
  caml_interrupt_self();
}


/* Pending asynchronous actions (the flag [Caml_state->action_pending])
   ===

   [Caml_state->action_pending] records that an asynchronous action
   might have been delayed.

   There are two kinds of asynchronous actions:

   - Those that we execute immediately in all circumstances (STW
     interrupts, requested minor or major GC); they must never call
     OCaml code.

   - Those that run OCaml code and may raise OCaml exceptions
     (asynchronous callbacks, finalisers, memprof callbacks, forced
     systhread yield); those can be delayed, and do not run during
     allocations from C.

   Queued asynchronous actions are notified to the domain by setting
   [young_limit] to a high value, thereby making the next allocation
   fail. When this happens, all non-delayable actions are performed
   immediately. Then, the delayable actions are either all processed
   immediately, if the context is ready to run OCaml code concurrently
   and receive an asynchronous exception (in the case of an allocation
   from OCaml), or [Caml_state->action_pending] is set in order to
   record that an action of the delayable kind might be pending (in
   the case of an allocation from C, typically).

   [Caml_state->action_pending] remains set until the program calls
   [caml_process_pending_actions], [caml_leave_blocking_section], or
   it returns to OCaml. When returning to OCaml, we set again
   [Caml_state->young_limit] to a high value if
   [Caml_state->action_pending] is set, to execute asynchronous
   actions as soon as possible when back in OCaml code.

   [Caml_state->action_pending] is then reset _at the beginning_ of
   processing all actions. Hence, when a delayable action is pending,
   either [Caml_state->action_pending] is true, or there is a function
   running which is in process of executing all actions.

   In case there are two different callbacks (say, a signal and a
   finaliser) arriving at the same time, then the processing of one
   awaits the return of the other. In case of long-running callbacks,
   we may want to run the second one without waiting the end of the
   first one. We do this by provoking an additional polling every
   minor collection and every major slice. In order to guarantee a low
   latency for signals, we avoid delaying signal handlers in that case
   by calling them first.
*/

/* We assume that we have unique access to dom_st. */
CAMLexport void caml_set_action_pending(caml_domain_state * dom_st)
{
  dom_st->action_pending = 1;
}

static int check_pending_actions(caml_domain_state * dom_st)
{
  return Caml_check_gc_interrupt(dom_st) || dom_st->action_pending;
}

CAMLexport int caml_check_pending_actions(void)
{
  Caml_check_caml_state();
  return check_pending_actions(Caml_state);
}

caml_result caml_do_pending_actions_flags_res(int flags)
{
  /* 1. Non-delayable actions that do not run OCaml code. */

  /* Do any pending STW interrupt, minor collection or major slice */
  caml_handle_gc_interrupt();
  /* [young_limit] has now been reset. */

  /* 2. Delayable actions that may run OCaml code and raise OCaml
     exceptions.

     We can now clear the action_pending flag since we are going to
     execute all actions. */
  Caml_state->action_pending = 0;

  /* Call signal handlers first */
  caml_result res = caml_process_pending_signals_res();
  caml_check_async(res, "signal handler");
  if (caml_result_is_exception(res)) goto exception;

  /* Call memprof callbacks */
  res = caml_memprof_do_pending_res();
  caml_check_async(res, "memprof callback");
  if (caml_result_is_exception(res)) goto exception;

  /* Call finalisers */
  res = caml_final_do_calls_res();
  caml_check_async(res, "finaliser");
  if (caml_result_is_exception(res)) goto exception;

  /* Process external interrupts (e.g. preemptive systhread switching). By doing
     this after all other possibly exception-returning actions, we do not need
     to set the action pending flag in case a context switch happens: all
     actions have been processed at this point. */
  res = caml_process_tick_res();
  caml_check_async(res, "tick handler");
  if (caml_result_is_exception(res)) goto exception;

  /* Check for a pending preemption

     This sets up an *uninitialized* 3-word preemption continuation, so we can
     only do it if pending actions were checked from ocaml (in
     caml_garbage_collection)

     It's important that after this function is called, we don't enter the gc
     again before returning to OCaml. The continuation this allocates is
     uninitialized, and should not be promoted before being initialized.
   */
#ifdef NATIVE_CODE
  if (flags & CAML_FROM_CAML) {
    caml_domain_setup_preemption();
  }
#endif

  return Result_unit;

exception:
  /* If an exception is raised during an asynchronous callback, then
     it might be the case that we did not run all the callbacks we
     needed. Therefore, we set [Caml_state->action_pending] again in
     order to force reexamination of callbacks. */
  caml_set_action_pending(Caml_state);
  return res;
}

caml_result caml_do_pending_actions_res(void)
{
  return caml_do_pending_actions_flags_res(CAML_FROM_C);
}

value caml_do_pending_actions_flags_exn(int flags)
{
  return caml_result_get_encoded_exception(
    caml_do_pending_actions_flags_res(flags));
}

value caml_do_pending_actions_exn(void)
{
  return caml_do_pending_actions_flags_exn(CAML_FROM_C);
}

caml_result caml_process_pending_actions_with_root_flags_res(value root,
                                                             int flags)
{
  if (caml_check_pending_actions()) {
    CAMLparam1(root);
    caml_result result = caml_do_pending_actions_flags_res(flags);
    if (caml_result_is_exception(result)) CAMLreturnT(caml_result, result);
    CAMLdrop;
  }
  return Result_value(root);
}

caml_result caml_process_pending_actions_with_root_res(value root)
{
  return caml_process_pending_actions_with_root_flags_res(root, CAML_FROM_C);
}

value caml_process_pending_actions_with_root_flags_exn(value root, int flags)
{
  return caml_result_get_encoded_exception(
    caml_process_pending_actions_with_root_flags_res(root, flags));
}

value caml_process_pending_actions_with_root_exn(value root)
{
  return caml_process_pending_actions_with_root_flags_exn(root, CAML_FROM_C);
}

value caml_process_pending_actions_with_root_flags(value root, int flags)
{
  return caml_get_value_or_raise_async(
    caml_process_pending_actions_with_root_flags_res(root, flags), "");
}

CAMLprim value caml_process_pending_actions_with_root(value root)
{
  return caml_process_pending_actions_with_root_flags(root, CAML_FROM_C);
}

CAMLexport caml_result caml_process_pending_actions_res(void)
{
  if (caml_check_pending_actions()) {
    return caml_do_pending_actions_res();
  } else {
    return Result_unit;
  }
}

CAMLexport void caml_process_pending_actions_flags(int flags)
{
  caml_process_pending_actions_with_root_flags(Val_unit, flags);
}

CAMLexport void caml_process_pending_actions(void)
{
  caml_process_pending_actions_flags(CAML_FROM_C);
}

/* deprecated, but kept around for backward-compatibility */
CAMLexport value caml_process_pending_actions_exn(void)
{
  return caml_result_get_encoded_exception(
    caml_process_pending_actions_res());
}

CAMLexport value caml_process_pending_actions_flags_exn(int flags)
{
  return caml_result_get_encoded_exception(
    caml_process_pending_actions_with_root_flags_res(Val_unit, flags));
}

/* OS-independent numbering of signals */

#ifndef SIGABRT
#define SIGABRT -1
#endif
#ifndef SIGALRM
#define SIGALRM -1
#endif
#ifndef SIGFPE
#define SIGFPE -1
#endif
#ifndef SIGHUP
#define SIGHUP -1
#endif
#ifndef SIGILL
#define SIGILL -1
#endif
#ifndef SIGINT
#define SIGINT -1
#endif
#ifndef SIGKILL
#define SIGKILL -1
#endif
#ifndef SIGPIPE
#define SIGPIPE -1
#endif
#ifndef SIGQUIT
#define SIGQUIT -1
#endif
#ifndef SIGSEGV
#define SIGSEGV -1
#endif
#ifndef SIGTERM
#define SIGTERM -1
#endif
#ifndef SIGUSR1
#define SIGUSR1 -1
#endif
#ifndef SIGUSR2
#define SIGUSR2 -1
#endif
#ifndef SIGCHLD
#define SIGCHLD -1
#endif
#ifndef SIGCONT
#define SIGCONT -1
#endif
#ifndef SIGSTOP
#define SIGSTOP -1
#endif
#ifndef SIGTSTP
#define SIGTSTP -1
#endif
#ifndef SIGTTIN
#define SIGTTIN -1
#endif
#ifndef SIGTTOU
#define SIGTTOU -1
#endif
#ifndef SIGVTALRM
#define SIGVTALRM -1
#endif
#ifndef SIGPROF
#define SIGPROF -1
#endif
#ifndef SIGBUS
#define SIGBUS -1
#endif
#ifndef SIGPOLL
#define SIGPOLL -1
#endif
#ifndef SIGSYS
#define SIGSYS -1
#endif
#ifndef SIGTRAP
#define SIGTRAP -1
#endif
#ifndef SIGURG
#define SIGURG -1
#endif
#ifndef SIGXCPU
#define SIGXCPU -1
#endif
#ifndef SIGXFSZ
#define SIGXFSZ -1
#endif
#ifndef SIGIO
#define SIGIO -1
#endif
#ifndef SIGWINCH
#define SIGWINCH -1
#endif

static const int posix_signals[] = {
  SIGABRT, SIGALRM, SIGFPE, SIGHUP, SIGILL, SIGINT, SIGKILL, SIGPIPE,
  SIGQUIT, SIGSEGV, SIGTERM, SIGUSR1, SIGUSR2, SIGCHLD, SIGCONT,
  SIGSTOP, SIGTSTP, SIGTTIN, SIGTTOU, SIGVTALRM, SIGPROF, SIGBUS,
  SIGPOLL, SIGSYS, SIGTRAP, SIGURG, SIGXCPU, SIGXFSZ, SIGIO, SIGWINCH
};

CAMLexport int caml_convert_signal_number(int signo)
{
  if (signo < 0 && signo >= -(int)(sizeof(posix_signals) / sizeof(int)))
    return posix_signals[-signo-1];
  else
    return signo;
}

CAMLprim value caml_sys_convert_signal_number(value signo)
{
  return Val_int(caml_convert_signal_number(Int_val(signo)));
}

CAMLexport int caml_rev_convert_signal_number(int signo)
{
  for (int i = 0; i < (int)(sizeof(posix_signals) / sizeof(int)); i++)
    if (signo == posix_signals[i]) return -i - 1;
  return signo;
}

#ifdef __linux__
static size_t max_size_t(size_t a, size_t b)
{
  return (a > b) ? a : b;
}
#endif

CAMLprim value caml_sys_rev_convert_signal_number(value signo)
{
  return Val_int(caml_rev_convert_signal_number(Int_val(signo)));
}

void * caml_init_signal_stack(size_t* signal_stack_size)
{
#ifdef POSIX_SIGNALS
  stack_t stk;
  stk.ss_flags = 0;

#ifdef __linux__
  /* On some systems, e.g. when AMX has been enabled on certain glibc versions,
     the dynamic value of MINSIGSTKSZ might be larger than SIGSTKSZ and/or any
     compile-time MINSIGSTKSZ.  As such we compute our own SIGSTKSZ.  The
     "4 * " scaling factor matches current glibc behaviour.

     If the values the system has provided look sensible, however, we
     trust SIGSTKSZ. */
  size_t at_minsigstksz = getauxval(AT_MINSIGSTKSZ);

  if (at_minsigstksz <= MINSIGSTKSZ && MINSIGSTKSZ <= SIGSTKSZ)
    stk.ss_size = SIGSTKSZ;
  else
    stk.ss_size = max_size_t(
      SIGSTKSZ, 4 * max_size_t(MINSIGSTKSZ, at_minsigstksz));
#else
  /* Preserve existing behaviour for now. */
  stk.ss_size = SIGSTKSZ;
#endif

  /* The memory used for the alternate signal stack must not free'd before
     calling sigaltstack with SS_DISABLE. malloc/mmap is therefore used rather
     than caml_stat_alloc_noexc so that if a shutdown path erroneously fails
     to call caml_free_signal_stack then we have a memory leak rather than a
     nasty piece of undefined behaviour forced on the caller. */
#ifdef USE_MMAP_MAP_STACK
  stk.ss_sp =
    mmap(NULL, stk.ss_size, PROT_WRITE | PROT_READ,
         MAP_ANONYMOUS | MAP_PRIVATE | MAP_STACK, -1, 0);
  if (stk.ss_sp == MAP_FAILED)
    return NULL;
  if (sigaltstack(&stk, NULL) < 0) {
    munmap(stk.ss_sp, stk.ss_size);
    return NULL;
  }
#else
  stk.ss_sp = malloc(stk.ss_size);
  if (stk.ss_sp == NULL)
    return NULL;
  if (sigaltstack(&stk, NULL) < 0) {
    free(stk.ss_sp);
    return NULL;
  }
#endif /* USE_MMAP_MAP_STACK */
  *signal_stack_size = stk.ss_size;
  return stk.ss_sp;
#else
  *signal_stack_size = 0;
  return NULL;
#endif /* POSIX_SIGNALS */
}

void caml_free_signal_stack(void * signal_stack, size_t signal_stack_size)
{
#ifdef POSIX_SIGNALS
  stack_t stk, disable;
  disable.ss_flags = SS_DISABLE;
  disable.ss_sp = NULL;  /* not required but avoids a valgrind false alarm */
  disable.ss_size = signal_stack_size; /* macOS wants a valid size here */
  if (sigaltstack(&disable, &stk) < 0) {
    caml_fatal_error("Failed to reset signal stack (err %d)", errno);
  }
  /* Check whether someone else installed their own signal stack */
  if (!(stk.ss_flags & SS_DISABLE) && stk.ss_sp != signal_stack) {
    /* Re-activate their signal stack. */
    sigaltstack(&stk, NULL);
  }
  /* Memory was allocated with malloc/mmap directly (see
     caml_init_signal_stack) */
#ifdef USE_MMAP_MAP_STACK
  munmap(signal_stack, signal_stack_size);
#else
  free(signal_stack);
#endif /* USE_MMAP_MAP_STACK */
#endif /* POSIX_SIGNALS */
}

#ifdef POSIX_SIGNALS
/* This is the alternate signal stack block for domain 0 */
static void * caml_signal_stack_0 = NULL;
static size_t caml_signal_stack_0_size = 0;
#endif

void caml_init_signals(void)
{
  /* Set up alternate signal stack for domain 0 */
#ifdef POSIX_SIGNALS
  errno = 0;
  caml_signal_stack_0 = caml_init_signal_stack(&caml_signal_stack_0_size);
  if (caml_signal_stack_0 == NULL) {
    caml_fatal_error("Failed to allocate signal stack for domain 0 (errno %d)",
      errno);
  }

  /* gprof installs a signal handler for SIGPROF.
     Make it run on the alternate signal stack, to prevent segfaults. */
  {
    struct sigaction act;
    sigaction(SIGPROF, NULL, &act);
    if ((act.sa_flags & SA_SIGINFO) ||
        (act.sa_handler != SIG_IGN && act.sa_handler != SIG_DFL)) {
      /* found a handler */
      if ((act.sa_flags & SA_ONSTACK) == 0) {
        act.sa_flags |= SA_ONSTACK;
        sigaction(SIGPROF, &act, NULL);
      }
    }
  }
#endif
}

void caml_terminate_signals(void)
{
#ifdef POSIX_SIGNALS
  caml_free_signal_stack(caml_signal_stack_0, caml_signal_stack_0_size);
  caml_signal_stack_0 = NULL;
#endif
}

/* Installation of a signal handler (as per [Sys.signal]) */

static void handle_signal(int signal_number)
{
  int saved_errno;
  /* Save the value of errno (PR#5982). */
  saved_errno = errno;
#if !defined(POSIX_SIGNALS) && !defined(BSD_SIGNALS)
  signal(signal_number, handle_signal);
#endif
  caml_record_signal(signal_number);
  errno = saved_errno;
}

static int caml_set_signal_action(int signo, int action)
{
  void (*act)(int signo), (*oldact)(int signo);
#ifdef POSIX_SIGNALS
  struct sigaction sigact, oldsigact;
#endif

  switch (action) {
  case 0:  act = SIG_DFL; break;
  case 1:  act = SIG_IGN; break;
  default: act = handle_signal; break;
  }

#ifdef POSIX_SIGNALS
  sigact.sa_handler = act;
  sigemptyset(&sigact.sa_mask);
  sigact.sa_flags = SA_ONSTACK;
  if (sigaction(signo, &sigact, &oldsigact) == -1) return -1;
  oldact = oldsigact.sa_handler;
#else
  oldact = signal(signo, act);
  if (oldact == SIG_ERR) return -1;
#endif
  if (oldact == handle_signal)
    return 2;
  else if (oldact == SIG_IGN)
    return 1;
  else
    return 0;
}

CAMLprim value caml_install_signal_handler(value signal_number, value action)
{
  CAMLparam2 (signal_number, action);
  CAMLlocal2 (res, old);
  int sig, act, oldact;

  sig = caml_convert_signal_number(Int_val(signal_number));
  if (sig <= 0 || sig >= NSIG)
    caml_invalid_argument("Sys.signal: unavailable signal");
  switch(action) {
  case Val_int(0):              /* Signal_default */
    act = 0;
    break;
  case Val_int(1):              /* Signal_ignore */
    act = 1;
    break;
  default:                      /* Signal_handle */
    act = 2;
    break;
  }
  caml_plat_lock_non_blocking(&signal_install_mutex);
  /* Note: no safepoint for calling signals in this critical section */
  /* Add closure to table before installing the OS handler */
  old = Field(caml_signal_handlers, sig);
  if (Is_block(action))
    caml_modify(&Field(caml_signal_handlers, sig), Field(action, 0));
  oldact = caml_set_signal_action(sig, act);
  switch (oldact) {
  case 0:                       /* was Signal_default */
    res = Val_int(0);
    break;
  case 1:                       /* was Signal_ignore */
    res = Val_int(1);
    break;
  case 2:                       /* was Signal_handle */
    res = caml_alloc_small (1, 0);
    Field(res, 0) = old;
    break;
  default:                      /* error in caml_set_signal_action */
    goto err;
  }
  caml_plat_unlock(&signal_install_mutex);
  caml_get_value_or_raise_async(caml_process_pending_signals_res(), "");
  CAMLreturn (res);
 err:
  /* Restore the previous closure: the OS handler was not changed. */
  if (Is_block(action))
    caml_modify(&Field(caml_signal_handlers, sig), old);
  caml_plat_unlock(&signal_install_mutex);
  caml_sys_error(NO_ARG);
}
