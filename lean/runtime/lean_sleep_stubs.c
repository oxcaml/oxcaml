/******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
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
 ******************************************************************************/

/* The places where the domains of Lean's task pool sleep. Like the rest of
   the runtime, this file is for Unix only. */

/* For [check_err]. */
#define CAML_INTERNALS
#include <caml/mlvalues.h>
#include <caml/platform.h>
#include <caml/signals.h>

#include <errno.h>
#include <pthread.h>
#include <time.h>

/* Where the domains of the task pool sleep ([Lean_task_sleep]): 0 for the
   workers with nothing to run, and 1 for the domains waiting for a task. Each
   is a mutex and a condition variable, like [Mutex] and [Condition], but with a
   wait that can time out, which [Condition] does not provide. As for the locks
   of OxCaml's runtime, a failure of the threads library is a fatal error. */
#define SLEEPS 2
static pthread_mutex_t sleep_mutex[SLEEPS] =
  { PTHREAD_MUTEX_INITIALIZER, PTHREAD_MUTEX_INITIALIZER };
static pthread_cond_t sleep_cond[SLEEPS];
static pthread_once_t sleep_once = PTHREAD_ONCE_INIT;

static void sleep_init(void)
{
  pthread_condattr_t attr;
  check_err("condattr_init", pthread_condattr_init(&attr));
#if !defined(__APPLE__)
  check_err("condattr_setclock",
            pthread_condattr_setclock(&attr, CLOCK_MONOTONIC));
#endif
  for (int i = 0; i < SLEEPS; i++)
    check_err("cond_init", pthread_cond_init(&sleep_cond[i], &attr));
  check_err("condattr_destroy", pthread_condattr_destroy(&attr));
}

/* The domain is in a blocking section while it waits for the mutex, so
   that the other domains can collect in the meantime. */
CAMLprim value lean_sleep_lock(value v_which)
{
  int which = Int_val(v_which);
  int code;
  check_err("once", pthread_once(&sleep_once, sleep_init));
  caml_enter_blocking_section();
  code = pthread_mutex_lock(&sleep_mutex[which]);
  caml_leave_blocking_section();
  check_err("lock", code);
  return Val_unit;
}

CAMLprim value lean_sleep_unlock(value v_which)
{
  check_err("unlock", pthread_mutex_unlock(&sleep_mutex[Int_val(v_which)]));
  return Val_unit;
}

/* Waits, with the mutex held, until woken or until [v_nanos] nanoseconds
   have passed. A negative [v_nanos] means no time limit. No signal handler
   is run on entering the blocking section, since a handler could raise an
   exception, or need the mutex, while the mutex is held. */
CAMLprim value lean_sleep_wait(value v_which, value v_nanos)
{
  int which = Int_val(v_which);
  long nanos = Long_val(v_nanos);
  int code;
  caml_enter_blocking_section_no_pending();
  if (nanos < 0) {
    code = pthread_cond_wait(&sleep_cond[which], &sleep_mutex[which]);
  } else {
    struct timespec time;
#if defined(__APPLE__)
    time.tv_sec = nanos / 1000000000L;
    time.tv_nsec = nanos % 1000000000L;
    code = pthread_cond_timedwait_relative_np(&sleep_cond[which],
                                              &sleep_mutex[which], &time);
#else
    clock_gettime(CLOCK_MONOTONIC, &time);
    time.tv_sec += nanos / 1000000000L;
    time.tv_nsec += nanos % 1000000000L;
    if (time.tv_nsec >= 1000000000L) {
      time.tv_sec++;
      time.tv_nsec -= 1000000000L;
    }
    code = pthread_cond_timedwait(&sleep_cond[which], &sleep_mutex[which],
                                  &time);
#endif
    if (code == ETIMEDOUT) code = 0;
  }
  caml_leave_blocking_section();
  check_err("wait", code);
  return Val_unit;
}

/* To be called with the mutex held. */
CAMLprim value lean_sleep_signal(value v_which)
{
  check_err("signal", pthread_cond_signal(&sleep_cond[Int_val(v_which)]));
  return Val_unit;
}

CAMLprim value lean_sleep_broadcast(value v_which)
{
  check_err("broadcast",
            pthread_cond_broadcast(&sleep_cond[Int_val(v_which)]));
  return Val_unit;
}
