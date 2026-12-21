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

/* Facts about the platform and the running program that Lean's runtime
   reports and that neither [Unix] nor the standard library provides. Like
   the rest of the runtime, this file is for Unix only. */

/* For the definition of [struct stack_info] and for [caml_time_counter]. */
#define CAML_INTERNALS
#include <caml/alloc.h>
#include <caml/domain_state.h>
#include <caml/fail.h>
#include <caml/fiber.h>
#include <caml/mlvalues.h>
#include <caml/osdeps.h>

#include <errno.h>
#include <stdio.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

/* The time in nanoseconds since the start of 1970, like C++'s
   [system_clock]. [Unix.gettimeofday] is only precise to a microsecond. */
CAMLprim int64_t lean_realtime_nanos(value v_unit)
{
  struct timespec time;
  (void)v_unit;
  if (clock_gettime(CLOCK_REALTIME, &time) < 0) {
    char message[128];
    snprintf(message, sizeof(message), "clock_gettime (CLOCK_REALTIME): %s",
             strerror(errno));
    caml_failwith(message);
  }
  return (int64_t)time.tv_sec * 1000000000 + (int64_t)time.tv_nsec;
}

CAMLprim value lean_realtime_nanos_bytecode(value v_unit)
{
  return caml_copy_int64(lean_realtime_nanos(v_unit));
}

/* The time in nanoseconds on a monotonic clock, like C++'s [steady_clock],
   as an unsigned 64-bit number. */
CAMLprim int64_t lean_monotonic_nanos(value v_unit)
{
  (void)v_unit;
  return (int64_t)caml_time_counter();
}

CAMLprim value lean_monotonic_nanos_bytecode(value v_unit)
{
  return caml_copy_int64(lean_monotonic_nanos(v_unit));
}

/* The number of processors that are online, like C++'s
   [std::thread::hardware_concurrency], or 0 if it is unknown. Unlike
   [Domain.recommended_domain_count], it does not depend on the processors
   that the process is allowed to run on. */
CAMLprim value lean_online_processors(value v_unit)
{
  long count = sysconf(_SC_NPROCESSORS_ONLN);
  (void)v_unit;
  return Val_long(count > 0 ? count : 0);
}

/* The number that the runtime gave to the stack on which the calling OxCaml
   code runs. Each fiber has a stack, which keeps its number when the fiber
   continues in another domain and when the stack is enlarged. Code that
   does not run in a fiber runs on the stack of its domain. No two stacks
   have the same number, and no number is negative. */
CAMLprim value lean_current_stack(value v_unit)
{
  (void)v_unit;
  return Val_long(Caml_state->current_stack->id);
}

/* A number that identifies the system thread that runs the calling OxCaml
   code, among the threads that exist at present: the address of a variable
   of that thread. The threads of a domain (the [Thread] library) are system
   threads, and a fiber runs on the thread of the code that resumes it. */
CAMLprim value lean_current_thread(value v_unit)
{
  static CAMLthread_local char in_this_thread;
  (void)v_unit;
  return Val_long((intnat)&in_this_thread);
}

/* Whether Lean's runtime prints backtraces on this platform. It does where
   the C library provides [backtrace]. OxCaml code cannot tell which C
   library is in use. */
CAMLprim value lean_supports_backtrace(value v_unit)
{
  (void)v_unit;
#if defined(__GLIBC__) || defined(__APPLE__)
  return Val_true;
#else
  return Val_false;
#endif
}
