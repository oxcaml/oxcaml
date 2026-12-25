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

/* What the checks of process_checks.ml need and the unix library does not
   provide. */

/* For posix_openpt and the functions that follow it, with glibc. */
#define _XOPEN_SOURCE 600

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/mlvalues.h>

#include <errno.h>
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

/* The value of EAGAIN. */
CAMLprim value process_checks_eagain(value v_unit)
{
  (void)v_unit;
  return Val_int(EAGAIN);
}

/* Opens a new pseudo-terminal. Returns the descriptor that controls it and the
   descriptor of the terminal. A program that is executed inherits neither. */
CAMLprim value process_checks_open_terminal(value v_unit)
{
  value v_result;
  const char *name;
  int terminal;
  int controller = posix_openpt(O_RDWR | O_NOCTTY);
  (void)v_unit;
  if (controller == -1) caml_failwith(strerror(errno));
  if (grantpt(controller) == -1 || unlockpt(controller) == -1
      || (name = ptsname(controller)) == NULL
      || (terminal = open(name, O_RDWR | O_NOCTTY)) == -1)
    caml_failwith(strerror(errno));
  if (fcntl(controller, F_SETFD, FD_CLOEXEC) == -1
      || fcntl(terminal, F_SETFD, FD_CLOEXEC) == -1)
    caml_failwith(strerror(errno));
  v_result = caml_alloc_small(2, 0);
  Field(v_result, 0) = Val_int(controller);
  Field(v_result, 1) = Val_int(terminal);
  return v_result;
}
