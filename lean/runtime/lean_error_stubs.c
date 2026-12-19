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

/* The error codes of the system, for [Lean_io_error]. Like the rest of the
   runtime, this file is for Unix only. */

#include <caml/alloc.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>

#include <errno.h>

/* The [Unix.error] for a value of [errno], as [Unix] converts it. */
CAMLprim value lean_unix_error_of_code(value v_code)
{
  return caml_unix_error_of_code(Int_val(v_code));
}

/* The value of [errno] for a [Unix.error]. */
CAMLprim value lean_code_of_unix_error(value v_error)
{
  return Val_int(caml_unix_code_of_unix_error(v_error));
}

#ifndef ETXTBSY
#define ETXTBSY (-1)
#endif
#ifndef ENOMSG
#define ENOMSG (-1)
#endif
#ifndef EIDRM
#define EIDRM (-1)
#endif
#ifndef EUNATCH
#define EUNATCH (-1)
#endif
#ifndef ENOSTR
#define ENOSTR (-1)
#endif
#ifndef ENODATA
#define ENODATA (-1)
#endif
#ifndef ETIME
#define ETIME (-1)
#endif
#ifndef ENOSR
#define ENOSR (-1)
#endif
#ifndef ENONET
#define ENONET (-1)
#endif
#ifndef ENOLINK
#define ENOLINK (-1)
#endif
#ifndef EPROTO
#define EPROTO (-1)
#endif
#ifndef EBADMSG
#define EBADMSG (-1)
#endif
#ifndef EILSEQ
#define EILSEQ (-1)
#endif
#ifndef EREMOTEIO
#define EREMOTEIO (-1)
#endif
#ifndef ECANCELED
#define ECANCELED (-1)
#endif

/* The errors that Lean describes and for which [Unix.error] has no
   constructor, in the order of the constructors of [extra_error] in
   [lean_io_error.ml]. */
static const int extra_error_table[] = {
  ETXTBSY, ENOMSG, EIDRM, EUNATCH, ENOSTR, ENODATA, ETIME, ENOSR, ENONET,
  ENOLINK, EPROTO, EBADMSG, EILSEQ, EREMOTEIO, ECANCELED
};

/* The [extra_error] for a value of [errno], if there is one. */
CAMLprim value lean_extra_error_of_code(value v_code)
{
  int code = Int_val(v_code);
  int size = sizeof(extra_error_table) / sizeof(int);
  if (code < 0) return Val_none;
  for (int i = 0; i < size; i++) {
    if (extra_error_table[i] == code) return caml_alloc_some(Val_int(i));
  }
  return Val_none;
}
