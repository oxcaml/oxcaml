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

/* The system calls on files and descriptors that Lean's runtime needs and
   that [Unix] does not provide. Like the rest of the runtime, this file is
   for Unix only. */

#define _GNU_SOURCE
#define CAML_INTERNALS
#include <caml/mlvalues.h>
#include <caml/io.h>
#include <caml/memory.h>
#include <caml/signals.h>
#include <caml/unixsupport.h>

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <stdio.h>
#include <unistd.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <sys/types.h>
#if defined(__linux__)
#include <sys/syscall.h>
#endif

/* In the order of the constructors of [lock_operation] in [lean_handle.ml]. */
static const int lock_operation_table[] = { LOCK_UN, LOCK_SH, LOCK_EX };

/* [flock], as Lean uses it. The lock belongs to the open file, not to the
   process as with [Unix.lockf]. The call does not wait for the lock. It
   fails with [EWOULDBLOCK] if the lock is held through another open
   file. */
CAMLprim value lean_flock(value v_fd, value v_operation)
{
  int fd = Int_val(v_fd);
  int operation = lock_operation_table[Int_val(v_operation)] | LOCK_NB;
  int result;
  caml_enter_blocking_section();
  do {
    result = flock(fd, operation);
  } while (result < 0 && errno == EINTR);
  caml_leave_blocking_section();
  if (result < 0) caml_uerror("flock", Nothing);
  return Val_unit;
}

/* Renames a file atomically unless the new name is already taken, as Lean
   does. Fails with [ENOSYS] where the system has no such call. */
CAMLprim value lean_rename_if_new(value v_source, value v_target)
{
  CAMLparam2(v_source, v_target);
  char *source = caml_stat_strdup(String_val(v_source));
  char *target = caml_stat_strdup(String_val(v_target));
  int result;
  caml_enter_blocking_section();
#if defined(__APPLE__)
  result = renameatx_np(AT_FDCWD, source, AT_FDCWD, target, RENAME_EXCL);
#elif defined(__linux__) && defined(SYS_renameat2)
  /* [RENAME_NOREPLACE], which old C libraries do not define. */
  result = syscall(SYS_renameat2, AT_FDCWD, source, AT_FDCWD, target, 1);
#else
  result = -1;
  errno = ENOSYS;
#endif
  caml_leave_blocking_section();
  caml_stat_free(source);
  caml_stat_free(target);
  if (result < 0) caml_uerror("rename", v_target);
  CAMLreturn(Val_unit);
}

/* The size of the buffer that the C library gives a stream on [v_fd]. It is
   the block size of the file, or [BUFSIZ] if the block size is unknown.
   glibc also uses [BUFSIZ] if the block size is larger. */
CAMLprim value lean_stdio_buffer_size(value v_fd)
{
  struct stat st;
  long size = BUFSIZ;
  if (fstat(Int_val(v_fd), &st) == 0 && st.st_blksize > 0) {
#if defined(__APPLE__)
    size = st.st_blksize;
#else
    if (st.st_blksize < BUFSIZ) size = st.st_blksize;
#endif
  }
  return Val_long(size);
}

/* The number of bytes that an input channel has read from its descriptor
   and that have not been consumed. */
CAMLprim value lean_unread_input(value v_channel)
{
  CAMLparam1(v_channel);
  struct channel *channel = Channel(v_channel);
  intnat unread;
  caml_channel_lock(channel);
  unread = channel->max - channel->curr;
  caml_channel_unlock(channel);
  CAMLreturn(Val_long(unread));
}

/* Whether there is something to read from [v_fd], or the end of its input,
   waiting for at most [v_timeout] milliseconds. Unlike [select], [poll] works
   for a descriptor of any number. */
CAMLprim value lean_wait_readable(value v_fd, value v_timeout)
{
  struct pollfd fd;
  int result;
  fd.fd = Int_val(v_fd);
  fd.events = POLLIN;
  fd.revents = 0;
  caml_enter_blocking_section();
  do {
    result = poll(&fd, 1, Int_val(v_timeout));
  } while (result < 0 && errno == EINTR);
  caml_leave_blocking_section();
  if (result < 0) caml_uerror("poll", Nothing);
  return Val_bool(result > 0);
}
