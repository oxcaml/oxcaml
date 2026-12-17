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


/* Starts a child process.

   This is in C because OxCaml's [Unix.fork] refuses to work once a domain
   has been created, as the child could not go on running OxCaml code, and
   Lean's tasks run on domains. [Unix.create_process] cannot change the
   working directory or the session of the child, restore its handling of
   [SIGPIPE], or tell why the command could not be run. The child here only
   makes system calls between [fork] and [exec]. */

#define _GNU_SOURCE
#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/signals.h>

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <time.h>
#include <unistd.h>
#include <sys/file.h>
#include <sys/types.h>
#include <sys/wait.h>
#if defined(__linux__)
#include <sys/syscall.h>
#endif

extern char **environ;

static char **strings_of_array(value array)
{
  mlsize_t n = Wosize_val(array);
  char **strings = caml_stat_alloc((n + 1) * sizeof(char *));
  for (mlsize_t i = 0; i < n; i++)
    strings[i] = caml_stat_strdup(String_val(Field(array, i)));
  strings[n] = NULL;
  return strings;
}

static void free_strings(char **strings)
{
  if (strings == NULL) return;
  for (char **s = strings; *s != NULL; s++) caml_stat_free(*s);
  caml_stat_free(strings);
}

/* A pipe whose ends are closed by [exec]. Without [pipe2] there is a moment
   when they are not: the caller's lock keeps any other child from being
   made then. */
static int report_pipe(int fds[2])
{
#ifdef HAS_PIPE2
  return pipe2(fds, O_CLOEXEC);
#else
  if (pipe(fds) < 0) return -1;
  fcntl(fds[0], F_SETFD, FD_CLOEXEC);
  fcntl(fds[1], F_SETFD, FD_CLOEXEC);
  return 0;
#endif
}

static void child(const char *cmd, char **argv, char **env, const char *cwd,
                  const int *fds, int new_session, int report)
{
  int error;
  int from[3];
  /* A descriptor below 3 that is not already in its place (the parent may
     have closed its own standard streams) would be overwritten before it
     is used. */
  if (report < 3) {
    report = fcntl(report, F_DUPFD_CLOEXEC, 3);
    if (report < 0) _exit(127);
  }
  for (int i = 0; i < 3; i++) {
    from[i] = fds[i];
    if (fds[i] < 3 && fds[i] != i) {
      from[i] = fcntl(fds[i], F_DUPFD_CLOEXEC, 3);
      if (from[i] < 0) goto failed;
    }
  }
  for (int i = 0; i < 3; i++) {
    if (from[i] != i) {
      if (dup2(from[i], i) < 0) goto failed;
    } else if (fcntl(i, F_SETFD, 0) < 0) {
      goto failed;
    }
  }
  if (cwd != NULL && chdir(cwd) < 0) goto failed;
  if (new_session) setsid();
  signal(SIGPIPE, SIG_DFL);
  if (env != NULL) environ = env;
  execvp(cmd, argv);
failed:
  error = errno;
  if (write(report, &error, sizeof(error)) < 0) _exit(127);
  _exit(127);
}

/* [fds] are the standard input, output and error of the child. Returns the
   process identifier, or the negation of [errno] if the child could not be
   created or could not run the command.

   The caller holds a lock that keeps other domains from making a pipe or a
   child meanwhile (see [spawn] in [lean_io.ml]). Everything is copied off
   the OxCaml heap first, so that the other domains run while this one waits
   to hear from the child. */
CAMLprim value lean_spawn_process(value v_cmd, value v_argv, value v_env,
                                  value v_cwd, value v_fds,
                                  value v_new_session)
{
  char *cmd = caml_stat_strdup(String_val(v_cmd));
  char **argv = strings_of_array(v_argv);
  char **env =
    Is_block(v_env) ? strings_of_array(Field(v_env, 0)) : NULL;
  char *cwd =
    Is_block(v_cwd) ? caml_stat_strdup(String_val(Field(v_cwd, 0))) : NULL;
  int new_session = Bool_val(v_new_session);
  int fds[3];
  int report[2];
  int error = 0;
  pid_t pid = -1;
  for (int i = 0; i < 3; i++) fds[i] = Int_val(Field(v_fds, i));
  if (report_pipe(report) < 0) {
    error = errno;
  } else {
    pid = fork();
    if (pid == 0)
      child(cmd, argv, env, cwd, fds, new_session, report[1]);
    if (pid < 0) error = errno;
    close(report[1]);
    if (pid > 0) {
      ssize_t n;
      /* No signal handler is run on the way in, so nothing is raised. */
      caml_enter_blocking_section_no_pending();
      do {
        n = read(report[0], &error, sizeof(error));
      } while (n < 0 && errno == EINTR);
      if (n != (ssize_t)sizeof(error)) error = 0;
      if (error != 0) {
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) { }
      }
      caml_leave_blocking_section();
    }
    close(report[0]);
  }
  caml_stat_free(cmd);
  free_strings(argv);
  free_strings(env);
  if (cwd != NULL) caml_stat_free(cwd);
  return Val_long(error != 0 ? -(long)error : (long)pid);
}

CAMLprim value lean_spawn_process_bytecode(value *argv, int argn)
{
  (void)argn;
  return lean_spawn_process(argv[0], argv[1], argv[2], argv[3], argv[4],
                            argv[5]);
}

/* The other system calls of Lean's runtime that [Unix] does not have. */

/* [flock], as Lean uses it: the lock belongs to the open file, not to the
   process as that of [Unix.lockf] does. [v_operation] is 0 to unlock, 1 for
   a shared lock and 2 for an exclusive one; with [v_wait] the call waits for
   the lock. Returns zero, or the negation of [errno]. */
CAMLprim value lean_flock(value v_fd, value v_operation, value v_wait)
{
  int fd = Int_val(v_fd);
  int operation =
    Int_val(v_operation) == 0 ? LOCK_UN
    : Int_val(v_operation) == 1 ? LOCK_SH : LOCK_EX;
  int result;
  if (!Bool_val(v_wait)) operation |= LOCK_NB;
  caml_enter_blocking_section();
  do {
    result = flock(fd, operation);
  } while (result < 0 && errno == EINTR);
  result = result < 0 ? -errno : 0;
  caml_leave_blocking_section();
  return Val_long(result);
}

/* Renames a file unless something has the new name, atomically, as Lean
   does. Returns zero, or the negation of [errno]: [ENOSYS] where the system
   has no such call. */
CAMLprim value lean_rename_if_new(value v_source, value v_target)
{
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
  result = result < 0 ? -errno : 0;
  caml_leave_blocking_section();
  caml_stat_free(source);
  caml_stat_free(target);
  return Val_long(result);
}

/* Whether the child [v_pid] has exited, waiting for it to if [v_block]. Its
   exit status is left for [waitpid] to collect: until then, the child stays
   a zombie, whose identifier is not given to another process. Returns 1 if
   the child has exited, 0 if not, or the negation of [errno]. */
CAMLprim value lean_child_exited(value v_pid, value v_block)
{
  pid_t pid = Int_val(v_pid);
  int options = WEXITED | WNOWAIT | (Bool_val(v_block) ? 0 : WNOHANG);
  siginfo_t info;
  int result;
  caml_enter_blocking_section();
  do {
    /* With [WNOHANG], [si_pid] stays zero if the child has not exited. */
    info.si_pid = 0;
    result = waitid(P_PID, pid, &info, options);
  } while (result < 0 && errno == EINTR);
  result = result < 0 ? -errno : info.si_pid != 0;
  caml_leave_blocking_section();
  return Val_long(result);
}

/* Nanoseconds of a clock that is never set, as C++'s [steady_clock] is. */
CAMLprim value lean_monotonic_nanos(value v_unit)
{
  struct timespec time;
  (void)v_unit;
  clock_gettime(CLOCK_MONOTONIC, &time);
  return Val_long((long)time.tv_sec * 1000000000L + time.tv_nsec);
}

/* Whether Lean's runtime prints backtraces here: it does where the C library
   has [backtrace], and OxCaml code cannot tell which C library this is. */
CAMLprim value lean_supports_backtrace(value v_unit)
{
  (void)v_unit;
#if defined(__GLIBC__) || defined(__APPLE__)
  return Val_true;
#else
  return Val_false;
#endif
}
