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

/* The system calls of Lean's runtime that [Unix] does not provide.

   The first starts a child process. OxCaml's [Unix.fork] fails once a
   domain has been created, because the child could not continue running
   OxCaml code. Lean's tasks run on domains, so this call is written in C.
   [Unix.create_process] cannot change the working directory or the session
   of the child, restore its handling of signals, or report why the command
   could not be run. The child here only makes system calls between [fork]
   and [exec]. */

#define _GNU_SOURCE
#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/signals.h>

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <sys/file.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#if defined(__linux__)
#include <sys/syscall.h>
#endif

extern char **environ;

static void free_strings(char **strings)
{
  if (strings == NULL) return;
  for (char **s = strings; *s != NULL; s++) caml_stat_free(*s);
  caml_stat_free(strings);
}

/* Returns [NULL] if there is not enough memory. */
static char **strings_of_array(value array)
{
  mlsize_t n = Wosize_val(array);
  char **strings = caml_stat_calloc_noexc(n + 1, sizeof(char *));
  if (strings == NULL) return NULL;
  for (mlsize_t i = 0; i < n; i++) {
    strings[i] = caml_stat_strdup_noexc(String_val(Field(array, i)));
    if (strings[i] == NULL) {
      free_strings(strings);
      return NULL;
    }
  }
  return strings;
}

/* Creates a pipe whose ends are closed by [exec]. Without [pipe2], there is
   a moment before the ends are marked close-on-exec. The lock held by the
   caller prevents any other child from being created at that moment. */
static int report_pipe(int fds[2])
{
#ifdef HAS_PIPE2
  return pipe2(fds, O_CLOEXEC);
#else
  if (pipe(fds) < 0) return -1;
  if (fcntl(fds[0], F_SETFD, FD_CLOEXEC) < 0
      || fcntl(fds[1], F_SETFD, FD_CLOEXEC) < 0) {
    int error = errno;
    close(fds[0]);
    close(fds[1]);
    errno = error;
    return -1;
  }
  return 0;
#endif
}

/* Tells the parent why the child could not run the command, and exits. */
static void report_failure(int report, int error)
{
  const char *bytes = (const char *)&error;
  size_t left = sizeof(error);
  while (left > 0) {
    ssize_t n = write(report, bytes, left);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0) break;
    bytes += n;
    left -= (size_t)n;
  }
  _exit(127);
}

static void child(const char *cmd, char **argv, char **env, const char *cwd,
                  const int *fds, int new_session, int report)
{
  int from[3];
  sigset_t no_signals;
  /* A descriptor below 3 that is not already in its place (the runtime
     connects closed standard streams to the null device, but a client may
     close them later) would be overwritten before it is used. */
  if (report < 3) {
    int moved = fcntl(report, F_DUPFD_CLOEXEC, 3);
    if (moved < 0) report_failure(report, errno);
    report = moved;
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
  if (new_session && setsid() < 0) goto failed;
  /* As in Lean, the child starts with the default action for every signal
     and with no signal blocked, whatever this process ignores or blocks.
     The signals from 32 are left alone, as the C library uses some of
     them. */
  for (int n = 1; n < 32; n++) {
    if (n != SIGKILL && n != SIGSTOP && signal(n, SIG_DFL) == SIG_ERR)
      goto failed;
  }
  sigemptyset(&no_signals);
  if (sigprocmask(SIG_SETMASK, &no_signals, NULL) < 0) goto failed;
  if (env != NULL) environ = env;
  execvp(cmd, argv);
failed:
  report_failure(report, errno);
}

/* [fds] are the standard input, output and error of the child. Returns the
   process identifier, or the negation of [errno] if the child could not be
   created or could not run the command.

   The caller holds a lock that prevents other domains from creating a pipe
   or a child in the meantime (see [spawn] in [lean_io.ml]). Everything is
   first copied off the OxCaml heap, so that the other domains can run while
   this one waits for the child to report. Nothing here raises, so the
   copies are always freed. */
CAMLprim value lean_spawn_process(value v_cmd, value v_argv, value v_env,
                                  value v_cwd, value v_fds,
                                  value v_new_session)
{
  char *cmd = caml_stat_strdup_noexc(String_val(v_cmd));
  char **argv = strings_of_array(v_argv);
  char **env =
    Is_block(v_env) ? strings_of_array(Field(v_env, 0)) : NULL;
  char *cwd =
    Is_block(v_cwd)
    ? caml_stat_strdup_noexc(String_val(Field(v_cwd, 0))) : NULL;
  int new_session = Bool_val(v_new_session);
  int fds[3];
  int report[2];
  int error = 0;
  pid_t pid = -1;
  for (int i = 0; i < 3; i++) fds[i] = Int_val(Field(v_fds, i));
  if (cmd == NULL || argv == NULL || (Is_block(v_env) && env == NULL)
      || (Is_block(v_cwd) && cwd == NULL)) {
    error = ENOMEM;
  } else if (report_pipe(report) < 0) {
    error = errno;
  } else {
    sigset_t most_signals, old_signals;
    /* Most signals are blocked across [fork], as libuv does, so that no
       handler of this process runs in the child before the child has
       restored the default actions. The signals that report a fault in the
       program itself are not blocked. */
    sigfillset(&most_signals);
    sigdelset(&most_signals, SIGTRAP);
    sigdelset(&most_signals, SIGSEGV);
    sigdelset(&most_signals, SIGBUS);
    sigdelset(&most_signals, SIGILL);
    sigdelset(&most_signals, SIGSYS);
    sigdelset(&most_signals, SIGABRT);
    pthread_sigmask(SIG_BLOCK, &most_signals, &old_signals);
    pid = fork();
    if (pid == 0)
      child(cmd, argv, env, cwd, fds, new_session, report[1]);
    if (pid < 0) error = errno;
    pthread_sigmask(SIG_SETMASK, &old_signals, NULL);
    close(report[1]);
    if (pid > 0) {
      char *bytes = (char *)&error;
      size_t got = 0;
      ssize_t n = 0;
      /* No signal handler is run on entering the blocking section, so
         nothing is raised. */
      caml_enter_blocking_section_no_pending();
      /* Reaching the end of the pipe with nothing read means that [exec]
         succeeded. */
      while (got < sizeof(error)) {
        n = read(report[0], bytes + got, sizeof(error) - got);
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) break;
        got += (size_t)n;
      }
      if (n < 0) {
        /* Whether the command is running is unknown, so the child is
           killed. */
        error = errno;
        kill(pid, SIGKILL);
      } else if (got > 0 && got < sizeof(error)) {
        /* The child exited without reporting why. */
        error = EIO;
      } else if (got == 0) {
        error = 0;
      }
      if (error != 0) {
        while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) { }
      }
      caml_leave_blocking_section();
    }
    close(report[0]);
  }
  if (cmd != NULL) caml_stat_free(cmd);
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

/* The other system calls. */

/* [flock], as Lean uses it. The lock belongs to the open file, not to the
   process as with [Unix.lockf]. [v_operation] is 0 to unlock, 1 for a shared
   lock and 2 for an exclusive one. If [v_wait] is true, the call waits for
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

/* Renames a file atomically unless the new name is already taken, as Lean
   does. Returns zero, or the negation of [errno], which is [ENOSYS] where the
   system has no such call. */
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

/* Whether there is something to read from [v_fd], or the end of its input,
   waiting for at most [v_timeout] milliseconds. Unlike [select], [poll] works
   for a descriptor of any number. Returns 1 if there is, 0 if not, or the
   negation of [errno]. */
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
  result = result < 0 ? -errno : result > 0;
  caml_leave_blocking_section();
  return Val_long(result);
}

/* Whether the child [v_pid] has exited, waiting for it to exit if [v_block].
   Its exit status is left for [waitpid] to collect. Until then the child
   remains a zombie, whose identifier is not given to another process.
   Returns 1 if the child has exited, 0 if not, or the negation of [errno]. */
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

/* Where the domains of the task pool sleep ([Lean_task]): 0 for the workers
   with nothing to run, and 1 for the domains waiting for a task. Each is a
   mutex and a condition variable, like [Mutex] and [Condition], but with a
   wait that can time out, which [Condition] does not provide. */
#define SLEEPS 2
static pthread_mutex_t sleep_mutex[SLEEPS] =
  { PTHREAD_MUTEX_INITIALIZER, PTHREAD_MUTEX_INITIALIZER };
static pthread_cond_t sleep_cond[SLEEPS];
static pthread_once_t sleep_once = PTHREAD_ONCE_INIT;

static void sleep_init(void)
{
  pthread_condattr_t attr;
  pthread_condattr_init(&attr);
#if !defined(__APPLE__)
  pthread_condattr_setclock(&attr, CLOCK_MONOTONIC);
#endif
  for (int i = 0; i < SLEEPS; i++) pthread_cond_init(&sleep_cond[i], &attr);
  pthread_condattr_destroy(&attr);
}

/* The domain is in a blocking section while it waits for the mutex, so
   that the other domains can collect in the meantime. */
CAMLprim value lean_sleep_lock(value v_which)
{
  int which = Int_val(v_which);
  pthread_once(&sleep_once, sleep_init);
  caml_enter_blocking_section();
  pthread_mutex_lock(&sleep_mutex[which]);
  caml_leave_blocking_section();
  return Val_unit;
}

CAMLprim value lean_sleep_unlock(value v_which)
{
  pthread_mutex_unlock(&sleep_mutex[Int_val(v_which)]);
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
  caml_enter_blocking_section_no_pending();
  if (nanos < 0) {
    pthread_cond_wait(&sleep_cond[which], &sleep_mutex[which]);
  } else {
    struct timespec time;
#if defined(__APPLE__)
    time.tv_sec = nanos / 1000000000L;
    time.tv_nsec = nanos % 1000000000L;
    pthread_cond_timedwait_relative_np(&sleep_cond[which],
                                       &sleep_mutex[which], &time);
#else
    clock_gettime(CLOCK_MONOTONIC, &time);
    time.tv_sec += nanos / 1000000000L;
    time.tv_nsec += nanos % 1000000000L;
    if (time.tv_nsec >= 1000000000L) {
      time.tv_sec++;
      time.tv_nsec -= 1000000000L;
    }
    pthread_cond_timedwait(&sleep_cond[which], &sleep_mutex[which], &time);
#endif
  }
  caml_leave_blocking_section();
  return Val_unit;
}

/* To be called with the mutex held. */
CAMLprim value lean_sleep_signal(value v_which)
{
  pthread_cond_signal(&sleep_cond[Int_val(v_which)]);
  return Val_unit;
}

CAMLprim value lean_sleep_broadcast(value v_which)
{
  pthread_cond_broadcast(&sleep_cond[Int_val(v_which)]);
  return Val_unit;
}

/* The time in nanoseconds on a monotonic clock, like C++'s [steady_clock],
   as an unsigned 64-bit number. */
CAMLprim int64_t lean_monotonic_nanos(value v_unit)
{
  struct timespec time;
  (void)v_unit;
  if (clock_gettime(CLOCK_MONOTONIC, &time) < 0) {
    char message[128];
    snprintf(message, sizeof(message), "clock_gettime (CLOCK_MONOTONIC): %s",
             strerror(errno));
    caml_failwith(message);
  }
  return (int64_t)((uint64_t)time.tv_sec * 1000000000u
                   + (uint64_t)time.tv_nsec);
}

CAMLprim value lean_monotonic_nanos_bytecode(value v_unit)
{
  return caml_copy_int64(lean_monotonic_nanos(v_unit));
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
