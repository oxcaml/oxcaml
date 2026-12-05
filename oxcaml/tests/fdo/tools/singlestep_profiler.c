/* A minimal in-process emulator of Linux perf sampling with LBR branch stacks,
   for testing FDO profile decoding in a hardware-independent and deterministic
   way (x86-64 Linux only).

   The primitive

     external trace : append:bool -> string -> (unit -> 'a) -> 'a
       = "caml_singlestep_trace"

   runs a closure with the x86 trap flag set, single-stepping the thread and
   recording the taken branches it executes. Every LBR_DEPTH branches, a sample
   is written to the named file (truncated first unless [append]) in the format
   of "perf script -F pid,period,brstack --show-mmap-events --show-task-events":
   the pid, the period (always 1) and the branch stack, most recent branch
   first. The file starts with the mmap events of the executable's code, as
   perf records them, so that the decoder translates the addresses as it does
   those of perf:

     <pid> PERF_RECORD_MMAP2 <pid>/<pid>: [0x<start>(0x<size>) @ 0x<offset> 00:00 0 0]: r-xp <path>
     <pid> 1 0x<from>/0x<to>/P/-/-/0//NON_SPEC_CORRECT_PATH 0x<from>/0x<to>/...

   oxcaml-fdo-decode consumes this via -perf-script-output. Consecutive samples
   overlap by one branch: the decoder only uses the oldest branch of a sample
   to set up its state (the code from its target to the next branch executed
   sequentially), so every branch and every straight-line stretch between two
   branches is counted exactly once. The branches left over at the end of the
   trace form a last, shorter sample.

   Taken branches are recognized by decoding the previously executed instruction
   just enough to detect control transfers: conditional jumps have fixed
   lengths, so their fallthrough address is known, and calls, returns and
   unconditional jumps always transfer.

   Only the branches from or to OCaml code (the segments of
   [caml_code_segments]) are recorded. Those within the C runtime, libc or the
   vDSO depend on how the program was built and where it runs, and would shift
   the boundaries of the samples. The decoder sees what runs between a call into
   C and the return from it as a stretch of unannotated code.

   Only intended for testing: taking two signals per executed instruction is
   orders of magnitude slower than hardware sampling, and only the calling
   thread is traced. */

#define _GNU_SOURCE
#include <fcntl.h>
#include <link.h>
#include <signal.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <ucontext.h>
#include <unistd.h>

#include "caml/callback.h"
#include "caml/fail.h"
#include "caml/memory.h"
#include "caml/mlvalues.h"

#define TRAP_FLAG 0x100ll
#define LBR_DEPTH 16

struct entry {
  uint64_t source, target;
};


static volatile int tracing = 0;
static const char *volatile failure = NULL;
static int out_fd = -1;
static uint64_t prev_ip;
static int num_entries;
static struct entry entries[LBR_DEPTH];
/* The pid and its separating space, formatted before tracing starts. */
static char pid_prefix[24];
static size_t pid_prefix_length;

enum transfer { SEQUENTIAL, TRANSFER };

/* The bounds of the code of each OCaml module, as in runtime/startup_nat.c. */
struct segment {
  char *begin, *end;
};

extern struct segment caml_code_segments[];

static int is_ocaml_code(uint64_t pc)
{
  int i;
  for (i = 0; caml_code_segments[i].begin != NULL; i++)
    if (pc >= (uint64_t)caml_code_segments[i].begin
        && pc < (uint64_t)caml_code_segments[i].end)
      return 1;
  return 0;
}

/* How execution went from [prev] (the previously executed instruction) to
   [cur], by decoding just enough of the instruction at [prev]. Anything
   unrecognized is treated as sequential execution. */
static enum transfer transfer_kind(uint64_t prev, uint64_t cur)
{
  const uint8_t *p = (const uint8_t *)prev;
  uint8_t b0 = p[0];
  /* jcc rel8 */
  if (b0 >= 0x70 && b0 <= 0x7f) return cur != prev + 2 ? TRANSFER : SEQUENTIAL;
  /* jcc rel32 */
  if (b0 == 0x0f && p[1] >= 0x80 && p[1] <= 0x8f)
    return cur != prev + 6 ? TRANSFER : SEQUENTIAL;
  /* loop*, jrcxz */
  if (b0 >= 0xe0 && b0 <= 0xe3) return cur != prev + 2 ? TRANSFER : SEQUENTIAL;
  /* call rel */
  if (b0 == 0xe8) return TRANSFER;
  /* jmp rel */
  if (b0 == 0xe9 || b0 == 0xeb) return TRANSFER;
  /* ret */
  if (b0 == 0xc2 || b0 == 0xc3) return TRANSFER;
  /* REX prefix */
  if (b0 >= 0x40 && b0 <= 0x4f) b0 = *++p;
  /* call/jmp *r/m */
  if (b0 == 0xff) {
    uint8_t reg = (p[1] >> 3) & 7;
    if (reg >= 2 && reg <= 5) return TRANSFER;
  }
  return SEQUENTIAL;
}

static char *append_hex(char *pos, uint64_t v)
{
  char digits[16];
  int n = 0;
  if (v == 0) {
    *pos++ = '0';
    return pos;
  }
  while (v != 0) {
    digits[n++] = "0123456789abcdef"[v & 0xf];
    v >>= 4;
  }
  while (n > 0) *pos++ = digits[--n];
  return pos;
}

static void fail(const char *message)
{
  failure = message;
  tracing = 0;
}

/* Async-signal-safe: hand-rolled formatting and a plain write. */
static void write_sample(void)
{
  static char buf[sizeof(pid_prefix) + 4 + 80 * LBR_DEPTH];
  char *pos = buf;
  int i;
  memcpy(pos, pid_prefix, pid_prefix_length);
  pos += pid_prefix_length;
  *pos++ = '1';
  for (i = num_entries - 1; i >= 0; i--) { /* most recent first */
    memcpy(pos, " 0x", 3);
    pos += 3;
    pos = append_hex(pos, entries[i].source);
    memcpy(pos, "/0x", 3);
    pos += 3;
    pos = append_hex(pos, entries[i].target);
    memcpy(pos, "/P/-/-/0//NON_SPEC_CORRECT_PATH", 31);
    pos += 31;
  }
  *pos++ = '\n';
  /* The next sample starts with this one's most recent branch. */
  entries[0] = entries[num_entries - 1];
  num_entries = 1;
  {
    const char *p = buf;
    size_t len = pos - buf;
    while (len > 0) {
      ssize_t n = write(out_fd, p, len);
      if (n < 0) {
        fail("singlestep_trace: cannot write the trace");
        return;
      }
      p += n;
      len -= (size_t)n;
    }
  }
}

/* Writes an mmap event for each executable segment of the main program, the
   first object [dl_iterate_phdr] reports. */
static int write_mmap_events(struct dl_phdr_info *info, size_t size,
                             void *path)
{
  int i;
  (void)size;
  for (i = 0; i < info->dlpi_phnum; i++) {
    const ElfW(Phdr) *phdr = &info->dlpi_phdr[i];
    if (phdr->p_type == PT_LOAD && (phdr->p_flags & PF_X))
      dprintf(out_fd,
              "%sPERF_RECORD_MMAP2 %d/%d: [0x%lx(0x%lx) @ 0x%lx 00:00 0 0]: "
              "r-xp %s\n",
              pid_prefix, (int)getpid(), (int)getpid(),
              (unsigned long)(info->dlpi_addr + phdr->p_vaddr),
              (unsigned long)phdr->p_memsz, (unsigned long)phdr->p_offset,
              (const char *)path);
  }
  return 1; /* Only the main program. */
}

/* Runs after every instruction while the trap flag is set. The kernel clears
   the flag for the handler itself and restores it on return, so the handler's
   own instructions are not traced. */
static void trap_handler(int sig, siginfo_t *info, void *uctx)
{
  ucontext_t *uc = (ucontext_t *)uctx;
  uint64_t ip = (uint64_t)uc->uc_mcontext.gregs[REG_RIP];
  (void)sig;
  (void)info;
  if (!tracing) {
    uc->uc_mcontext.gregs[REG_EFL] &= ~TRAP_FLAG;
    return;
  }
  enum transfer kind = prev_ip == 0 ? SEQUENTIAL : transfer_kind(prev_ip, ip);
  if (kind != SEQUENTIAL && (is_ocaml_code(prev_ip) || is_ocaml_code(ip))) {
    entries[num_entries].source = prev_ip;
    entries[num_entries].target = ip;
    num_entries++;
  }
  prev_ip = ip;
  if (num_entries == LBR_DEPTH) {
    write_sample();
    if (!tracing) uc->uc_mcontext.gregs[REG_EFL] &= ~TRAP_FLAG;
  }
}

/* Sets the trap flag; the first trap is taken after the following
   instruction. Skips the red zone in case this gets inlined into a leaf. */
static void set_trap_flag(void)
{
  __asm__ volatile("lea -128(%%rsp), %%rsp\n\t"
                   "pushfq\n\t"
                   "orq $0x100, (%%rsp)\n\t"
                   "popfq\n\t"
                   "lea 128(%%rsp), %%rsp" ::: "memory", "cc");
}

CAMLprim value caml_singlestep_trace(value append, value path, value closure)
{
  CAMLparam3(append, path, closure);
  CAMLlocal1(result);
  struct sigaction sa;
  if (tracing) caml_invalid_argument("singlestep_trace: already tracing");
  out_fd = open(String_val(path),
                O_WRONLY | O_CREAT | (Bool_val(append) ? O_APPEND : O_TRUNC),
                0644);
  if (out_fd < 0) caml_failwith("singlestep_trace: cannot open the output file");
  pid_prefix_length =
    snprintf(pid_prefix, sizeof(pid_prefix), "%d ", (int)getpid());
  if (!Bool_val(append)) {
    char path[4096];
    ssize_t n = readlink("/proc/self/exe", path, sizeof(path) - 1);
    if (n < 0) {
      close(out_fd);
      caml_failwith("singlestep_trace: cannot find the executable");
    }
    path[n] = '\0';
    dl_iterate_phdr(write_mmap_events, path);
  }
  memset(&sa, 0, sizeof(sa));
  sigemptyset(&sa.sa_mask);
  sa.sa_flags = SA_SIGINFO | SA_RESTART | SA_ONSTACK;
  sa.sa_sigaction = trap_handler;
  sigaction(SIGTRAP, &sa, NULL);
  prev_ip = 0;
  num_entries = 0;
  failure = NULL;
  tracing = 1;
  set_trap_flag();
  result = caml_callback_exn(closure, Val_unit);
  /* The next trap clears the flag. */
  tracing = 0;
  if (failure == NULL && num_entries > 1) write_sample();
  close(out_fd);
  out_fd = -1;
  if (failure != NULL) caml_failwith((const char *)failure);
  if (Is_exception_result(result)) caml_raise(Extract_exception(result));
  CAMLreturn(result);
}
