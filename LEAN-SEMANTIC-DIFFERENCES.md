# Where Lean code compiled by OxCaml behaves differently

Lean code compiled by `ocamlopt` should behave as it does when compiled by
Lean's own compiler. This file lists the cases where it does not, and where
this cannot yet be fixed. Most of them follow from one fact: Lean values
are ordinary OxCaml blocks, managed by OxCaml's garbage collector, with no
reference counts. Within each section, the most important differences come
first.

Features that are not supported at all, such as the elaborator and C code
written against `lean.h`, are listed in `LEAN-USER-GUIDE.md`, not here.

## No reference counts

- **Handles.** A handle that the program drops is closed some time after
  the drop, whereas Lean closes it at the drop. Closing the handle releases
  its file lock, and lets a child see the end of its input. Writes are
  flushed immediately.
  - Closing a dropped handle takes two steps. First, a collection finds the
    handle unreachable. Then its descriptor is closed, either by the domain
    that created the handle, when that domain next runs its finalisers, or
    by a sweep of the open handles that the runtime performs after a
    collection.
  - The runtime forces a collection when it runs out of file descriptors,
    and when `lock` or `tryLock` finds a lock held while another handle of
    the program holds a lock. While a pipe to a child's input or a file
    lock is open, it also forces collections from time to time when it
    waits for, reads from or polls a child.
  - There is no bound on the time before a drop takes effect. Until it
    does, another process that waits for such a lock, or a child that waits
    for the end of such an input, keeps waiting.
  - A wait for a child that began while no such pipe or lock was open
    forces no collections, even if a lock is taken later.
- **`getLine` on input that does not block.** When only part of a line has
  arrived, `getLine` fails with the "try again" error, and a later call
  returns the whole line. In Lean, every later `getLine` on that stream
  fails too. A line longer than the channel's buffer (64 KiB) that has only
  partly arrived is returned in parts. If a part ends in the middle of a
  character, that character becomes U+FFFD.
- **Standard output that does not block.** When standard output is
  non-blocking and full, a read from standard input fails with the "try
  again" error, because the runtime flushes standard output first. Lean
  performs the read. Output that could not be written when a child was
  started stays in the buffer and is written later. Lean drops it when the
  child inherits standard output.
- **Dropped tasks.** A task created by `Task.spawn`, `Task.map` or
  `Task.bind` still runs when nothing refers to it. Lean discards such a
  task if it is queued, and asks it to cancel if it is running. A task
  created by `IO.asTask` or the other `IO` functions runs to completion in
  both.
- **Dropped promises.** A promise that is dropped unresolved resolves to
  `none` some time after the drop. In Lean, it resolves at the drop. Two
  separate steps must happen first, and neither is bounded in time.
  - A collection must find the promise unreachable.
  - A domain must then resolve the promise, which runs its callbacks. This
    is done by a domain that waits for a task while it holds no reference
    being modified and forces no thunk, by an idle worker, or at the end of
    the program.

  Collections come from four sources:
  - the program's own allocation;
  - a domain that waits for a task while some promise is unresolved, with
    at most one such collection at a time, at a rate that falls from a
    hundred a second to one a second;
  - the runtime, when it runs out of descriptors or waits for a child or a
    lock (these collections find dropped promises but do not resolve them);
  - the end of the program, whose first and last collections follow no
    schedule.

  A program that polls (`IO.hasFinished`, `IO.Promise.isResolved`) or
  sleeps instead of waiting sees a dropped promise resolved only when its
  own allocation causes a collection and a wait or a worker then resolves
  the promise, which may never happen. The same applies to a callback that
  polls for another dropped promise, if that promise is found after the
  callback's own promise has been resolved. The synchronous callbacks
  (`sync := true`) of a dropped promise run on the stack of the waiting
  domain, so a wait made inside `IO.Ref.modify`, or while a thunk is being
  forced, leaves them for later. A promise that is still reachable from
  something that is kept is not dropped.
- **Array updates.** An `Array`, `ByteArray` or `FloatArray` is never
  updated in place. It is an immutable tree, and an update creates a new
  array that shares most of the tree with the old one. The results are the
  same as Lean's, but the cost is not.
  - An update of one element (`set`, `push`, `pop`, `swap`) and
    `ByteArray.shrink` take time proportional to the logarithm of the size,
    and allocate, whether or not the old array is used again. In Lean they
    take constant time when the reference count is one, and copy the array
    otherwise.
  - Operations on many elements (`append`, `extract`, `copySlice`) take
    time proportional to the number of elements, as in Lean.
  - Whether two arrays are physically the same object after an update also
    differs.
  - Strings are never updated in place.
- **Elements of arrays.** An array keeps its own elements alive, and
  nothing else. An element that was replaced or popped is released when the
  last array that still contains it is collected. This happens when the
  collector runs, not at the update as in Lean. A promise or a handle whose
  last reference was such an element is therefore treated as described in
  "Dropped promises" and "Handles" above.
- **Capacities.** `Array.emptyWithCapacity`, `ByteArray.emptyWithCapacity`
  and similar functions reserve nothing. A capacity that Lean could not
  allocate, but that is a possible size of an array, is therefore accepted.
- **Exclusivity.** `isExclusiveUnsafe` is false for every object that is
  not a scalar, whereas Lean returns whether the reference count is one.
  `dbgTraceIfShared` never prints anything. The `LEAN_ABORT_ON_NONLINEAR`
  checks are not implemented.
- **`Runtime.forget` and `hold`** do nothing. `markMultiThreaded` and
  `markPersistent` both mark the value as shared.

## Object identity

- **Addresses.** `ptrAddrUnsafe` returns eight times a counter value that
  is assigned to the object the first time that the object is queried.
  The result is stable for the lifetime of the object and is never reused,
  but it is not an address and is unrelated to allocation order. Hashes
  computed from it differ numerically from Lean's.
- **Scalars.** OxCaml integers have 63 bits. A `Nat` from 2^62 to
  2^63 - 1 is therefore a block here and a scalar in Lean. An `Int` beyond
  32 bits that fits in 63 bits with its sign is a scalar here and a block
  in Lean. Arithmetic is the same, but `isScalar` and identity on such
  values differ.
- **`ShareCommon.shareCommon`** returns the same object for a constructor
  or an array whose subterms need no sharing, whereas Lean always creates a
  new one. It shares equal strings regardless of their capacities, whereas
  Lean only shares strings of the same capacity. A value with one field that
  contains an unfinished task is returned unchanged and not traversed, as a
  promise is, because the two look the same here. Two equal structures with
  a `Float32` field may be left as distinct objects, because the unused
  half of the field's word can differ.
- **Budgeted equality on `Expr`.** `eqvBudgeted` and `equalBudgeted` cache
  subterms by depth, where Lean uses the reference count. They can
  therefore return `undef` where Lean returns a definite answer, or the
  reverse.

## Compilation

- **Initialisation order.** As with OxCaml units, modules are initialised
  in link order. Lean's library modules come first, in a fixed order that
  depends only on which of them are present and on their dependencies. The
  program's own modules follow, in command-line order. A module is always
  initialised after those of its imports, direct or indirect, that it
  refers to or that have `initialize` declarations. Lean initialises the
  imports of each module in the order in which they are written. Two
  modules, neither of which imports the other, may therefore be
  initialised in the opposite order here. The difference is visible when
  both register something in a shared table whose order can be observed.
- **Constants and `initialize` within a module.** A constant is computed
  after the declarations on which it depends, rather than in declaration
  order among the `initialize` actions of its module, so a constant that
  reads a reference set by an earlier `initialize` can see the value that
  the reference had before that action.
- **Which modules are initialised.** Only modules that are referred to, or
  that have `initialize` declarations, are linked.
- **`@[export]`.** A function exported under a C name is found only in the
  module that names it or in its imports. Lean's linker finds it anywhere.
- **Erased values.** An erased value is a function that returns itself
  when applied. In Lean it is the boxed number zero, and applying it
  returns the same value. OxCaml callers pass `()`.
- **Closed terms.** A constant subterm is computed when it is first used,
  and then kept, as in Lean. If several tasks first use one at the same
  time, each may compute it, and all then use the value of the first task
  to finish. Lean makes the other tasks wait. The constant subterms of
  `main` and of constants are instead computed in place, since that code
  runs once. Only the cost differs. A boxed constant (`_boxed_const`) is
  computed at first use. Lean computes it when its module is initialised.
  A closed call to another function of the same mutual block is computed
  once. Lean computes it at each use.
- **Code marked `meta`.** Under `module`, code marked `meta` is still part
  of the program. A module that a `meta` declaration uses through
  `meta import` is linked and initialised when the program starts, and a
  named `meta initialize` runs at that point. Lean runs both only during
  compilation. When the main module is not under `module`, Lean also does
  two things when the program starts: it initialises the modules that the
  imported modules bring in only through `meta import`, and it runs their
  anonymous `meta initialize` actions. A program compiled here does
  neither.
- **Unreachable code.** Unsafe code that reaches code that Lean's compiler
  marked unreachable has undefined behaviour here, whereas Lean panics.
- **Object layout.** As in OxCaml, block tags number only the constructors
  that have fields, and scalar fields follow OxCaml's layout. The
  difference is visible to foreign code, and to Lean's unsafe queries of an
  object's tag.

## Tasks

- **Scheduling.** Tasks run on a pool of domains.
  - With `-lean-task-fibers`, the default, each task of the pool runs in a
    fiber, and a task that waits yields its domain to another task. When
    no fiber can be allocated, a task runs on the stack of its worker, and
    keeps that worker while it waits.
  - A dedicated task (`Task.Priority.dedicated`) runs on its own domain,
    not in a fiber. If no more domains can be created, it is instead
    queued in the pool with the highest priority.
  - When tasks do not run in fibers (see "Stack size"), a waiting task
    keeps its domain, and the pool grows, up to 96 workers. Lean grows its
    pool without that bound.
  - A task in a fiber that has waited resumes when a worker is free. If
    every worker runs a task that never waits (a loop that polls a flag,
    for instance), the task does not resume, whereas Lean resumes it on the
    thread on which it waited. Such loops belong in dedicated tasks.
- **Stack size.** The size of a fiber's stack is fixed when the program
  starts. It is one million words (8 MiB, the usual size of the main
  stack), unless `-ocamlrunparam` or `OCAMLRUNPARAM` sets
  `Xfiber_stack_size`. If the main stack is larger than that, tasks do not
  run in fibers. The only effect of `-no-lean-task-fibers` is that the link
  does not set this size, which then has the value set by other means.
- **Redirected standard streams** belong to the task and move with it. A
  new task starts with none. In Lean, they belong to the thread.
- **`IO.getTID`** is the process identifier plus the number of the domain,
  and can change across a wait when tasks run in fibers.
- **End of program.** When `main` returns, the program proceeds as
  follows.
  1. If some promise is unresolved, it collects, and resolves the promises
     found to be dropped.
  2. It runs the queued tasks. It waits while a task is queued or running,
     while a task with its own domain runs, or while a dropped promise is
     being resolved. During this wait it collects as a waiting task does.
  3. If some promise is unresolved, it collects, resolves the promises
     found to be dropped, and waits again. It repeats this step until a
     round resolves no promise.

  A promise that is still reachable at that point is never resolved, and
  nothing that depends on it runs. None of these steps is taken while
  another domain is ending the process. A worker asleep on something that
  can no longer happen is abandoned, whereas Lean would not exit.
  `IO.Process.exit` does not wait.
- **`Task.get` on a task that has not started** may run the task on the
  caller's stack, which is visible through `IO.getTID` and the stack
  depth. `Task.get` called from a synchronous task waits. Lean panics.
- **`LEAN_NUM_THREADS=0`** runs each task at the point where it is
  started. Waiting for something unresolved is then an error.
- **`IO.Promise.new` before the task manager runs** (in an `initialize`
  declaration), or with `LEAN_NUM_THREADS=0`, creates a promise that can be
  resolved. Lean stops with an internal panic.

## Input, output and the system

- **Child processes.** The exit status of a child that nothing waits for
  is collected, and kept, when the program next starts or waits for a
  child. Until then the child remains a zombie. Lean's event loop collects
  the status when the child exits.
- **Running out of memory.** An allocation whose size the Lean runtime
  checks beforehand fails as in Lean. An allocation that OxCaml's own
  runtime cannot satisfy ends the program with `Fatal error: Out of memory`
  and SIGABRT. In that case Lean prints `INTERNAL PANIC: out of memory` and
  exits with status 1.
- **Stack overflow.** As in Lean, a stack overflow ends the program with
  Lean's message and SIGABRT. A stack overflow on the main domain while
  another domain is starting may instead end the program with SIGBUS.
- **Exit from a task.** An internal panic or `IO.Process.exit` on a domain
  other than the main one flushes standard output and standard error, then
  exits without running the functions that an OxCaml host program
  registered with `at_exit`. Lean's C `exit` runs the functions registered
  with `atexit` on the calling thread.
- **An error from `main` while a task exits.** If `main` fails with an
  error at the moment when a task calls `IO.Process.exit`, the message
  `uncaught exception: ...` may be printed, although the exit status is the
  task's. Lean prints no message in that case.
- **SIGPIPE in an initialiser.** A program ignores SIGPIPE from the start
  of its `main`, and also from the moment when an `initialize` declaration
  first starts a child. An initialiser that writes to a closed pipe before
  either point ends the program with SIGPIPE. In Lean, the initialiser
  gets an error that it can catch.
- **File times** returned by `metadata` lose the nanoseconds below about a
  quarter of a microsecond, since they pass through a float.
- **Backtraces.** The backtrace printed by a panic or by `dbgStackTrace`
  shows OxCaml's frames, in OxCaml's format, and only the frames that have
  debugging information. `LEAN_BACKTRACE_RAW` has no effect.
- **Heartbeats.** `IO.getNumHeartbeats` counts the words allocated by the
  domain, by any task, since the count was last set. Lean counts
  allocations, per thread.
- **Version.** The Lean version and Git hash are those of the toolchain
  named in `lean/tools/lean-toolchain`, regardless of the toolchain in use.
  `Lean.Internal.isStage0` and `hasLLVMBackend` are false.

## `Runtime.deepCopy`

- A task that ended with an exception is rejected as unfinished.
- An OxCaml custom block other than a boxed number is rejected as an
  external object.
- Mutable OxCaml data captured by an OxCaml closure, such as a `ref`, is
  not rejected as a Lean `IO.Ref` is. It is copied with its current
  contents, and the copy of the closure no longer shares it with the
  original.
- A value with one field that contains an unfinished task is rejected with
  the error message for promises, since the two look the same here.
- A cycle from a task or a thunk back to itself through constructors is
  preserved. If the cycle also passes through a second task or thunk, such
  as one created by `Task.pure` or `Thunk.pure`, the copy of that second
  task or thunk points to the original, not to the copy. The copy is equal
  to the original, and only the physical identity of objects differs.

## Where Lean's runtime is wrong and this one is not

- **`Float.scaleB` and `Float32.scaleB`** with an exponent beyond 32 bits
  follow IEEE 754. Lean returns `+0` for every such negative exponent, even
  for NaN and infinities, and loses the sign of zero.
- **`Expr.lt` and `Expr.quickLt`** order integers and syntax in metadata.
  Lean leaves them unordered, so its order is not total.
- **`IO.Process.setCurrentDir`** rejects a path that contains a NUL byte,
  with the same error as the other functions on paths. Lean does not check
  the path in this function, and changes to the directory named by the
  part before the byte.
