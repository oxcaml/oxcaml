# Where Lean code compiled by OxCaml behaves differently

Lean code compiled by `ocamlopt` should behave as it does when compiled by
Lean itself. This file lists the places where it does not, and cannot for
now. Most follow from one fact: Lean values are ordinary OxCaml blocks,
managed by OxCaml's garbage collector, with no reference counts. Within
each section the most important differences come first.

What is not supported at all (the elaborator, C code written against
`lean.h`, and so on) is listed in `LEAN-USER-GUIDE.md`, not here.

## No reference counts

- **Handles.** A handle that the program drops is closed, which releases
  its file lock and lets a child see the end of its input, some time after
  the drop; in Lean, at the drop. Writes are flushed at once. Two steps are
  needed: a collection finds the handle unreachable, and then its
  descriptor is closed, by the domain that made the handle when it next
  runs its finalisers, or by a sweep of the open handles that the runtime
  makes after a collection. The runtime forces collections when it runs out
  of file descriptors, when `lock` or `tryLock` finds a lock held while
  another handle of the program holds a lock, and, while a pipe to a
  child's input or a file lock is open, now and then while it waits for,
  reads from or polls a child. Nothing bounds when a drop takes effect.
  Until it does, another process that waits for such a lock, or a child
  that waits for the end of such an input, waits too. A wait for a child
  that began while no such pipe or lock was open does not look again for
  locks taken later.
- **`getLine` on input that does not block.** When a line has not all
  come, `getLine` fails with the error for "try again" and a later call
  returns the whole line. In Lean every later `getLine` on that stream
  fails too. A line longer than the channel's buffer (64 KiB) that has not
  all come is returned in parts, and a character that a part ends in the
  middle of becomes U+FFFD.
- **Standard output that does not block.** When standard output is full
  and does not block, a read from standard input fails with the error for
  "try again", because the runtime flushes standard output first; Lean
  reads. Output that could not be written when a child was started stays
  in the buffer and is written later; Lean drops it when the child
  inherits standard output.
- **Dropped tasks.** A task of `Task.spawn`, `Task.map` or `Task.bind`
  that nothing refers to still runs. Lean discards it if it is queued and
  asks it to cancel if it is running. A task of `IO.asTask` and the other
  `IO` functions runs to its end in both.
- **Dropped promises.** A promise that is dropped unresolved resolves to
  `none` some time after the drop; in Lean, at the drop. Two separate
  steps, neither bounded in time, come first. A collection has to find it
  unreachable; then a domain has to resolve it, which runs its callbacks:
  a domain that waits for a task while it holds no reference being
  modified and no thunk being forced, an idle worker, or the end of the
  program. Collections come from the program's own allocation; from a
  domain that waits for a task while some promise is unresolved, at most
  one at a time and at a rate that falls from a hundred a second to one a
  second; from the runtime when it runs out of descriptors or waits for a
  child or a lock, which only find the promises; and at the end of the
  program, whose first and last collections are on no schedule. A program
  that polls (`IO.hasFinished`, `IO.Promise.isResolved`) or sleeps instead
  of waiting sees a dropped promise only when its own allocation causes a
  collection and a wait or a worker resolves it, which may be never; so
  does a callback that polls for another dropped promise found after it.
  Its synchronous callbacks (`sync := true`) run on the stack of the
  domain that waits, so a wait made inside `IO.Ref.modify`, or while a
  thunk is forced, leaves them for later. A promise that is still
  reachable from something that is kept is not dropped.
- **Array updates.** An `Array`, `ByteArray` or `FloatArray` is never
  updated in place. It is an immutable tree, and an update makes a new
  array that shares most of the tree with the old one. The results are the
  same as Lean's. The cost is not. An update of one element (`set`, `push`,
  `pop`, `swap`) and `ByteArray.shrink` take time in proportion to the
  logarithm of the size, and allocate, whether or not the old array is used
  again; Lean's take constant time when the reference count is one, and
  copy the array otherwise. What works on many elements (`append`,
  `extract`, `copySlice`) costs in proportion to them, as in Lean. Whether
  two arrays are physically the same object after an update differs too.
  Strings are never updated in place.
- **Elements of arrays.** An array keeps its own elements alive and nothing
  else. An element that was replaced or popped is released when the last
  array that still holds it is collected: when the collector runs, not at
  the update as in Lean. So a promise or a handle whose last reference was
  such an element is treated as the entries on dropped promises and handles
  above say.
- **Capacities.** `Array.emptyWithCapacity`, `ByteArray.emptyWithCapacity`
  and the like reserve nothing. A capacity that Lean could not allocate but
  that an array could have is therefore accepted.
- **Exclusivity.** `isExclusiveUnsafe` is false for every object that is
  not a scalar; Lean answers whether the reference count is one.
  `dbgTraceIfShared` never prints. The `LEAN_ABORT_ON_NONLINEAR` checks do
  not exist.
- **`Runtime.forget` and `hold`** do nothing. `markMultiThreaded` and
  `markPersistent` both mark the value as shared.

## Object identity

- **Addresses.** `ptrAddrUnsafe` returns eight times a counter given to the
  object when first asked: stable for the object's life and never reused,
  but not an address and unrelated to allocation order. Hashes made from it
  differ numerically from Lean's.
- **Scalars.** OxCaml integers have 63 bits, so a `Nat` from 2^62 to
  2^63 - 1 is a block here and a scalar in Lean, and an `Int` beyond 32
  bits that fits 63 bits with its sign is a scalar here and a block in
  Lean. Arithmetic is the same; `isScalar` and identity on such values are
  not.
- **`ShareCommon.shareCommon`** keeps a constructor or an array whose
  subterms need no sharing as the object it is; Lean always makes a new
  one. It shares equal strings whatever their capacities; Lean only shares
  those of the same capacity. A value with one field that holds an
  unfinished task is kept as it is and not looked into, as a promise is,
  which looks the same here. Two equal structures with a `Float32` field
  may be left as distinct objects, because the unused half of the field's
  word can differ.
- **Budgeted equality on `Expr`.** `eqvBudgeted` and `equalBudgeted` cache
  subterms by depth where Lean uses the reference count, so they can
  return `undef` where Lean gives a verdict, or the reverse.

## Compilation

- **Initialisation order.** Modules are initialised in link order, as
  OxCaml units are: Lean's library modules first, in a fixed order that
  depends only on which are present and on their dependencies, then your
  modules in command-line order. A module always comes after the modules
  it imports. Lean initialises each module's imports in the order written,
  so two modules of which neither imports the other may be initialised in
  the opposite order here. This shows when both register something in a
  shared table whose order can be observed.
- **Constants and `initialize` within a module.** A constant is computed
  after the declarations it depends on, not in declaration order among the
  `initialize` actions of its module, so a constant that reads a reference
  set by an earlier `initialize` can see the value from before.
- **Which modules are initialised.** Only modules that are referred to, or
  that have `initialize` declarations, are linked.
- **`@[export]`.** A function exported under a C name is found only in the
  module that names it or in its imports. Lean's linker finds it anywhere.
- **Erased values.** An erased value is a function that returns itself
  when applied; in Lean it is the boxed number zero, and applying it
  returns it. OxCaml callers pass `()`.
- **Closed terms.** A constant subterm is computed when it is first used
  and then kept, as in Lean. If several tasks first use one at the same
  time, each may compute it, and all then use the value of the first to
  finish; Lean makes the others wait. Those of `main` and of constants
  are computed where they stand instead, since that code runs once. Only
  cost differs. A boxed constant (`_boxed_const`) is computed at first use;
  Lean computes it when its module is initialised. A closed call to
  another function of the same mutual block is computed once; Lean
  computes it at each use.
- **Code marked `meta`.** Under `module`, code marked `meta` is still part
  of the program: a module that a `meta` declaration uses through `meta
  import` is linked and initialised when the program starts, and a named
  `meta initialize` runs then. Lean runs both only while compiling. When
  the main module is not under `module`, Lean also initialises, when the
  program starts, the modules that the imported modules bring in only
  through `meta import`, and runs their anonymous `meta initialize`
  actions; a program compiled here does neither.
- **Unreachable code.** Unsafe code that reaches code that Lean's compiler
  marked unreachable has undefined behaviour here; Lean panics.
- **Object layout.** Block tags number the constructors that have fields
  only, as OxCaml's do, and scalar fields are laid out as OxCaml lays them
  out. Foreign code can tell, and so can Lean's unsafe queries of an
  object's tag.

## Tasks

- **Scheduling.** Tasks run on a pool of domains. With `-lean-task-fibers`,
  the default, each task of the pool runs in a fiber, and one that waits
  gives its domain to another task; when no fiber can be had, a task runs
  on the stack of its worker, which it keeps while it waits. A dedicated
  task (`Task.Priority.dedicated`) runs on a domain of its own, not in a
  fiber, unless no more domains can be made: it is then queued in the pool
  with the highest priority. When tasks do not run in fibers (see "Stack
  size"), a waiting task keeps its domain and the pool grows, up to 96
  workers. Lean grows its pool without that bound. A task in a fiber that
  has waited goes on when a worker is free: if every worker runs a task
  that never waits (a loop that polls a flag, for instance), it does not go
  on, where Lean resumes it on the thread it waited on. Such loops belong
  in dedicated tasks.
- **Stack size.** A fiber's stack is fixed when the program starts, at one
  million words (8 MiB, the usual size of the main stack) unless
  `-ocamlrunparam` or `OCAMLRUNPARAM` sets `Xfiber_stack_size`. If the main
  stack is larger than that, tasks do not run in fibers.
  `-no-lean-task-fibers` only leaves that size as it is set otherwise.
- **Redirected standard streams** belong to the task and move with it; a
  new task starts with none. In Lean they belong to the thread.
- **`IO.getTID`** is the process identifier plus the domain's number, and
  can change across a wait when tasks run in fibers.
- **End of program.** When `main` returns, the program first collects and
  resolves the promises found dropped, if some promise is unresolved, and
  then runs what is queued. It waits while a task is queued or running, a
  task with a domain of its own runs, or a dropped promise is being
  resolved, and collects meanwhile as a waiting task does. Then, if some
  promise is unresolved, it collects, resolves the promises found dropped,
  and waits again, until a round resolves none. A promise that is still
  reachable then is never resolved, and what depends on it does not run.
  None of this is done while another domain ends the process. A worker
  asleep on something that can no longer happen is abandoned; Lean would
  not exit. `IO.Process.exit` does not wait.
- **`Task.get` on a task that has not started** may run it on the waiting
  stack, which shows through `IO.getTID` and stack depth. `Task.get` from
  a synchronous task waits; Lean panics.
- **`LEAN_NUM_THREADS=0`** runs each task where it is started; waiting for
  something unresolved is then an error.
- **`IO.Promise.new` before the task manager runs** (in an `initialize`
  declaration), or with `LEAN_NUM_THREADS=0`, makes a promise that can be
  resolved; Lean stops with an internal panic.

## Input, output and the system

- **Child processes.** The exit status of a child that nothing waits for
  is collected when the program next starts a child or waits for one, and
  kept; until then the child stays a zombie. Lean's event loop collects it
  when the child exits.
- **Running out of memory.** An allocation whose size the Lean runtime
  checks first fails as in Lean. One that OxCaml's own runtime cannot make
  ends the program with `Fatal error: Out of memory` and SIGABRT; Lean
  prints `INTERNAL PANIC: out of memory` and exits with status 1.
- **Stack overflow.** A stack overflow ends the program with Lean's message
  and SIGABRT, as in Lean. On the main domain while another domain is
  starting, it may end it with SIGBUS instead.
- **Exit from a task.** An internal panic or `IO.Process.exit` on a domain
  other than the main one flushes standard output and standard error and
  exits, without running the functions that an OxCaml host program gave to
  `at_exit`. Lean's C `exit` runs the functions given to `atexit` on the
  thread that calls it.
- **An error from `main` while a task exits.** When `main` fails with an
  error at the moment a task calls `IO.Process.exit`, the message
  `uncaught exception: ...` may be printed although the status is the
  task's. Lean prints no message then.
- **SIGPIPE in an initialiser.** A program ignores SIGPIPE from the start
  of its `main`, and from the first child that an `initialize` declaration
  starts. An initialiser that writes to a closed pipe before either ends
  the program with SIGPIPE; in Lean it gets an error that it can catch.
- **File times** from `metadata` lose their nanoseconds below about a
  quarter of a microsecond, since they pass through a float.
- **Backtraces.** The backtrace that a panic or `dbgStackTrace` prints
  shows OxCaml's frames, in OxCaml's words, and only those that have
  debugging information. `LEAN_BACKTRACE_RAW` changes nothing.
- **Heartbeats.** `IO.getNumHeartbeats` counts the words the domain has
  allocated since the number was last set, by any task. Lean counts
  allocations, per thread.
- **Version.** The Lean version and Git hash are those of the toolchain
  named in `lean/tools/lean-toolchain`, whatever toolchain is in use.
  `Lean.Internal.isStage0` and `hasLLVMBackend` are false.

## `Runtime.deepCopy`

- A task that ended with an exception is refused as unfinished.
- An OxCaml custom block other than a boxed number is refused as an
  external object.
- Mutable OxCaml data captured by an OxCaml closure is copied as it is.
- A value with one field that holds an unfinished task is refused with the
  message for promises, which look the same here.
- A cycle from a task or a thunk back to itself through constructors is
  kept. Where the cycle also goes through a second task or thunk, such as
  one made by `Task.pure` or `Thunk.pure`, the copy of that second one
  points to the original, not to the copy. The copy is equal to the
  original; only which objects are physically the same differs.

## Where Lean's runtime is wrong and this one is not

- **`Float.scaleB` and `Float32.scaleB`** with an exponent beyond 32 bits
  follow IEEE 754. Lean returns `+0` for every such negative exponent, even
  for NaN and infinities, and loses the sign of zero.
- **`Expr.lt` and `Expr.quickLt`** order integers and syntax in metadata.
  Lean leaves them unordered, so its order is not total.
- **`IO.Process.setCurrentDir`** refuses a path with a NUL byte, with the
  error that the other functions on paths give. Lean does not check this
  one, and changes to the directory named by what precedes the byte.
