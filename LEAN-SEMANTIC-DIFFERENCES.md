# Where Lean code compiled by OxCaml behaves differently

Lean code compiled by `ocamlopt` should behave as it does when compiled by
Lean itself. This file lists the places where it does not, and cannot for
now. Most follow from one fact: Lean values are ordinary OxCaml blocks,
managed by OxCaml's garbage collector, with no reference counts. Within
each section the most important differences come first.

What is not supported at all (the elaborator, C code written against
`lean.h`, and so on) is listed in `LEAN-USER-GUIDE.md`, not here.

## No reference counts

- **Handles.** A file handle is closed when it is collected, not at its
  last use. Writes are flushed at once.
- **Dropped tasks.** A task that nothing refers to still runs. Lean
  discards it if it is queued and asks it to cancel if it is running.
- **Dropped promises.** A promise that is dropped unresolved resolves to
  `none` once a collection finds it unreachable and a domain next waits;
  in Lean, at the drop. For a dedicated task waiting on one, the collection
  is only triggered once the main domain sleeps or the program ends.
- **A child's standard input.** A dropped pipe to a child is closed when
  some domain next waits for a child or reads from one, so the child sees
  end of input then, not at the drop.
- **In-place updates.** An array update is in place when the old version is
  not used again, whoever else holds it; Lean decides by the reference
  count. The results are the same. Whether two values are physically the
  same object after an update is not. Strings are never updated in place.
  An array reached through a reference or a task that is shared between
  tasks is copied at each update, as in Lean, where an object that several
  threads can reach never counts as exclusive.
- **Replaced elements.** An array that has ever held a pointer keeps the
  elements that its last updates replaced or popped, in case an older
  version is used again: at most as many as it has elements, and 16 more.
  One that has only held small values keeps none, but its log occupies up
  to twice its size and 32 more words. They are released as it is updated
  further, when it is shared with other tasks, or with the array. An older
  version keeps the buffer and log it was made from until it is read or
  dropped. One that has only been pushed to since also keeps the elements
  pushed after it, and reading it does not release them: updating it or
  dropping it does. Lean releases an element when it is replaced.
- **What an array keeps alive is not finalised.** This follows from the two
  entries above and from those on promises and handles. A promise whose last
  reference was an element that has been replaced or popped, or that was
  pushed after an older version that is still held, does not resolve to
  `none` while the array keeps it: a task that waits for it waits until
  then, which can be for ever. A handle so kept stays open.
- **Exclusivity.** `isExclusiveUnsafe` is false for every object; Lean
  answers whether the reference count is one. `dbgTraceIfShared` never
  prints. The `LEAN_ABORT_ON_NONLINEAR` checks do not exist.
- **`Runtime.forget` and `hold`** do nothing. `markMultiThreaded` and
  `markPersistent` both mark the value as shared.

## Object identity

- **Addresses.** `ptrAddrUnsafe` returns eight times a counter given to the
  object when first asked: stable for the object's life and never reused,
  but not an address and unrelated to allocation order. Hashes made from it
  differ numerically from Lean's.
- **Scalars.** OxCaml integers have 63 bits, so a `Nat` from 2^62 to
  2^63 - 1 is a block here and a scalar in Lean, and an `Int` beyond 32
  bits is a scalar here and a block in Lean. Arithmetic is the same;
  `isScalar` and identity on such values are not.
- **`ShareCommon.shareCommon`** keeps a constructor or an array whose
  subterms need no sharing as the object it is; Lean always makes a new
  one. It shares equal strings whatever their capacities; Lean only shares
  those of the same capacity. A value with one field that holds an
  unfinished task is kept as it is and not looked into, as a promise is,
  which looks the same here.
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
- **Object layout.** Block tags number the constructors that have fields
  only, as OxCaml's do, and scalar fields are laid out as OxCaml lays them
  out. Only foreign code can tell.

## Tasks

- **Scheduling.** Tasks run on a pool of domains. With `-lean-task-fibers`,
  the default, each runs in a fiber, and one that waits gives its domain
  to another task. Without it a waiting task keeps its domain and the pool
  grows, up to 96 workers. Lean grows its pool without that bound.
- **Stack size.** A fiber's stack is fixed when the program starts, at one
  million words (8 MiB, the usual size of the main stack) unless
  `-ocamlrunparam` or `OCAMLRUNPARAM` sets `Xfiber_stack_size`. If the main
  stack is larger than that, tasks do not run in fibers.
- **Redirected standard streams** belong to the task and move with it; a
  new task starts with none. In Lean they belong to the thread.
- **`IO.getTID`** is the process identifier plus the domain's number, and
  can change across a wait when tasks run in fibers.
- **End of program.** A worker asleep on something that can no longer
  happen is abandoned.
- **`Task.get` on a task that has not started** may run it on the waiting
  stack, which shows through `IO.getTID` and stack depth. `Task.get` from
  a synchronous task waits; Lean panics.
- **`LEAN_NUM_THREADS=0`** runs each task where it is started; waiting for
  something unresolved is then an error.

## Input, output and the system

- **Child processes.** The exit status of a child that nothing waits for
  is collected when the program next starts a child or waits for one, and
  kept; until then the child stays a zombie. Lean's event loop collects it
  when the child exits.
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

## Where Lean's runtime is wrong and this one is not

- **`Float.scaleB` and `Float32.scaleB`** with an exponent beyond 32 bits
  follow IEEE 754. Lean returns `+0` for every such negative exponent, even
  for NaN and infinities, and loses the sign of zero.
- **`Expr.lt` and `Expr.quickLt`** order integers and syntax in metadata.
  Lean leaves them unordered, so its order is not total.
- **`IO.Process.setCurrentDir`** refuses a path with a NUL byte, with the
  error that the other functions on paths give. Lean does not check this
  one, and changes to the directory named by what precedes the byte.
