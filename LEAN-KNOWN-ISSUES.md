# Known issues in the OxCaml backend for Lean

This file lists the problems found by the reviews of the branch that are
neither fixed nor documented as differences. Each of them needs a decision
or later work.

## Deferred: bugs that need a design

Each of these needs a design decision rather than a local change. The
first three form one piece of work: deciding which values may pass between
OxCaml and Lean, and at which types. The last two form another: checking
the inputs of the compiler.

### D1. Erasing a proof turns a safe function into a cast

- **What happens.** The interface generator drops arguments and fields
  that are proofs, but keeps the type variables that the proofs relate.
  `def convert {α β : Type} (eq : α = β) (x : α) : β` is exported as
  `unit -> unit -> unit -> 'a -> 'b`. An OxCaml client can use it to
  change the type of any value without using `Obj`.
- **Why deferred.** The fix determines what the typed interface may
  export. Either such declarations are left out, or the proof becomes a
  typed witness that the client must supply. Both options change which
  Lean declarations OxCaml code can call.
- **What would fix it.** Do not export a declaration (or make a type
  abstract) when an erased proof relates type variables that are
  otherwise unrelated in its OxCaml type.
- **Related, fixed.** Declarations marked `unsafe` are no longer
  exported, except a program's `main`. A type variable no longer survives
  where the translation drops or loses the part of a type that relates it
  to another. Such a declared type is abstract, and such a variable in the
  type of a value is `Lean_value.t` (review 8, EX-2). A type whose
  representation depends on a parameter that is a value, such as
  `Choice (b : Bool)` with a field of type `if b then α else β`, is no
  longer declared, and its values are `Lean_value.t`. Proofs are not covered,
  since almost every proof mentions the type variables of its declaration.
- **Related, conservative.** The exporter decides whether the
  representation of a type depends on a parameter that is a value from the
  syntax of the types of the fields. The type is not declared, and its
  values are `Lean_value.t`, if the parameter occurs in any part of the
  type of a field that OxCaml cannot express: a conditional, a quotient, an
  indexed family, an application whose head is a variable, or an argument
  of one of these. A parameter that occurs only in proofs, or in arguments
  of declared types whose own representation does not depend on it
  (`Fin n`, `Vector α n`), does not count. The rule is conservative on
  purpose. It also withholds types whose representation does not depend on
  the parameter, where the part is erased at run time or does not
  determine what is stored. In Lean's libraries these are `Std.ExtHashMap`
  and the five other extensional maps and sets, `Std.IteratorAccess`,
  `Lean.MonadHashMapCacheAdapter` and `Lean.Compiler.LCNF.MonadFVarSubst`
  (15 interfaces of `Init`, `Std` and `Lean` name them). OxCaml code still
  passes their values between Lean functions. The compiler no longer
  rejects a map that is passed where Lean expects a map of another type.
  The rule does not cover two forms, which are declared although a value
  selects what they store. In the first, a field that is a proof relates a
  field that is a type to the parameter (`T : Type`,
  `h : T = if b then Nat else String`, `x : T`). This is the hazard of this
  entry inside a type, and it needs no classical logic. In the second, the
  parameter occurs in a type argument of a declared type, which applies a
  family of types to that argument (`boxed : Boxed (Fin n) α Body`, where
  `Boxed` has the field `payload : Body T α`). The family must then
  distinguish `Fin 3` from `Fin 4`, which needs classical logic. The
  precise rule is part of the decision above.

### D2. `ShareCommon.shareCommon` merges OxCaml references of different types

- **What happens.** A Lean function of type `α → α` that calls
  `shareCommon` is exported as `'a -> 'a`. Applied to
  `(ref 0, ref false)`, it merges the two references into one object,
  because an OxCaml reference looks like an immutable Lean constructor with
  one field. Writing to the first reference then changes the second.
- **Why deferred.** The runtime traverses any value as if Lean had created
  it. A fix must determine which OxCaml values may be passed at a
  polymorphic Lean type.
- **What would fix it.** Restrict the types at which a client may apply a
  polymorphic Lean function (for example to types with a representation
  witness), or wrap foreign values so that the traversal does not look
  inside them.

### D3. An exported `UInt32 → Nat` takes any `int`

- **What happens.** `def toNat (x : UInt32) : Nat` is exported as
  `int -> Lean_types.Nat.t`. A client can pass `-1` and get a negative
  `Nat`, which the abstract `Nat` type is supposed to rule out.
- **Unboxed fields.** The same holds for a field that Lean stores unboxed.
  A `Bool`, a `Char`, an enumeration and the integers of at most 32 bits
  are all exported as `int#`, so a client that builds a record or a
  constructor can store any number there. The constructor
  `| tagged (c : Color) (n : UInt32) (name : String)` is
  `Tagged of string * int# * int#`. For an enumeration, a number that is
  not the index of a constructor makes a Lean `match` on the field jump
  outside its table, and the program crashes (review 8, EX-4:
  `Iface.lean`, `client2.ml`). The field cannot have the OxCaml type of
  the enumeration, because a value of that type is a tagged integer and
  the field contains an untagged one.
- **Why deferred.** This needs the same decision as D1 and D2. The
  interface exports bounded unsigned types as `int` and trusts the client.
- **What would fix it.** Export `UInt8`, `UInt16`, `UInt32` and `Char` as
  abstract types with checked constructors, or wrap each exported
  function so that it checks or masks such arguments. For unboxed fields,
  export a type that has such a field with `private` constructors, so
  that only Lean code creates its values.
- **Related, fixed.** `getObjTagNat` on an immediate no longer returns a
  negative or 64-bit `Nat`.

### D4. A hand-written `.mli` is not checked against a `.lcnf` file

- **What happens.** When `ocamlopt` compiles a `.lcnf` file directly and
  an `.mli` of the same name exists, the compiler uses that interface
  without checking that the module has those exports at those types. A
  wrong `.mli` lets a client use values at the wrong types.
- **Why deferred.** The `.lcnf` file does not contain the typed signature
  of its exports, so the compiler has nothing to check the interface
  against. Compiling a `.lean` file is not affected, because the driver
  generates the `.mli`.
- **What would fix it.** Have the exporter write the ordered, typed
  export signature into the `.lcnf` file, and have the compiler check the
  `.cmi` against it. Until then, direct `.lcnf` input is for the driver
  and for tests only.

### D5. The signature of an `@[extern]` runtime function is not checked

- **What happens.** A Lean declaration `@[extern "lean_nat_add"]` with
  one argument compiles. Lean's C compiler rejects it, because the C
  function takes two. A call to it would pass the wrong number of
  arguments to the runtime function.
- **Why deferred.** The translator looks up a runtime function by name
  only. A check needs the arity and the representation of each parameter
  of each runtime function, read from the runtime's `.cmi`.
  `tests/lcnf/check_extern_signatures.sh` checks this for the externs
  that Lean's own libraries declare, but not for those of user code.
- **What would fix it.** Compare the arity and the representations that
  the translator assigns to a call with the type in the runtime's `.cmi`,
  and reject a mismatch with an error that names the declaration.

## Decisions for the owner

Small changes that were not made because each involves a choice:

- **Arrays.** Two ways to make updates cheaper have been considered.
  Copying full nodes without a C call would take about a quarter off `set`
  and `swap`, and is a small change but an ugly one. Updating in place
  where the translator proves an array unshared would give Lean's cost for
  loops that fill an array, but needs an analysis and a second set of
  runtime functions.
- **Unboxed floats in `Array Float`.** Lean boxes each element of an
  `Array`, and this runtime does the same: only `FloatArray` holds unboxed
  floats. A leaf of an `Array` whose elements are all floats could be an
  array of unboxed floats: 8 bytes for each element in place of 24, and no
  pointer to follow. The functions on arrays do not know the type of the
  elements. The kind of a leaf would therefore be chosen when the leaf is
  created, as OCaml chooses it for its own arrays, and each read and write
  of any array would test for it. A read would allocate a box unless the
  translator joined it to the unboxing that follows it. A leaf of unboxed
  floats would be converted when a value of another type is stored in it,
  which `Array.map` from `Float` to another type does. A `CR` in
  `lean/runtime/lean_array.ml` marks the place.
- **The cost of a wait inside `IO.Ref.modify`.** A domain that waits for a
  task runs the synchronous callbacks of dropped promises on its own stack.
  A wait made inside `IO.Ref.modify` could therefore run a callback that
  modifies the same reference, and wait indefinitely (third confirmation
  review, blocker 7, `Refwait`). To prevent this, each domain counts the
  references taken and the thunks being forced, and a wait runs no such
  callback while the count is non-zero (`Lean_task.hold`). This mechanism is
  in place for now, and it is a performance problem. Every `modify` and
  `modifyGet` of a reference, and every forced thunk, looks up domain-local
  state and updates the count. `take` and `put` of a reference in a loop
  take 8.9 ns instead of 4.4 ns. A cheaper way to keep the callbacks off a
  stack that holds a reference is needed. The locks of `Std.Sync` use the
  same count: `lock` raises it, also while it waits, and `unlock` lowers
  it. A lock that one task locks and another unlocks leaves the count of
  the first task raised.
- **The pinned Lean installer in CI.** `.github/workflows/build.yml` now
  pins elan 4.5.0, and checks a SHA-256 digest for each architecture
  (x86_64 and aarch64 Linux). Both digests were obtained from the GitHub
  API. Verify them before relying on them.

## Deferred: later work

Design:

- **A typed record of each unit from the exporter** (its exports, its
  initialisers, its `main`). It would replace the driver's scan of the
  `.lcnf` text and the manually maintained list `runtimeExports` (a check
  fails if that list becomes out of date). D4 also needs it.
- **Phases under `module`.** Code marked `meta`, and the modules that it
  brings in through `meta import`, are linked and run when the program
  starts. Lean runs them only during compilation (third review,
  "Compile-time-only code still runs at startup"). Leaving them out
  changes 114 `.lcnf` files of Lean's library, and drops 67 modules that a
  program whose main module is not under `module` may need. The change
  therefore requires the exporter to know the phase of each declaration.
- **Hiding the runtime's own modules** from OxCaml clients (a wrapped
  library or private modules). The translator finds runtime functions by
  name in `Lean_runtime`, so hiding them changes that lookup. This work
  belongs with D1 to D3.
- **The library way** (`-lean-library`): libraries can only be made from
  the toolchain's own modules. The modules below one root must be compiled
  into one output directory. A library is compiled by one process, one
  unit after another (24 minutes for all of `Init` at `-O3`).
- **The Lean directory** (`-lean-dir`) remains a cache for interactive
  use. It has no lock, and does not record the options with which its
  units were compiled.
- **Constructor indices whose type the exporter does not recover.** The
  translator numbers the constructors of a type as OxCaml does, so it
  needs the type of each value whose constructor index (`T.ctorIdx`) is
  computed. The exporter takes it from the mono code, then from the types
  of the Lean program, and rejects the declaration if it is not certain
  (`TypeRecovery.lean`; the user guide lists the forms that are
  rejected). What the recovery does not cover, and what would cover it:
  - The result of a function that Lean specialised has no type in the
    Lean program, except for the two functions of the library that map
    an array. `(xs.filter p).map f` is therefore rejected if `f` computes
    an index, as is `xs.map f` after `mapM` in a monad. The type of such
    a result could be taken from the values that the code of the function
    returns. This needs a type for the empty collection with which a loop
    starts, and it must exclude the functions that cast their result.
  - A parameter of a lambda that Lean neither inlines nor specialises has
    no type in the Lean program. The type of the binder that receives the
    closure determines the types of the parameters that the closure still
    expects. This is a second direction of inference: the type is known
    after the closure is created. A method of an instance is such a
    lambda, and there the closure is the instance itself.
  - A type parameter that only an instance argument or a proof
    determines is not recovered. Lean's base-phase code still names the
    type at each index, but a fact taken from it holds only at that
    point of the program, and the mono phase moves and merges code.
  - The rules for `xs.map f` rely on the definitions of
    `Array.mapMUnsafe.map` and `Array.mapFinIdxMUnsafe.map` in the
    version of Lean that the exporter is built with. These functions
    cast the elements of the array to `NonScalar`, so their code does not
    show the types. A later version of Lean that changes them needs the
    rules to be checked again (`isArrayMap`, `mappedArrayType?`).

  None of this would be needed if the runtime could compute the index
  from the value alone. That requires a representation in which the tag
  of a value is the number of its constructor among all the constructors
  of its type, which is not how OxCaml represents a variant type with
  constant and non-constant constructors.

Structure, with no change of behaviour:

- one OxCaml checker in place of the Perl parsers of the coverage and
  signature scripts;
- splitting `runtime_checks.ml`.

Smaller:

- A task in a fiber that has waited is resumed only by a free worker. When
  every worker runs a task that never waits, the waiting task starves
  (second confirmation review, `BusyResolved`, with one worker). Letting a
  resumed fiber run on a domain beyond the limit of the pool, as Lean's
  woken thread does, would fix this.
- A host OxCaml program can be left waiting at its end. This happens when
  it catches an exception that escaped from `Lean_program.run`, or
  when one of its `at_exit` functions waits for a task that ends the
  process. In both cases the main domain already owns the end of the
  process, and nothing ends it (third confirmation review,
  `probe/app/host`, `host_domain`). Programs whose entry point is
  generated by the driver are not affected. `Lean_program.run` could claim the
  end of the process only when it is the last thing that the main domain
  does.
- While a callback on an already resolved promise runs, the promise still
  counts as unresolved, so a domain that waits during that time makes
  timed collections that find nothing (third confirmation review,
  `all_resolved`).
- `-nocwd -lean-make-library` works, because the driver names its own
  files explicitly (the fourth confirmation review ran it). However, no
  driver check covers it, since making a library takes about a minute.
- In a command that compiles a Lean file and an OxCaml file with `-nocwd`,
  the object of the OxCaml file is looked for in the search path, as
  `ocamlopt` does for any `.ml` file. A stale object with the same relative
  name in an `-I` directory is therefore linked instead (fourth
  confirmation review, `mixed`). The guide advises naming the file with
  `./`. Making the driver pass an explicit name would need a change to
  `driver/compenv.ml` that affects every OxCaml program.
- Conversion of large numbers to and from decimal is quadratic.
- `lean_version.ml` is maintained manually, not generated from the
  toolchain. The test `Versions` compares it with the toolchain, and
  `run.sh` skips that test when the Lean in use is not the release named
  in `lean/tools/lean-toolchain`.
- Two runs of the tests with the same key share one work directory.
- In a mixed block with a `Float32` field, the unused half of the field's
  word is not cleared. This is why `shareCommon` may leave equal records
  as distinct objects.
- A host OxCaml program whose signal handler or finaliser raises an
  asynchronous exception (`Sys.Break` under `Sys.catch_break`, for
  instance) while a domain waits for a task leaves the scheduler in an
  inconsistent state. The mutexes of the scheduler are not left locked.
  However, the task that the domain was running never finishes, and the
  counts of sleeping domains are not restored. The end of the program may
  then not wait for the tasks, or may wait indefinitely (review 8, TK-10,
  `runtime-expr/items/item1.ml`). Programs whose entry point is generated
  by the driver are not affected.
- In a program whose entry point is OxCaml code that calls
  `Lean_program.start`, `IO.Process.output` and `IO.Process.run`
  with an input are slow: by ten milliseconds with a small heap, and by
  seconds with a large one. The handle of the child's input is given to a
  task with a dedicated domain. A new domain starts with the minor heap
  that the program started with, and enlarges it to the size that
  `Lean_program.start` set (`Lean_task_pool.adopt_minor_heap`). This runs a
  minor collection while the task still has the handle. The handle is then
  found only by a major collection, and the child waits for that collection
  before it sees the end of its input (review 8, IO-17). When new domains
  start with the minor heap that the runtime chooses, the collection that a
  domain runs when it ends finds the handle. The driver therefore links a
  program whose entry point it generates with `-ocamlrunparam s=8M`. Ten
  calls then take 15 ms instead of 123 ms, and 106 ms instead of 12 s with
  100 MB of live data. Another program must be linked with that option to
  get the same result. The runtime cannot set the size of the minor heap of
  a new domain without a collection.
- A recursive mutex (`Std.RecursiveMutex`) can be granted to a task that
  runs on the stack of its holder. This happens when the holder waited
  for that task before a worker had started it, or when tasks run where
  they are started (`LEAN_NUM_THREADS=0`). In Lean such a task is on
  another thread, where `lock` waits and `tryLock` fails. The lock
  identifies its holder by its stack. `Lean_task` could instead give a
  number to each task that is not synchronous, and to each domain outside
  any task, and the lock could use that number.
- A task that waits for a lock or a condition variable of `Std.Sync`
  waits for a promise, since that is the only wait that `Lean_task`
  offers. While it waits, the promise counts as unresolved, so the
  domains that wait make timed collections that find nothing, at most one
  a second. A wait in `Lean_task` for something that is never dropped
  would avoid them.
- Every link of a program reads each `.cmx` file of its command line once
  more than the linker does, to find the units compiled from Lean (review
  8, DR-2: 0.06 ms a file). A link without such a unit reads nothing of
  the Lean runtime.
- A Lean `main` in a module that is not the last file of the program is
  not run. The driver prints a warning when the last file is a Lean
  module. It cannot tell whether OxCaml code that comes last calls `main`
  itself (review 8, DR-5).
- `-lean-make-library` ignores a file given with `-impl` or `-intf`. The
  driver only sees the files given without an option (review 8, DR-10).
- The `.cmi` file and the symbols that the compiler produces for a unit
  depend on what the same process compiled before. This holds for OxCaml
  files too: `ocamlopt -c a.mli b.mli` and `ocamlopt -c b.mli` produce
  different files `b.cmi`, because `Subst` saves the sort variable of
  each value (`val_kind`) with its identifier and its level. The driver
  therefore compiles again the units that depend on a unit of the Lean
  directory that it compiles again. Making the files independent of the
  process needs a change to `typing/subst.ml`, and to the counters in the
  names of Flambda 2.
- Two test scripts still take their expected output from Lean's
  interpreter, not from its native backend: the check of programs built
  against a library in `run_driver_checks.sh`
  (`compile_and_link_with_library`), and `mandelbrot/run.sh`.
