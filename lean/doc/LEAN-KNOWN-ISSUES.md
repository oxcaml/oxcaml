# Known issues in the OxCaml backend for Lean

This file lists the open faults and the open decisions of the backend.

## Deferred: bugs that need a design

### D1. What the typed interface may export

A Lean type has an OxCaml type that a client can build only where every
value that the client can build is a value of the Lean type. Any other
type is abstract, private or `Lean_value.t`, and a declaration that takes
a proof is not exported. A client names a conversion to pass a value that
has no OxCaml type (`Lean_value.unchecked`), a pure function
(`Lean_value.unchecked_pure`) or an action (`Lean_value.actionN`).
"Using Lean definitions from OxCaml" in `LEAN-USER-GUIDE.md` states the
rule, which is conservative on purpose.
Its cost, over the 2,689 interfaces of `Init`, `Std` and `Lean`:

| | Without the rule | With the rule |
|---|---|---|
| Types that a client can build | 2,902 | 1,281 |
| Private types | none | 513 |
| Abstract types | 62 | 949 |
| Exported values | 29,237 | 26,380 |
| Values that mention `Lean_value.t` or `Lean_value.unchecked` | 4,921 | 7,659 |
| Values that take a `Lean_value.unchecked` | none | 6,870 |
| Values that take a `Lean_value.unchecked_pure` | none | 3,225 |
| Values that take a `Lean_value.actionN` | none | 946 |

The 946 values that take an action, or a function that returns one (see
"Actions" in the guide), are in 231 interfaces, most of them in `Lean`,
whose monads are such functions. No such function has more than 15
parameters before the token. 38 types are private only because a field
contains such a function, among them `IO.FS.Stream`.

The rule is most visible in `Std.Time`. A fixed-length offset such as
`Day.Offset` is `Std.Time.Internal.UnitVal r` for a rational number `r`,
so it is `Lean_value.t`, and `DateTime.addDays` takes one as a
`Lean_value.unchecked`. Typing such functions needs an abstract type with
an argument for each value of `r`.

**Not checked:** the obligations of `Lean_value.unchecked` and
`Lean_value.unchecked_pure`, which include that a pure function does not
raise, and the rest of "What OxCaml code must not do" in the same section
of the guide. No proof shows that every function reaches Lean code
through a conversion.

**Lean types that are still one OxCaml type.** A client can pass a value
of an abstract type applied to one of them where Lean code expects it
applied to the other:

- types that differ only in universe levels (`PUnit.{1}` and `PUnit.{2}`);
- a definition and the type that it abbreviates, where Lean hides the body
  of the definition from other modules.

One program is known to go wrong by the first. An inductive type in
`Sort u`, such as `SUnit`, is a proposition at universe 0, where Lean
erases a field of that type. The interface describes a structure once,
for every universe, with the field as ordinary data. A client that reads
such a field of a structure at universe 0, or passes that structure to a
function for universe 1, makes the program take a closure for a
constructor: it gives a wrong answer, or stops with "Invalid code". No
program is known to go wrong by the second. Neither has been shown to be
harmless otherwise, and the list is not known to be complete.

**Refinements** that would restore part of the interface, each of which
needs an argument for its soundness:

- a private type, in place of an abstract one, for a type with a proof
  field (OxCaml would infer its variance from the fields that it sees,
  which an erased field can contradict);
- a number for a type such as `Fin n`, where Lean code returns it;
- the export of a declaration whose proof parameters do not matter to the
  compiled code;
- a token for the state of `IO` at a type with the state as an argument,
  with which a client calls `ST.Prim.Ref.set` for a reference of `IO`
  only. No Lean function may return such a token.

### D2. `ShareCommon.shareCommon` does not share

`ShareCommon.shareCommon` returns its argument, and
`ShareCommon.State.shareCommon` returns the value and the state unchanged.
Both results are correct, and only the sharing is lost (see "Object
identity" in `LEAN-SEMANTIC-DIFFERENCES.md`).

**Why.** A client can apply an exported Lean function of type `α → α` to
`(ref 0, ref false)`. The runtime cannot tell an OxCaml reference, byte
sequence, array or mutable record from a Lean constructor or string, so
merging would make the two references one. Withholding declarations does
not prevent this: `shareCommon` also reaches a client's value through a
function in a field, and through a structure that contains a type (driver
check `shared_mutable_values`).

**Fix.** `Lean_share_common` still merges, and a `CR` in
`lean/runtime/lean_runtime.ml` marks the two primitives. These could call
it in a program without an OxCaml client, which the driver can detect at
link time, or if the type variables of generated interfaces had a kind
that excludes mutable values.

### D3. A small integer in an unboxed field is the number that Lean stores

A field that Lean stores as an unboxed integer of at most 32 bits has the
type `int#` in a private type, where a client reads the number that Lean
stores. For an `Int8`, `Int16` or `Int32`, that is the unsigned number
with the same bits: 255 for the `Int8` -1. The conversions of `Lean_types`
use the signed number.

**Fix.** A conversion from `int#` in each module of `Lean_types`, whose
interface would then name an unboxed type. The formatter used for that
file does not parse one.

### D4. A hand-written `.mli` is not checked against a `.lcnf` file

`ocamlopt -c U.lcnf` uses the compiled interface `U.cmi`, which must
exist, and does not check that the module has those exports at those
types. A wrong `.mli` lets a client use values at the wrong types. A
`.lean` file is not affected, since the driver generates its `.mli`.
Direct `.lcnf` input is for the driver and for tests only.

**Fix.** The exporter writes the ordered, typed signature of the exports
into the `.lcnf` file, and the compiler checks the `.cmi` against it.

### D5. The signature of an `@[extern]` runtime function is not checked

The translator looks up a runtime function by name only. This declaration
compiles, and a call of `addOne` passes one argument to a function of two:

```lean
@[extern "lean_nat_add"] opaque addOne (a : Nat) : Nat
```

Lean's C compiler rejects it. The tests check the externs of Lean's own
libraries (`lean_test extern-signatures`), and nothing checks those of
user code.

**Fix.** A comparison of the arity and the representations that the
translator assigns to a call with the type of the function in the
runtime's `.cmi`.

### D6. The order of two `[init]` actions

A program can run two initialisers of one module in the opposite order to
that of native Lean, without an error.

Lean runs the initialisers in the order in which it compiled their
declarations, and does not store that order. The exporter uses the order
in which the declarations received their attribute, and rejects a module
in which their positions contradict it (see "Compilation" in
`LEAN-SEMANTIC-DIFFERENCES.md`). An `attribute` command can give an
initialiser its attribute (`[init]` or `[builtin_init]`) after a second
initialiser, which Lean compiled later, has the same attribute. The
positions do not reveal this in four cases:

- a macro, or another command that elaborates commands, made Lean compile
  the two declarations in the opposite order to that of their positions;
- one use of a macro declares both, at one position;
- one of the two has no recorded position;
- one command declares both, in a `where` clause or in a `mutual` block
  whose declarations are not all one group.

The first case, which the test module `Initswapped` records:

```lean
macro "later " a:command " after " b:command : command =>
  `($b:command $a:command)

later @[init] def first : IO Unit := IO.println "first"
  after def second : IO Unit := IO.println "second"

attribute [init] second
```

Native Lean runs `second`, then `first`. The program built here runs
`first`, then `second`.

**Avoiding it.** Give each initialiser its attribute in its declaration,
and not with an `attribute` command.

**Why it is not fixed.** The `.olean` file does not show whether an
`@[init] def` or an `@[init f] opaque` received its attribute in its
declaration. The rule that closes the fault therefore rejects every module
that has such an initialiser and another of the same kind. That rejects
ordinary uses of `[init]`.

**Fix.** An exporter that runs in the process that elaborates the file, or
that receives the order from it.

### D7. A callback of a dropped promise can hold up another one

A program does not end, where native Lean's ends:

```lean
@[noinline] def schedule (r : IO.Ref Nat) :
    BaseIO (Task Nat × Task Unit) := do
  let p ← IO.Promise.new (α := Unit)
  let gate ← BaseIO.mapTask (sync := true) (fun _ => pure 100) p.result?
  let job ← BaseIO.mapTask (sync := true) (fun _ => r.modify (· + 1))
    p.result?
  return (gate, job)

def main : IO Unit := do
  let r ← IO.mkRef 0
  let (gate, job) ← schedule r
  r.modify fun n => n + gate.get
  IO.wait job
  IO.println s!"{← r.get}"
```

Native Lean prints `101`: it drops `p` as soon as `p.result?` has been
evaluated, before either callback is registered, so each `mapTask` runs
its function at once. Here a collection finds `p` dropped later, while
`main` is inside its `modify` and waits for `gate` (see "No reference
counts" in `LEAN-SEMANTIC-DIFFERENCES.md`). The synchronous callbacks of
the dropped promises that have been found run in sequence. The callback
that modifies `r` runs first, and waits for the reference, which `main`
holds. The callback that resolves `gate` is behind it and never runs.

A second form needs `unsafe` code. A task that puts (`ST.Ref.put`) a
reference that another task took, while it holds one that it took itself,
is counted as holding none. Its next wait can then run a callback that
modifies the held reference, and that callback waits for code below it on
the same stack.

**Avoiding it.** The program above prints `101` if `main` waits for `gate`
before its `modify`, or if `schedule` registers `job` before `gate`.

**Fix (later work).** The recommended design queues one item of the pool
for each dropped promise. A fiber carries out the callbacks of that
promise one at a time, in their present order, and a callback that waits
passes the remaining ones to a new item. A separate task for each
callback would not keep that order.

## Decisions for the owner

Each entry is a choice, except the entry on unsafe code, which is a limit
that is documented and not prevented.

- **Arrays.** An update of an unshared array was measured at about 40
  times Lean's cost, a `swap` at about 100 times and a read at about 3
  times. An update of a shared array costs less than Lean's, which
  copies. About 60% of the time of an update is in the C primitives that
  copy a leaf or a node. Copying full nodes without a C call would take
  about a quarter off `set` and `swap`, and is small but ugly. Updating
  in place where the translator proves an array unshared would give
  Lean's cost for loops that fill an array, and needs an analysis and a
  second set of runtime functions.
- **Unboxed floats in `Array Float`.** A leaf whose elements are all
  floats could hold them unboxed, in 8 bytes for each element in place of
  24. Each read and write of any array would then test the kind of the
  leaf. A read would allocate a box unless the translator joined it to the
  unboxing that follows, and storing a value of another type would convert
  the leaf (`CR` in `lean/runtime/lean_array.ml`).
- **The cost of a wait inside `IO.Ref.modify`.** Each thread counts the
  references that it has taken and the thunks that it is forcing
  (`Lean_task.hold`). While the count is not zero, a wait runs no callback
  of a dropped promise on its own stack. The count is slow: `take` and
  `put` in a loop take 8.9 ns in place of 4.4 ns. The locks of `Std.Sync`
  use it too, and it stays raised in a task whose lock another task
  unlocks. The fix of D7 removes the need for the count.
- **Proofs and values that unsafe code forges.** A module of the program
  is rejected if it depends on a proof that is not genuine, so a
  hypothesis is trusted at a cast. That rule does not examine unsafe code,
  which can prove any statement, and can make a value that its type does
  not describe (see "Casts that are not detected" in
  `LEAN-SEMANTIC-DIFFERENCES.md`). Rejecting every `unsafe` declaration of
  a program would prevent this. The rule on proofs rejects at most 284 of
  the 4,558 files of Lean's tests that the check of casts accepts. In the
  census that gave that number, 13 were rejected only for a declaration
  `@f = @g` that nothing uses.
- **The pinned Lean installer in CI.** `.github/workflows/build.yml` pins
  elan 4.5.0, with a SHA-256 digest for x86_64 and for aarch64 Linux. Both
  digests came from the GitHub API: verify them before relying on them.

## Deferred: later work

Below, `tests/lcnf` is `middle_end/flambda2/tests/lcnf`, and `LcnfExport`
is `lean/tools/LcnfExport`.

### Simplifications to consider

- **The reader of s-expressions** (`lean/lcnf/lcnf_sexp.ml`) could be
  replaced by an existing library, vendored under `external/`.
- **A Lean with a slightly different standard library** could be
  supported, instead of the unmodified upstream one. This could for
  example avoid the treatment of the identity of objects.
- **`Nat` and `Int`** could be implemented with an existing library such
  as Zarith. This may depend on the previous item.
- **`ocamldep`** could print the dependencies of Lean files, as
  `ocamlopt -lean-deps` does.

### Exporter

- **No typed record of a unit** (its exports, its initialisers, its
  `main`). The driver scans the `.lcnf` text instead, and the list
  `runtimeExports` of `LcnfExport/ExportModule.lean` is maintained
  manually (the driver check `runtime_exports` detects a stale list).
- **Phases under `module`.** A unit has one initialisation function, where
  Lean has two for a module under `module`. An initialiser marked `meta`
  can therefore run here only, in native Lean only, or at another point
  (see "Compilation" in `LEAN-SEMANTIC-DIFFERENCES.md`).
- **Six modules of Lean's libraries have initialisers with `[init]` and
  with `[builtin_init]`**, which the exporter merges by position
  (`LcnfExport/InitOrderExceptions.lean`). When the pinned Lean changes,
  build the alias `lean-init-order` with a build of that Lean from source
  (see `tests/lcnf/init_order/dune`), and revise the table.
- **A constant subterm that Lean replaced by the closed term of another
  declaration can be computed at each use**: where the function called was
  marked `never_extract` after the declaration, or where the module, under
  `module`, imports the function with a type that is not written as a
  function type (`useStoredClosedTerms` in `LcnfExport/Lower.lean`).
- **The types of constructor indices come from a rerun of Lean's mono
  passes** (`LcnfExport/Rerun.lean`, which lists the assumptions about
  Lean). A declaration that the rerun does not reproduce is rejected,
  unless the difference comes from the indices of two types that Lean
  merged. When the pinned Lean changes, run the driver check
  `index_types_of_libraries`.
  - A declaration with merged indices is exported from the rerun, or
    rejected (see "Constructor indices" in `LEAN-USER-GUIDE.md`). Where it
    is exported, a computation that refers to a function lifted out of it
    is not moved into a closed term. A later declaration for which Lean
    reused such a function at another type is exported from the rerun too.
  - The rerun uses the default compiler options, so an index computed
    under an option that changes the mono passes, such as
    `compiler.small`, can be rejected.
  - The rerun covers every loaded module that computes an index, once in
    each run of the exporter that needs the type of one.
- **The search for the closed terms of a declaration that has one can
  take exponential time and memory**: the work doubles with each binding
  of a chain `let a1 := a0 + a0`, `let a2 := a1 + a1`.
- **`@[export c]` on a declaration without code is counted.** With `api`
  marked `@[implemented_by impl]` and `@[export c]`, and `impl` marked
  `@[export c]` too, a call through `@[extern "c"]` becomes a call of an
  external function, and the link fails with an undefined reference to
  `c`.
- **A call through `@[extern "c"]` reaches the `@[export c]` definition
  only if both have the same parameters without the erased ones.** Lean's
  C code keeps an erased parameter of an exported definition: one program
  that Lean links fails to link here, and one that Lean's C compiler
  rejects links.
- **A constructor `C` with more than 255 pointer fields is wrongly
  rejected** where a macro declares it, and in most cases where the first
  constructor of its type is `C.spill`, with pointer fields only.
- **The exporter reduces the type of a state within its own limits**: a
  module that raises `maxRecDepth`, and that Lean compiles, can be
  rejected, with a message that suggests that option.
- **`compiler.postponeCompile` true at the end of a file with `module`.**
  Lean writes no `.ir` data for the module. The file is rejected, although
  Lean compiles it. The message names the files that Lean did not write,
  and the option.

### Reader and translator

- **A constant of Lean's libraries whose computation calls a missing
  primitive stops the program before `main`**, used or not, since a module
  computes its constants when it is initialised. When the pinned Lean
  changes, run the tests that import all of `Lean` or of `Lake`, with
  `LEAN_TEST_IMPORT_ALL=1`: their first build takes about an hour and 18
  GB of memory.
- **The runtime's own modules are visible to OxCaml clients** (see "What
  OxCaml code must not do" in `LEAN-USER-GUIDE.md`). Hiding them changes
  how the translator finds runtime functions, which is by name in
  `Lean_runtime`.
- **The reader of a description** (`lean/lcnf/lcnf_interface.ml`) accepts
  more than the exporter writes, without giving a wrong interface. A type
  nested 300,000 deep ends the compiler with `Stack overflow`, without the
  file and the place.
- **The symbol of a declaration `x` of a module `M` is that of the unit
  of a module `M.lean_x`.** A program with both ends the compiler with a
  fatal error (`Cannot define symbol ...`). Rename the module.

### Runtime

- **A task in a fiber that has waited is resumed only by a free worker.**
  It starves when every worker runs a task that never waits.
- **A host OxCaml program can be left waiting at its end**, when it
  catches an exception that escaped from `Lean_program.run`, or when one
  of its `at_exit` functions waits for a task or a domain that ends the
  process, as an action that raises does.
- **`OCAMLRUNPARAM=c`** makes OxCaml's runtime run the functions
  registered with `at_exit` at every exit, also when an action that
  OxCaml code supplied raises. A function that uses a reference or a lock
  of the abandoned Lean code then waits indefinitely.
- **An asynchronous exception in a host OxCaml program** passes through
  Lean code, which the conversions of `Lean_value` do not prevent. An
  effect whose handler never resumes a function passed to Lean code
  abandons the Lean code in the same way. An asynchronous exception that
  is raised while a domain waits for a task also leaves the scheduler
  inconsistent. The end of the program may then not wait for the tasks,
  or may wait indefinitely.
- **The exceptions that the runtime itself raises into Lean code are not
  audited**: the `Failure` of a primitive stubbed with
  `-lean-stub-missing-externs`, and `Out_of_memory` in a primitive. In a
  task such an exception ends the program. On the main domain it passes
  through the Lean code to the client.
- **`IO.Process.output` and `IO.Process.run` with an input are slow** in a
  program whose entry point is OxCaml code that calls
  `Lean_program.start`, by seconds where the heap is large. Linking with
  `-ocamlrunparam s=8M` avoids it. The driver adds that setting for a
  program whose entry point it generates, unless `s` is already set.
- **A recursive mutex (`Std.RecursiveMutex`) can be granted to a task that
  runs on the stack of its holder**: one that the holder waited for before
  a worker had started it, or any task with `LEAN_NUM_THREADS=0`. In Lean,
  `lock` waits there and `tryLock` fails.
- **Timed collections that find nothing.** A promise counts as unresolved
  while its synchronous callbacks run, and a task that waits for a lock or
  a condition variable of `Std.Sync` waits for a promise. The waiting
  domains then make timed collections.
- **Conversion of large numbers to and from decimal is quadratic.**
- **`Runtime.deepCopy` of OxCaml data that contains `Null`** (of
  `or_null`) fails with the error "external objects cannot be copied".
- **The unused half of the word of a `Float32` field in a mixed block is
  not cleared**, so `Lean_share_common` (see D2) may leave equal records
  as distinct objects.
- **The version numbers and the commit in `lean_version.ml` are maintained
  manually.** The build checks them against the name of the toolchain in
  `lean/VERSION`, which contains neither the commit nor, for a nightly,
  the numbers.

### Driver

- **A library** (`-lean-library`) contains modules of the toolchain only,
  and the modules below one root must be compiled into one output
  directory.
- **The Lean directory** (`-lean-dir`) has no lock, and does not record
  the options of the units of Lean's libraries (see "The Lean directory is
  a cache for interactive use" in `LEAN-USER-GUIDE.md`).
  - Two commands that run in it at the same time can both succeed and
    leave a unit that has code of two compilations of a module. A later
    link accepts it.
  - Without the record `U.lean-user`, the driver takes a user module for
    one of Lean's libraries. A compilation of an importer can then compile
    the unit again, into `lean_lib.cmxa`, and a later link without `U.cmx`
    can contain code of two compilations.
  - A failed export of a module `details` leaves its `.olean` file and an
    empty record of the unit `Details`. A module `Details` compiled
    afterwards writes that record, an importer of `details` is checked
    against it, and a program can contain code of two compilations.
- **A link compares the compilations of the loose `.cmx` files compiled
  from Lean, and of no other unit** (see "What is not checked" in
  `LEAN-USER-GUIDE.md`).
  - No record is read for a unit of an archive, a pack or a plugin
    (`-shared`). The link detects no OxCaml unit there in the place of a
    unit that a Lean unit needs, and none with the name and the interface
    of a unit of Lean's libraries.
  - The rejection of a loose OxCaml unit with the name of a needed unit is
    too wide: a unit also needs a user module that it only imports with
    `meta import`, or all of whose code Lean inlined.
  - A record `U.lean-user` cut short after its line `compilation` is read
    as complete.
- **The driver runs the Lean `main` of the last file of the program
  only.** It warns about another `main` only if that file is a Lean
  module: OxCaml code that comes last can call `main` itself.
- **With `-nocwd`, a command that compiles a Lean file and an OxCaml
  file** can link a stale object of the OxCaml file from an `-I`
  directory. Naming the OxCaml file with `./` avoids it.
- **The `.cmi` file and the symbols of a unit depend on the units that the
  same process compiled before**, as for OxCaml files. The driver
  therefore compiles again the units that depend on a unit of the Lean
  directory that it compiles again.
- **A copy of a `.cmi` file of the Lean directory, in an `-I` directory
  or the current directory,** is found first. It is stale if the driver
  compiles the unit again with another interface: commands then fail
  ("inconsistent assumptions over interface") until the copy and the
  units compiled with it are removed.
- **A link looks up twice a `.cmx` file that is not at the path given**,
  and can find two files: the program then has stale code, or does not
  run Lean's `main`.
- **A manifest entry that gives the `.cmx` file of a Lean unit under a
  name without that extension** (`Status.cmxa`, `Status`) is linked as an
  ordinary unit: its `main` does not run, and the link reports nothing.
- **The exporter that `OCAMLLIB` or an `-I` directory gives** is not
  checked to be the compiler's own.
- **The driver writes a file of the Lean directory through a symbolic
  link**, and into a hard-linked copy.
- **After a failed compilation of a module `Input`, `-lean-library`
  accepts an importer** where `input.olean` remains or the directory
  cannot be listed.
- **On a file system that ignores case, a module `LAKE` is accepted**,
  although `Lake` is a root of the toolchain.
- **With `-lean-library`, a unit is rejected unless the directory of its
  `.olean` file is searched before every other directory with its
  record.**
- **A Lean option that the compiler's parameter file sets for one
  file**, also `lean-allow-unsafe-casts`, applies to the files after it
  in the command.
- **A script given with `-lean` that changes `LEAN_PATH`**
  (`lake env lean`), with the Lean directory: the driver can export an
  older `.olean` file of the module in place of the file just written,
  or compile a module that only Lake built once, as a unit of Lean's
  libraries. When that module changes, the program mixes old and new
  code, with no message. `-lean-library` rejects both.
- **A script given with `-lean` that changes the output of `--version`**,
  by a carriage return or another line, is rejected as another version of
  Lean.
- **`-lean-deps` does not check the version of Lean** that it runs. The
  compilation of the file does.
- **`ocamlnat` lists the Lean options of `ocamlopt`**, accepts them and
  ignores them.
- **Files of another build of the compiler are not all rejected.** The
  format of `.cmx` and `.cmxa` files changed without new magic numbers,
  and the version of the records stayed. A file of an OxCaml unit from
  before that change is read as a unit compiled from Lean (a link asks
  for its record, and `ocamlopt -a` can crash). A unit of the user from
  another build with the same version can be accepted. Compile every
  file again when the compiler changes.
- **A link of a program reads each `.cmx` file of its command line once
  more than the linker does**, and twice more if it finds a unit compiled
  from Lean. In a link without any Lean unit, the alerts for libraries in
  directories that the compiler adds by itself can come in another order,
  another of two errors can come first, and with a limit of 128 open
  files a link of about 70 loose `.cmx` files fails.
- **With `-lean-library`, a compilation tests several files in each `-I`
  directory for each needed library unit**, which a network file system
  can make slow.
- **Two error messages mislead.** The error for a command that disables
  `layouts` or `small_numbers` names `-no-extension` and
  `-extension-universe`, also where `-disable-all-extensions`, or
  `disable-all-extensions=1` in `OCAMLPARAM`, disabled the extension. The
  error for a file `N.lean-deps` that describes another module assumes two
  modules with the same unit, which holds only for names that differ in
  the case of the first letter.

### Tests

- `tests/lcnf/runtime_checks.ml` should be split.
- No test runs `-lean-make-library` with `-nocwd` and `-lean-modules`.
- Two tests take their expected output from Lean's interpreter, not from
  its native backend: `tests/lcnf/driver/library/library_compile_link.t`
  and the Mandelbrot test (`mandelbrot/dune`).
- No test covers the error for either way of disabling all extensions, or
  the last case of D6.
