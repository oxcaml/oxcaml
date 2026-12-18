# Known issues in the OxCaml backend for Lean

This file lists the problems found by the reviews of the branch that are
neither fixed nor documented as differences. Each of them needs a decision
or later work.

## Deferred: bugs that need a design

Each of these needs a design decision rather than a local change. The
first three form one piece of work: deciding which values may pass between
OxCaml and Lean, and at which types (item 4.7 of the plan in
`LEAN-LCNF-REVIEW.md`). The last two are checks on the inputs of the
compiler (item 4.8).

### D1. Erasing a proof turns a safe function into a cast

- **What happens.** The interface generator drops arguments and fields
  that are proofs, but keeps the type variables that the proofs relate.
  `def convert {α β : Type} (eq : α = β) (x : α) : β` is exported as
  `unit -> unit -> unit -> 'a -> 'b`. An OxCaml client can use it to
  change the type of any value without using `Obj`.
- **Where.** Review lines 51-67 (`Witness.lean`).
- **Why deferred.** The fix determines what the typed interface may
  export. Either such declarations are left out, or the proof becomes a
  typed witness that the client must supply. Both options change which
  Lean declarations OxCaml code can call.
- **What would fix it.** Do not export a declaration (or make a type
  abstract) when an erased proof relates type variables that are
  otherwise unrelated in its OxCaml type.
- **Related, fixed.** Declarations marked `unsafe` are no longer exported
  (review lines 68-72), except a program's `main`.

### D2. `ShareCommon.shareCommon` merges OxCaml references of different types

- **What happens.** A Lean function of type `α → α` that calls
  `shareCommon` is exported as `'a -> 'a`. Applied to
  `(ref 0, ref false)`, it merges the two references into one object,
  because an OxCaml reference looks like an immutable Lean constructor with
  one field. Writing to the first reference then changes the second.
- **Where.** Review lines 74-88 (`Inter.lean`, `interop.ml`).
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
- **Where.** Review lines 92-101 (`Check.lean`, `client.ml`).
- **Why deferred.** This needs the same decision as D1 and D2. The
  interface exports bounded unsigned types as `int` and trusts the client.
- **What would fix it.** Export `UInt8`, `UInt16`, `UInt32` and `Char` as
  abstract types with checked constructors, or wrap each exported
  function so that it checks or masks such arguments.
- **Related, fixed.** `getObjTagNat` on an immediate no longer returns a
  negative or 64-bit `Nat` (review lines 102-112).

### D4. A hand-written `.mli` is not checked against a `.lcnf` file

- **What happens.** When `ocamlopt` compiles a `.lcnf` file directly and
  an `.mli` of the same name exists, the compiler uses that interface
  without checking that the module has those exports at those types. A
  wrong `.mli` lets a client use values at the wrong types.
- **Where.** Review lines 127-139 (`rev-main/reverse.sh`).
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
- **Where.** Review lines 143-151 (`Foreign.lean`).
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

- **Arrays.** `LEAN-ARRAYS-DESIGN.md` lists ways to make updates cheaper,
  with the gain and the cost of each. Copying full nodes without a C call
  would take about a quarter off `set` and `swap`, and is a small change
  but an ugly one. Updating in place where the translator proves an array
  unshared would give Lean's cost for loops that fill an array, but needs
  an analysis and a second set of runtime functions.
- **The cost of a wait inside `IO.Ref.modify`.** A domain that waits for a
  task runs the synchronous callbacks of dropped promises on its own stack.
  A wait made inside `IO.Ref.modify` could therefore run a callback that
  modifies the same reference, and wait indefinitely (third confirmation
  review, blocker 7, `Refwait`). To prevent this, each domain counts the
  references taken and the thunks being forced, and a wait runs no such
  callback while the count is non-zero (`Lean_ref.held`). This mechanism is
  in place for now, and it is a performance problem. Every `modify` and
  `modifyGet` of a reference, and every forced thunk, looks up domain-local
  state and updates the count. `take` and `put` of an unshared reference
  in a loop take 8.9 ns instead of 4.4 ns. A cheaper way to keep the
  callbacks off a stack that holds a reference is needed.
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

Structure, with no change of behaviour:

- splitting `lean_runtime.ml`, `lean_io.ml`, `lean_expr.ml` and the
  exporter's stages;
- the scheduler of `lean_task.ml`;
- one classifier of objects for `lean_copy.ml`, `lean_share_common.ml` and
  `lean_share.ml`;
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
  it catches an exception that escaped from `Lean_types.Program.run`, or
  when one of its `at_exit` functions waits for a task that ends the
  process. In both cases the main domain already owns the end of the
  process, and nothing ends it (third confirmation review,
  `probe/app/host`, `host_domain`). Programs whose entry point is
  generated by the driver are not affected. `Program.run` could claim the
  end of the process only when it is the last thing that the main domain
  does.
- While a callback on an already resolved promise runs, the promise still
  counts as unresolved, so a domain that waits during that time makes
  timed collections that find nothing (third confirmation review,
  `all_resolved`).
- `-nocwd -lean-make-library` works, because the driver names its own
  files explicitly (the fourth confirmation review ran it). However, no
  driver check covers it, since making a library takes about a minute.
- `-I-manifest`, `-H-manifest` and a directory whose name contains a colon
  are rejected when a Lean file is compiled or linked, but not by
  `-lean-make-library` (fourth confirmation review, `make-extra.log`).
- In a command that compiles a Lean file and an OxCaml file with `-nocwd`,
  the object of the OxCaml file is looked for in the search path, as
  `ocamlopt` does for any `.ml` file. A stale object with the same relative
  name in an `-I` directory is therefore linked instead (fourth
  confirmation review, `mixed`). The guide advises naming the file with
  `./`. Making the driver pass an explicit name would need a change to
  `driver/compenv.ml` that affects every OxCaml program.
- Conversion of large numbers to and from decimal is quadratic.
- `lean_version.ml` is maintained manually, not generated from the
  toolchain.
- The six CFG passes with which Lean files are compiled stay enabled even
  when the corresponding `-no-...` option is given.
- Errors from the translator name the declaration but give no source
  position.
- Two runs of the tests with the same key share one work directory.
- In a mixed block with a `Float32` field, the unused half of the field's
  word is not cleared. This is why `shareCommon` may leave equal records
  as distinct objects.
