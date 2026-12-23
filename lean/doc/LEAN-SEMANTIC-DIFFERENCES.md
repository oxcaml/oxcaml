# Where Lean code compiled by OxCaml behaves differently

Lean code compiled by `ocamlopt` should behave as it does when compiled by
Lean's own compiler. This document lists the cases where it does not. Most
of them follow from one fact: Lean values are ordinary OxCaml blocks,
managed by OxCaml's garbage collector, with no reference counts.

Features that are not supported at all are listed under "Not supported"
in `LEAN-USER-GUIDE.md`.

## No reference counts

Lean acts on a value when its last reference is dropped. This backend acts
when a garbage collection finds the value unreachable, which can be much
later.

- **Handles.** A dropped handle is closed after a collection has found it
  unreachable, and the delay has no bound. Until then its file lock is
  held, the reader of its pipe sees no end of input, a child that writes
  to its pipe keeps running, another program cannot execute a file that
  it wrote (`ETXTBSY`), and on NFS `removeDir` can fail.

  The child of `IO.Process.output` or `IO.Process.run` with an input sees
  the end of its input when such a handle is closed. In a program whose
  entry point is OxCaml code that calls `Lean_program.start`, the call
  can therefore take over a second, where Lean takes milliseconds: link
  the program with `-ocamlrunparam s=8M`. In any program, a hundred such
  calls at once on more than a hundred domains can take minutes.
- **Dropped tasks.** A task created by `Task.spawn`, `Task.map` or
  `Task.bind` still runs when nothing refers to it. Lean discards such a
  task if it is queued, and asks it to cancel if it is running.
- **Dropped promises.** A promise that is dropped unresolved resolves to
  `none`: in Lean at the drop, here once a collection has found it
  unreachable and a domain has then resolved it. Neither step is bounded
  in time. The domain is an idle worker of the pool, the main domain at
  the end of the program, or a domain that waits for a task while it
  holds no reference being modified, forces no thunk, and neither holds
  nor waits for a lock of `Std.Sync`. A wait for the promise does not end
  if no such domain comes (see also D7 in `LEAN-KNOWN-ISSUES.md`). A
  program that polls (`IO.hasFinished`, `IO.Promise.isResolved`) or
  sleeps instead of waiting may never see the promise resolved. The order
  of the callbacks can differ too. Lean drops a promise where the
  compiled code last uses it, and runs a synchronous callback that is
  registered on its result after that point at once. Here the promise is
  found dropped some time later, and its callbacks then run with the most
  recently registered first: three such callbacks that append `1`, `2`
  and `3` to a string give `123` with Lean and `321` here.
- **Array updates.** An `Array`, `ByteArray` or `FloatArray` is an
  immutable tree. `set`, `push`, `pop`, `swap` and `ByteArray.shrink`
  take time proportional to the logarithm of the size, and allocate,
  whether or not the old array is used again. In Lean they take constant
  time when the reference count is one (amortised for `push`, which
  copies a full array), and copy the array otherwise. A string is never
  updated in place either: each append copies it.
- **Elements of arrays.** A replaced or popped element is released when
  the last array that contains it is collected, not at the update.
- **Capacities.** `Array.emptyWithCapacity`, `ByteArray.emptyWithCapacity`
  and similar functions reserve nothing, so they accept a possible size
  of an array that Lean could not allocate. `Array.replicate` and
  `ByteArray.replicate` accept one too when the result fits in memory.
- **Exclusivity.** `isExclusiveUnsafe` is false for every object that is
  not a scalar, where Lean tests the reference count. `dbgTraceIfShared`
  never prints anything. The `LEAN_ABORT_ON_NONLINEAR` checks are not
  implemented.
- **`Runtime.forget`, `hold`, `markMultiThreaded` and `markPersistent`**
  do nothing.

## Object identity

- **Addresses.** `ptrAddrUnsafe` returns eight times a number that is
  assigned to the object when it is first queried. The result is stable
  and is never reused, but it is not an address and is unrelated to
  allocation order, and hashes computed from it differ from Lean's.
  `ptrEq`, `ptrEqList` and `withPtrEq` compare the values themselves and
  assign no number. The address of a scalar differs from Lean's for a
  negative `Int`, and for a constructor without fields that follows a
  constructor with fields.
- **One object here, two in Lean:**
  - a function taken as a value in two modules;
  - a string literal, also where Lean makes a new string at each
    evaluation (`set_option compiler.extract_closed false`);
  - a shared array after an update that changes nothing (`swap i i`,
    `pop` of an empty array, a `copySlice` of no bytes, `markLinear`).

  `ptrEq` is then true where Lean's is false, and `withPtrEq` does not
  call its comparison, so a `dbgTrace` in it prints nothing.
- **Scalars.** OxCaml integers have 63 bits. A `Nat` from 2^62 to
  2^63 - 1 is a block here and a scalar in Lean. An `Int` beyond 32 bits
  that fits in 63 bits with its sign is a scalar here and a block in
  Lean. `isScalarObj`, `isExclusiveUnsafe` and identity differ on such
  values. Arithmetic does not.
- **`ShareCommon.shareCommon` returns its argument.** Lean returns an
  equal value in which equal constructors, arrays, strings and numbers
  are one object. `ShareCommon.State.shareCommon`, which
  `withShareCommon` calls in `ShareCommonM`, likewise returns its value
  and its state unchanged. A program that relies on the sharing uses more
  memory and time. The reason is given under D2 in
  `LEAN-KNOWN-ISSUES.md`.
- **Sharing in `Expr`.** The functions of Lean's kernel that traverse a
  term (`instantiate`, `abstract`, `liftLooseBVars`, `hasLooseBVar`,
  `replace`, `find?`, `instantiateLevelParams`, `==`, `Expr.lt` and their
  variants) recognise a shared subterm by its depth, where Lean uses the
  reference count. The results are equal to Lean's. The identity of
  their subterms, the number of applications of the function given to
  `Expr.replace`, `find?` or `findExt?`, and the time taken on a term
  with many equal subterms can differ. `eqvBudgeted` and `equalBudgeted`
  can return `undef` where Lean returns a definite answer, or the
  reverse.

## Casts

A cast changes the type of a value and not the value. OxCaml does not
represent a Lean value as Lean does, so a value that is built at one type
and read at another can be read wrongly here where the program that Lean
builds works: the `Nat` 300 cast to `UInt8` is 44 in Lean and 300 here.
The compiler examines each cast in the body of a definition of a module,
other than a proof, and rejects the casts described below.

### Casts that are examined

- `unsafeCast`.
- A cast by a proof that two types are equal: `cast`, `Eq.mp`, `Eq.mpr`,
  `h ▸ e`, a rewrite of a type by a tactic, and the recursors of `Eq` and
  `HEq` to which Lean elaborates these, with their variants.
- A definition whose body only applies a cast to one of its parameters,
  with or without the last arguments of the cast (`def coerce := @cast`).
  The cast can be another such definition.
- A declaration that Lean's compiler replaces by a cast, through
  `@[implemented_by]` or a `@[csimp]` theorem.

An application of such a definition or declaration is checked as an
application of the cast. A definition, or a method of an instance, is
examined where it is declared, not where it is inlined.

### Which casts are rejected

The two types that Lean's elaborator recorded for the cast are compared
(see "The same representation").

| Result | `unsafeCast` | Cast by a proof |
|---|---|---|
| The same | accepted | accepted |
| Different | rejected | rejected, even if the proof is trusted |
| Not comparable | rejected | rejected unless the proof is trusted |

Two types that are not comparable count as one type if Lean finds them
equal by definition, within a limit on its work. A definition is rejected
if Lean cannot reduce a type of one of its casts within its limits.

A proof is trusted unless it depends on `sorry`, on an axiom other than
`propext`, `Quot.sound` and `Classical.choice`, or on an `unsafe`
declaration:

- It depends on these through the declarations that it uses, as for
  `#print axioms`, except through a safe declaration that is a type, a
  function to types or a predicate. A proof by `native_decide` declares
  an axiom, so it is not trusted. Neither is a proof by `bv_decide`,
  unless simplification alone proves the goal.
- A hypothesis is trusted: a variable of the proof that a function, a
  `match` or the declaration binds is not examined. The arguments that a
  cast lacks where it is written are such variables. The rule of "The
  proofs of a program" justifies this trust.
- In the proof, a variable of a `let` or a `have` stands for its value. A
  `fun` that is applied directly to its arguments is replaced by its
  body, repeatedly. A function that a `let` or a `have` names is not.
- For a definition that only casts, the proof is every argument other
  than the value and the types, with everything that the definition
  itself uses.

The casts that Lean generates for a type with computed fields, and those
of Lean's libraries listed in
`lean/tools/LcnfExport/CastExceptions.lean`, are accepted.
`Init.Data.Nat.BigRuntime` is not compiled. A declaration that refers to
one of its declarations, other than in the proof of a theorem, is
rejected, with or without `-lean-allow-unsafe-casts`.

### The proofs of a program

A hypothesis is trusted at a cast, so every proof that the code of a
program passes to a cast must be genuine, and true of the code that runs.
When a module of the program is compiled, these declarations are
examined:

- each declaration of the module that has code, or that code can name:
  every declaration except a theorem, an axiom, and a definition or
  opaque constant of a proposition, unless it is `unsafe`;
- each theorem, axiom, definition or opaque constant whose statement is
  `@f = @g` for two constants, in the module and in the modules of the
  program that it imports, even if nothing uses it. Lean accepts the
  attribute `@[csimp]` on each of these. With the attribute, which the
  compiled file of a module does not record where it is `local`, Lean's
  compiler replaces `f` by `g`;
- every declaration of the program, of any module, to which the type or
  the value of an examined declaration `d` refers, and those from which
  Lean compiles the code of `d`: the implementation that
  `@[implemented_by]` names, the constant `d._unsafe_rec` if there is
  one, the action of `[init f]`, and the csimp theorem that replaces `d`.

Any other theorem, or definition of a proposition, that no examined
declaration uses can contain `sorry`. The module is rejected if an
examined declaration:

- is, or refers to, an axiom other than `propext`, `Quot.sound` and
  `Classical.choice`: `sorry`, an axiom of the program, the axiom that
  `native_decide` or `bv_decide` declares for a proof that it makes by
  running compiled code, or an axiom of Lean's libraries such as
  `lcProof`;
- or refers, in its type or in its value, to the definition
  `f._unsafe_rec` that Lean makes for the code of a recursive function
  `f` of another group of mutually recursive functions. Lean's kernel
  unfolds that definition without a check that it ends, so a term that
  refers to it can pass for a proof of a false statement;
- or has a name of the form `f._unsafe_rec`, and is not the definition
  that Lean makes under that name. Such a declaration of the module is
  examined even if nothing uses it. Lean's compiler compiles `f` from
  any constant of that name, and compiles a reference to the name as a
  reference to `f`, so a theorem about either can be false of the code
  that runs;
- or has the attribute `[init f]` or `[builtin_init f]`, and is not an
  opaque constant. The program may compute a definition with `f` when
  it starts, so a theorem about the definition can be false of the
  program.
  A constant that `initialize` declares is opaque, and is accepted.

A proof in an `unsafe` declaration is not examined (see "Casts that are
not detected"). Neither are the declarations of Lean's libraries, whose
compiled files are in the directory of the toolchain: a program can call
a library function that uses `lcProof`.

### `-lean-allow-unsafe-casts`

The option accepts the rejected casts in the modules that the command
compiles, and does not apply the rule on proofs to them. The behaviour of
the program is then undefined where it reads the value at the new type. A
`match` on the value, a field and a constructor index can each give a
wrong answer or stop the program.

### The same representation

Each type that is compared is first reduced. Its definitions are unfolded
at the head, as Lean's compiler unfolds them. Then:

- A structure with exactly one field that is not a proof, a type or a
  function to types (`Subtype`, `Fin`) is replaced by that field, as in
  Lean's compiler. A recursive type, an `unsafe` type and a type of the
  runtime (`UInt8`) are not replaced. Neither is a structure in which
  only the other fields mention a type parameter (`IO.Ref α`).
- A quotient (`Quot`, `Quotient`, `Squash`) is replaced by the type that
  it divides.
- A type `T._impl`, by which Lean implements a type `T` with computed
  fields, is replaced by `T`.

Two types then have the same representation in these cases only.
Arguments that must be identical are compared as terms: they are reduced
no further, and proofs among them are not compared.

1. Both are erased: each is a proposition, a type of types, or a function
   type whose result is erased.
2. One of them is opaque: `NonScalar`, `PNonScalar`, a type declared with
   `opaque` or `axiom`, or a component of such a declaration (`Dynamic`).
   The declaration must have no part that is compiled: its type is
   erased, a non-recursive structure whose fields all have such types (as
   in `opaque Spec : NonemptyType`, whose `Spec.type` is opaque), or a
   function to such a type. Two applications of one opaque type must have
   identical arguments.
3. Both are function types whose argument types have the same
   representation, and whose result types have. Dependent result types
   are compared with one variable for the argument.
4. Both are applications of one inductive type without indices, such as a
   type of the runtime (`Nat`, `Array`, `String`), and both of these
   hold:
   - The two arguments for each type parameter that a field mentions
     agree. If every field that mentions the parameter is a proof, or
     uses it only as the type of a value (`Array α`, `Option (α × Nat)`,
     `IO.Ref α`), they must have the same representation. The parameter
     is the type of a value where it stands alone, in a function type, or
     as the argument for such a parameter of another such type. A family
     of types of which the fields store results (`Sigma β`) is compared
     by its results, with one variable for each argument. For any other
     parameter, such as one that a constructor passes to a type variable
     or to an opaque type, the two arguments must be identical once
     reduced at the head.
   - If an argument is a value, a proposition or a predicate, the types
     of the fields have the same representation, in order, in the two
     applications. Every field has its place in that order: a field that
     is a proof, a type or a function to types is erased. A recursive
     occurrence of the type with the same arguments is not followed, and
     one with other arguments must be identical in the two. Two
     applications of which only one has such an argument do not have the
     same representation, unless the type has no field.
5. Both are the same application, with identical arguments, of a type
   variable, of a function that computes a type and that Lean cannot
   reduce, of a component of a record of types, or of an inductive type
   with indices.

Two types are different if the comparison reaches two different inductive
types, even with the same fields. They are also different if it reaches
an inductive type and a function type, or an erased type and either an
inductive type or a function type whose final result is an inductive or
an opaque type.

Any other two types are not comparable, as are `m (Array α)` and
`m (Array β)` for a type variable `m`. Where a cast under a monad `m` is
rejected for this reason, cast inside the monad: `unsafeCast <$> action`.

### Casts that are not detected

The result of each of these is undefined, as with
`-lean-allow-unsafe-casts`.

- A value that is cast to an opaque type and cast back to a type other
  than its own. The field of `NonScalar` can also be read as a `Nat`.
- A proof or a value that unsafe code makes. Lean's kernel unfolds an
  unsafe declaration without a check that it ends, so unsafe code can
  prove any statement: `unsafe def forged : A = B := forged`,
  `(unsafeCast () : A = B)`, or `(loop n).property` for an unsafe
  function `loop` that does not end. The rule on proofs does not examine
  such a proof. The check of casts does not trust it where the cast is
  written, but it trusts a hypothesis, to which unsafe code can pass the
  proof. Unsafe code can also make a value that its type does not
  describe. An `unsafeCast` between two types with the same
  representation makes one where the type of the result states a fact
  that the value does not satisfy: an array cast to `Vector α 5`, or `()`
  cast to `{ u : Unit // A = B }`. A proof taken from such a value is a
  hypothesis (see "Decisions for the owner" in `LEAN-KNOWN-ISSUES.md`).
- A declaration whose implementation has another type, or computes
  another result. Lean asks for no proof that an implementation
  (`@[implemented_by]`, `@[extern]`) computes what the definition states,
  so a genuine proof about the definition can be false of the code that
  runs. The type can differ through `setImplementedBy`, which a
  metaprogram can call without the test of `@[implemented_by]`, or
  through `@[extern]`, which has no test. A Lean function exported with
  `@[export]` is called through an `@[extern]` declaration of the same C
  name, whose type can differ wherever both are boxed. A metaprogram can
  also register a rewrite of Lean's compiler directly
  (`Lean.Compiler.CSimp.ext.add`): its theorem need not state `@f = @g`,
  and the compiled file of the module does not record a local entry.
- A declaration that a metaprogram adds with the safety `partial`, as
  Lean adds `f._unsafe_rec`. The rule on proofs accepts a reference
  within its group, and takes that safety as the mark of Lean's
  definition: under the name `f._unsafe_rec`, the declaration supplies
  the code of `f`.
- Code that a metaprogram stores under a name that Lean's compiler
  makes, without a constant of that name. The rule on such names (see
  "Compilation") examines constants only.
- A theorem declared under `set_option debug.skipKernelTC true`: Lean's
  kernel does not check it, and the compiled file of the module does not
  record the option.
- A cast in OxCaml code that uses a Lean module: a conversion of
  `Lean_value` whose assertion is false (see "What OxCaml code must not
  do" in `LEAN-USER-GUIDE.md`).

## Compilation

- **Initialisation order.** Modules are initialised in link order: first
  those of Lean's libraries, in a fixed order, then those of the program
  in command-line order. Each comes after the imports that it refers to,
  and after those that have `initialize` declarations unless only
  `meta import` brings them in. Lean initialises the imports of each
  module in the order in which they are written. Two modules of which
  neither imports the other can therefore be initialised in the opposite
  order.
- **Which modules are initialised.** Only modules that are referred to,
  or that have `initialize` declarations, are linked.
- **Constants and `initialize` within a module.** A constant is computed
  after the declarations on which it depends, not in declaration order
  among the `initialize` actions of its module. It can therefore see the
  value that a reference had before an earlier `initialize` set it.
  Independent constants are computed in an order derived from their
  names.
- **The order of the initialisers of a module.** Lean runs the
  initialisers of a module in the order in which it compiled them. The
  compiler runs those of each kind in the order in which they received
  their attribute: `[init]`, which `initialize` gives, or
  `[builtin_init]`, which `builtin_initialize` and attributes such as
  `[builtin_term_elab]` give. A module that Lean compiles is rejected in
  four cases:
  1. It has initialisers of both kinds. Put each kind in a separate
     module.
  2. The positions of two declarations contradict the order of their
     attributes. An `attribute` command that adds `[init]` after a later
     initialiser, a macro that reorders declarations, a `mutual` block
     and a `where` clause can cause this. Declare each initialiser in a
     separate command, with its attribute, in the order of execution.
  3. Two initialisers of one kind belong to one group of declarations
     that refer to each other: a `mutual` block, or the `where` or
     `let rec` definitions of one declaration.
  4. The internal option `compiler.postponeCompile` postponed the
     compilation of one of several initialisers.

  One difference of order is not detected: see D6 in
  `LEAN-KNOWN-ISSUES.md`.
- **Attributes added after a declaration.** A declaration that an
  `attribute` command marks `[extern]` or `[tagged_return]` after Lean
  has compiled it is rejected, as is a declaration that has both
  `[extern]` and an initialiser.
- **Constants that depend on themselves.** A constant whose computation
  reads the constant, which unsafe code can define, ends the program with
  a stack overflow. Lean reads a value that is not yet set. If an
  `initialize` action computes the constant, the module is rejected. Safe
  code causes that where an `initialize` action refers to a function,
  declared before its definition by `@[extern]` and `@[export]`, that
  reads the constant of the same or of a later `initialize` declaration.
- **Which `main` runs.** A program runs the `main` of the last file given
  to the link, if that file is a Lean module. Lean runs `main` wherever
  its module is among the files linked. If the last file is a Lean
  module, the driver warns about the `main` of an earlier one.
- **Names of modules.** A module whose unit would not have the name of an
  OxCaml module in ASCII (`hello-world.lean`), and a module named after a
  root of Lean's own libraries (`Std.lean`), are rejected. See "Module
  names" in `LEAN-USER-GUIDE.md`.
- **`@[export]`.** A function exported under a C name is found only in the
  module that names it or in its imports. Lean's linker finds it anywhere.
- **Names that Lean's compiler makes.** A module is rejected if it
  declares a constant, of any kind, whose name has a component of a form
  that Lean's compiler gives to the code that it derives from another
  declaration: `_redArg`, `_lam_N`, `_elam_N`, `_closed_N`, `_boxed`,
  `_boxed_const_N`, `_at_` or `spec_N` (`f._redArg`, `g._at_.f.spec_0`). The
  compiler keeps one code for a name and does not test that it made the
  name, so the code of one declaration could run in place of another.
  `-lean-allow-unsafe-casts` does not accept such a name. Ordinary code
  can have `spec_N`, and `spec_01` is rejected too, although the
  compiler writes no zero before a number:
  - a theorem or a structure field (`Stack.push.spec_1`): rename it;
  - private and hygienic declarations of a module with `spec_1` in its
    name, which is part of theirs: rename the file or the directory,
    although the message names a declaration;
  - `syntax "_1" : spec`: add `(name := ...)`.
- **A name with two declarations.** A module is rejected where a name
  that it declares or uses has two compiled declarations, whatever their
  code, in the module or among the modules loaded with it, and where an
  `@[extern]` function is a Lean function exported with `@[export]` whose
  Lean name another module has for another declaration. Lean builds such
  a program where the two declarations have different C names. Two
  modules can each prove a theorem of one name.
- **Erased values.** In a generated interface, the token of the state of
  `IO` has the type `Lean_value.token`, as a parameter and as the result
  of a function. A parameter that is a type or a family of types has the
  type `Lean_value.erased`. OxCaml code passes the value of the same name
  for each. Neither is a `unit`, which is Lean's `Unit` only. A type that
  has the type of the token as an argument, such as a list of tokens or
  the result of an action of `IO` that returns a token, is a
  `Lean_value.t`. An erased value is a function that returns itself when
  applied, as `Lean_value.erased` is. A token that Lean code gives to
  OxCaml code is such a function or `()`. OxCaml code receives these
  values as arguments of the functions that it supplies, and a token also
  as the result of a Lean function. It can only pass them on. Comparing
  one, hashing it or serialising it gives a wrong result or raises an
  exception.
- **Closed terms.** A constant subterm that Lean's compiler moves out of
  its function is computed when it is first used, and then kept, as in
  Lean. The differences are these:
  - A constant subterm of `main` is computed where it stands, whether or
    not the path taken uses it, and again at each call of `main` from
    another module or from OxCaml code. This matters for a term that is
    expensive, panics, traces or does not terminate. A subterm that
    `main` shares with a later declaration is computed once for each.
    None of this applies to a `main` to which a declaration of its module
    refers. An `[init]` attribute that names `main` is not such a
    reference: the constant subterms of that `main` are computed once
    more than in Lean, with the same values.
  - A boxed constant (`_boxed_const`) is computed at first use, and in
    Lean when its module is initialised.
  - Several tasks that first use a closed term at the same time may each
    compute it, where Lean makes the others wait. All of them use the
    value of the first to finish. A subterm that Lean left in place is
    computed once if Lean moved an identical one out of another
    declaration of the module.
- **Code marked `meta`.** The mark changes nothing in a file without
  `module`. Under `module`, a module that a `meta` declaration uses
  through `meta import` is linked and initialised here, and a named
  `meta initialize` (one that declares a constant) runs at its place
  among the initialisers of its module. The program that Lean builds does
  neither if its main module is under `module`. Otherwise it runs every
  initialiser marked `meta` of an imported module under `module` after
  the others of that module, and initialises every module that
  `meta import` brings in, used or not. An action marked `meta` (a
  `meta initialize` without a name, or a `meta def` with `[init]` or
  `[builtin_init]`) in a module under `module` never runs here, and runs
  in Lean in that second case.
- **Unreachable code.** Unsafe code that reaches code that Lean's compiler
  marked unreachable has undefined behaviour here. Lean panics.
- **Object layout.** Block tags number only the constructors that have
  fields, and scalar fields follow OxCaml's layout. `getObjTagNat` is
  compiled as the constructor index of the type of the value, and is
  rejected where that type is not known or is one that the runtime
  represents in its own way (see "Constructor indices" in
  `LEAN-USER-GUIDE.md`).
- **Fused multiply-add on arm64.** Lean never fuses a floating-point
  multiplication with the addition or subtraction that follows it, and
  neither does a Lean unit compiled here, unless `-float-op-fusion` is
  given. A Lean function that the optimiser inlines into an OxCaml unit
  is compiled with the options of that unit, however. The arm64 backend
  then fuses `a * b + c` by default, which rounds once where Lean rounds
  twice. Compile the OxCaml units that call Lean code with
  `-no-float-op-fusion`, as the driver compiles the entry point that it
  generates.

## Tasks

- **Scheduling.** With `-lean-task-fibers`, the default when a unit
  compiled from Lean is given to the link, each task of the pool runs in
  a fiber, and a task that waits yields its worker. It keeps the worker
  if no fiber could be allocated for it, or if it waits inside a call
  from C. Otherwise it resumes when a worker is free. If every worker
  runs a task that never waits, such as a loop that polls a flag, it does
  not resume, where Lean resumes it on the thread on which it waited. Put
  such loops in dedicated tasks. Where tasks do not run in fibers (see
  "Stack size"), a waiting task keeps its worker, and the pool grows up
  to 96 workers, where Lean's grows without bound. Once the pool cannot
  grow, a waiting worker runs queued tasks in fibers.
- **Dedicated tasks.** A dedicated task (`Task.Priority.dedicated`) runs
  on a dedicated domain, outside the pool. Lean sets no limit on the
  number of such tasks. Here the domains that OxCaml allows (128 by
  default, `d` in `OCAMLRUNPARAM`) limit it: to 119 with the defaults on
  a machine with at least nine processors, and to fewer where the pool
  has more than eight workers or a host program has domains.

  A task beyond the limit is delayed until a dedicated domain has
  finished its task. If no dedicated domain exists, it runs in the pool,
  before the other tasks. Only `Task.get` or `IO.wait`, called on a
  domain other than a worker of the pool for a task that is delayed at
  that moment, runs a delayed task earlier, on the stack of the caller. A
  program therefore waits indefinitely, where the program that Lean
  builds ends, if the task of every dedicated domain waits for something
  that requires a delayed task to run, and no such call runs that task.
  `IO.Process.output` and `IO.Process.run` can cause this. They write the
  input of the command and read its standard output in dedicated tasks,
  and then wait for these tasks. While the tasks are delayed, a command
  that waits for the end of its input, or that writes more than a pipe
  holds (at most 64 KiB by default on Linux), does not exit, and a call
  made on a worker of the pool does not return.

  Such a program needs a higher limit: `-ocamlrunparam d=1024` given to
  the link, or `d=1024` in `OCAMLRUNPARAM`.
- **Stack size.** The stack of a fiber has one million words (8 MiB, the
  usual size of the main stack), unless `-ocamlrunparam` or
  `OCAMLRUNPARAM` sets `Xfiber_stack_size`. If the main stack is larger
  when the program starts, tasks do not run in fibers. The link sets this
  size only when a unit compiled from Lean is given to it, as a file or
  in an archive, or when `-lean-task-fibers` is given. The only effect of
  `-no-lean-task-fibers` is that the link does not set it.
- **Redirected standard streams** belong to the task and move with it.
  Where the program has a pool, a task of the pool and a dedicated task
  start with none. Outside any task, the streams belong to the thread. In
  Lean they always do.
- **Locks and condition variables.** `Std.BaseMutex`,
  `Std.BaseRecursiveMutex`, `Std.BaseSharedMutex` and `Std.Condvar` are
  not the locks of the operating system, which block a thread and belong
  to it. A task that waits for one waits as it does for a promise: in a
  fiber, it yields its worker. The differences are these:
  - Requests for a lock are granted in the order in which they were made.
    A reader of a shared mutex waits behind a waiting writer.
    `Condvar.wait` returns only after a notification.
  - A recursive mutex belongs to a task and to the tasks that run on its
    stack, not to a thread. A task that it runs itself (see "`Task.get`
    on a task that has not started") is therefore granted a mutex that
    it holds. In Lean such a task runs on another thread, where `lock`
    waits and `tryLock` fails.
  - Unlocking a lock that nothing holds does nothing, and a task may
    unlock a lock that another task locked. Lean leaves both undefined. A
    task that locks a `BaseMutex` that it already holds waits
    indefinitely.
- **`IO.getTID`** is the process identifier plus the number of the domain,
  and can change across a wait when tasks run in fibers.
- **Heartbeats** (`IO.getNumHeartbeats`, `IO.setNumHeartbeats`,
  `IO.addHeartbeats`) count the words that the domain allocates in its
  minor heap. The first force of a thunk that tasks share is counted,
  where Lean leaves the count as it was. Two threads of one domain share
  the count, where Lean has one for each.
- **End of program.** When `main` returns, the program resolves the
  promises that a collection finds dropped, runs the queued tasks, and
  waits while a task is queued or running. It collects again during the
  wait and after it, and repeats this until a round resolves no promise.
  A promise that is still reachable is never resolved, and nothing that
  depends on it runs. A worker asleep on something that can no longer
  happen, such as a lock, is abandoned, where Lean would not exit. A task
  that a dedicated task queues after the workers of the pool have ended
  runs here, and not in Lean. `IO.Process.exit` does not wait.
- **`Task.get` on a task that has not started** may run the task on the
  stack of the caller, which is visible through `IO.getTID` and the stack
  depth. `Task.get` called from a synchronous task waits, where Lean
  panics.
- **A reference taken by `ST.Ref.take`.** The unsafe `ST.Ref.take` empties
  a reference until `ST.Ref.put` fills it again, and `modify` is a `take`
  followed by a `put`. Until the `put`, every `get`, `set`, `swap`,
  `modify` and `take` on that reference waits, also in the code that
  called `take`. Lean does the same for a reference that another thread
  can reach or that an `initialize` declaration created, and otherwise
  ends the program with the internal panic `null reference read`.

  An OxCaml exception that escapes from a function applied inside a
  `modify` leaves the reference taken: see "Exceptions" in
  `LEAN-USER-GUIDE.md`.
- **`LEAN_NUM_THREADS=0`** runs each task at the point where it is
  started. Waiting for something unresolved, a lock or a notification
  included, is then an error. The same holds when OxCaml allows a single
  domain (`d=1` in `OCAMLRUNPARAM`, or a compiler configured without
  `--enable-multidomain`).
- **`IO.Promise.new` before the task manager runs** (in an `initialize`
  declaration), or with `LEAN_NUM_THREADS=0`, creates a promise that can
  be resolved. Lean stops with an internal panic.

## Input, output and the system

| Case | Lean | This backend |
|---|---|---|
| **Child processes**: the exit status of a child that nothing waits for | collected when the child exits | collected when the program next starts or waits for a child; the child is a zombie until then |
| **Reading ahead on standard input** | one block (4 or 8 KiB) | up to 64 KiB, so a child that inherits standard input while the program runs starts further on |
| **Running out of memory**: an allocation failure that is fatal in OxCaml's runtime | `INTERNAL PANIC: out of memory`, exit status 1 | `Fatal error: Out of memory`, SIGABRT |
| `Handle.read` or `IO.getRandomBytes` with a count that cannot be allocated | internal panic, or the "not enough memory" error for a count within 24 of 2^64 | the "not enough memory" error for a count above 2^49 - 9; otherwise `Handle.read` returns the available bytes; on a handle that cannot read, the "bad file descriptor" error |
| **Stack overflow** | Lean's message, SIGABRT | the same, or SIGBUS on the main domain while another domain is starting |
| **Exit from a task**: `IO.Process.exit`, or an internal panic without `LEAN_ABORT_ON_PANIC`, on a domain other than the main one | runs the functions registered with `atexit` | flushes standard output and standard error, and does not run the functions that an OxCaml host program registered with `at_exit` |
| **SIGPIPE in an initialiser**: a write to a closed pipe before `main` starts and before an `initialize` declaration first starts a child | an error that the initialiser can catch | SIGPIPE ends the program |

- **Standard input read by Lean code, then through OxCaml's `stdin`.**
  At exit, the runtime gives back to a file on standard input the bytes
  read ahead, counted at Lean's last read: also those that OxCaml code
  consumed afterwards, which the next reader of the open file reads
  again. Read it through one of the two.
- **Writes to a handle** are flushed immediately, so the write reports an
  error of the file. Lean reports it when its buffer is flushed, and not
  at all if that is when the handle is closed:
  `IO.FS.writeFile "/dev/full" "x"` succeeds in Lean. The writes of two
  handles that append to one file arrive in the order of the writes, and
  in Lean in the order of the flushes. After a write fails (a full disk, a
  file size limit), its bytes stay in the buffer, and each later write,
  even an empty one, `rewind` or `truncate` tries to write them again.
  Lean drops them.
- **A prompt on a terminal.** When standard input and output are
  terminals, every read of standard input first flushes standard output.
  Lean flushes it only if the read needs more input from the terminal.
- **`getLine` on input that does not block.** When only part of a line
  has arrived, `getLine` fails with `EAGAIN`, and a later call returns
  the whole line. In Lean every later `getLine` on that stream fails too.
  A line longer than 64 KiB that has only partly arrived is returned in
  parts, and a character cut by the end of a part becomes U+FFFD.
- **Standard output that does not block.** When standard output is
  non-blocking and full, a write or a flush fails with `EAGAIN`, as in
  Lean. The output that could not be written stays in the buffer and is
  written later. Lean drops it.
- **The label of `timeit` and of `allocprof`, and the message of an
  uncaught error,** are written whole. Lean stops at the first NUL byte.
  `allocprof` prints Lean's advice to build Lean with `RUNTIME_STATS=ON`,
  which does not apply here: the runtime has no such statistics.
- **A child that inherits a standard stream in non-blocking mode** gets
  it in that mode, and a read by a child such as `cat` fails with
  `EAGAIN`. Lean makes the stream blocking for the child.
- **C libraries other than glibc.** The runtime follows glibc's streams
  on every system. Lean on macOS is known to differ in three ways. A
  `read` at the end of a file returns nothing until a `rewind`, even if
  the file has grown, where a `read` of at least the size of the buffer
  reads the file here. A write that directly follows a read on the same
  handle, or the reverse, may act on another position of the file. An
  internal panic under `LEAN_ABORT_ON_PANIC` writes out the buffered
  standard output, which is lost here.
- **The size of C's buffers.** On a file system where the block size of a
  file changes as the file grows (ZFS, for example), the runtime can
  choose another size than C for the buffer of standard output or of a
  handle. A program that writes to standard error first, with both
  standard streams on the same new file, may write them in another order
  than Lean. After a `rewind` that precedes the first `read` of a handle,
  a `read` at the end of a file that has since grown may return nothing
  where Lean returns bytes, or the reverse.
- **Version.** A program reports the Lean version and the Git hash of the
  toolchain named in `lean/VERSION`. The driver also accepts a Lean built
  from the sources of that toolchain, which reports another description
  of its version, and no Git hash unless it was built in a Git
  repository. `Lean.Internal.isStage0` and `hasLLVMBackend` are false.
- **Facts about the runtime.** `Lean.maxSmallNat` is 2^62 - 1, where
  Lean's is 2^63 - 1 (see "Scalars"). `Lean.libUVVersion`,
  `Lean.openSSLVersion` and `Lean.openSSLLinkedVersion` are 0, and
  `Lean.Cadical.Internal.signature` is empty, as in a Lean built without
  these libraries. The options for a C compiler and linker that
  `Lean.Compiler.FFI` returns are empty, apart from the include directory
  that `getCFlags` adds. The build type is `Release`, even if that of the
  toolchain is not. The option `interpreter.prefer_native` does not
  exist. `Lean.Internal.isMultiThread` is true if the process may have
  more than one domain, so it is false under `OCAMLRUNPARAM=d=1`. Lean's
  value is a fact of its build.

## Values and functions that OxCaml code supplies

- **Strings that are not valid UTF-8.** Lean code cannot create one, but
  OxCaml code can pass any `string` where Lean expects a `String`. The
  runtime reads any sequence of bytes as a valid string of the same
  length: the UTF-8 encoding of a Unicode scalar value is that character,
  and every other byte is a separate character, read as `A`, also by
  `String.getUTF8Byte`. Lean's string functions therefore terminate and
  stay inside the string. Their results are not specified further, and
  they do not all read the same bytes. `==`, `<`, `hash`, `++`,
  `String.toUTF8` and the functions that copy part of a string use the
  bytes as they are. `String.length` counts the bytes that do not have
  the form of a continuation byte.
- **OxCaml exceptions and effects.** Lean has neither. Lean code does not
  catch an exception: `try`, `catch` and `finally` in Lean code concern
  the errors of `IO`. An exception of an action of an OxCaml client, or
  one that reaches the function of a task, ends the program. An exception
  of a pure function of the client passes through the Lean code, and no
  `finally` runs. See "Exceptions" in `LEAN-USER-GUIDE.md`. A stack
  overflow in a task or under `Lean_program.run`, and running out of
  memory in a task or in an action of the client, end the program as in
  Lean.

## `Runtime.deepCopy`

- A mutable value of an OxCaml client (a reference, `bytes`, an array),
  also one that an OxCaml closure captured, is copied with its current
  contents. It is not rejected as a Lean `IO.Ref` is.
- An OxCaml custom block other than a boxed number is rejected as an
  external object.
- A value with one field that contains an unfinished task is rejected
  with the error message for promises.
- For a closure that captured several values that cannot be copied, the
  error may concern another of them than Lean's.
- A cycle from a task or a thunk back to itself through constructors is
  preserved. If the cycle also passes through a second task or thunk
  whose value is the first one itself, such as `Task.pure first`, the
  copy of the second contains the original of the first, not its copy.

## Where Lean's runtime is wrong and this one is not

- `Float.scaleB` and `Float32.scaleB` follow IEEE 754 for an exponent
  beyond 32 bits. Lean returns `+0` for every such negative exponent.
- `Expr.lt` and `Expr.quickLt` order integers and syntax in metadata.
  Lean leaves them unordered, so its order is not total.
- `IO.Process.setCurrentDir` rejects a path that contains a NUL byte. Lean
  changes to the directory named by the part before the byte.
- `Handle.truncate` truncates the file at the position that the program
  sees. Lean truncates at the position of C's stream without flushing it.
- After a failed write to a handle opened for reading, later reads
  succeed. In Lean every later `getLine` on the handle fails.
