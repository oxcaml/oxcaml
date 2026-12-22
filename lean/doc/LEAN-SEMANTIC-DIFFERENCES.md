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

- **Handles.** A handle that the program drops is closed once a collection
  has found it unreachable, whereas Lean closes it at the drop. Closing the
  handle releases its file lock and lets the reader of a pipe see the end
  of its input. It also allows the file to be executed and, on NFS, its
  directory to be removed.
  - Closing a dropped handle takes two steps. First, a collection finds the
    handle unreachable. Then its descriptor is closed, either by the domain
    that created the handle, when that domain next runs its finalisers, or
    by a sweep of the open handles that the runtime performs after a
    collection.
  - A handle dropped before the first collection after its creation is
    found by a minor collection. The handles of `IO.FS.readFile` and
    `IO.FS.writeFile` are of this kind, as are most handles used within
    one `IO.FS.withFile`. If a handle has been created since the last
    collection, the runtime runs a minor collection before it starts a
    child, before it sleeps, when it runs out of file descriptors, and
    when a directory cannot be removed because it is not empty. It also
    runs one when 256 handles have been created since the last collection,
    so a program that opens many files in turn keeps at most that many
    dropped handles open. While a file lock or a pipe that the program
    writes to (the input of a child, or a FIFO) is open, the runtime also
    does this when it waits for, reads from or polls a child.
  - A handle that has survived a collection is found only by a major
    collection. The runtime forces one when it runs out of file
    descriptors and a minor collection has closed no handle, when a
    command cannot be executed because its file is open for writing, and
    when `lock` or `tryLock` finds a lock held while another handle of the
    program holds a lock. It also forces a major collection, unless one
    ended recently, when a directory is not empty and when it waits for,
    reads from or polls a child as above. These collections take at most
    about a tenth of the processor time, so with a large heap or many
    domains they are far apart.
  - There is no bound on the time before the drop of such a handle takes
    effect. Until it does, another process that waits for the lock, or for
    the end of the pipe, keeps waiting. A program other than the command
    that the runtime starts, such as a shell that the command runs, cannot
    execute a file that the handle wrote ("text file busy"). On NFS, a
    removed file that the handle has open stays in its directory under a
    name that starts with `.nfs`, and `removeDir` can fail because the
    directory is not empty. A child that writes to a pipe whose handle the
    program has dropped keeps running.
  - In a program whose entry point is OxCaml code that calls
    `Lean_program.start`, a handle given to a task with a dedicated
    thread survives a collection before the task runs, because a new
    domain collects when it enlarges its minor heap.
    `IO.Process.output` and `IO.Process.run` give the input of the child
    to such a task. A child that reads its input to the end therefore
    takes at least a hundredth of a second. With a large heap it takes up
    to ten times as long as a major collection: more than a second with
    100 MB of live data, where Lean takes a few milliseconds. Linking the
    program with `-ocamlrunparam s=8M` avoids that collection. The driver
    does so for a program whose entry point it generates.
  - In any program, a handle held by a task survives a collection that
    another domain runs, because a minor collection empties the minor
    heaps of all domains. When many calls of `IO.Process.output` or
    `IO.Process.run` with an input are in progress at the same time, the
    runtime runs minor collections for each of them, before it starts the
    child and while it waits for it. These collections come while the
    tasks of other calls still hold the inputs of their children. Those
    children then see the end of their input only after a forced major
    collection, which the runtime does not start until ten times the
    processor time of the previous one has passed. With more than a
    hundred domains, a major collection uses several seconds of processor
    time even when the heap is small. A hundred such commands, started at
    the same time by dedicated tasks, then take more than two minutes,
    where Lean takes two seconds.
  - A minor heap smaller than the one that the runtime chooses
    (`OCAMLRUNPARAM=s=...`) makes it less likely that a handle is dropped
    before its first collection.
  - A wait for a child that began while no such pipe or lock was open
    forces no collections, even if a lock is taken later.
  - Writes to a handle are flushed immediately, so an error of the file is
    reported by the write. Lean buffers the writes, and reports the error
    when the buffer is flushed. If that happens when the handle is closed,
    Lean reports no error (`IO.FS.writeFile "/dev/full" "x"` succeeds in
    Lean). The writes of two handles that append to one file reach the
    file in the order of the writes, and in Lean in the order of the
    flushes.
- **`getLine` on input that does not block.** When only part of a line has
  arrived, `getLine` fails with the "try again" error, and a later call
  returns the whole line. In Lean, every later `getLine` on that stream
  fails too. A line longer than the channel's buffer (64 KiB) that has only
  partly arrived is returned in parts. If a part ends in the middle of a
  character, that character becomes U+FFFD.
- **Standard output that does not block.** When standard output is
  non-blocking and full, a write or a flush fails with the "try again"
  error, as in Lean. The output that could not be written stays in the
  buffer and is written later, whereas Lean drops it.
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
    is done by an idle worker, at the end of the program, or by a domain
    that waits for a task while it holds no reference being modified,
    forces no thunk, and neither holds nor waits for a lock of `Std.Sync`.
    A domain that waits while it holds one of these leaves the promises
    to a worker of the pool. If every worker is occupied, or the pool has
    none, a worker is created for them, unless the pool already has 96
    workers or OxCaml allows no more domains. In that case the promises
    stay unresolved until a worker is idle or another domain waits while
    it holds none of these. If neither ever happens, a wait for one of
    the promises does not end. A worker created for the promises keeps
    its domain afterwards, which can lower the limit on dedicated tasks
    (see "Scheduling").

  Collections come from four sources:
  - the program's own allocation;
  - the timed collections described below;
  - the runtime, when it runs out of descriptors or waits for a child or a
    lock (these collections find dropped promises but do not resolve them);
  - the end of the program, whose first and last collections follow no
    schedule.

  While some promise is unresolved, a domain that waits for a task, or a
  worker that has nothing to run while a task is suspended, makes timed
  collections. At most one such collection runs at a time. The interval
  between two of them starts at a hundredth of a second and doubles up to
  one second. A collection is also not started until ten times the
  duration of the previous one has passed, where the duration includes the
  processor time of every domain. These collections therefore take at most
  about a tenth of the processor time. With a large heap or many domains, a
  dropped promise can wait ten times as long as a full collection takes.

  A program that polls (`IO.hasFinished`, `IO.Promise.isResolved`) or
  sleeps instead of waiting sees a dropped promise resolved only when its
  own allocation causes a collection and a wait or a worker then resolves
  the promise, which may never happen. The same applies to a callback that
  polls for another dropped promise, if that promise is found after the
  callback's own promise has been resolved. The synchronous callbacks
  (`sync := true`) of a dropped promise run on the stack of the waiting
  thread. A wait made inside `IO.Ref.modify`, while a thunk is being
  forced or while a lock of `Std.Sync` is held therefore leaves them to a
  worker of the pool. A promise that is still reachable from something
  that is kept is not dropped.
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
  `Array.replicate` and `ByteArray.replicate` accept such a size too when
  the result fits in memory, because the full leaves of the result are a
  single block. A size for which the result does not fit ends the program
  as described in "Running out of memory".
- **Exclusivity.** `isExclusiveUnsafe` is false for every object that is
  not a scalar, whereas Lean returns whether the reference count is one.
  `dbgTraceIfShared` never prints anything. The `LEAN_ABORT_ON_NONLINEAR`
  checks are not implemented.
- **`Runtime.forget`, `hold`, `markMultiThreaded` and `markPersistent`** do
  nothing. No value is marked before another task can use it. References,
  thunks and tasks always synchronise their own accesses, and every other
  value is immutable.

## Object identity

- **Addresses.** `ptrAddrUnsafe` returns eight times a counter value that
  is assigned to the object the first time that the object is queried.
  The result is stable for the lifetime of the object and is never reused,
  but it is not an address and is unrelated to allocation order. Hashes
  computed from it differ numerically from Lean's. The address of a scalar
  is `2n + 1`, where `n` is the OxCaml immediate. Lean computes it in the
  same way from the number that it boxes, which differs from `n` in two
  cases.
  - For a negative `Int`, Lean boxes the low 32 bits.
    `ptrAddrUnsafe (-1 : Int)` is 8589934591 in Lean and
    18446744073709551615 here.
  - For a constructor without fields of a type that also has constructors
    with fields, Lean boxes the index among all the constructors of the
    type, and `n` is the index among those without fields.

  A comparison of two addresses that have no other use, which is what
  `ptrEq`, `ptrEqList` and `withPtrEq` become, compares the two values
  themselves and assigns no counter value to either.
- **Scalars.** OxCaml integers have 63 bits. A `Nat` from 2^62 to
  2^63 - 1 is therefore a block here and a scalar in Lean. An `Int` beyond
  32 bits that fits in 63 bits with its sign is a scalar here and a block
  in Lean. Arithmetic is the same, but `isScalar` and identity on such
  values differ.
- **`ShareCommon.shareCommon` returns its argument.** Lean returns an
  equal value in which equal constructors, arrays, strings and numbers are
  one object. Here nothing is merged. The same holds for
  `ShareCommon.State.shareCommon`, which `withShareCommon` calls in
  `ShareCommonM`: it returns the value and the state unchanged. The result
  is equal to Lean's, but object identity after the call differs. Two
  equal subterms that Lean makes one object stay two objects: `ptrEq` on
  them is false, their addresses differ, and a table keyed by address does
  not find one under the other. A program that calls `shareCommon` to save
  memory, or so that a later traversal visits a shared subterm once, uses
  more memory and time here. The reason is that the value may contain
  mutable values of an OxCaml client, which the runtime cannot tell from
  Lean constructors and strings (D2 in `LEAN-KNOWN-ISSUES.md`).
- **Sharing in `Expr`.** The functions of Lean's kernel that traverse a
  term (`instantiate`, `abstract`, `liftLooseBVars`, `hasLooseBVar`,
  `replace`, `find?`, `instantiateLevelParams`, `==`, `Expr.lt` and their
  variants) record the subterms that they have visited, so that a shared
  subterm is visited once. Lean records a subterm whose reference count is
  above one. Here a subterm is recorded if its depth is above 2.
  - The results are equal to Lean's, but which of their subterms are one
    object can differ.
  - `instantiate` and its variants lift a substituted term once for each
    number of binders under which it is placed, where Lean lifts it once
    for each bound variable object.
  - The function given to `Expr.replace`, `find?` or `findExt?` can be
    applied to a shared subterm more often than in Lean.
  - Of the recorded subterms that have the same key but are separate
    objects, only the eight most recent are kept. The key is the hash of
    the subterm, combined with the number of enclosing binders in the
    traversals that count them. Equal subterms have the same hash, and so
    have subterms that differ only in their metadata. A term can therefore
    take much longer to traverse than in Lean if, at several levels of
    nesting, it has more than eight such subterms that each occur several
    times.
- **Budgeted equality on `Expr`.** `eqvBudgeted` and `equalBudgeted` cache
  subterms by depth, where Lean uses the reference count, and keep a
  bounded number of them (see "Sharing in `Expr`"). They can therefore
  return `undef` where Lean returns a definite answer, or the reverse.

## Casts

- **A cast between two types with different representations is
  rejected.** OxCaml does not represent a Lean value as Lean does, so a
  value that is built at one type and read at another can be read wrongly
  here where the program that Lean builds works. Three examples, with
  `inductive Shape | dot | circle (r : Nat) | square | rect (w h : Nat)`
  and `inductive Paint | red | green | blue`:
  - Lean numbers the constructors of a type in order. Here the
    constructors without fields and the constructors with fields are
    numbered separately. `Shape.square` cast to `Paint` is `blue` in Lean
    and `green` here.
  - Lean truncates a small integer when it unboxes it, and OxCaml does not.
    The `Nat` 300 cast to `UInt8` is 44 in Lean and 300 here.
  - A boxed `Float`, a boxed `UInt64` and a boxed `USize` are one kind of
    object in Lean and three kinds of value here. `some 1.0` cast to
    `Option UInt64` contains 4607182418800017408 in Lean. Here the program
    reads another number, or stops.

  A program can change the type of a value without a check in two ways:
  with `unsafeCast`, and with a cast by a proof that two types are equal,
  where the proof is `sorry`, an axiom or `lcProof`. Lean's compiler erases
  both. The casts by a proof are `cast`, `Eq.mp`, `Eq.mpr`, `h ▸ e`, a
  rewrite of a type by a tactic, and the recursors of `Eq` and `HEq` to
  which Lean elaborates these, with their variants (`Eq.ndrec_symm`). A
  definition whose body only applies one of these functions to one of its
  parameters is a cast too, in Lean's libraries and in the program:
  `def coerce {α β : Type} (h : α = β) (a : α) : β := h ▸ a` is accepted,
  and each application of `coerce` is checked as an application of `cast`.
  The body can leave out the last arguments of the cast, as in
  `def coerce {α β : Type} (h : α = β) : α → β := cast h` and in
  `def coerce := @cast`. A definition whose body only applies such a
  definition is a cast in the same way, through any number of
  definitions. The same holds for a declaration that Lean's compiler
  replaces by a cast: one that a cast implements
  (`@[implemented_by unsafeCast]`), and one that a `@[csimp]` theorem
  states to be equal to a cast.

  Lean's compiler also copies a definition into its callers (`@[inline]`,
  `@[macro_inline]`, and the inlining that it decides itself). The check
  examines the term of each definition where it is declared, and not the
  code after inlining, so a cast in a definition that is copied is
  examined once, in that definition. A method of an instance is a
  definition, and is examined in the same way.

  When a module is compiled, every application of one of these functions
  in its definitions is examined, with the two types that Lean's
  elaborator recorded for it. A definition that casts a value between two
  types whose representations differ is an error. The message names the
  declaration, the two types and the option described below.

  The comparison of two types has three results, which "The same
  representation" defines: the same, different, and not comparable. Two
  types that Lean finds equal by definition, within a limit on its work,
  are one type, and a cast between them is accepted. An application of
  `unsafeCast` between two other types that are not comparable is an
  error too. `unsafe def coerce {α β : Type} (a : α) : β := unsafeCast a`
  is therefore rejected, whatever its uses are.

  A cast by a proof between two types that are not comparable is an error
  only if the proof depends on `sorry`, on an axiom other than Lean's
  three standard axioms (`propext`, `Quot.sound` and `Classical.choice`)
  or on an `unsafe` declaration. Any other proof that is written at the
  cast shows that the two types are equal, so that they are one type: a
  theorem such as `Nat.add_comm n m`, `rfl`, and a proof by `simp`, by
  `omega` or by `decide`. With a vector indexed by its length,
  `def Vec.swap (v : Vec α (n + m)) : Vec α (m + n) := Nat.add_comm n m ▸ v`
  is accepted, and so is each of its applications. A proof by
  `native_decide` declares an axiom of its own, which the check cannot
  tell from an axiom of the program, so it counts as one. Lean's kernel
  does not check that an `unsafe` definition ends or that an `unsafe`
  inductive type is positive, so a proof that uses one shows nothing:
  `unsafe def forged : A = B := forged` is accepted by Lean for every `A`
  and `B`.

  A proof depends on `sorry`, on an axiom or on an `unsafe` declaration
  if a declaration that it uses does, as for `#print axioms`, except
  through a safe declaration that is a type, a function to types or a
  predicate: such a declaration gives no proof. For `cast`, `Eq.mp` and
  the other functions that take the proof as an argument, that argument
  is the proof. A definition that only casts can make the proof from any
  of its arguments other than the value and the types, and from what it
  uses itself. The value of a variable of a `let` or of a `have` replaces
  the variable in the proof.

  A local function that takes the proof as a parameter is replaced by its
  body, so that the proof is examined, in these forms only:
  - a `fun` that is written in front of its arguments, as in
    `(fun h => cast h x) ax`, also under an annotation (`no_index`), under
    a `let` or under `show`:
    `(show A = B → B from fun h => cast h x) ax`;
  - a `fun` that a `let` or a `have` names, where the name is applied, as
    in `let f := fun h => cast h x; f ax`. The name can be applied
    anywhere in the body of the `let`: in an alternative of a `match`, in
    another local function, or through another name (`let g := f; g ax`).
    The proof must be, or be made from, a parameter that the `fun` binds
    before its body: the proof is not examined for
    `fun n => let y := n; fun h => cast h x`, where a `let` separates the
    parameters;
  - a `fun` with a cast that is an argument of a local function of one of
    these two forms, which applies it:
    `let f := fun g => g ax; f (fun h => cast h x)`.

  A cast without its proof that a `let` or a `have` names is examined
  where the name is applied: `let f := @cast A B; f ax x`.

  The parameter of a local function in any other place is a hypothesis.
  That is so for a local function that is passed to a constant (`id f ax`,
  `Function.comp f id ax`, `apply f` for a definition `apply` that applies
  its argument to `ax`), that is stored in a structure (`(f, 1).1 ax`), or
  that a `match` or an `if` returns before it is applied.

  For the second form, the check writes a copy of the function in place
  of its name, if a cast in the function was accepted because of a proof
  and that cast mentions a parameter of the function. A function that
  applies another one twice doubles the number of copies. A declaration
  that needs more than 10,000 copies is an error, and the message states
  the limit. No declaration of `Init`, `Std`, `Lean` and `Lake` needs a
  copy.

  A hypothesis is trusted. The proof is not examined where it is, or
  uses, a variable that a function, a `match` or the declaration binds:
  the hypothesis of a `match h : e with` or of an `if h : c then`, a
  field taken out of a structure, a parameter. The check supposes that
  whatever supplies the hypothesis proved it (see "Casts that are not
  detected").

  A cast by a proof between two types whose representations differ is
  always an error. If the proof depends neither on `sorry`, nor on such an
  axiom, nor on an `unsafe` declaration, the message says so. Either the
  code cannot run, as an alternative of a `match` that is impossible, or
  the check is wrong about the two types.

  A definition is also an error if Lean cannot reduce a type of one of
  its casts within its limits, such as the limit on the depth of
  recursion. The message names the declaration and the two types.
- **`-lean-allow-unsafe-casts`** accepts these casts in the modules that
  the command compiles. The behaviour of the program is then undefined
  where it reads the value at the new type. A `match` on the value, a
  field and a constructor index can each give a wrong answer or stop the
  program.
- **The same representation.** The two types of a cast are compared after
  their definitions are unfolded, as Lean's compiler unfolds them, so that
  a type computed from a constant is the type that it computes. A
  structure that Lean represents as its only field (`Subtype`, `Fin`, a
  structure with one field that is not a proof) is replaced by that field.
  `structure Length (unit : Type) where size : Float` is a `Float` for
  every `unit`. The exception is a structure with a type parameter that
  only a proof mentions: `IO.Ref α` has a pointer of an opaque type and a
  proof of `Nonempty α`, and it is not replaced, since `Ref.get` reads an
  `α`. A quotient (`Quot`, `Quotient`, `Squash`) is replaced by the type
  that it divides. The type `T._impl` by which Lean implements a type `T`
  with computed fields is replaced by `T`. Two types then have the same
  representation in these cases only:
  - both are types of types or of proofs, whose values Lean erases;
  - one of them is opaque: it is declared with `opaque` or `axiom`, or is
    a component of such a declaration (`Dynamic`), or is `NonScalar` or
    `PNonScalar`. Lean code can neither build nor inspect a value of an
    opaque type without a cast. For that, the declaration must have no
    part that is compiled: its type is a type of types, or a structure
    whose fields are types and proofs, as `NonemptyType` is. The body of
    `opaque packed : (T : Type) × T := ⟨Shape, .square⟩` builds a value
    of `packed.1` without a cast, so `packed.1` is not opaque, and is not
    comparable with another type. The same holds for an opaque record of
    a function to types and of functions on its results, whatever
    implements it. Two applications of one opaque type are the same only
    if their arguments are identical, since the functions of that type
    can depend on them;
  - both are function types, their argument types have the same
    representation, and so have their result types. For two dependent
    function types, the result types are compared with one variable for
    the argument;
  - both are applications of the same inductive type without indices, or
    of the same type of the runtime (`Nat`, `Array`, `String`), and their
    arguments agree as the rule below requires. A parameter that is a
    value can select the type of a field, as in
    `structure Entry (b : Bool) where item : Pick b`. If the type has such
    a parameter, the types of the fields of its constructors, for the
    parameters of each application, must also have the same
    representation, in order. `Entry true` and `Entry false` therefore
    differ, and `Vector α n` and `Vector α m` are the same, because no
    field that is not a proof depends on the length;
  - both are the same application, with identical arguments, of a type
    variable, of a function that computes a type and that Lean cannot
    reduce, of a component of a record of types, or of an inductive type
    with indices.

  One rule governs the arguments of two applications of one head. That
  the two applications have the same representation is concluded from the
  representations of their arguments only where the head depends on an
  argument through its representation alone. That is so for a function
  type, and for a type parameter of an inductive type without indices
  whose constructors only store values of the parameter, as in `Array α`,
  `List α` and `Option (α × Nat)`. Two arguments for such a parameter must
  have the same representation. The parameter can be a family of types of
  which the constructors store values, as in `Sigma β`: the results of the
  two families are then compared, with one variable for the argument,
  whether a family is written as a function or not (`Sigma Fin`).
  A parameter that no field mentions does not change the representation,
  and its two arguments are not compared. A parameter that only a proof
  mentions is compared as one that is stored: Lean declares in this way
  the references and the promises of the runtime, which hold a value of
  the parameter. `IO.Ref Shape` and `IO.Ref Paint` therefore differ.
  Every other argument must be identical in the two types, and the two
  types are not comparable otherwise:
  - an argument of a type variable, of a function that computes a type or
    of an opaque type. `f (Fin 0)` and `f (Fin 1)` are not comparable for
    a variable `f : Type → Type`, although `Fin 0` and `Fin 1` have the
    same representation: `f` can be a function that gives two different
    types for them. With
    `def Pick : Bool → Type | true => Shape | false => Paint`, `Pick b`
    and `Pick c` are not comparable for two variables;
  - any argument of an inductive type with indices, since the type of a
    constructor can compute with it. `HList [Shape]` and `HList [Paint]`,
    for a type indexed by the list of the types of its elements, are not
    comparable;
  - a type parameter that a constructor passes to one of these heads, as
    `α` in `structure Wrap (f : Type → Type) (α : Type) where item : f α`,
    and a parameter that is a function to types and that a constructor
    uses in another way than to store its results.

  Two types are different if the comparison reaches two different
  inductive types or types of the runtime (even if their constructors have
  the same fields), or reaches one of these and a function type, or an
  erased type and a type that is not erased. Two types that are neither
  the same nor different are not comparable. The comparison then reaches
  one of the following, with nothing different elsewhere:
  - a type variable, or an application of a variable, and a type that is
    not identical;
  - two applications of one head whose arguments must be identical, and
    are not;
  - an application of a function that computes a type and that Lean
    cannot reduce, and another type.
- **Types with computed fields.** Lean implements a type `T` that has
  computed fields by a type `T._impl`, and generates casts between the
  two. One of them, in the implementation of `T.casesOn`, casts the
  result of each alternative from `motive (C x)` to `motive t`, which are
  applications of a variable to different values. This cast is accepted,
  because `t` is `C x` in that alternative. It is recognised by the
  declaration that contains it: the implementation of `T.casesOn` named
  `T.casesOn._override`, for an inductive type `T._impl`, with no position
  in a source file. A declaration of that name written in the program has
  a position, and is checked as any other. The rule and the reason are in
  `lean/tools/LcnfExport/CastExceptions.lean`.
- **Casts that are accepted and correct.** A value that is cast to an
  opaque type and cast back to its own type is unchanged. This is how a
  `Dynamic`, the entries of an environment extension and the method tables
  of Lean's elaborator are stored. A cast between two types with the same
  representation is the identity here as in Lean. `Array.map` and
  `Array.mapM` cast the elements of an array to `NonScalar`, so that Lean
  can store the results in the array of the arguments. Here an array is a
  persistent vector whose elements are always boxed and which is never
  updated in place (see `lean/runtime/lean_array.mli`), so these casts
  change nothing.
- **The casts of Lean's libraries.** The libraries are checked when they
  are compiled, and 22 of their declarations contain a cast that the
  check rejects. They are listed, with the reason for each, in
  `lean/tools/LcnfExport/CastExceptions.lean`. A rejected cast in any other
  declaration of the libraries is an error when the library is made.
  - `Lean.Expr.ReplaceLevelImpl.initCache` and
    `Lean.ForEachExprWhere.initCache` cast a pair of units to `Expr`, as a
    key of an empty cache. A key is only compared by address.
  - `Array.modifyMUnsafe` casts a unit to the type of the elements, and
    stores it in place of the element that it passes to the function. The
    unit is replaced by the result before the array is returned.
  - `Array.mapMUnsafe` and `Array.mapFinIdxMUnsafe`, which implement
    `Array.mapM` and `Array.mapFinIdxM`, cast the result of the loop from
    `m (Array PNonScalar)` to `m (Array β)`, for the monad `m` of the
    function that is mapped. `m` is a type variable, so the two types are
    not comparable. The value is built by `pure` and `bind` of the monad,
    whose compiled code cannot depend on the type argument that Lean
    erases, so it is the value that the same code builds at `Array β`.
    A program that casts under a type variable in this way is rejected.
    It can cast the value inside the monad instead, as in
    `unsafeCast <$> action`, where the cast is from `Array PNonScalar`
    to `Array β`.
  - `Lake.Job.collectVector` casts a unit to the type of the results, and
    fills the vector of results with it. Every index is assigned before
    the vector is returned.
  - Fifteen declarations store and read the state of an extension at one
    of four types: `Lean.EnvExtensionState`,
    `Lean.Elab.Command.LinterState`, `Lean.Meta.Sym.SymExtensionState` and
    `Lean.Meta.Grind.SolverExtensionState`. Each type is a component of an
    opaque constant that also has a default value, the unit, so the type
    is not opaque for the check. The libraries take that default value
    only where they have failed, after `panic!` or an access outside an
    array, and Lean's own runtime reads the unit at the same type there.
    Every other value of these types is stored by one of these
    declarations, and read by another at the type of the state of the
    extension that has the same index. A program that declares the type
    of its states in this way, with
    `opaque Spec : (α : Type) × Inhabited α`, is rejected where it casts
    to or from the type `Spec.1`. It can declare
    `opaque Spec : NonemptyType` instead: the type `Spec.type` is opaque.
  - `Lean.Runtime.rt`, in `Init.Data.Nat.BigRuntime`, casts between a
    `Nat` or an `Int` and the byte array of its digits. The module
    implements big numbers for Lean's own runtime, and would read a big
    number of the OxCaml runtime wrongly. The module is therefore not
    compiled, and a declaration that refers to one of its declarations is
    rejected, with or without `-lean-allow-unsafe-casts`. No module of
    Lean's libraries refers to it, since the OxCaml runtime implements the
    primitives of arithmetic itself.
- **Casts that are not detected.** The result of each of these is
  undefined, as with `-lean-allow-unsafe-casts`.
  - A value that is cast to an opaque type and cast back to another type:
    `(unsafeCast (unsafeCast s : NonScalar) : Paint)`. The field of
    `NonScalar` can also be read as a `Nat`.
  - A cast by a hypothesis, between two types that are not comparable. A
    hypothesis is trusted: the proof of a cast is not examined where it
    is a variable that a function, a `match` or a parameter binds. A
    forged proof, by `sorry`, by an axiom or by `unsafe` code, that
    reaches the cast through a hypothesis is therefore not seen:
    - a proof passed to a function that does more than cast its
      parameter. `def first {α β : Type} (h : α = β) (p : α × Nat) : β :=
      h ▸ p.1` is accepted, and `first sorry (Shape.dot, 0)` then has any
      type. The check follows a cast to its callers only through a
      definition whose body is the cast of a parameter;
    - a field of a `Subtype` or of another structure that was built with
      such a proof;
    - the hypothesis of an `if h : A = B then`, where the instance of
      `Decidable` holds an axiom (`.isTrue ax`);
    - the parameter of a local function that is not applied in one of
      the forms that the first entry lists: `id (fun h => cast h x) ax`;
    - a cast without its proof that is passed to a function, which
      applies it to the proof: `apply (@cast A B) ax x`, for a definition
      `apply` such that `apply f h a` is `f h a`;
    - a `match` on a proof of equality, a method of an instance that
      casts and is called through its class, and the eliminator of a
      proposition that the program declares with indices, as `Eq` is.

    The way to close this is a rule for the whole program: no compiled
    declaration may depend on `sorry`, on an axiom of the program or on a
    proof that `unsafe` code makes. It is not in place (see "Decisions
    for the owner" in `LEAN-KNOWN-ISSUES.md`).
  - An `unsafeCast` between two types with the same representation, where
    the type of the result states a fact that the value does not satisfy:
    an array cast to `Vector α 5`, or `()` cast to
    `{ u : Unit // A = B }`. The cast itself changes no representation,
    and is accepted. A later cast by the proof that the value carries is
    a cast by a hypothesis.
  - A declaration whose implementation has another type. The attribute
    `@[implemented_by]` requires the two declarations to have the same
    type, so it cannot change a type itself, but a metaprogram can call
    `setImplementedBy` without that test. `@[extern]` has no such test: a
    C function can return its argument at any type, and a Lean function
    exported with `@[export]` is called through an `@[extern]`
    declaration of the same C name, whose type can differ from that of
    the function wherever both are boxed.
  - A cast in OxCaml code that uses a Lean module, which a declaration
    with an erased proof can provide (see D1 in `LEAN-KNOWN-ISSUES.md`).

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
  order among the `initialize` actions of its module. A constant that
  reads a reference set by an earlier `initialize` can therefore see the
  value that the reference had before that action. Constants that do not
  depend on each other are computed in an order derived from their names,
  where Lean computes them in the order of their declarations. The
  difference is visible when two such constants print something as they
  are computed, for example a panic message.
- **The order of the initialisers of a module.** Lean runs the
  declarations of a module made with `initialize`, `builtin_initialize`,
  `[init]` and `[builtin_init]` in the order in which it compiled them. It
  does not store that order. It stores the order in which the declarations
  of each of the two kinds (`[init]`, which `initialize` gives, and
  `[builtin_init]`, which `builtin_initialize` gives) were given their
  attribute, and the position of each declaration. The compiler uses the
  stored order of a kind. A module is rejected, with a message that names
  the declarations, in four cases. Lean compiles such modules.
  - The module has initialisers of both kinds. Nothing that Lean stores
    orders two initialisers of different kinds with certainty. Declare the
    initialisers of each kind in a module of their own.
    `builtin_initialize` and `[builtin_init]` are meant for the code that
    is built into Lean itself. Attributes such as `[builtin_term_elab]`
    also declare an initialiser with `[builtin_init]`.
  - The positions of two declarations contradict the stored order of their
    kind. This happens when an `attribute` command adds `[init]` to a
    declaration after a later initialiser, when a macro declares two
    initialisers in another order than that of the source, and for
    initialisers declared in one `mutual` block or with a `where` clause,
    which Lean compiles in the order of their dependencies. Declare each
    initialiser in a command of its own, with its attribute, in the order
    in which the initialisers must run.
  - Two initialisers of one kind are declarations of one group that refer
    to each other, in a `mutual` block or among the `where` or `let rec`
    definitions of one declaration. Lean compiles such a group together,
    in an order that it does not store.
  - The module has several initialisers, and the internal option
    `compiler.postponeCompile` postponed the compilation of one of them.
    Lean compiles such a declaration when it compiles one that refers to
    it, and does not store when.

  One case in which the order differs from that of Lean is not detected:
  see "The order of two `[init]` actions" in `LEAN-KNOWN-ISSUES.md`.
- **Attributes added after a declaration.** An `attribute` command can
  mark a declaration after Lean has compiled it. A declaration that is
  marked `[extern]` in this way is rejected: Lean calls the external
  function, but has stored the declaration as it was before, with its
  code or with the external function of an earlier `[extern]`. A
  declaration that has both `[extern]` and an initialiser is rejected
  however the two were given: Lean runs the initialiser, and calls the
  external function at each use. A declaration that is marked
  `[tagged_return]` after it was compiled is rejected too. A declaration
  is also rejected if Lean moved a constant subterm out of it and the
  compiler does not find that subterm in the code that Lean stored (no
  program is known to cause this). A function marked `[never_extract]`
  after a declaration that calls it does not cause it: the subterms that
  Lean had moved out of that declaration are computed once, as in Lean.
- **Constants that depend on themselves.** Unsafe code can define a
  constant with a function that refers to the constant. As in Lean, such a
  constant is computed when its module is initialised. If the computation
  itself reads the constant, Lean reads a value that is not yet set. Here
  the computation starts again, and the program ends with a stack
  overflow. A constant computed by an `initialize` action is not
  supported in such a cycle, and its module is rejected. Safe code reaches
  this when an `initialize` action refers to a function, declared before
  its definition with `@[extern]` and `@[export]`, that reads the constant
  of the same or of a later `initialize` declaration. The order of the
  initialisers closes the cycle, so the message names constants that do
  not depend on themselves. Lean compiles such a module.
- **Which modules are initialised.** Only modules that are referred to, or
  that have `initialize` declarations, are linked.
- **Which `main` runs.** A program runs the `main` of the last file given
  to the link, if that file is a Lean module. Lean runs `main` wherever
  its module is among the files linked. The driver prints a warning about
  a `main` that the program does not run.
- **Names of modules.** A module whose unit would not have the name of an
  OxCaml module in ASCII (`hello-world.lean`), and a module named after a
  root of Lean's own libraries (`Std.lean`), are rejected. Lean compiles
  both. The rules are given in "Module names" in `LEAN-USER-GUIDE.md`.
- **`@[export]`.** A function exported under a C name is found only in the
  module that names it or in its imports. Lean's linker finds it anywhere.
- **A name with two declarations.** Lean's compiler creates declarations
  under names that it derives from the name of a declaration, such as
  `f._boxed`, `f._lam_0` and `f._redArg`. A module can declare a constant
  under such a name. The exporter refers to a declaration by its name. A
  module is rejected where a name that it declares or uses has two
  declarations among the modules loaded with it: a constant of one module
  and a declaration that Lean's compiler created in another, or a
  declaration of the module and one of another module. A module is also
  rejected where an `@[extern]` function is a Lean function exported with
  `@[export]` whose Lean name another module has for another declaration.
  The message names the two modules. Lean builds such a program where the
  two declarations have different C names, as when the constant is exported
  with `@[export]`. A program that names its own declarations as the
  compiler names those that it creates (`keep._redArg`) can therefore be
  rejected although Lean builds it.
- **Erased values.** An erased value is a function that returns itself
  when applied. In Lean it is the boxed number zero, and applying it
  returns the same value. In a generated interface the type of an erased
  value is `unit`. OxCaml code passes `()` where Lean code expects an
  erased value, and Lean code ignores it. Where Lean code gives an erased
  value to OxCaml code, the value is that function, not `()`. This is the
  case for:
  - the last argument of an OxCaml function that Lean code runs as an `IO`
    action;
  - an argument that is a type or a proof, when Lean code calls an OxCaml
    function;
  - a component whose Lean type is a type, such as the first component of
    a value of `(α : Type) × α`.

  OxCaml code must ignore such a value. Comparing it with `()`, hashing it
  or serialising it gives a wrong result or raises an exception. Where the
  compiler has inlined the Lean function, it can also stop the program
  with "Invalid code".
- **Closed terms.** A constant subterm that Lean's compiler moves out of
  its function is computed when it is first used, and then kept, as in
  Lean. The other constant subterms are computed at each use, as in Lean.
  These include the subterms under
  `set_option compiler.extract_closed false`. The closed terms of
  constants are treated as those of the other declarations, as in Lean.
  The differences are the following.
  - A constant subterm of `main` is computed where it stands, whether or
    not the path that runs uses it. A term of `main` that is expensive,
    panics, traces or does not terminate therefore behaves differently
    from Lean. Two panics inside such terms can also come in another
    order. A subterm that `main` shares with a declaration that follows it
    is computed once for `main` and once for that declaration. This does
    not apply to a `main` to which a declaration of its module refers,
    such as a `main` that calls itself: its constant subterms are computed
    once, as in Lean. If only another module or OxCaml code calls `main`
    again, each call computes the constant subterms of `main` again.
  - If several tasks first use a closed term at the same time, each may
    compute it, and all then use the value of the first task to finish.
    Lean makes the other tasks wait.
  - A boxed constant (`_boxed_const`) is computed at first use. Lean
    computes it when its module is initialised.
  - A constant subterm that Lean left in place is computed once if Lean
    moved an identical subterm out of another declaration of the same
    module. Lean computes it at each use.
  - The value of a closed term is kept until the program ends, as in Lean.
    Here the collector traverses it at each major collection. A program
    that computes a large closed term and then allocates much can
    therefore be several times slower than if the value were not kept.
- **Code marked `meta`.** In a file without `module`, the mark changes
  nothing in the program: every initialiser of the file runs, in the order
  of the declarations, as in Lean. The differences are those of a module
  under `module`.
  - Code marked `meta` is still part of the program. A module that a
    `meta` declaration uses through `meta import` is linked and initialised
    when the program starts, and a named `meta initialize` (one that
    declares a constant) runs at that point, at its place among the other
    initialisers of its module. An action marked `meta` (a `meta initialize`
    without a name, or a `meta def` with `[init]` or `[builtin_init]`) does
    not run.
  - When the main module is under `module`, the program that Lean builds
    does none of this: it runs the code marked `meta` only during
    compilation. The difference is the linked module and the named
    `meta initialize`.
  - When the main module is not under `module`, the program that Lean
    builds initialises each imported module under `module` in two steps:
    first the initialisers that are not marked `meta`, then those that are,
    named or not. It also initialises the modules that the imported modules
    bring in only through `meta import`. A program compiled here does not
    run the actions marked `meta` of the imported modules, does not
    initialise a module that only `meta import` brings in and that no
    `meta` declaration uses, and runs a named `meta initialize` at its
    place and not after the other initialisers of its module.
- **Unreachable code.** Unsafe code that reaches code that Lean's compiler
  marked unreachable has undefined behaviour here, whereas Lean panics.
- **Object layout.** As in OxCaml, block tags number only the constructors
  that have fields, and scalar fields follow OxCaml's layout. The
  difference is visible to foreign code. Lean's unsafe query of an object's
  tag (`getObjTagNat`) is compiled as the constructor index of the type of
  the value. Where that type is not known, or is a type that the runtime
  represents in its own way (`Nat`, `String`, an array), the query is
  rejected (see the user guide).
- **Fused multiply-add on arm64.** Lean never fuses a floating-point
  multiplication with the addition or subtraction that follows it, and
  neither does a Lean unit compiled here, unless `-float-op-fusion` is
  given. However, that setting belongs to the unit being compiled, not to
  the code. When the optimiser inlines a Lean function into an OxCaml
  unit, the arithmetic of the function is compiled with the options of
  that unit. By default the arm64 backend
  then fuses `a * b + c` into one operation, which rounds once where Lean
  rounds twice. One Lean function can therefore return different results
  when Lean code and OxCaml code call it. To prevent this, compile the
  OxCaml units that call Lean code with `-no-float-op-fusion`. The entry
  point that the driver generates for a Lean `main` is compiled in that
  way, so a program made only of Lean modules is not affected. The x86-64
  backend does not fuse these operations, so x86-64 is not affected
  either.

## Tasks

- **Scheduling.** Tasks run on a pool of domains.
  - With `-lean-task-fibers`, the default when a unit compiled from Lean
    is given to the link, each task of the pool runs in a fiber, and a
    task that waits yields its domain to another task. When no fiber can
    be allocated, a task runs on the stack of its worker, and keeps that
    worker while it waits.
  - A dedicated task (`Task.Priority.dedicated`) runs on its own domain,
    not in a fiber, and never on a worker of the pool. Only a limited
    number of dedicated tasks have domains at the same time. A dedicated
    task started beyond the limit is delayed, and runs on the first
    dedicated domain to finish its task. Lean has no such limit. If no
    domain can be created for a dedicated task and no dedicated domain
    exists, the task is queued in the pool with the highest priority.
  - The limit is the number of domains that OxCaml allows (128 by default,
    `d` in `OCAMLRUNPARAM`), less one for the main domain, less the
    workers that the pool has created so far. The pool is counted here as
    having at least eight workers, or at least its maximum number of
    workers (`LEAN_NUM_THREADS`) if that is smaller, so that some domains
    are left for a pool that has yet to create them. The limit is
    therefore 119 with the defaults on a machine with at least nine
    processors, until the pool creates a ninth worker. When OxCaml allows
    three domains or more, one dedicated task can have a domain even where
    this number is below one, provided that the pool has left a domain
    free.
  - The pool creates a worker when more tasks are queued than it has idle
    workers, up to its maximum number of workers. It creates further
    workers, up to 96 in all, to replace workers that waiting tasks keep
    and to resolve dropped promises (see "Dropped promises"). A worker
    keeps its domain until the program ends, whether or not it has a task
    to run, so the limit on dedicated tasks does not rise again. The
    domains that a host program creates lower the limit in the same way.
  - A domain that has run its last dedicated task takes a moment to end,
    and still counts against the number of domains that OxCaml allows
    until it has. The code that starts a dedicated task in that moment,
    when every other domain is in use, waits for the domain to end. It
    stops waiting one second after a dedicated task last finished. The
    task is then delayed as it would be beyond the limit, until another
    dedicated task finishes.
  - A delayed task is run before a dedicated domain is free in one case
    only. When `Task.get` or `IO.wait` is called on a domain other than a
    worker of the pool, for a dedicated task that is delayed at that
    moment, the caller runs that task on its own stack. This applies to
    the main task, to a dedicated task on its domain and to a task of the
    pool that either of them runs on its own stack. A chain of dedicated
    tasks, each of which starts the next and waits for it in this way,
    therefore ends, however long it is.
  - No other wait runs a delayed task. Unless a call of that kind runs it,
    a delayed task stays delayed until a dedicated domain has finished its
    own task. A program can therefore wait indefinitely where in Lean,
    which has no limit, it ends. This happens when the task of every
    dedicated domain waits for something that requires a delayed task to
    run, and no call of that kind runs that task. The waits that never run
    a delayed task themselves are:
    - a wait made on a worker of the pool;
    - `IO.waitAny`;
    - a wait for a dedicated task created by `Task.map`, `Task.bind`,
      `IO.mapTask` or `IO.bindTask` whose source finishes after the wait
      has begun, since such a task is only delayed once its source has
      finished;
    - a wait for something that the delayed task must do first, such as
      the exit of a child that cannot exit until the task has written its
      input or read its output.
  - `IO.Process.output` and `IO.Process.run` write the input of their
    command and read its standard output in dedicated tasks, and call
    `Task.get` on those tasks once the command has exited. While those
    tasks are delayed, the command receives no input and its standard
    output is not read. If the command nevertheless exits, and the call
    was not made on a worker of the pool, `Task.get` runs the delayed
    tasks on the stack of the caller and the call ends. A command can exit
    in that situation if it neither waits for the end of its input nor
    writes more to its standard output than the pipe holds. With the
    defaults of Linux a new pipe holds 64 KiB, or 8 KiB once the pipes of
    the user hold 64 MiB in total. A command that waits for the end of its
    input, or that writes more than the pipe holds, exits only after a
    dedicated domain has finished its own task and then run the delayed
    one. A program in which every dedicated domain runs a call for such a
    command therefore waits indefinitely. The same applies, with any
    command, to a program in which every dedicated domain waits for a task
    of the pool that makes the call on a worker.
  - A program that can occupy every dedicated domain in one of these two
    ways needs a higher limit: `-ocamlrunparam d=1024` given to the link,
    or `d=1024` in `OCAMLRUNPARAM`. The link does not raise the limit
    itself. For each domain that it allows, OxCaml reserves the address
    space of a minor heap (64 MiB with the `s=8M` that the link sets, so
    64 GiB for 1024 domains), and a program whose address space is limited
    to less does not start. A higher limit does not shorten the wait
    described in "Handles" for many commands with inputs.
  - When no domain can be created for the pool, because dedicated tasks or
    a host program use them all, the pool continues with the workers that
    it has, and tries again after a hundredth of a second. While the pool
    has no worker at all, a task runs at the point where it is started.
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
  run in fibers. The link sets this size only when a unit compiled from
  Lean is given to it, or when `-lean-task-fibers` is given. The only
  effect of `-no-lean-task-fibers` is that the link does not set this size,
  which then has the value set by other means.
- **Redirected standard streams** belong to the task and move with it. A
  task of the pool and a dedicated task start with none. As in Lean, a
  synchronous task uses the streams of the code that runs it, and so does
  a task that runs where it is created because there is no pool
  (`LEAN_NUM_THREADS=0`, or before the task manager has started). Outside
  any task, the streams belong to the thread. In Lean, they always belong
  to the thread.
- **Locks and condition variables.** `Std.BaseMutex`,
  `Std.BaseRecursiveMutex`, `Std.BaseSharedMutex` and `Std.Condvar` are
  not the locks of the operating system, which block a thread and belong
  to it.
  - A task that waits for a lock or for a notification waits as it does
    for a promise. A task in a fiber yields its domain to another task, so
    tasks that wait for a lock never prevent the pool from running the
    task that holds it. In Lean, each of them blocks a thread of the pool.
  - Requests for a lock are granted in the order in which they were made.
    A reader of a shared mutex waits behind a waiting writer.
    `Condvar.wait` returns only after a notification.
  - A lock that is released while tasks wait for it passes directly to
    the task that has waited longest, which the pool must then continue.
    A lock that many tasks want at the same time therefore changes hands
    more slowly than in Lean, where a running thread may take a lock ahead
    of the waiting threads. With 80,000 tasks waiting on a machine with 64
    processors, the lock changes hands in about 12 microseconds, against
    1.5 in Lean.
  - A recursive mutex belongs to a task, together with the tasks that run
    on its stack, and stays with the task when the task continues on
    another domain. In Lean it belongs to a thread. The tasks that run on
    the stack of a task are the synchronous tasks that it starts, as in
    Lean, and also a task that it runs itself (see "`Task.get` on a task
    that has not started" and "`LEAN_NUM_THREADS=0`"). Such a task is
    granted a recursive mutex that the waiting task holds. In Lean it runs
    on another thread, where `lock` waits and `tryLock` fails.
  - Unlocking a lock that nothing holds does nothing, and a task may
    unlock a lock that another task locked. Lean leaves both undefined. A
    task that locks a `BaseMutex` that it already holds waits
    indefinitely.
  - A task that holds a lock, or waits for one, does not resolve dropped
    promises when it waits. It leaves them to a worker of the pool (see
    "Dropped promises").
  - A task that waits for a lock or a notification has an unresolved
    promise of its own. The domains that wait in the meantime therefore
    make the timed collections described in "Dropped promises".
  - With `LEAN_NUM_THREADS=0`, waiting for a lock or a notification is an
    error, as is any other wait.
  - A task that still waits for a lock when `main` returns is abandoned,
    as described in "End of program". Lean would not exit.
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
  `IO.Process.exit` does not wait. Every task that is queued during these
  steps runs. In Lean, a task that a dedicated task queues after the
  workers of the pool have ended does not run.
- **`Task.get` on a task that has not started** may run the task on the
  caller's stack, which is visible through `IO.getTID` and the stack
  depth. A dedicated task is run in this way only when it is delayed and
  the caller is not on a worker of the pool (see "Scheduling"). `Task.get`
  called from a synchronous task waits. Lean panics.
- **A reference taken by `ST.Ref.take`.** The unsafe `ST.Ref.take` empties
  a reference until `ST.Ref.put` fills it again, and `modify` is a `take`
  followed by a `put`. Until the `put`, `get`, `set`, `swap`, `modify` and
  `take` on that reference wait, in the code that called `take` as in any
  other code. Lean does the same for a reference that another thread can
  reach, or that an `initialize` declaration created. For any other
  reference, Lean ends the program with the internal panic
  `null reference read`. Only code that uses a reference that it has
  itself taken can observe the difference: Lean code that calls the unsafe
  `ST.Ref.take`, or an OxCaml function that uses the reference to which
  `modify` applies it. As in Lean, `put` stores the value whichever code
  calls it, and only a `put` makes a taken reference available again.

  An OxCaml exception, which Lean does not have, can leave a `modify`
  between its `take` and its `put`: it escapes from an OxCaml function
  that Lean code applies inside the `modify`. Lean code does not catch the
  exception, so the `put` is never reached and the reference stays taken.
  Every later use of it waits, in any task, thread or domain. A program in
  which a task waits for such a reference does not end, since the end of
  the program waits for its tasks. A function that OxCaml code passes to
  Lean code must therefore not let an exception escape (see "What OxCaml
  code must not do" in the user guide).
- **`LEAN_NUM_THREADS=0`** runs each task at the point where it is
  started. Waiting for something unresolved is then an error. The same
  holds when OxCaml allows a single domain (`d=1` in `OCAMLRUNPARAM`, or a
  compiler configured without `--enable-multidomain`).
- **`IO.Promise.new` before the task manager runs** (in an `initialize`
  declaration), or with `LEAN_NUM_THREADS=0`, creates a promise that can be
  resolved. Lean stops with an internal panic.

## Input, output and the system

- **Child processes.** The exit status of a child that nothing waits for
  is collected, and kept, when the program next starts or waits for a
  child. Until then the child remains a zombie. Lean's event loop collects
  the status when the child exits.
- **Reading ahead on standard input.** Standard input is read up to 64 KiB
  at a time, where Lean reads one block (4 or 8 KiB). As in Lean, a
  program that ends leaves a standard input that can seek at the first
  byte that it has not consumed. A child that inherits standard input
  while the program runs starts after the bytes that the program has read
  ahead, of which there are more here.
- **C libraries other than glibc.** Where the behaviour of C's streams
  depends on the C library, the runtime follows glibc on every system. On
  macOS, Lean differs from it in three ways that are known:
  - Once a handle has reached the end of a file, a `read` of any size
    returns nothing until a `rewind`, even if the file has grown. Here, as
    with glibc, this does not hold for a `read` of at least the size of the
    buffer.
  - On a handle that reads and writes, a write that directly follows a read,
    or a read that directly follows a write, may act on another position of
    the file.
  - An internal panic under `LEAN_ABORT_ON_PANIC` writes out the buffered
    standard output. Here this output is lost.
- **The size of C's buffers.** Lean reads and writes through C's streams,
  and the runtime follows their buffering where a program can observe it.
  C derives the size of the buffer of a stream from the block size that
  the file has when C allocates the buffer. The runtime takes the block
  size at another moment in two cases.
  - For standard output, the runtime takes it when the program starts. C
    takes it at the first write to standard output that is not empty.
  - For a handle, the runtime takes it at the first `read` of at least
    one byte or the first `getLine`. C takes it at the first operation
    that uses the buffer, which may be an earlier `rewind` or, for a
    handle that also writes, an earlier write.

  The two sizes differ only on a file system where the block size of a
  file changes as the file grows (ZFS, for example), and only if the file
  grows between the two moments. Two effects are known. A program whose
  standard output and standard error are the same new file, and which
  writes to standard error first, may write the output of the two streams
  to the file in a different order from Lean. No output is lost. After a
  `rewind` that precedes the first `read` of a handle, a `read` at the end
  of a file that another handle has since extended may return nothing
  where Lean returns bytes, or bytes where Lean returns nothing.
- **Running out of memory.** An allocation whose size the Lean runtime
  checks beforehand fails as in Lean. An allocation that OxCaml's own
  runtime cannot satisfy ends the program with `Fatal error: Out of memory`
  and SIGABRT. In that case Lean prints `INTERNAL PANIC: out of memory` and
  exits with status 1. Lean allocates the whole result of `Handle.read`
  before it reads, so a count that cannot be allocated ends the program
  with that internal panic. Here the result grows as the bytes arrive. The
  read returns the bytes that are available, and a count of 2^57 or more
  returns the "not enough memory" error. `IO.getRandomBytes` with such a
  count returns the same error, where Lean panics unless the count is
  within 24 of 2^64.
- **Stack overflow.** As in Lean, a stack overflow ends the program with
  Lean's message and SIGABRT. A stack overflow on the main domain while
  another domain is starting may instead end the program with SIGBUS.
- **Exit from a task.** An internal panic or `IO.Process.exit` on a domain
  other than the main one flushes standard output and standard error, then
  exits without running the functions that an OxCaml host program
  registered with `at_exit`. Lean's C `exit` runs the functions registered
  with `atexit` on the calling thread.
- **SIGPIPE in an initialiser.** A program ignores SIGPIPE from the start
  of its `main`, and also from the moment when an `initialize` declaration
  first starts a child. An initialiser that writes to a closed pipe before
  either point ends the program with SIGPIPE. In Lean, the initialiser
  gets an error that it can catch.
- **File times** returned by `metadata` lose the nanoseconds below about a
  quarter of a microsecond, since they pass through a float.
- **Network addresses.** `Std.Net.IPv4Addr.ofString`, `IPv6Addr.ofString`
  and the two `toString` functions use the C library, where Lean uses
  libuv. On Linux with glibc the results are the same. Another C library
  may accept or print an address differently.
- **Backtraces.** The backtrace printed by a panic or by `dbgStackTrace`
  shows OxCaml's frames, in OxCaml's format, and only the frames that have
  debugging information. `LEAN_BACKTRACE_RAW` has no effect.
- **Heartbeats.** `IO.getNumHeartbeats` counts the words allocated by the
  domain, by any task, since the count was last set. Lean counts
  allocations, per thread.
- **Version.** The Lean version and Git hash are those of the toolchain
  named in `lean/VERSION`. The driver also accepts a Lean built from the
  sources of that toolchain, which reports another description of its
  version, and no Git hash unless it was built in a Git repository.
  `Lean.Internal.isStage0` and `hasLLVMBackend` are false.
- **Facts about the runtime.** `Lean.maxSmallNat` is 2^62 - 1, where
  Lean's is 2^63 - 1 (see "Scalars"). `Lean.libUVVersion`,
  `Lean.openSSLVersion` and `Lean.openSSLLinkedVersion` are 0, and
  `Lean.Cadical.Internal.signature` is empty, as in a Lean built without
  these libraries. The options for a C compiler and linker that
  `Lean.Compiler.FFI` returns are empty, apart from the include directory
  that `getCFlags` adds. They are for the C code that Lean generates, which
  cannot be linked with this runtime. `Lean.closureMaxArgs`,
  `maxCtorNumObjs`, `maxCtorScalarsSize` and `maxCtorTag` have Lean's
  values. They describe the objects of Lean's own runtime, for Lean's
  compiler, and are not limits of this runtime. The runtime reports a
  release build without Lean's debugging assertions, and the defaults of
  Lean's command line are those of a Lean built without a limit on memory
  or heartbeats. The option `interpreter.prefer_native`, which Lean's
  interpreter registers, does not exist.

## Values and functions that OxCaml code supplies

- **Strings that are not valid UTF-8.** Lean code cannot create one, but
  OxCaml code can pass any `string` where Lean expects a `String`. Lean's
  string functions rely on the string being valid, and those that are
  compiled from Lean do not check it. The runtime therefore reads any
  sequence of bytes as a valid string of the same length. The UTF-8
  encoding of a Unicode scalar value is that character. Every other byte
  is a character of its own, which is read as `A`: a byte that cannot
  occur in UTF-8, a byte that continues no character, a first byte whose
  encoding is cut short, and each byte of an encoding that is too long or
  that denotes a surrogate or a number above U+10FFFF. Every function that
  reads characters, steps over them, tests a position or reads a byte
  (`String.getUTF8Byte`) agrees on this, so Lean's string functions
  terminate and stay inside the string. What they return is not specified
  further, and the functions do not all read the same bytes:
  - `==`, `<`, `hash`, `++`, `String.toUTF8` and the functions that copy
    part of a string use the bytes as they are. Two strings that are read
    as the same characters can therefore be different strings.
  - `String.length` counts the bytes that do not have the form of a
    continuation byte, and can differ from the number of characters that a
    traversal visits.
  - A comparison of a range of bytes of one string with a range of
    another, as in `String.isPrefixOf` and in the search for a pattern,
    finds them different, although their bytes are equal, if one starts or
    ends at a character boundary and the other does not.

  A valid string is read as Lean reads it.

- **OxCaml exceptions and effects.** Lean has neither. An OxCaml function
  that Lean code calls can raise an exception or perform an effect, and
  Lean code can run out of stack or memory, which OxCaml reports as an
  exception. Lean code does not catch an exception: `try`, `catch` and
  `finally` in Lean code concern the errors of `IO`, and do not run. The
  section "Using Lean definitions from OxCaml" of the user guide lists
  what the runtime restores when an exception leaves Lean code, and what
  it does not. A stack overflow ends the program as in Lean, in a task and
  under `Lean_program.run`. Running out of memory in a task ends the
  program with an internal panic, as in Lean.

## `Runtime.deepCopy`

- The copy visits a value as if Lean code had created all of it. A mutable
  value of an OxCaml client that the value contains, such as a reference,
  `bytes` or an array, is therefore copied with its current contents, as a
  constructor or a string is. The copy is a separate object of the same
  type: nothing is merged, and nothing is read at another type. A later
  write to the original is not seen through the copy.
- A task that ended with an exception is rejected as unfinished.
- An OxCaml custom block other than a boxed number is rejected as an
  external object.
- Mutable OxCaml data captured by an OxCaml closure, such as a `ref`, is
  not rejected as a Lean `IO.Ref` is. It is copied with its current
  contents, and the copy of the closure no longer shares it with the
  original.
- A value with one field that contains an unfinished task is rejected with
  the error message for promises, since the two look the same here.
- For a closure that captured several values that cannot be copied, the
  error may concern a different one of them from Lean's. Lean reports the
  value captured last. The order here is that of the environment of the
  closure, which OxCaml chooses.
- A cycle from a task or a thunk back to itself through constructors is
  preserved. If the cycle also passes through a second task or thunk whose
  value is the first one itself, such as `Task.pure first`, the copy of
  that second task or thunk contains the original of the first, not its
  copy. The copy is equal to the original, and only the physical identity
  of objects differs.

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
- **`Handle.truncate` with buffered data.** Lean truncates the file at the
  position that C's stream reports, without flushing the stream. Bytes
  that the program wrote before `truncate`, and that C had not yet
  written, reach the file afterwards, after a gap of zero bytes. Bytes that
  C had read ahead are still returned by later reads, although the file no
  longer contains them. Here the file is truncated at the position that
  the program sees, after its writes, and later reads see the truncated
  file.
- **A write to a handle opened for reading** fails in both. In Lean every
  later `getLine` on the handle fails too, because C's error indicator
  stays set. Here later reads succeed.
