# Known issues in the OxCaml backend for Lean

This file lists the problems found by the reviews of the branch that are
neither fixed nor documented as differences. Each of them needs a decision
or later work.

## Deferred: bugs that need a design

Each of these needs a design decision rather than a local change. The
first three form one piece of work: deciding which values may pass between
OxCaml and Lean, and at which types. The next two form another: checking
the inputs of the compiler. The last one stands alone.

### D1. What the typed interface may export

- **The rule.** Compiled Lean code relies on what Lean's type checker has
  established about the values that it receives. The interface generator
  therefore gives a Lean type an OxCaml type whose values a client can
  build only where every such value is a value of the Lean type.
  - A type that has a parameter that is not a type has no OxCaml type, and
    its values are `Lean_value.t`. Such a parameter is a value, an
    instance, a proposition or a family of types. `Fin n`, `Vector α n`,
    `{ x // p x }`, `Std.HashMap α β` and the classes of monads are
    examples.
  - A structure with one field at run time, which Lean represents by that
    field, is a record with the attribute `[@@unboxed]`, and not an
    abbreviation of the type of the field. Two Lean types are then not one
    OxCaml type, which matters where they are arguments of an abstract
    type: `Key Department` is not `Key Office`. Where the type of the
    field contains `Lean_value.t` or the type of a pure function, the
    structure is the type of its field in the type of a value, as a class
    with one method is. A declared type applied to it is `Lean_value.t`.
  - A type whose parameters are all types is abstract if it has a field
    that is a proof, a type or a proposition, a private constructor, or a
    field whose type contains `Lean_value.t`.
  - A type that has an unboxed field is private, unless each such field
    is a `Float`, a `Float32`, a `UInt64` or a `USize` in Lean. A field of
    type `int#` has more values than the Lean type (see D3). A field whose
    Lean type is a structure that Lean represents by a number has the
    unboxed type of the number, and the structure can have an invariant.
    A structure that a client may build from its field in any case, such
    as `Int64`, does not make the type private.
  - An integer of at most 32 bits has an abstract type of `Lean_types`,
    whose conversion from `int` checks the range (see D3).
  - `Decidable p` is `Lean_value.t`, since Lean code that receives `true`
    relies on `p`.
  - A type applied to a sort or to a family of types (`List Prop`) is
    `Lean_value.t`. With `unit` for the argument, it would be the OxCaml
    type of the same type applied to `Unit`.
  - A declaration that takes a proof has no value in the interface, and a
    function type that takes a proof is `Lean_value.t`.
    `def convert {α β : Type} (eq : α = β) (x : α) : β`, which was
    `unit -> unit -> unit -> 'a -> 'b`, is no longer exported.
  - A value whose Lean type has no OxCaml type is a `Lean_value.t` where
    Lean code supplies it, and a `Lean_value.unchecked` where OxCaml code
    supplies it: in an argument of a Lean function, in the result of a
    function that OxCaml code passes, and so on through each arrow. A
    client that passes a value from one Lean function to another names the
    conversion `Lean_value.unchecked`, which states that the value has the
    Lean type that the Lean code expects. Without it a `Fin 9` no longer
    passes for a `Fin 3`.
  - A pure function that OxCaml code supplies is a
    `Lean_value.unchecked_pure`, also obtained by a conversion, which
    states that the function is pure. Compiled Lean code uses a proof about
    the result of one call for the result of another. An action of `IO`
    that Lean code supplies, or an OxCaml function with a counter, no
    longer passes for a pure function. Actions of `IO` are OxCaml
    functions in both directions. An action of `ST σ` for another state is
    a pure function where OxCaml code supplies it, since pure Lean code
    can run it. So is a function that takes the token of the state of `IO`
    and does not return the result of an action for that state: it was an
    action for the interface, and a client's counter in its place made Lean
    code read outside an array.
  - The result of an action, `ST.Out σ α` or `EST.Out ε σ α`, has the
    OxCaml type of its value only as the result of a function that takes
    the token of the same state (the two states are written as one
    expression, or both are the state of `IO`), which is how an action
    returns it:
    `BaseIO Nat` is `unit -> Lean_types.Nat.t`. Anywhere else it is a
    `Lean_value.t`: as the argument of a type, in an option, an array or
    a pair, in a field, as a parameter, and as the result of a function
    that takes no token or the token of another state. Lean represents
    `ST.Out σ α` as it represents `α`, and the interface gave both the
    type of `α`. With

    ```lean
    structure W (α : Type) where
      f : ST.Internal.Void IO.RealWorld → α
      tag : Nat
    ```

    the field is an action of `BaseIO` in `W (ST.Out IO.RealWorld Nat)`
    and a pure function of the token in `W Nat`, and both were
    `Lean_types.Nat.t w`. A client passed a `W` that holds a counter,
    which a Lean action returned, to a Lean function on `W Nat` that
    calls the field twice with one token, and Lean code read outside an
    array. `W (EST.Out String IO.RealWorld Nat)` and
    `W (EST.Out String Unit Nat)` were one type in the same way. `W`
    applied to the result of an action is now `Lean_value.t`, and a
    client names `Lean_value.unchecked` to pass it to Lean code that
    expects it.
  - A client passes `()` for the token of the state of `IO` only. The
    token of any other state of `ST`, also of a state that is a type
    variable, is a `Lean_value.t`, so a client cannot run an action that
    Lean code supplies for such a state. With `unit` for every token, a
    client wrote a reference of the state `Unit` from an action of `IO`,
    between two reads of it by pure Lean code, which then read outside an
    array. A function that is polymorphic in the state, such as
    `ST.Prim.Ref.set`, takes the token as a `Lean_value.unchecked` too, so
    a client uses a reference of `IO` through Lean functions that are
    written for `IO`. A type with a field that takes such a token is
    abstract, and is one OxCaml type whether a function written for the
    state of `IO` or one that is polymorphic in the state supplies it.
  - A declared type applied to a type of one of these two kinds is
    `Lean_value.t` as a whole, since the position of the argument does not
    show who supplies its values: a client reads and writes an
    `IO.Ref (Fin 3)` through polymorphic Lean functions. A type with a
    field whose type contains that of a pure function is private. The
    rule holds in the type of a field as in the type of a value: a field
    of type `Slot (Nat → Nat)` is a `Lean_value.t`.
- **What it costs.** Of the 2,689 interfaces of `Init`, `Std` and `Lean`,
  1,126 change. The types that a client can build (records, variants and
  abbreviations) go from 2,902 to 1,517. Another 359 are private, and 814
  are abstract (62 before). The exported
  values go from 29,237 to 26,915, and those whose type does not mention
  `Lean_value.t` from 24,316 to 20,344. A user's module of functions over
  numbers, strings, lists, options, and structures and inductive types
  without proofs keeps its interface, except that a type with a field that
  is a `Bool`, a `Char`, an enumeration, a small integer or a pure
  function is private. The two types for the values that OxCaml code
  supplies, and the types of the small integers, change 992 interfaces.
  6,049 values take a `Lean_value.unchecked`. 3,506 values take a
  `Lean_value.unchecked_pure`: every function that takes a function, and
  every function that takes an instance of a class such as `BEq α`. In
  753 values a declared type applied to one of these types is now
  `Lean_value.t` (a reference in 310 of them, an iterator in 144, an
  `Except` in 70). Another 44 types are private (403), and two instances
  are no longer exported. A client that passes a function, or a value of a
  type such as `Fin n`, to Lean code now names a conversion: the demo and
  the clients of four driver checks changed.
- **Structures with one field and a parameter that is not a type.** The
  earlier rule gave such a structure the type of its field for the
  parameters given. `Lean.TSyntax ks` was then `Lean.Syntax` for every
  `ks`, `Std.Time.Internal.UnitVal α` was `Lean_types.Int.t` for every
  unit of time, and a `Lean.PersistentHashMap α β` was the type of its
  root whatever its two instances. Each is now `Lean_value.t`, as
  `Std.HashMap α β` is. The functions of `Std.Time`, and those of Lean's
  elaborator that take syntax, lose their typed signatures in this way.
  Making the structures with one field records of their own costs nothing
  more in the three libraries.
- **`Std.Time`.** This is where a user is most likely to meet the rule
  above. A fixed-length offset of `Std.Time`, such as `Second.Offset` or
  `Day.Offset`, is `Std.Time.Internal.UnitVal r` for a rational number `r`,
  the length of the unit in seconds, which the field `val : Int` does not
  mention. A day and a second would be one OxCaml type, so each is
  `Lean_value.t`. 307 instances over these types are no longer exported,
  and 239 functions, `DateTime.addDays` and `DateTime.addHours` among
  them, take or return a `Lean_value.t`. A client calls them with an
  offset that a Lean function returned, and names
  `Lean_value.unchecked` to pass it. To keep these functions typed, each
  value of `r` would need an OxCaml type of its own: an abstract type with
  an argument that stands for the value, which the generator would have
  to compute and compare as Lean does. That is not a small change.
- **What the last rules cost.** The rules on structures with one field, on
  unboxed fields and on type arguments that are sorts change 1,032
  interfaces. The types that a client can build go from 1,470 to 1,319:
  1,097 records and variants, and 222 structures with one field. 475
  types are private (403 before), of which 99 are structures with one
  field that is a function, and 949 are abstract (814 before). The
  exported values go from 26,913 to 26,459. Those whose type mentions
  `Lean_value.t` or `Lean_value.unchecked` go from 6,582 to 7,631, those
  that take a `Lean_value.unchecked` from 6,049 to 6,859, and those that
  take a `Lean_value.unchecked_pure` from 3,506 to 3,234. Nearly all of
  this comes from the structures with a parameter that is not a type.
  A user's module changes where it has a structure with one field, which
  the client now builds as a record, and where it uses `Int64` or `ISize`,
  which are such structures.
- **What the rules on tokens cost.** Two of the 2,689 interfaces change,
  that of `Init.System.ST` and that of one module of Lean's linter, and no
  declaration of a type changes. 14 values change: the functions of `ST`
  and `EST` that are polymorphic in the state (`ST.pure`, `ST.bind`,
  `EST.pure`, `EST.bind`, `EST.throw`, `EST.tryCatch`, `runST`, `runEST`,
  and `ST.Prim.Ref.set`, `modify` and `modifyGet`), and three functions of
  the linter. Two instances, `instInhabitedST` and `instInhabitedEST`, are
  no longer exported. The values whose type mentions `Lean_value.t` or
  `Lean_value.unchecked` go from 7,631 to 7,642, and those that take a
  `Lean_value.unchecked` from 6,859 to 6,868. The other functions of
  references were `Lean_value.t` already, since they take an instance. A
  user's module changes where it runs `ST` for a state of its own, or
  exports a function that is polymorphic in the state: its client calls a
  Lean function that is written for `IO` instead.
- **What the rule on the results of actions costs.** Nothing in the three
  libraries: none of the 2,689 interfaces of `Init`, `Std` and `Lean`
  changes, and the counts above stand. No value that they export names
  `ST.Out` or `EST.Out` outside the result of an action. A user's module
  changes only where it names one of the two types itself: a structure
  with such a field is abstract, and a value whose type has one as an
  argument or as a parameter is `Lean_value.t` there. A module that uses
  `IO`, `BaseIO`, `EIO`, `ST` and the monads built on them keeps its
  interface.
- **What remains.** The obligations of the two conversions are not
  checked: a client that names `Lean_value.unchecked` or
  `Lean_value.unchecked_pure` answers for the Lean type of the value, or
  for the purity of the function. The guide lists what the types do not
  rule out ("What OxCaml code must not do"): a cyclic value, a function
  that waits for the thunk or the task that runs it, an exception that
  escapes from a function passed to Lean code, a call of Lean code from a
  signal handler, a finaliser, a function of `Gc.create_alarm` or a
  memprof callback, the unchecked features of OxCaml (`Obj`, `external`,
  `Marshal`), and the other modules of the runtime. The exception is the
  one that a client is most likely to meet.
  Lean code has no exceptions, so the Lean code that called the function
  is abandoned at the call: its `finally` and `catch` do not run, a lock
  that it holds stays held, and the client that catches the exception
  finds the Lean module in the state that it had at the call. The
  conversions of `Lean_types` raise `Invalid_argument`, so a function that
  converts a number is such a function (see "An exception from an action
  that OxCaml code supplies" under "Decisions for the owner").
- **Lean types that are still one OxCaml type.** A client can pass a
  value of an abstract type applied to one of them where Lean code expects
  it applied to the other, as it could for two structures with one field.
  Three kinds remain: types that differ only in universe levels
  (`PUnit.{1}` and `PUnit.{2}`, `ULift.{1} Nat` and `ULift.{2} Nat`); a
  definition and the type that it abbreviates, where Lean hides the body
  of the definition from other modules; and `Unit` and the token of the
  state of `IO` inside the type of an action, which are both `unit`
  (`W (Unit → BaseIO Nat)` and `W (BaseIO (BaseIO Nat))` are one OxCaml
  type, and so are `W (BaseIO Unit)` and `W (BaseIO Tok)` for the type
  `Tok` of the token). No program is known to go wrong by any of the
  three, and nobody has shown that any of them is harmless. Two
  other members of this list did make Lean code go wrong, and are no
  longer on it. The state of `IO` was `unit`: a client passed a structure
  that contains an action of `IO` where pure Lean code runs an action of
  `ST` for the state `Unit`. `IO.RealWorld` is now
  `Lean_types.Real_world.t`, a type that has no values. `ST.Out σ α` was
  the type of `α`, and `EST.Out ε σ α` one type for every `σ`, where they
  were type arguments and not the result of an action: this is the case
  of `W` in the rule above, and such a result is now `Lean_value.t`. Two
  faults of the same kind were not on the list: a client supplied the
  token of every state as `()`, and a function of the token of `IO` that
  is not an action was an action for the interface. The rules on tokens
  above close these two. A review found each of these four, so the list is
  not known to be complete.
- **Other ways in which a typed client makes a program go wrong.** A
  string that is not valid UTF-8 does not make a program hang or crash,
  but what Lean code computes from it is not specified (see "Strings that
  are not valid UTF-8" in `LEAN-SEMANTIC-DIFFERENCES.md`).
  An OxCaml function that raises an exception inside `IO.Ref.modify`
  leaves the reference taken: every later use of it waits, and a program
  in which a task waits for it does not end (see "A reference taken by
  `ST.Ref.take`" in `LEAN-SEMANTIC-DIFFERENCES.md`, and "Exceptions" in
  the guide). The obligation that a function passed to Lean code does not
  let an exception escape is what protects a client.
- **The rule is conservative on purpose.** It withholds types and values
  that are safe, so that a form that nobody has examined is not exported.
  Four refinements would restore part of the interface, and each needs
  an argument for its soundness. A type with a proof field could be
  private instead of abstract, so that a client reads its fields. OxCaml
  infers the variance of a private type from the fields that it sees, and
  an erased field can constrain a type parameter in another way. A type
  such as `Fin n` could be a number where Lean code returns it, now that
  an interface distinguishes that position from the one where a client
  supplies the value. A declaration could be
  exported where its proof parameters are known not to matter to the
  compiled code. The token of a state could have a type of its own that
  has the state as an argument, of which a client has one value, for the
  state of `IO`. A client could then call a function that is polymorphic
  in the state, such as `ST.Prim.Ref.set`, for a reference of `IO`, and
  for no other state. This needs a type of the runtime, and no Lean
  function may return such a token to a client.
- **Related, fixed.** Declarations marked `unsafe` are no longer
  exported, except a program's `main`. A type variable no longer survives
  where the translation drops or loses the part of a type that relates it
  to another. Such a declared type is abstract, and such a variable in the
  type of a value is `Lean_value.t` (review 8, EX-2).

### D2. `ShareCommon.shareCommon` does not share

- **What was wrong.** `ShareCommon.shareCommon` visited a value as if Lean
  code had created all of it, and made one object of any two equal
  constructors, arrays, strings or numbers. A Lean function of type
  `α → α` that calls it is exported as `'a -> 'a`, and an OxCaml client
  can apply it at a type that has mutable values. The runtime cannot tell
  an OxCaml reference, byte sequence, array or mutable record from a Lean
  constructor or string. Applied to `(ref 0, ref false)`, the function
  merged the two references into one object, and a write to the first
  then changed the second. Withholding declarations from the interface
  does not close this. The function also reaches a client's value through
  a function in a field of a value whose type has no variable, and through
  a structure that contains a type (the driver check
  `shared_mutable_values` has both).
- **What is done.** `ShareCommon.shareCommon` returns its argument, and
  `ShareCommon.State.shareCommon`, which `withShareCommon` calls in
  `ShareCommonM`, returns the value and the state unchanged. This is a
  correct result of both functions, whose specification only requires an
  equal value. The module `Lean_share_common` of the runtime, which
  merges, is kept with its checks, and a `CR` in
  `lean/runtime/lean_runtime.ml` marks the two primitives.
  `Runtime.deepCopy` is not changed: a copy of a client's mutable value is
  a separate object of the same type, so nothing is merged and nothing is
  read at another type.
- **What is lost.** The sharing, and so the memory and the time that a
  program saves by it. Two values that Lean makes one object stay two:
  `ptrEq` on them is false, and a later traversal that recognises a
  subterm by its address visits it twice. Lean's elaborator and Lean's
  formatter (`Lean.Fmt`) call `shareCommon` for this reason. The five
  benchmarks of Lean's repository that format a document (`fmtConcat`,
  `fmtFillSep`, `fmtFlatten`, `fmtJson` and `fmtSExprFull`) call it once
  for each document. Without the sharing, four of them execute 1% to 5%
  fewer instructions, and `fmtJson` executes 8% more. Their peak memory
  is between 20% lower (`fmtFillSep`) and 11% higher (`fmtJson`). The
  other benchmarks of `tests/compile_bench` do not call it. A program
  whose data has many equal parts that it builds separately is the one
  that loses.
  The test modules `Sharecommon` and `Sharedstate` have expected outputs of
  their own, which differ from native Lean's in the lines that report
  sharing.
- **How it could be lifted.** The runtime could merge again where no
  mutable value of a client can reach the function. That is the case in a
  program that has no OxCaml client: the driver knows at link time whether
  every unit of a program is compiled from Lean, and could select the
  merging primitives then. It would also be the case if the type variables
  of generated interfaces had a kind that excludes mutable values, or if
  a client's values were wrapped so that the visit does not look inside
  them.

### D3. A small integer in an unboxed field is the number that Lean stores

- **What is done.** `UInt8`, `UInt16`, `UInt32`, `Int8`, `Int16` and
  `Int32` are abstract types of `Lean_types`, each with a conversion from
  `int` that raises `Invalid_argument` outside the range of the Lean type,
  and a conversion to `int`. `def toNat (x : UInt32) : Nat` is
  `Lean_types.Uint32.t -> Lean_types.Nat.t`. A client can no longer pass
  `-1` and obtain a negative `Nat`, index an array of 256 elements with a
  `UInt8` that exceeds 255, or pass an `Array UInt32` where Lean expects
  an `Array UInt8`. Lean stores a signed integer as the unsigned integer
  with the same bits. The conversions of the signed types take and return
  the signed number, so a client no longer reads 255 for the `Int8` -1.
  560 values of `Init`, `Std` and `Lean` have one of the six types in
  their signatures. The other types of numbers have exactly the values of
  their OxCaml types (`UInt64` is `int64` and `USize` is `nativeint`;
  `Int64` and `ISize` are records with one field of these types), and
  `Char` is `Uchar.t`, which only has the valid characters.
- **What remains.** A field that Lean stores unboxed in at most 32 bits
  has the type `int#`, and its type is private. A client reads the number
  that Lean stores: for a field of type `Int8`, `Int16` or `Int32`, the
  unsigned number with the same bits. The guide states this.
- **What would fix it.** A conversion from `int#` in each module of
  `Lean_types`. The interface of `Lean_types` would then name an unboxed
  type, which the formatter used for that file does not parse.
- **Related, fixed.** `getObjTagNat` on an immediate no longer returns a
  negative or 64-bit `Nat`. A field that Lean stores unboxed in at most 32
  bits (a `Bool`, a `Char`, an enumeration, a `UInt8`, a `UInt16` or a
  `UInt32`) has the type `int#`, in which a client could store any number.
  A Lean `match` on an enumeration then jumped outside its table (review
  8, EX-4). A type that has such a field is now private: OxCaml code reads
  its values, and only Lean code builds them.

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
  The tests check this for the externs that Lean's own libraries declare
  (`lean_test extern-signatures`, run by `tests/lcnf/externs/dune`), but
  not for those of user code.
- **What would fix it.** Compare the arity and the representations that
  the translator assigns to a call with the type in the runtime's `.cmi`,
  and reject a mismatch with an error that names the declaration.

### D6. The order of two `[init]` actions

- **What happens.** A program runs two initialisers of one module in the
  opposite order to that of Lean, and the module is not rejected. The two
  initialisers have the same attribute (`[init]`, or `[builtin_init]`). An
  `attribute` command gives one of them its attribute after its
  declaration, and after the other has its own, although Lean compiled it
  before the other. The compiler rejects the module when the positions of
  the two declarations show this. They do not show it in four cases:
  - a macro, or another command that elaborates commands, made Lean
    compile the two declarations in the opposite order to that of their
    positions;
  - one use of a macro declares both, so that they have one position;
  - one of the two has no recorded position;
  - one command declares both, alone or with other declarations: a
    function of a `where` clause, or the declarations of a `mutual` block
    that are not all one group. Lean compiles the declarations of such a
    command in an order that follows the references between all of them,
    also those of a declaration that is not an initialiser, and not in the
    order of their positions.

  An example of the first case:

  ```lean
  macro "later " a:command " after " b:command : command =>
    `($b:command $a:command)

  later @[init] def first : IO Unit := IO.println "first"
    after def second : IO Unit := IO.println "second"

  attribute [init] second
  ```

  The program that Lean builds runs `second`, then `first`. The program
  built here runs `first`, then `second`. The test module `Initswapped`
  records this.

  An example of the fourth case:

  ```lean
  initialize ready : IO.Ref Bool ← IO.mkRef false

  @[init] def ensureReady : IO Unit := do
    unless ← ready.get do
      IO.println "fallback"
      setup
  where
    setup : IO Unit := ready.set true

  attribute [init] ensureReady.setup
  ```

  The program that Lean builds runs `ensureReady.setup` first, and prints
  nothing. The program built here runs `ensureReady` first, which prints
  `fallback`. No test records this case. A rule on the references between
  the two initialisers does not close it: in a `mutual` block, a third
  declaration that refers to one of two initialisers that do not refer to
  each other changes their order in the same way.
- **Why.** Lean runs the initialisers in the order in which it compiled
  their declarations, and does not store that order (it is the state of
  `declOrderExt`, which is not written to the `.olean` file). It stores
  the order in which the declarations were given the attribute, and their
  positions. The compiler uses the first, and rejects a module in which
  the second contradicts it. Here both put `first` before `second`. Lean
  gives a declaration the attributes of its declaration when it has
  checked it, and then compiles it, so the order in which the attributes
  were given is the order of compilation unless an `attribute` command
  gives one later, Lean compiles several declarations together, or the
  internal option `compiler.postponeCompile` postpones a compilation. Lean
  compiles together the declarations of a group that refer to each other,
  which the environment records: a module with two initialisers in one
  such group is rejected. A reference in one direction only does not make
  such a group. The environment also records the declarations
  whose compilation was postponed: a module with several initialisers, one
  of them postponed, is rejected. No other case of a wrong order is known:
  a module with initialisers of both attributes is rejected too.
- **Why deferred.** The rule that would close the case rejects every
  module that has an initialiser not declared with `initialize` (an
  `@[init] def`, or an `@[init f] opaque`) together with another
  initialiser of the same kind, because the `.olean` file does not show
  whether the attribute of such a declaration was given in the
  declaration. That rejects ordinary uses of `[init]`, and needs three
  more entries (`Lean.Class`, `Lean.PrettyPrinter` and
  `Lean.Compiler.CSimpAttr`) in the table of
  `lean/tools/LcnfExport/InitOrderExceptions.lean`.
- **What would fix it.** The order is known in the process that elaborates
  the file. An exporter that runs in that process, or that is given the
  order by it, need not infer anything for a module of the program.

### D7. A callback of a dropped promise can hold up another one

- **What happens.** A program does not end, where the program that Lean
  builds ends. Two forms are known. The first needs no `unsafe` code:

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

  The program that Lean builds prints `101`. The promise `p` is dropped
  when `schedule` returns, and Lean runs its two callbacks there, before
  the `modify` of `main`. Here a collection finds the promise dropped
  later, when `main` is inside its `modify` and waits for `gate`. The
  callbacks are then run one after the other by the same code. The
  callback that modifies `r` is run first, and waits for the reference,
  which `main` holds. The callback that gives `gate` its value is behind
  it and is never run. With the two callbacks registered in the other
  order, the program prints `101`. The same happens with two promises
  that are found dropped together (the second with `gate.resultD 100`):
  the callbacks of both are run by the same code.

  The second form needs `unsafe` code. A task takes a reference
  (`ST.Ref.take`) and ends. Another task puts that reference
  (`ST.Ref.put`) while it holds a second reference that it took itself,
  then waits for a task. The runtime counts the references and thunks
  that the running code holds, and a `put` lowers the count of the code
  that calls it, so the count of the second task is zero although it
  holds a reference. Its wait then runs the callbacks of dropped
  promises on its own stack. A callback that modifies the held
  reference waits for code that is below it on the same stack.
- **Why.** Lean counts references, and resolves a dropped promise where
  the last reference to it goes away. This backend finds a dropped
  promise by a collection, at a later point of the program (see "Dropped
  promises" in `LEAN-SEMANTIC-DIFFERENCES.md`). The callbacks of the
  promises that have been found are run in sequence, by a wait or by a
  worker of the pool, so a callback that waits holds up those behind it.
  A wait runs them on its own stack only where the count of what the
  running code holds is zero, and that count is wrong where one task
  takes a reference and another puts it.
- **Why deferred.** Both forms were found by the last read of the
  runtime, and both are as old as the callbacks of dropped promises:
  the build of Monday evening behaves in the same way. The fix changes
  how the scheduler runs callbacks.
- **What would fix it.** Each synchronous callback of a dropped promise
  runs as a task of its own, in a fiber of the pool, and never on the
  stack of a wait. A callback that waits then holds up nothing else, and
  the count of what the running code holds is no longer needed for the
  callbacks.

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
  review, blocker 7, `Refwait`). To prevent this, each thread counts the
  references taken and the thunks being forced, and a wait runs no such
  callback while the count is non-zero (`Lean_task.hold`). This mechanism is
  in place for now, and it is a performance problem. Every `modify` and
  `modifyGet` of a reference, and every forced thunk, looks up thread-local
  state and updates the count. `take` and `put` of a reference in a loop
  take 8.9 ns instead of 4.4 ns. A cheaper way to keep the callbacks off a
  stack that holds a reference is needed. The locks of `Std.Sync` use the
  same count: `lock` raises it, also while it waits, and `unlock` lowers
  it. A lock that one task locks and another unlocks leaves the count of
  the first task raised.
- **An exception from an action that OxCaml code supplies.** An action
  that OxCaml code passes to Lean code (`IO α`, `α → IO β`, `BaseIO α`) is
  an OxCaml function in an interface. An exception that it raises passes
  through the Lean code that called it, whose `finally` and `catch` do not
  run. The user guide states this as an obligation of the client, and the
  types do not rule it out. An action that OxCaml code supplies could have
  a type of its own, as a pure function has, with a conversion that
  catches an exception and returns it as a Lean error. The conversion
  applies the function inside a handler when the token of the state
  arrives, so it needs the number of parameters that precede the token:
  one conversion for each number, or a wrapper that the interface
  generates. Only an action of `IO` has an error that can carry the
  exception. For `BaseIO`, `ST σ` and `EIO ε` the program would stop with
  a message. Every position in which OxCaml code supplies an action would
  change, which is a parameter of about 900 values of `Init`, `Std` and
  `Lean`, and every client that passes an action would name the
  conversion. A pure function needs nothing more: the conversion
  `Lean_value.unchecked_pure` already states that it has no effect.
- **A hypothesis is trusted at a cast.** The check of casts accepts a cast
  by a proof between two types that it cannot compare if the proof is a
  hypothesis: a variable that a function, a `match` or a parameter binds
  (see "Casts" in `LEAN-SEMANTIC-DIFFERENCES.md`). A proof by `sorry`, by
  an axiom or by `unsafe` code that reaches the cast through a hypothesis
  is not seen, and the program can then read a value at a type with
  another representation. The parameter of a local function is such a
  hypothesis, unless the `fun` is written directly in front of its
  arguments: `let f := fun h => cast h x; f ax` is accepted for an axiom
  `ax`. A check that copied a function that a `let` names at each use of
  the name was made and taken back on the same day. The join points of a
  `do` block are such functions. A cast by a proof that mentions a
  variable of the block made the check copy each of them, three times
  for each `if` before the cast: a block of nine `if` statements needed
  19,682 copies, and one of eight took 8 to 27 seconds where it took 2
  before. A check of this form must examine each function once, and keep
  for each use only which parameters the proofs of its casts mention.
  Rejecting every cast by a hypothesis is not
  possible: 2,466 declarations of `Init`, `Std`, `Lean` and `Lake` have
  one between two types that cannot be compared (568 functions that Lean
  generates for a `match`, 1,108 `noConfusion` functions and 790 other
  definitions), and the check cannot tell the hypotheses that Lean's own
  matching makes from one that carries a forged proof. The rule that
  closes the gap is for the whole program: a compiled declaration of a
  module of the program is rejected if it depends, through the
  definitions and theorems that it uses, on `sorry`, on an axiom other
  than the three standard ones, or on a proof that `unsafe` code makes.
  Every proof that compiled code can pass is then genuine. Its costs:
  - Lean's libraries do not satisfy it and would be exempt: 338 of their
    declarations, all `unsafe`, use `lcProof` for the bounds of unchecked
    array accesses, and about 300 declarations of Lake depend on the
    axioms that `family_def` declares;
  - every program whose compiled code uses `sorry`, an axiom of its own
    (also one that only declares an uninterpreted function), a proof by
    `native_decide` or `lcProof` would be rejected without
    `-lean-allow-unsafe-casts`. Five of Lean's 1,200 test files with
    casts are of that kind for an axiom alone;
  - an `unsafeCast` between two types with one representation can still
    make a value whose type states a false fact, without any proof.

  The rule was not measured on the test suite.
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
- **A constant that a missing primitive computes stops the program when
  it starts.** A module computes its constants when it is initialised. If
  the computation of a constant of Lean's libraries calls a primitive that
  the runtime lacks, every program that links the module stops before
  `main`, even one that never uses the constant. A program that imported
  all of `Lean` stopped in this way. The runtime now has the 18 primitives
  that the initialisers of the modules of `Lean` and `Lake` reach, and
  four that belong with them. With another version of Lean there may be
  new ones. The tests that import all of `Lean` or of `Lake` then fail,
  and their message names the primitive. These are the test `Importall`
  and five of Lean's compile tests (`compile_tests.import_all`). They run
  only if `LEAN_TEST_IMPORT_ALL` is set, because their first build takes
  about an hour and 18 GB of memory, so run them when the version of Lean
  changes. The general remedy is to compute such a constant when it is
  first used, as a closed term is. It was not made, because a unit reads a
  constant of another unit from the static data of that unit, without a
  call, and OxCaml code reads it from the module block. Each unit that
  imports the constant, and the interface of its unit, would have to know
  that the constant is computed late, which the typed record above would
  tell them. The cases are not rare enough to ignore:
  `Lean.Compiler.LCNF.spillLinkIdx` is computed from `Lean.maxCtorNumObjs`
  of another module, and the default instance of `Lake.LeanInstall` from
  the options of `Lean.Compiler.FFI`.
- **Phases under `module`.** Under `module`, code marked `meta`, and the
  modules that it brings in through `meta import`, are linked and
  initialised when the program starts. When the main module is under
  `module`, Lean runs them only during compilation (third review,
  "Compile-time-only code still runs at startup"). Leaving them out
  changes 114 `.lcnf` files of Lean's library, and drops 67 modules that a
  program whose main module is not under `module` may need. The change
  therefore requires the exporter to know the phase of each declaration.
  When the main module is not under `module`, Lean runs the initialisers
  marked `meta` of each imported module under `module` after the others of
  that module. A program compiled here does not run those that are
  actions, and runs the others at their places ("Code marked `meta`" in
  `LEAN-SEMANTIC-DIFFERENCES.md`). A unit is compiled once, for main
  modules of both kinds. The remedy is that of Lean: two initialisation
  functions for each unit under `module`, one for each kind of main
  module.
- **Hiding the runtime's own modules** from OxCaml clients (a wrapped
  library or private modules). The translator finds runtime functions by
  name in `Lean_runtime`, so hiding them changes that lookup. This work
  belongs with D1 to D3.
- **The library way** (`-lean-library`): libraries can only be made from
  the toolchain's own modules. The modules below one root must be compiled
  into one output directory.
- **The Lean directory** (`-lean-dir`) remains a cache for interactive
  use. It has no lock, and does not record the options with which its
  units were compiled.
- **The order of initialisers in six modules of Lean's libraries is tied
  to the version of Lean.** These modules have an initialiser with `[init]`
  and one with `[builtin_init]`. The exporter rejects such a module of a
  program (see "The order of the initialisers of a module" in
  `LEAN-SEMANTIC-DIFFERENCES.md`). For the modules listed in
  `lean/tools/LcnfExport/InitOrderExceptions.lean` it merges the two kinds
  by position. When the pinned Lean changes, build the alias
  `lean-init-order` (see `tests/lcnf/init_order/dune`) with a build of that
  Lean from source.
  It compares the initialisers of each module of Lean's libraries, and
  their order, with the C code that Lean generated for the module. It
  reports the modules that the exporter rejects, and the entries of the
  table that are no longer needed. Revise the table from what it reports.
- **A constant subterm that Lean replaced by the closed term of another
  declaration can be computed at each use.** The result is the same. The
  cost and the traces differ. Lean stores the code of a declaration as it
  was before it moved the closed terms out, so the exporter moves them
  out again. It moves a computation out where Lean's own test holds in
  the environment of the end of the module, or where the computation has
  the code of a closed term that is named after the declaration. Lean
  uses one closed term for all the computations of a module that have
  the same code, and names it after the first declaration in which it
  finds one. A declaration that it compiles later has no closed term of
  its own for that computation. Where Lean's test no longer holds at the
  end of the module, the computation stays in that declaration. This is
  the case if the function called was marked `never_extract` after the
  declaration, or if the module, under `module`, imports the function
  with a type that is not written as a function type. An example:

  ```lean
  @[noinline] def build (n : Nat) : Array Nat :=
    dbgTrace s!"build {n}" fun _ => (List.range n).toArray

  @[noinline] def run (f : Nat → Nat) : Nat := f 1 + f 2

  @[noinline] def g (c : Nat) : Nat :=
    run (fun j => j + c + (build 300).size) + (build 300).size

  attribute [never_extract] build

  def main : IO Unit := IO.println [g 1, g 2, g 3]
  ```

  The program that Lean builds prints `build 300` once, and the program
  built here four times. Lean created the closed term for the function
  that it lifted out of `g`, which uses it here too, and `g` computes the
  size at each call. The code of the last phase that Lean stores for a
  declaration (the IR) names the closed terms that the declaration uses.
  `usedClosedTerms` in `lean/tools/LcnfExport/Lower.lean` reads them, for
  a function that the rerun lifted (see the next item). Adding them to
  the closed terms of the declaration in `useStoredClosedTerms`, in the
  same file, is a change of one line that would remove the difference.
  It was not made, because it changes the export of every module that
  has such a computation, also in Lean's libraries.
- **The types of constructor indices depend on Lean's mono passes.** The
  translator numbers the constructors of a type as OxCaml does, so it
  needs the type of each value whose constructor index (`T.ctorIdx`) is
  computed. Lean's mono code does not name it. The exporter runs Lean's
  passes of the mono phase again on the base code that Lean stored, with
  the type of each index recorded in the universe levels of its call, and
  uses the result only where it is the mono code that Lean stored
  (`lean/tools/LcnfExport/Rerun.lean`, whose first comment lists what is
  assumed about Lean). Every assumption that fails gives a rejected
  declaration, not a wrong type. When the pinned Lean changes, run the
  check `tests/lcnf/driver/index_types_of_libraries.t`
  (or `lean --run LcnfExport.lean --check-index-types Init Std Lean`). It
  prints each declaration of Lean's libraries that the rerun no longer
  reproduces, with the cause. What to look at then:
  - the passes of the mono phase and their order (`builtinPassManager`),
    and the name of the pass that stores the mono code (`saveMono`);
  - what a module of the module system sees of another module (the
    exported declarations, signatures and function summaries, and
    `import all`). This is the most fragile part: with the wrong view the
    rerun inlines other functions than Lean did;
  - how Lean groups declarations for compilation, and the names that it
    gives to specialisations and lifted functions;
  - whether a pass now reads or drops the universe levels of a constant;
  - which attributes the passes look up by the name of a declaration. A
    module outside the module system is rerun under fresh names, because
    Lean has no public function that replaces the entries that it stored
    for the interpreter (`irBaseExts`). Of the attributes, only
    `never_extract` is given to the fresh names, as Lean's test for it
    (`hasNeverExtractAttribute`) finds it for the names themselves.

  Two further points:
  - A declaration in which Lean merged the code for the constructor
    indices of two types is exported from the rerun, which keeps the two
    apart, and not from Lean's stored code. Its code then differs from
    Lean's: the functions lifted out of it have other names, and a
    computation that refers to one of them is not moved into a closed
    term.
    This can spread to a declaration in which nothing is merged. Lean
    uses the function that it lifted out of the first declaration for a
    later declaration that has a lambda with the same compiled code. The
    exporter gives that function the types of the first of the lambdas
    that Lean merged. A later declaration whose lambda takes the index of
    the type of another one is exported from the rerun too, and a
    constant computation of it that refers to its lambda runs at each
    call. The first declaration that is exported from Lean's code and
    calls the function could give it its types instead. That was not
    done: Lean inlines a small lifted function, so a rerun must then be
    shown never to have read the types that are replaced.
    Such a declaration is rejected in the cases that the user guide
    lists: Lean removed a parameter that only the separate code uses, the
    separate code would make a call that Lean removed, or Lean moved the
    merged index into a closed term. A declaration of another group into
    which Lean inlined the merged code is rejected too. The closed term
    could be left out and its computation left in the declaration, as is
    done for a computation that refers to a new lifted function.
    No declaration of Lean's libraries is exported from the rerun.
  - The rerun uses the default compiler options. Lean does not record the
    options under which it compiled a declaration, so a declaration that
    computes a constructor index under `set_option compiler.small`, or
    another option that changes the mono passes, is rejected where the
    option changed its code. The comparison decides whether a rerun is
    used, so the rerun could be tried again with other values of the
    option, but the values to try would be a guess.
  - The rerun covers every module that the exported module imports, each
    time a module that computes a constructor index is exported. A file
    with the types of each unit, written when the unit is exported and
    checked against the stored code when it is read, would avoid that.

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
- On a file system that ignores the case of letters, such as the default one
  of macOS, compiling a module whose name differs from that of a compiled
  module only in the case of its first letter is rejected, but only after
  Lean has replaced the `.olean` file of the compiled module. That module
  must then be compiled again. The driver check `module_names` skips this
  case there.
- Conversion of large numbers to and from decimal is quadratic.
- The version numbers and the commit in `lean_version.ml` are maintained
  manually. The build checks them against the name of the toolchain in
  `lean/VERSION`. That name contains neither the commit nor, for a nightly,
  the numbers. The test `Versions` compares all of them with the toolchain,
  and is skipped when the Lean in use is not the release named in
  `lean/VERSION`.
- In a mixed block with a `Float32` field, the unused half of the field's
  word is not cleared. This is why `Lean_share_common`, which
  `shareCommon` no longer calls (D2), may leave equal records as distinct
  objects.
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
- A link compares the compilations of the units compiled from Lean that
  it is given as loose `.cmx` files, and no others (see "What is not
  checked" in `LEAN-USER-GUIDE.md`):
  - No record is read for a unit of an archive or of a pack
    (`Lean_link.unit_file` returns `None` for a `.cmx` file that defines
    more than one unit, and `ocamlopt -pack` reads no record of its
    members). Two units compiled with `-for-pack` against two
    compilations of a module are therefore packed and linked without an
    error (WDF-1), and so are the units of a plugin made with `-shared`.
    The smallest fix: `-pack` and `-shared` run the comparison of
    compilations on the units compiled from Lean.
  - A link rejects an OxCaml unit, given as a `.cmx` file, that has the
    name of a unit that a unit compiled from Lean needs (WDG-5). It does
    not look for such a unit in an archive or in a pack. The records name
    no unit of a Lean library, so an OxCaml unit with the name and the
    interface of a unit of the library is not rejected either. Whether
    the linker accepts such a link was not tried: it refuses two
    definitions of one unit, so the unit of the library archive must not
    be needed by another unit of that archive. A fix would compare the
    units that the link defines with those of the library (`UNITS`), and
    require that each is compiled from Lean.
  - A record `U.lean-user` that was cut short after its line
    `compilation` is read as a complete record without lines `needs`
    (WDG-2). The driver writes records atomically, so this needs a file
    damaged from outside. Fix: write the version line last, so that a
    file without it is rejected.
- With the Lean directory, the driver takes a module that Lean finds in
  the directory for a user module only if the directory has the record
  `U.lean-user` of its unit. After the record is removed, a compilation
  of a module that imports the module compiles the unit a second time, as
  a unit of Lean's libraries, and records no compilation of it, and a
  later link of two compilations succeeds (WDF-2). That second
  compilation stays in `lean_lib.cmxa`, so a later link that omits the
  `.cmx` file of the unit succeeds with it. No sequence of the driver's
  own commands removes a record. The proposal: decide
  that a unit is one of Lean's libraries by something other than the
  absence of the record (`Lean_paths.has_reserved_root`, or that Lean
  finds the `.olean` file outside the Lean directory), and report the
  missing record as `Needed_unit_unfinished` reports an empty one. This
  was tried and withdrawn: the driver checks `missing_primitive` and
  `stubbed_extern` compile a module into the Lean directory with Lean
  alone, so that the driver takes it for a module of Lean's libraries,
  and they fail with the proposal. They would need another way to make
  such a module, or the rule would need a marker for it.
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
- Two tests still take their expected output from Lean's interpreter, not
  from its native backend: the check of programs built against a library in
  `tests/lcnf/driver/library/library_compile_link.t`, and the Mandelbrot
  test (`mandelbrot/dune`).
- The search for the closed terms of a function that the rerun lifted
  copies an expression once for each use of a variable, as Lean's
  extraction does for a closed expression, before it finds that an open
  expression cannot be a closed term. For a chain `let a1 := a0 + a0`,
  `let a2 := a1 + a1`, ... in such a function the work doubles with each
  binding: 14 bindings take five million heartbeats of Lean, where they
  took about a thousand before the search existed. The search should stop
  at a dependency on a parameter or on a field of a match, or at the size
  of the longest closed term of the module.
- A declaration `api` with `@[implemented_by impl]` and `@[export c]`,
  where `impl` has `@[export c]` too: Lean defines the C function `c`
  once, in `impl`, because `api` has no code. The exporter counts two
  declarations for `c`, so a call of a declaration with `@[extern "c"]`
  becomes a call of an external function, and the link fails with an
  undefined reference to `c`. The exporter should count only the
  declarations that have code.
- Where the internal option `compiler.postponeCompile` is true at the end
  of a file with `module`, Lean writes no `.ir` data for the module. The
  export of the module then prints panics of Lean's compiler, and the
  compilation fails with `Jump to join point 0, which is not bound here`.
  The module is rejected, but the message does not name the option.
- With the Lean directory, the record of a unit lists the files that Lean
  can write beside the `.olean` file (`.olean.server`, `.olean.private`,
  `.ir`, `.ir.sig`) as they are after the compilation. A compilation of a
  file that no longer starts with `module` does not write them, and leaves
  those of the earlier compilation in place. The record then names them
  as files of the last compilation, and a compilation of an importer fails
  if they are removed afterwards. The driver should remove these files
  before Lean runs.
- The error for a command that disables `layouts` or `small_numbers` says
  that `-no-extension` or `-extension-universe` disables the extension,
  also where `-disable-all-extensions`, or `disable-all-extensions=1` in
  `OCAMLPARAM`, did. No test has these two cases.
- The error for a file `N.lean-deps` that describes another module than
  `N` says that the two modules have the same unit, and advises keeping
  one of them. That is true only of two modules whose names differ in
  the case of the first letter. For a file of another module that is
  there by mistake, the right advice is that of the error for the
  description of another unit: compile the module of the unit again.
- The reader of a description (`lean/lcnf/lcnf_interface.ml`) checks the
  syntax and the names, and not every form that the exporter writes. It
  accepts atoms beside the sections, a number with leading zeros in a
  name or an index, the escape `\xHH` of a printable byte, a value
  before a type, and an arrow whose result is written as an arrow. A type
  nested 300,000 deep ends the compiler with `Stack overflow`, without
  the file and the place. None of these gives a wrong interface: two
  texts that are read as one name are an error, because a repeated name
  is one, and no Lean type is that deep.
- A link rejects an OxCaml unit that has the name of a unit that a unit
  compiled from Lean needs. A unit needs every user module that Lean
  loaded for it, also one that it only imports with `meta import`, and
  one all of whose code Lean inlined, so that the program has no unit of
  that module. An OxCaml unit of that name, in a program that linked
  before, is then rejected, although no code reads its values as Lean
  lays them out. The link could reject such a unit only where the `.cmx`
  file of the Lean unit imports it.
- With the Lean directory, an export that fails for a module `details`
  leaves the `.olean` file of the module and an empty record of the unit
  `Details`. A module `Details`, in another file, has the same unit. If
  it is compiled then, it writes the record. A module that imports
  `details` is then checked against that record, which is of the other
  module, and a program can contain code of two compilations. The driver
  should compare the name of each loaded module with the `.olean` file
  that the record of its unit names.
