# Compiling Lean code with OxCaml

`ocamlopt` accepts Lean source files. A Lean module is compiled to an
ordinary OxCaml compilation unit, with a typed interface, which can be
linked into an OxCaml program. The backend is a prototype: read
"Limitations" before relying on it.

## Quick start

A Lean program, `Hello.lean`:

```lean
def main (args : List String) : IO UInt32 := do
  IO.println s!"hello, {args}"
  return 0
```

```
ocamlopt -O3 Hello.lean -o hello
./hello world
```

If the last file of a program is a Lean module that defines `main`, the
compiler adds an entry point. The entry point calls `main` with the
command-line arguments and exits with the code that `main` returns. An
uncaught error is reported as in Lean.

The `main` of a Lean module that is not the last file of the program is
not run. If the last file is a Lean module, the compiler prints a warning
that names each earlier Lean module with a `main`. If the last file is
OxCaml code, that code is the program, and it can call `main` itself (see
"Using Lean definitions from OxCaml"). Lean's own compiler runs `main`
wherever its module is in the link.

Lean code called from OxCaml, `Hi.lean`:

```lean
def fib : Nat → Nat
  | 0 => 0
  | 1 => 1
  | n + 2 => fib n + fib (n + 1)

def greet (name : String) : String := s!"hello, {name}"
```

`main.ml`:

```ocaml
let () =
  Lean_program.start ();
  print_endline (Hi.greet "OxCaml");
  let n = Hi.fib (Lean_types.Nat.of_int 30) in
  print_endline (Lean_types.Nat.to_string n)
```

```
ocamlopt -O3 Hi.lean main.ml -o hi
./hi
```

The libraries needed by Lean code (`unix`, `lean_runtime` and
`_lean/lean_lib.cmxa`, described below) are added to the link. Their
directories, and the directories of the Lean files already compiled, are
added to the include path of the files that follow the Lean files on the
same command line. With `-lean-library`, they are added for the OxCaml
files only (see "Compiling under a build system").

As with OxCaml sources, files can be compiled separately with `-c`:
`ocamlopt -c Hi.lean` produces `Hi.cmi`, `Hi.cmx` and `Hi.o`. An OxCaml
file compiled by a separate command needs `-I +lean_runtime -I _lean`.

Without `-lean-library`, a Lean file that imports another Lean file of the
program, directly or through other modules, is compiled against the
`.cmx` file of that other file, as an OxCaml file would be. OxCaml must
find that `.cmx` file in its search path: the current directory, a
directory given with `-I`, or the directory of a Lean file compiled earlier
by the same command. The compilation fails if OxCaml does not find the
file, or finds a file other than the one produced by the last compilation
of the imported module. The unit records the version of each unit against
which it was compiled, and the link rejects any other version. Lean can
inline all the code of an imported module that is used. OxCaml then reads
no file of that module, and its `.cmx` file is not looked up. The record
of the unit names the compilation of that module all the same (see "The
Lean directory is a cache for interactive use" under "Limitations").

## What you need

- The Lean 4 toolchain that the compiler needs. The file `lean/VERSION` of
  the compiler's sources names it, and `ocamlopt -lean-version` prints that
  name. The `lean` command is found in `PATH`, or can be specified with
  `-lean <command>`. The compiler stops with an error if `lean --version`
  reports another version or another commit. A Lean built from the sources
  of that toolchain is accepted.
- An OxCaml compiler. For Lean tasks to run in parallel, it must be
  configured with `--enable-multidomain --enable-poll-insertion`.

## How it works, briefly

To compile `Foo.lean`, the driver runs Lean to elaborate the file, then
exports Lean's intermediate code (LCNF, after Lean's own optimisations).
This code is translated directly to Flambda 2, and from there compiled like
any OxCaml unit, so the usual optimisations apply, including inlining in
both directions between Lean and OxCaml code.

The modules of Lean's own libraries used by `Foo` are compiled in the same
way, once, into the directory `_lean`, and collected in the archive
`_lean/lean_lib.cmxa`. The first compilation is therefore slow: a minute or
two for a program that uses a few dozen library modules. Later compilations
reuse the directory.

The compiler owns this directory: it writes, replaces and removes files
there. It uses the directory only if the directory is empty or was created
by the compiler, in which case the directory contains a file
`MADE-BY-OCAMLOPT`. Otherwise the compiler stops with an error. In
particular, `-lean-dir .` is rejected if the current directory contains
anything, such as the Lean source. Use a dedicated directory instead. Even
in its own directory, the compiler does not replace a hand-written `.mli`
or `.ml` file with a generated file of the same name.

The name of a module is the path of its file below the Lean root
directory (see `-lean-root`). Some names are rejected, as described in
"Module names" under "Limitations". The path of the Lean directory, and
that of a library, must not contain a colon.

## Using Lean definitions from OxCaml

Each Lean module has a generated interface, which is written to
`_lean/Foo.mli` and is worth reading:

| Lean | OxCaml |
|---|---|
| module `A.B.C` | unit `A__B__C` |
| `def fooBar`, `Shape.area` | `foo_bar`, `shape_area` |
| inductive type `Shape` | variant type `shape`, with the constructors in the same order, each named after the last component of its Lean name (`Shape.circle` is `Circle`) |
| structure | record, with the fields named as declarations are (`fooBar` is `foo_bar`) |
| structure whose fields are all `Float` | variant type with one constructor, as in `Mk of float# * float#` |
| structure with one field | record with that field and the attribute `[@@unboxed]`, or an abstract type (see "Structures with one field" below) |
| `List α`, `Option α`, `α × β` | `'a list`, `'a option`, `'a * 'b` |
| `Bool`, `Unit`, `String` | `bool`, `unit`, `string` |
| `Nat`, `Int` | `Lean_types.Nat.t`, `Lean_types.Int.t` (arbitrary precision) |
| `Array α` | `'a Lean_types.Array.t` |
| `Float`, `Float32` | `float`, `float32` |
| `UInt64`, `USize` | `int64`, `nativeint` |
| `Int64`, `ISize` | records with one field of type `int64` and `nativeint` (see "Structures with one field" below) |
| `UInt8`, `UInt16`, `UInt32`, `Int8`, `Int16`, `Int32` | `Lean_types.Uint8.t`, `Lean_types.Uint16.t`, `Lean_types.Uint32.t`, `Lean_types.Int8.t`, `Lean_types.Int16.t`, `Lean_types.Int32.t` (see "Small integers" below) |
| `Char` | `Lean_types.Char.t`, which is `Uchar.t` |
| `IO α` | `unit -> ('a, io_error) result` |
| a function `α → β` | `'a -> 'b` where Lean code supplies it, `('a -> 'b) Lean_value.unchecked_pure` where OxCaml code supplies it (see "Values that OxCaml code supplies" below) |
| `Fin n`, `Vector α n`, `{ x // p x }`, `Std.HashMap α β` | `Lean_value.t` where Lean code supplies the value, `Lean_value.unchecked` where OxCaml code supplies it (see "What OxCaml code may build" and "Values that OxCaml code supplies" below) |
| `IO.Ref α` | `(Lean_types.Real_world.t, 'a) Init__System__ST.st_ref`: the first argument is the state of `IO`, a type that has no values. OxCaml code reads and writes the reference through Lean functions written for `IO` (see "Values that OxCaml code supplies" below) |
| a type OxCaml cannot express | an abstract type or `Lean_value.t` |

**Fields.** A type that has a field that is a proof or a type is abstract
(see "What OxCaml code may build" below), so a record or a constructor has
all the fields of the Lean declaration. A field that Lean stores unboxed has
an unboxed type:

- `float#` for `Float`;
- `float32_u` for `Float32`;
- `int64_u` for `UInt64` and `Int64`;
- `nativeint_u` for `USize` and `ISize`;
- `int#` for `Bool`, `Char`, an enumeration and the integers of at most 32
  bits.

In a record or a constructor, the other fields come first, in the order of
the Lean declaration. The unboxed fields follow, in the order in which Lean
lays them out: the `USize` and `ISize` fields, then the fields of 8, 4, 2
and 1 bytes, each group in the order of the declaration. For instance, the
structure

```lean
structure Person where
  name : String
  tall : Bool
  score : Float
  age : Nat
```

is
`private { name : string; age : Lean_types.Nat.t; score : float#; tall : int# }`.
A type that has a field of type `int#` is private, because `int#` has more
values than such a field can contain. OxCaml code reads the fields of its
values and matches on its constructors, and obtains the values from Lean
functions. A field of type `Int8`, `Int16` or `Int32` contains the unsigned
number with the same bits: 255 for the `Int8` -1.

Lean also stores a field unboxed where its type is a structure that Lean
represents by one of these numbers, such as
`structure Amount where cents : UInt64; positive : cents > 0`. The field
has the unboxed type of the number (`int64_u` for an `Amount`), whatever
the OxCaml type of the structure. A type that has such a field is private
as well: the structure can have an invariant or a private constructor, and
OxCaml code could store a number that is not one of its values. This does
not apply to a structure that OxCaml code may build from its field in any
case (see "Structures with one field"), such as `Int64`, which is a
structure of a `UInt64`, or `structure Meters where v : Float`. A type is
therefore not private only if each of its unboxed fields is a `Float`, a
`Float32`, a `UInt64` or a `USize` in Lean, or such a structure of one of
them:

```lean
structure Entry where
  amount : Int64
  memo : String
```

is `{ memo : string; amount : int64_u }`, which OxCaml code builds.

**Structures with one field.** Lean represents a structure that has one
field at run time by the value of that field. The OxCaml type of such a
structure is a record with the attribute `[@@unboxed]`, which has the same
representation and is a type of its own:

```lean
structure Department where
  name : String
```

is `type department = { name : string } [@@unboxed]`. OxCaml code builds a
value with `{ name = "Sales" }` and reads the field as for any record. The
record is not the type `string`: Lean does not accept a `Department` where
it expects a `String`, or a value of `Key Department` where it expects a
`Key Office`, and neither does OxCaml. The same holds for:

- an inductive type with one constructor that has one field, which is a
  variant with the attribute (`Mk of string [@@unboxed]`);
- `Int64` and `ISize`, which are structures of `UInt64` and `USize` in
  Lean: an `Int64` is `{ Init__Data__SInt__Basic.to_uint64 = 5L }`, and
  the `int64` -1 in that field is the `Int64` -1. The signed integers of
  at most 32 bits have types of `Lean_types` instead (see "Small
  integers").

Where the type of the field contains the type of a pure function or
`Lean_value.t`, the structure is the type of its field in the type of a
value, so that each part is written as the side that supplies it requires
(see "Values that OxCaml code supplies"). This is the case of a class with
one method: an argument `[BEq α]` is
`('a -> 'a -> bool) Lean_value.unchecked_pure`, and an instance that Lean
code supplies is a function that OxCaml code calls. It is also the case of
`Box (Fin 3)`, which is `Lean_value.t`, where `Box α` has the field
`item : α`. The interface still declares the structure. The declaration is
private where the field contains the type of a pure function, as for any
type with such a field. The type of a value names that declaration in one
case only: where the field is an action for the arguments given. With
`structure Callback (α : Type) where run : Nat → α`, a
`Callback (BaseIO Nat)` is `(unit -> Lean_types.Nat.t) callback`. OxCaml
code cannot build a value of the private type, so it calls a Lean function
that builds one, such as
`def mkCallback (f : Nat → BaseIO Nat) : Callback (BaseIO Nat) := ⟨f⟩`.

A field of such a type that Lean stores unboxed has the unboxed type of the
number (see "Fields"). The structure is abstract
if OxCaml code may not build its values, or if the field does not determine
its type parameters (see "What OxCaml code may build" and "Type variables"
below).

**Names.** When several declarations of a module would have the same
OxCaml name, the declaration whose Lean name is spelt as that OxCaml name
keeps it, if there is one. Each of the others is named with that name,
followed by `_Lean_` and its Lean name as Lean writes it in the names of C
functions. In a module that declares `foo_bar`, `fooBar` and `Foo.bar`,
the last two are `foo_bar_Lean_fooBar` and `foo_bar_Lean_Foo_bar`. The
name of a declaration therefore changes only when another declaration of
the module comes to have the same OxCaml name. OxCaml code that used the
name then no longer compiles. If the new declaration is spelt as that
name, the name denotes the new declaration instead. Types and fields are
named in the same way. Constructors of different types can have the same
name, as in OxCaml. A type annotation is needed where the compiler cannot
tell which type is meant. The declaration `main` is always `main`.

A name that is a keyword of OxCaml is followed by an underscore: `open`
is `open_`. So is the name of a type that would be the name of a
predefined type of OxCaml: the type `Box` of a module of yours is `box_`,
and `Expr` is `expr_`. A second underscore follows where the name with one
underscore is itself a keyword: the type `Addr` is `addr__`, because `addr`
is a predefined type and `addr_` is a keyword. The compiler takes the
keywords from its own lexer and the predefined types from its own initial
environment, whatever `-keywords` and the language extensions of the
command are.

**What OxCaml code may build.** Compiled Lean code relies on what Lean's
type checker has established about the values that it receives: that an
index is below a bound, that a case cannot occur, that a structure satisfies
its invariant. A Lean type therefore has an OxCaml type whose values OxCaml
code can build only where every such value is a value of the Lean type.

- A type that has a parameter that is not a type has no OxCaml type, and
  its values are `Lean_value.t`. Such a parameter is a value (`n` in `Fin n`
  and `Vector α n`), an instance (`Std.HashMap α β` has two), a proposition
  or a predicate (`p` in `{ x // p x }`), or a family of types (`m` in a
  class of monads, `β` in `Std.DHashMap α β`). An OxCaml type has no
  parameter for it, so two Lean types that differ in it would be the same
  OxCaml type. With

  ```lean
  structure Choice (b : Bool) (α β : Type) where
    item : if b then α else β
    tag : String
  ```

  `Choice true α β` and `Choice false α β` are both `Lean_value.t`, and so
  are `α` and `β` in the type of a function that takes or returns one.
- A type whose parameters are all types is abstract if it has a field that
  is a proof, a type or a proposition, a private constructor, or a field
  whose type contains `Lean_value.t`. The structure
  `structure Positive where val : Nat; pos : 0 < val` is the abstract type
  `positive`, not a record. OxCaml code obtains values of such a
  type from Lean functions and passes them back. Lean's projections are not
  exported, so to read a field it calls a Lean function that returns the
  field.
- A type that has an unboxed field is private, unless each such field is a
  `Float`, a `Float32`, a `UInt64` or a `USize` in Lean, or a structure of
  one of them that OxCaml code may build (see "Fields").
  This holds whatever the Lean type of the field: a `Decidable p` that Lean
  stores as a `Bool` is read as an `int#`. So is a type that has a field
  whose type contains the type of a pure function, such as
  `structure Handler where run : Nat → Nat`: OxCaml code could otherwise
  store a function that is not pure (see "Values that OxCaml code
  supplies"). OxCaml code reads such a field and calls the function. A
  field that is an action, such as `run : Nat → IO Unit`, does not make its
  type private.
- `Decidable p` is `Lean_value.t`, not `bool`: Lean code that receives
  `true` relies on `p`.
- A type applied to a sort or to a family of types, such as `List Prop` or
  `Array (Type → Type)`, is `Lean_value.t`. The values of such an argument
  are erased at run time, and no OxCaml type stands for it: with `unit` in
  its place, `Cover Prop` and `Cover Unit` would be one OxCaml type. A
  parameter of a function that is a type or a family is still `unit`.
- A declaration that takes a proof has no value in the interface, whether
  the proof is an explicit hypothesis (`h : i < xs.size`) or an instance of
  a class of propositions (`[LawfulBEq α]`). To call it, write a Lean
  function that checks the condition (`if h : i < xs.size then ... else
  ...`) and call that. A function type that takes a proof is `Lean_value.t`
  where it is the type of an argument or of a field.

**Type variables.** An OxCaml type variable represents a Lean type
parameter only where the OxCaml type relates its occurrences as the Lean
type does. Otherwise OxCaml code could read a value at the wrong type
without using `Obj`. The interface therefore follows two rules.

- A declared type keeps all its type parameters. The type is abstract if
  its representation does not mention one of them, or mentions it only
  inside something that OxCaml cannot express. The structure
  `structure Tagged (α : Type) where n : Nat` is the abstract type
  `'a tagged`, not a record, and `IO.Ref α` is abstract. OxCaml
  code obtains values of such a type from Lean functions and passes them
  back.
- In the type of a value, a type variable that also occurs in a part of
  the Lean type that OxCaml cannot express has no OxCaml type throughout:
  it is `Lean_value.t` where Lean code supplies the value and
  `Lean_value.unchecked` where OxCaml code supplies it (see "Values that
  OxCaml code supplies" below). If `Vec α n` is a type indexed by its
  length, `def head : Vec α (n + 1) → α` is
  `unit -> Lean_types.Nat.t -> Lean_value.unchecked -> Lean_value.t`. An
  instance whose type loses a variable in this way is not exported.

**Values that OxCaml code supplies.** An interface distinguishes the
values that Lean code supplies to OxCaml code from those that OxCaml code
supplies to Lean code. Lean code supplies the value of a declaration.
OxCaml code supplies the arguments of a Lean function, and Lean code
supplies its result. For a function that OxCaml code passes, it is the
reverse. The parts of a tuple, a list, an option, an array, a thunk, a task
and the result of an `IO` action are supplied as the whole is. Two kinds of
value have one type where Lean code supplies them and another where OxCaml
code does, because compiled Lean code relies on a property of them that
nothing checks. In each case OxCaml code obtains the second type only by a
conversion of `Lean_value`, which states that the property holds.

- **A value whose Lean type has no OxCaml type** is a `Lean_value.t` where
  Lean code supplies it and a `Lean_value.unchecked` where OxCaml code
  supplies it. With

  ```lean
  def last : Fin 3 := 2
  def pick (i : Fin 3) : String := #["x", "y", "z"][i]
  ```

  the interface has `val last : Lean_value.t` and
  `val pick : Lean_value.unchecked -> string`, and OxCaml code writes
  `pick (Lean_value.unchecked last)`. The conversion states that the value
  has the Lean type that the Lean code expects, with the same parameters.
  `Fin 3` and `Fin 9` are both `Lean_value.t`. If `pick` receives a
  `Fin 9`, the program ends with an internal panic, and other Lean code
  can crash.
- **A pure function** is an OxCaml function where Lean code supplies it
  and a `Lean_value.unchecked_pure` where OxCaml code supplies it.
  `def twice (f : Nat → Nat) (x : Nat) : Nat := f (f x)` is

  ```ocaml
  val twice :
    (Lean_types.Nat.t -> Lean_types.Nat.t) Lean_value.unchecked_pure ->
    Lean_types.Nat.t ->
    Lean_types.Nat.t
  ```

  and OxCaml code writes `twice (Lean_value.unchecked_pure f) x`. The
  conversion states that the function returns the same result whenever it
  is applied to the same arguments, and has no effect that the program
  observes. Compiled Lean code may call the function once where the source
  calls it twice. It also uses a proof about the result of one call for
  the result of another, so with a function that returns a different
  result each time it can use an index that is outside an array, and the
  program ends with an internal panic. A function that Lean code supplied
  also needs the conversion to be passed back.

  An action of `IO` is an OxCaml function in both directions, since it may
  have effects: `IO α` and `BaseIO α` are `unit -> ...`, and
  `Nat → IO Unit` is `Lean_types.Nat.t -> unit -> ...`. An action that
  Lean code supplied does not pass for a pure function: `BaseIO String`
  and `Unit → String` are both `unit -> string` where Lean code supplies
  them, and only the second may be passed where Lean code expects a
  `Unit → String`. An action of `ST` for every state, `∀ σ, ST σ α`, is a
  pure function, since `runST` runs it as a pure computation. So is an
  action of `ST σ` or `EST ε σ` for a state `σ` other than that of `IO`:
  pure Lean code can run it with a token that `ST.Internal.Void.mk`
  creates. Only the actions of `IO`, `BaseIO` and `EIO` are OxCaml
  functions where OxCaml code supplies them. A function that takes the
  token of the state of `IO` and does not return the result of an action
  for that state, such as `ST.Internal.Void IO.RealWorld → Nat`, is a pure
  function as well: Lean code may call it twice with one token.

  The result of an action, `ST.Out σ α` or `EST.Out ε σ α`, has the type
  of its value only as the result of a function that takes the token of
  the same state (the two states are written as one expression, or both
  are the state of `IO`), which is how an action returns it: `BaseIO Nat` is
  `unit -> Lean_types.Nat.t`, and `EIO String Nat` is
  `unit -> (Lean_types.Nat.t, string) result`. Anywhere else it is a
  `Lean_value.t`: as the argument of a type, in an option, an array or a
  pair, in a field, as a parameter, and as the result of a function that
  takes no token or the token of another state. Lean represents
  `ST.Out σ α` as it represents `α`, but the two are not one OxCaml type.
  With
  `structure W (α : Type) where f : ST.Internal.Void IO.RealWorld → α`
  and a second field, the field `f` is an action of `BaseIO` in
  `W (ST.Out IO.RealWorld Nat)`, which is a `Lean_value.t`, and a pure
  function in `W Nat`, which is a `Lean_types.Nat.t w`. A Lean module that
  uses `IO`, `BaseIO`, `EIO` and the monads built on them, and does not
  name `ST.Out` or `EST.Out`, is not affected.

  OxCaml code passes `()` for the token of the state of `IO`, and has the
  token of no other state. The token of another state is a `Lean_value.t`,
  also where the state is a type variable: an `ST Unit Nat` that OxCaml
  code supplies is a
  `(Lean_value.t -> Lean_types.Nat.t) Lean_value.unchecked_pure`, and one
  that Lean code supplies is
  `Lean_value.unchecked -> Lean_types.Nat.t`, which OxCaml code cannot
  call with `()`. Pure Lean code that runs an action for a state such as
  `Unit` relies on nothing else running it. A Lean function that is
  polymorphic in the state takes the token in the same way:
  `ST.Prim.Ref.set`, of type `ST.Ref σ α → α → ST σ Unit`, ends in
  `('s, 'a) st_ref -> 'a -> Lean_value.unchecked -> unit`. OxCaml code
  therefore uses a reference of `IO` through Lean functions that are
  written for `IO`. `IO.mkRef` is one, and the Lean module exports the
  others that its client needs, such as
  `def get (r : IO.Ref Nat) : BaseIO Nat := r.get`. A type with a field
  that takes such a token is abstract. With
  `structure Writer (σ : Type) where write : ST.Ref σ Nat → Nat → ST σ Unit`,
  a `Writer IO.RealWorld` is a `Lean_types.Real_world.t writer`, which
  OxCaml code obtains from Lean code and passes back.

To pass a list of such values, OxCaml code converts each of them:
`List.map Lean_value.unchecked l`. It converts the elements of an array
through `Lean_types.Array.to_list` and `Lean_types.Array.of_list`, the
value of a thunk with `Init__Core.thunk_map`, and the value of a task with
`Init__Task.task_map_list` applied to a list of one task. Both take the
function that converts the value as a `Lean_value.unchecked_pure`. A
program has the unit of a module of Lean's library only if its Lean code
refers to that module: `Init__Task` is there if the Lean code uses
`Task.mapList`, or another declaration of `Init.Task`. Otherwise the Lean
module exports a function of its own that converts the task.

A declared type applied to a type of one of these two kinds is
`Lean_value.t` as a whole: `IO.Ref (Fin 3)`, `Except String (Fin 3)` and
`Named (Nat → Nat)` are `Lean_value.t`. The position of such a type does
not show who supplies the values inside it. OxCaml code both reads and
writes a reference through Lean functions that are polymorphic in its
contents, and could write a `Fin 9` to a reference to a `Fin 3`. OxCaml
code passes such a value back with `Lean_value.unchecked`, and calls a
Lean function to read it. The same holds in the type of a field: a field
of type `Slot (Nat → Nat)` is a `Lean_value.t`, in a type that is private
because the field contains the type of a pure function.

**Small integers.** `UInt8`, `UInt16`, `UInt32`, `Int8`, `Int16` and
`Int32` are abstract types of `Lean_types`, since an OxCaml `int` has more
values than any of them and compiled Lean code relies on their ranges. Each
has two conversions. `of_int` raises `Invalid_argument` for a number
outside the range of the Lean type: `Lean_types.Uint8.of_int 256` and
`Lean_types.Int8.of_int 128` raise. `to_int` returns the number. For a
signed type, both conversions use the signed number:
`Lean_types.Int8.of_int (-1)` is the `Int8` -1, and `to_int` returns -1
for it. An unboxed field shows what Lean stores instead (see "Fields").
`UInt64` is `int64` and `USize` is `nativeint`. Every value of these
OxCaml types is a value of the Lean type: the `int64` -1 is the `UInt64`
18446744073709551615. `Int64` and `ISize` are structures with one field of
these types (see "Structures with one field").

**What OxCaml code must not do.** The types of an interface do not rule
out the following, and compiled Lean code does not check for it.

- **A cyclic value.** Lean values are finite. OxCaml code can build a
  cyclic value of a recursive type or a cyclic list, as in
  `let rec c = Link (c, n)`. A Lean function that traverses such a value
  does not terminate, or ends the program with
  `Stack overflow detected. Aborting.`
- **A function that waits for itself.** A function that OxCaml code passes
  to Lean code must not force the thunk that it computes, or wait for the
  task that runs it, which it could reach through a reference. The program
  then waits indefinitely.
- **An exception that escapes from a function passed to Lean code.** A
  function that OxCaml code passes to Lean code, as an action or as a pure
  function, must not let an exception escape. Lean code has no exceptions:
  its `try`, `catch` and `finally` concern the errors that an action
  returns. An action reports a failure by returning one, as in
  `Error (Init__System__IOError.io_user_error "no such entry")`. If an
  exception escapes, the Lean code that called the function is abandoned
  at the call. Its `finally` and `catch` do not run, and a lock that it
  holds stays held. The OxCaml code that catches the exception finds the
  Lean module in the state that it had at the call: a flag that the Lean
  code would have reset is still set, and a later call that takes the lock
  waits indefinitely. This includes the `Invalid_argument` that the
  conversions of `Lean_types` raise, such as `Lean_types.Uint8.of_int` for
  256. A function checks the number, or catches the exception, before it
  returns to Lean code.
- **A call of Lean code from code that OxCaml runs asynchronously.** A
  signal handler, a finaliser, a function given to `Gc.create_alarm` and
  a memprof callback run in the middle of other code, on the thread of
  that code. They must not call Lean code. If the interrupted code is
  Lean code that is modifying a reference, a Lean function that reads or
  modifies the same reference waits for the end of the `modify`, which
  cannot continue until the handler returns, so the program waits
  indefinitely. The same holds for a function registered with `at_exit`
  when such code calls `exit`.
- **A mutex of OxCaml, or the state of a thread, kept across a call of
  Lean code in a task.** A function or an action that Lean code runs in a
  task can continue in another thread after a call of Lean code that can
  wait (see "The thread of a task" below). It must not hold a `Mutex`
  across such a call, and must not rely on `Domain.DLS`, on thread-local
  state or on `Thread.self`.
- **The unchecked features of OxCaml.** `Obj`, an `external` declaration
  and `Marshal` can produce a value of an abstract type of `Lean_types` or
  `Lean_value` that their conversions would not return. Such a value has
  the effect of a conversion whose obligation does not hold.
- **The other modules of the runtime** (see "Limitations").

The generated interface is always used. A hand-written interface is an
error, whether it is `Foo.mli` beside `Foo.lean` or at the path of the
unit's interface (`Foo__Bar.mli` for `Foo/Bar.lean` under `-lean-root .`).
The compiler does not yet check such an interface against the Lean code. If
the interface were accepted, the compiler would ignore it and replace its
`.cmi`. Remove or rename the file.

The files that `ocamlopt -c Foo.lean` writes for the module itself are
determined by the command line and by whether the file starts with
`module`. Below, `P` is the output prefix (as for an `.ml` file), `D` the
Lean directory, `U` the unit and `A/B` the path of the module `A.B`. Every
successful invocation writes:

- `P.cmi`, `P.cmx` and `P.o`;
- `D/A/B.olean`, written by Lean, together with `D/A/B.olean.server`,
  `D/A/B.olean.private`, `D/A/B.ir` and `D/A/B.ir.sig` for a file that
  starts with `module`;
- `D/U.lcnf`, `D/U.lean-main`, `D/U.lean-deps` and `D/U.lean-loaded`,
  written by the exporter. `D/U.lean-loaded` lists the user modules that
  Lean loaded for the module, and only this command reads it;
- `D/U.mli`, the interface, which the compiler writes from the description
  of the interface that the exporter puts in `D/U.lean-deps`;
- `D/U.lean-user`, which records the digests of `P.cmx` and `P.o`, and how to
  run the module's `main`. It also identifies the compilation of the unit,
  by a digest of the files above except `P.o`, `D/U.lean-main` and
  `D/U.lean-loaded`, and the compilation of each user module that Lean
  loaded for the module: the user modules that it imports, directly or
  through other modules.

The command never writes an `.mli` file anywhere else. The other files that
it writes in `D` (the units of Lean's library modules, `ORDER`, `LIBRARY`,
the archive and the record of versions) depend on the existing contents of
`D`.

**The names of the files of a unit.** The name of a file of a unit is the
name of the unit followed by an extension: `Models__Foo.cmx` for the module
`Models.Foo`. As for an OxCaml unit, the name can also start with a
lower-case letter: `models__Foo.cmx`. A build system that names object
files as dune does uses that name. The driver uses the first name, unless
`-o` names the output with the second. With `-o models__Foo.cmx`, every
file that the command writes at the output prefix has the second name
(`models__Foo.cmi` and `models__Foo.o`, and with `-lean-library` also
`models__Foo.lcnf`, `models__Foo.mli`, `models__Foo.lean-deps` and
`models__Foo.lean-user`). No other name is accepted for the output. The files
in the Lean directory always have the first name. The `.olean` file is
named after the module, not after the unit. Lean looks for the module
`Models.Foo` in the file `Models/Foo.olean` of a directory that it
searches, so the name of that file does not depend on the name of the
output.

A unit is found under either name by a module that imports its module, by
OxCaml code and by the link. A compilation fails if it needs the file
`U.lean-deps` or `U.lcnf` of a unit and a directory has that file under both
names. OxCaml uses the first `.cmi` or `.cmx` file that it finds, as for
any unit.

Lean values are ordinary OxCaml heap values, managed by the OxCaml garbage
collector. A Lean list is an OxCaml list. OxCaml code can build Lean data
with the constructors that an interface declares and pattern-match on it,
and OxCaml closures can be passed where Lean expects functions (see "Values
that OxCaml code supplies").

A program whose entry point is OxCaml code calls
`Lean_program.start ()` once, after the Lean modules have been
initialised and before it calls Lean code. The call therefore belongs in a
unit that is linked after the Lean units. If the call is made earlier, the
initialisers of the Lean modules run as if initialisation had finished:
`IO.initializing` is false in them, and their tasks run on other domains.
A Lean `main` can be called from OxCaml as `Foo.main args ()` (or
`Foo.main ()`). An OxCaml program that keeps its own process settings (its
handler for uncaught exceptions, its signal handling and its minor heap)
calls `Lean_program.start_in_host ()` instead. If Lean code starts a
process before that call, for example in the initialiser of a Lean module,
the runtime sets `SIGPIPE` to be ignored and `SIGCHLD` to its default
action, as a Lean program does when it starts. The host can restore its own
settings after the call.

Once the main domain of the host has begun to exit, a Lean task can no
longer terminate the process. A function that the host registers with
`at_exit` must therefore not wait for a Lean task that may call
`IO.Process.exit` or panic, since the program would then wait
indefinitely. The same applies after the host catches an exception that
escaped from `Lean_program.run`.

**What OxCaml code may do around Lean code.** Lean functions may be called
from several domains at once, and from several threads of one domain
(`Thread`): references, thunks, tasks and locks are synchronised as they
are between Lean's threads. The runtime keeps the state of the running Lean
code for each thread: its task, the standard streams that it has
redirected, and the references and thunks that it holds. Lean functions may
also be called before `Lean_program.start`, without it, and from a function
registered with `at_exit`. Until `Lean_program.start`, Lean code runs as it
does while the modules are initialised: `IO.initializing` is true, and a
task runs in the domain that creates it, where it is created. Four things
are obligations of the OxCaml code.

- **Exceptions.** A function or an action that OxCaml code passes to Lean
  code must not let an exception escape (see "What OxCaml code must not
  do"). This item says what the runtime does if one escapes. The exception
  passes through the Lean code to the OxCaml code that called it. If the
  Lean code was running in a
  task, the task ends with the exception, which is reported on standard
  error and raised again by every wait for the task. Lean code does not
  see the exception, so no `finally` of Lean code runs. A thunk that was
  being forced runs again when it is next forced. Nothing restores what
  the Lean code had set up itself. A lock of `Std.Sync` that it had locked
  stays locked, as inside `Std.Mutex.atomically`, and a standard stream
  that it had redirected stays redirected in that thread, as inside
  `IO.FS.withIsolatedStreams`. A function that Lean code calls in such a
  place must therefore not raise.

  A reference that was being modified (`IO.Ref.modify`, `modifyGet`)
  stays taken, as a lock stays locked. Lean code compiles a `modify` to a
  `take` and a `put`, and the `put` is never reached. Nothing else
  releases the reference: the runtime does not record which code took it,
  since Lean code may leave the `put` to another task. Every later use of
  the reference therefore waits: in the thread that caught the exception,
  in another thread or domain, and in a task. A program in which a task
  waits for the reference does not end, since the end of the program
  waits for its tasks. The obligation is the only protection: a function
  passed to Lean code does not let an exception escape.

  A program must not continue after an asynchronous exception
  (`Stack_overflow`, or `Sys.Break` raised by a signal handler) has passed
  through Lean code.
- **Effects.** An action that OxCaml code passes to Lean code may perform
  an effect whose handler is outside the Lean code, provided that the
  handler resumes the continuation once, with `continue` or `discontinue`,
  in the same thread, and that the thread runs no other Lean code before
  it does. The runtime keeps the state of the running Lean code for the
  thread, and cannot see the fibers of the OxCaml code. A handler that
  starts or resumes a second computation with Lean code in the same
  thread, as a scheduler written with effects does, gives it the state of
  the first: output that `IO.FS.withIsolatedStreams` captures goes to the
  wrong computation, and the standard streams of the thread can stay
  redirected after both have ended. Until the handler resumes the
  continuation, the Lean code is suspended and keeps what it holds: a
  lock that it had locked stays locked, a thunk that it was forcing
  cannot be forced, and every use of a reference that it was modifying
  waits. A continuation that is never resumed leaves them in that state.
  A function passed with `Lean_value.unchecked_pure` is pure,
  so an effect that it performs, and what the handler does before it
  resumes, must not be observable by the program. The function that
  `modify` applies to the value of a reference is such a function. Neither
  it nor a handler that it reaches may use that reference. Such a use
  waits for the end of the `modify`, which cannot end while its own
  function or the handler waits. A function or an action that Lean code
  runs in a task (`Task.spawn`, `Task.map`, `IO.asTask`) must not perform
  an effect that it does not handle itself: the handlers of the caller are
  not on the stack of a task, which then ends with `Effect.Unhandled`.
- **The thread of a task.** A function or an action that Lean code runs
  in a task can continue in another domain, and so in another thread,
  after any call of Lean code that can wait: a wait for a task or a
  promise, a lock of `Std.Sync`, and a use of a reference or of a thunk
  that other code holds at that moment (`IO.Ref.modify` of a reference
  that another task is modifying). A task is a fiber, and the worker that
  continues it need not be the one that started it. Such a function must
  therefore not hold a `Mutex` of OxCaml across a call of Lean code (the
  `Mutex.unlock` fails with `Sys_error` in the other thread, and the mutex
  stays locked), and must not rely on `Domain.DLS`, on thread-local state
  or on `Thread.self` being the same before and after the call. A task
  stays in one thread where tasks do not run in fibers, which is the case
  when the main stack is larger than the stacks of fibers when the
  program runs (see "Stack size" in `LEAN-SEMANTIC-DIFFERENCES.md`).
  Linking with `-no-lean-task-fibers` does not by itself make it so.
- **Asynchronous code.** Lean code must not be called from a signal
  handler, a finaliser, a function given to `Gc.create_alarm` or a
  memprof callback (see "What OxCaml code must not do"). A function
  registered with `at_exit` may call Lean code, unless such code calls
  `exit`.

When a program consists of several Lean modules, list them on the command
line with imported modules first, as for OxCaml files.

## Options

| Option | Meaning |
|---|---|
| `-lean <command>` | the Lean executable (default `lean`) |
| `-leanopt <opt>` | pass an option to Lean |
| `-lean-dir <dir>` | where compiled library modules are kept (`_lean`) |
| `-lean-root <dir>` | the directory relative to which modules are named |
| `-lean-stub-missing-externs` | compile what the runtime or the translator lacks as code that fails when run |
| `-lean-task-fibers` | set the fiber stack size (link time only; the default when a Lean unit is linked) |
| `-no-lean-task-fibers` | do not set the fiber stack size (link time only) |
| `-lean-library <dir>` | use a prebuilt library instead of `-lean-dir` |
| `-lean-make-library <dir>` | build such a library, and do nothing else |
| `-lean-modules <m1>,<m2>,...` | the modules of the library |
| `-lean-export-library <dir>` | export the units of such a library, to be compiled one by one, and do nothing else |
| `-lean-library-unit` | compile the `.lcnf` file of a unit of an export |
| `-lean-from-export <dir>` | with `-lean-make-library`: build the library from an export and its compiled units |
| `-lean-deps` | print the imports of each `.lean` file, and do nothing else |
| `-lean-module` | with `-lean-library`: the file starts with `module` |
| `-lean-version` | print the name of the Lean toolchain that the compiler needs, and do nothing else |
| `-lean-allow-unsafe-casts` | accept a cast between two types that OxCaml does not represent in the same way, or cannot compare |

`OCAMLPARAM` accepts four of these options, without the initial dash:
`lean=<command>`, `lean-root=<dir>`, `lean-allow-unsafe-casts=1` and
`lean-stub-missing-externs=1`. A setting before the `_` can be overridden
on the command line. A setting after it overrides the command line, but is
read only when a file is compiled or a program is linked: `-lean-deps`,
`-lean-make-library` and `-lean-export-library` do not see it.

Given `-lean-root . Render/Vec3.lean`, the file is the module
`Render.Vec3`. The default root is the directory of the file.

A module that calls a primitive of Lean's runtime that the OxCaml runtime
lacks is rejected. A primitive of Lean's runtime is any function that a
module of Lean's own libraries declares with `@[extern]`. These are the
modules of the Lean toolchain, such as those of `Init`, `Std`, `Lean` and
`Lake`. A function that another module declares with `@[extern]` is a
primitive if its name starts with `lean_`, or is that of a function of the
C mathematical library. The error names the primitive and the declaration
that calls it. A call to any other `@[extern]` function is compiled as a
call to a C function of the same name. As with Lean's own compiler, the
program then links only if it is linked with a definition of that function.
A module that contains a construct that the translator does not support is
also rejected.

With `-lean-stub-missing-externs`, such a module compiles, and the program
fails only if it reaches that code. The option does not change a call to a
C function of the program, which is still compiled as a call. The compiler
reports what it compiled in this way by warning 223 (`lean-unsupported`):
each primitive that the runtime lacks and each unsupported construct, once
for each declaration that uses it, and each declaration that the module
uses for which Lean provided no code. The warning is enabled by default.
`-w -223` disables it, and `-warn-error +223` makes it an error.

The modules of Lean's libraries are treated differently. In these modules,
a call to a primitive that the runtime lacks always compiles, and nothing
is reported, so that a program can import the module. The program fails
only if it reaches the call. The message then names the primitive and the
declaration that calls it. With `OCAMLRUNPARAM=b`, the backtrace that
follows the message lists the declarations of the program that led to the
call. A module computes its constants when it is initialised. A constant
whose computation reaches such a call therefore stops the program before
`main`, whether or not the program uses the constant. The message then ends
with "the call was reached before Lean_program.start, which in a Lean
program is while its modules are initialised". An OxCaml program that has
not called `Lean_program.start` gets the same ending whenever it reaches
such a call. With the Lean version of this compiler, no module of Lean's
libraries or of Lake has such a constant (see "Importing all of `Lean`"
under "Limitations").

A module that casts a value between two types that OxCaml does not
represent in the same way is rejected (see "Limitations").
`-lean-allow-unsafe-casts` accepts such a module, and a module with a
cast between two types that cannot be compared. The behaviour of the
program is then undefined where it reads the value at the new type.

The option is a property of the command that compiles a module: it
applies to the Lean files of the command, and to the modules of a library
that the command makes. Nothing in the compiled files records it. A
module that is compiled without the option, and OxCaml code, can
therefore use a module whose casts were not checked, without a
diagnostic.

When one of the files given to the link is a unit compiled from Lean, or an
archive that contains one, the link makes fiber stacks as large as the main
stack by default. Each task
of the pool then runs in a fiber, so a task that waits for another does
not occupy a domain, unless no fiber can be allocated. A dedicated task
runs in its own domain. If too many dedicated tasks run at the same time,
a new one waits for one of them to finish. The driver does not look for
Lean code inside a pack (see "Limitations"). Give `-lean-task-fibers` to
the link of a program whose Lean code is only in packs.
`-no-lean-task-fibers` leaves the size of fiber stacks as set by other
means (`OCAMLRUNPARAM`). Tasks then run in fibers only if that size is as
large as the main stack, and otherwise on the stacks of domains. See
`LEAN-SEMANTIC-DIFFERENCES.md`. Both options are rejected, before anything
is compiled, by a command that does not link a program.

When the driver generates the entry point of the program, the link also
gives every domain, from its start, the minor heap that
`Lean_program.start` sets (by adding `s=8M` to `-ocamlrunparam`,
unless `s` is already set there).

When one Lean file imports another, compile the imported file first, or
list it first on the command line.

Some backend options have other defaults for Lean files. Floating-point
operations are not fused (`-no-float-op-fusion`), so that the results match
Lean's. Lean code that is inlined into an OxCaml unit is compiled with the
options of that unit instead: see "Fused multiply-add on arm64" in
`LEAN-SEMANTIC-DIFFERENCES.md`. The backend passes enabled by
`-cfg-block-layout`, `-cfg-merge-blocks`, `-cfg-copy-propagation`,
`-cfg-value-propagation-float`, `-cfg-value-propagation-flow` and
`-align-loops` are on. The heap of the compiler is not compacted before
each unit is assembled (`-heap-reduction-threshold -1`), since one command
compiles many units of Lean's libraries. An option given on the command
line, or its `-no-` form, replaces the default for that option. A setting
in `OCAMLPARAM` does not. `-O3` is recommended.

The options that change how OxCaml source is read apply only to the OxCaml
files of a command. The interface generated for a Lean module, and the
entry point generated for its `main`, are compiled without `-open`,
`-open-cmi`, `-open-global`, `-bind`, `-nopervasives`, `-pp`, `-ppx`,
`-keywords` and `-unboxed-types`, and with warnings disabled.

The options that select the language extensions (`-extension`,
`-no-extension`, `-extension-universe`) apply to every file of a command,
generated or not. A generated interface can need two extensions, which are
enabled by default:

- `layouts`, for a type that has a field that Lean stores unboxed. The
  field has the type `int#`, `float#`, `float32_u`, `int64_u` or
  `nativeint_u`. `Init.Prelude` has such a type, so a Lean file that
  imports it needs this extension.
- `small_numbers`, for the types `float32` and `float32_u`, which a
  declaration that takes, returns or stores a `Float32` has. The types
  `int64_u` and `nativeint_u` do not need it.

Whether an interface has one of these depends on the module and on the
modules of Lean's libraries that it needs. The rule therefore does not
depend on the module: a command that compiles a Lean file is rejected,
before Lean runs, with any of these options:

- `-no-extension layouts` or `-no-extension small_numbers`;
- `-extension-universe no_extensions` or
  `-extension-universe upstream_compatible`;
- `-disable-all-extensions`, also as `disable-all-extensions=1` in
  `OCAMLPARAM`.

The error names the extension. The compiler cannot enable an extension for
the generated files alone: the types of an extension are available to
every file of a command or to none. Compile the Lean file with a command
that leaves both extensions enabled. No other `-no-extension` option, and
no other universe, affects a generated file. In `OCAMLPARAM`, the settings
`no-extension` and `extension-universe` have no effect: the compiler
discards them with warning 46.

The compiler also accepts `-experimental-lean-driver`,
`-experimental-lean-from-lcnf`, `-experimental-lean-lcnf` and
`-experimental-lean-runtime`, and their `-no-` forms, because the
directories of the Lean backend are registered for review tracking (see
`scrutiny/README.md`). These options have no effect: Lean files are
compiled in the same way with or without them.

## Compiling under a build system

The Lean directory is a cache: the files that a command writes there
depend on those left by earlier commands. A build system such as Dune, in
which each rule declares the files that it reads and writes, cannot use
it. With `-lean-library`, the modules of Lean's libraries are taken from a
library that is made once, and every other command reads and writes only
files that its command line determines. This section states what each
command reads, what it writes and when it fails, in these terms:

- A **user module** is a Lean module of the project, as opposed to a
  module of Lean's own libraries (`Init`, `Std`, `Lean`). The module
  `Models.Report` is the file `Models/Report.lean` below the directory
  given with `-lean-root` (by default, the directory of the file).
- `U` is the **unit** of a module, `Models__Report`, and `u` is the unit
  with a lower-case first letter, `models__Report`. A file of the unit is
  named `U.EXT` or `u.EXT` (see "The names of the files of a unit").
- `P` is the output prefix of a compilation, `O` is the directory of `P`,
  and `A/B` is the path of the module `A.B`. With
  `-o obj/models__Report.cmx`, `P` is `obj/models__Report`.
- `L` is the library, which is a directory.

A build system can ask the compiler which Lean to provide:
`ocamlopt -lean-version` prints the name of the toolchain, in the form that
Lean's tools take, and needs neither Lean nor a library.

The examples compile two user modules, `src/Models/Shape.lean` and
`src/Models/Report.lean`, into the directory `obj`. `Models.Report`
imports `Models.Shape` and defines `main`.

**Making the library.**

```
ocamlopt -O3 -lean-make-library lean_lib -lean-modules Init
```

`-lean-modules` names the modules of Lean's libraries that user modules
can import. The modules that these import at run time (not with
`meta import`) are included. `Init` is sufficient for a file that imports
nothing explicitly.

- **Reads** Lean's toolchain and the compiler's installation.
- **Writes** the directory `L` and nothing else: for each unit, `U.lcnf`,
  `U.mli`, `U.lean-main`, `U.lean-deps`, `U.cmi`, `U.cmx` and `U.o`; then
  `lean_lib.cmxa`, `lean_lib.a`, `LcnfInterface.olean`,
  `LcnfExport/*.olean`, `VERSION`, `ORDER`, `UNITS`, `LIBRARY`,
  `MADE-BY-OCAMLOPT` and, last, `COMPLETE`.
- **Fails**, before it writes anything, if `L` exists and is not an empty
  directory. It also fails then if the command is given a file,
  `-I-manifest`, `-H-manifest`, or an option or a mode that is rejected
  for a Lean file (see "Limitations"). If the command fails later, remove
  `L` before running it again.

The units are compiled one after another, with the options of the command
except `-for-pack`. `Init` (687 units) takes about 20 minutes at `-O3` on
a Linux x86-64 machine. "Making the library in steps" describes commands
that compile the units in parallel.

A library is never changed afterwards. A compilation reads its files from
the directory itself, not through manifests, so a rule that names `L`
depends on the directory as a whole. A library is rejected by a compiler,
a runtime or a version of Lean other than those that made it, so the rule
for `L` depends on the compiler's installation and on Lean's toolchain.

**Making the library in steps.** Three kinds of command make the same
library with one process for each unit. A build system can then compile
the units in parallel, and compile again only those that change. `E` is
the export, which is a directory.

*Exporting the units.*

```
ocamlopt -lean-export-library lean_export -lean-modules Init
```

The command runs Lean and compiles no unit.

- **Reads** Lean's toolchain and the compiler's installation.
- **Writes** the directory `E` and nothing else: for each unit, `U.lcnf`,
  `U.mli`, `U.lean-main` and `U.lean-deps`; then `LcnfInterface.olean`,
  `LcnfExport/*.olean`, `VERSION`, `ORDER`, `MADE-BY-OCAMLOPT` and, last,
  `UNITS`.
- **Fails** as the command of "Making the library" does.

The units of a library are not known before this command runs.
`E/UNITS` lists them, with one line for each unit: the unit, a colon,
and the units on which it depends directly, each preceded by a space.

```
Init__Prelude:
Init__Coe: Init__Prelude
Init__Core: Init__Prelude
Init__Control__Basic: Init__Prelude Init__Core
```

A unit is listed after the units on which it depends. The order of the
lines is the order of the units in the archive of the library. The name
of a unit consists of ASCII letters, digits, underscores and apostrophes.
A generator of rules needs no other file of `E`. An export is never
changed afterwards, and a rule that names `E` depends on the directory as
a whole. The two commands that read an export reject it if it lacks a
file that this command writes, or if `UNITS` is not the list that `ORDER`
and the `.lean-deps` files give.

*Compiling a unit.*

```
ocamlopt -O3 -c -lean-library-unit -I obj \
  -o obj/init__Core.cmx lean_export/Init__Core.lcnf
```

The file is `E/U.lcnf`, for a unit `U` of `E/UNITS`. The base name of
the output must be `u` or `U`, and `O` must exist. Give `-o`: without it,
`P` is `E/U`, and the command writes to the export.

- **Writes** `P.cmi`, `P.cmx`, `P.o` and `P.lean-unit`, and `P.cmti` with
  `-bin-annot` and `P.s` with `-S`. `P.lean-unit` is the record of the
  unit: it identifies the three compiled files and the files of `E` from
  which they were compiled.
- **Reads** `E`, the compiler's installation and, for each unit `D` on
  which `U` depends, directly or through other units, `D.cmi` and `D.cmx`.
  The command does not run Lean. These files are looked for, under either
  name, in OxCaml's load path: the current directory unless `-nocwd` is
  given, the directories of `-I`, then `O` unless the command is given a
  manifest, the standard library and the directories of `-H`. A directory
  of `-I` therefore comes before `O`. A manifest lists the files as
  `D.cmi` or `d.cmi`, and `D.cmx` or `d.cmx`. "With manifests", below,
  gives the order of the entries of manifests and of the directories.
  Give `-nocwd` with manifests.
- **Fails**, before it writes anything, if `D.cmi` or `D.cmx` is not
  found for one of these units. The error names the unit, which must be
  compiled first. The command also fails then if `-c` is not given, if `E`
  is not a complete export, if `E` was made by another compiler, runtime
  or exporter, or if the command is given an option or a mode that is
  rejected for a Lean file. It fails then if `O` is a library, which has
  the files of an export and is never changed.

The unit is compiled with the options of the command, except `-for-pack`.
The units of one library can be compiled with different options, as the
units of an OxCaml archive can. The compiled files depend only on the
command line and on the files that the command reads. `P.cmi` records the
path of `E/U.mli` as the command line gives it, as any compiled interface
records the path of its source. With `-g`, `P.o` and `P.s` also record
the absolute path of the current directory, and so does `P.cmti` with
`-bin-annot`, as for any OxCaml compilation. They do not if the
environment variable `BUILD_PATH_PREFIX_MAP` maps that path. Commands for
different units can run at the same time.

*Making the library from the compiled units.*

```
ocamlopt -lean-make-library lean_lib -lean-from-export lean_export -I obj
```

- **Reads** `E`, Lean's toolchain, the compiler's installation and, for
  each unit of `E/UNITS`, `U.cmi`, `U.cmx`, `U.o` and `U.lean-unit`. These
  four files are looked for, under either name, in OxCaml's load path,
  which consists of directories or of the entries of manifests. With
  `-lean-from-export`, the command accepts `-I-manifest` and
  `-H-manifest`.
- **Writes** the directory `L` and nothing else. `L` has the files that
  the command of "Making the library" writes: copies of the files of `E`
  and of the three compiled files of each unit, named `U.cmi`, `U.cmx` and
  `U.o`, then the archive and the other files.
- **Fails**, before it writes anything, if `L` exists and is not an empty
  directory, or if `E` is not a complete export. It also fails then if
  `E` was made by a compiler, a runtime, an exporter or a version of Lean
  other than those of the command. It fails then if a file of a unit is
  not found, if the record of a unit shows that the unit was compiled
  from other files than those of `E`, or if the compiled files found are
  not those that the record identifies. It fails then if a unit was
  compiled against other files of a unit than those found, as happens
  when a unit is compiled again with other options after the units that
  depend on it. Each of these errors names the unit. An option or a mode
  that is rejected for a Lean file is rejected too. If the command fails
  later, remove `L` before running it again.

The library is used as a library made by one command is. The `.cmi`,
`.cmx` and `.o` files of the two libraries differ, because the files that
the compiler produces for a unit depend on what the same process compiled
before (see `LEAN-KNOWN-ISSUES.md`), and because a `.cmi` file records
the path of its source. For `Init` at `-O3`, the three steps take about
3 minutes with 8 processes on the same machine. The export takes half of
that time, and needs 1.4 GB of memory. The largest unit needs 0.6 GB.

**Asking what a file imports.**

```
ocamlopt -lean-deps -lean-root src \
  src/Models/Shape.lean src/Models/Report.lean
```

This command writes no file. It prints one line for each file, in the
format of `ocamldep -modules`:

```
src/Models/Shape.lean: Init
src/Models/Report.lean: Init Models.Shape
```

It reads the files given and parses only their headers, with Lean's own
parser, so the imported modules need not have been compiled. A line lists
the modules that the file imports directly, each once, with `Init` first
unless the file starts with `prelude`. For a file that starts with
`module` (Lean's module system), the modules are preceded by
`-lean-module`, the option that its compilation needs:
`Foo.lean: -lean-module Init`. A space in the name of a file is preceded
by a backslash, and a component of the name of a module that is not an
identifier is printed between `«` and `»`. An imported module is a user
module if its file is below the Lean root. Otherwise it must be in the
library.

**Compiling a module.**

```
ocamlopt -O3 -c -lean-library lean_lib -lean-root src \
  -o obj/models__Report.cmx src/Models/Report.lean
```

`Models.Shape`, which this module imports, is compiled first, by the same
command with its own names. The base name of the output must be `u` or
`U`, and `O` must exist. Without `-o`, `P` is `U` in the Lean root
directory. Give `-lean-module` if, and only if, the file starts with
`module`.

**Writes**, on every successful run, exactly these files for the module
`A.B`:

| File | Written |
|---|---|
| `O/A/B.olean` | always |
| `O/A/B.olean.server`, `O/A/B.olean.private`, `O/A/B.ir`, `O/A/B.ir.sig` | with `-lean-module` |
| `P.lcnf`, `P.mli`, `P.lean-deps`, `P.lean-user`, `P.cmi`, `P.cmx`, `P.o` | always |
| `P.cmti` | with `-bin-annot` |
| `P.s` | with `-S` |

Lean writes the files of the first two rows, and looks for a module at
that path, so their names do not depend on the name given with `-o`.
`P.mli` is the generated interface. `P.lean-deps` lists the modules on
which the unit depends, then describes the interface of the unit. It ends
with the compilation of each user module against which the unit was
compiled, and with the digests of `O/A/B.olean`, of the files beside it,
and of `P.lcnf`, `P.mli`, `P.cmi` and `P.cmx`. An output that exists is
replaced.
`P.cmi` records the path of `P.mli` as `-o` gives it, as any compiled
interface records the path of its source, and `P.cmx` records the digest
of `P.cmi`. The same source compiled at another output path is therefore
another compilation: a unit compiled against one is not linked with the
other. The same relative path in another working directory gives the same
compilation digest: `P.lean-deps` and the files that it names are the
same. The other files need not be: with `-g`, `P.o` contains the absolute
path of the current directory, and so does `P.cmti` with `-bin-annot`
(see "Compiling a unit" under "Making the library in steps", where
`BUILD_PATH_PREFIX_MAP` is named). A build that keeps or moves compiled
files, as a cache does, must use the same relative output paths.
Any other file is written to a temporary directory, which is removed
when the command exits. A command that a signal ends does not remove it,
nor the directory of links that is created for manifests. A build system
can give each command a temporary directory of its own, with `TMPDIR`,
and remove that.

**Reads** the source file, `L`, Lean's toolchain, the compiler's
installation and, for each user module `A.B` of unit `U` that the file
imports directly or indirectly, these files:

| File | Read by | Name of its entry in a manifest |
|---|---|---|
| `A/B.olean` | Lean | `A.B.olean` |
| `A/B.olean.server`, `A/B.olean.private`, `A/B.ir`, `A/B.ir.sig`, if `A.B` was compiled with `-lean-module` | Lean | `A.B.olean.server`, `A.B.olean.private`, `A.B.ir`, `A.B.ir.sig` |
| `U.lean-deps`, `U.lcnf` | the driver and the exporter | `U.lean-deps` or `u.lean-deps`, `U.lcnf` or `u.lcnf` |
| `U.cmi`, `U.cmx` | OxCaml | `U.cmi` or `u.cmi`, `U.cmx` or `u.cmx` |

The rule for a module must depend on all of them (see "What is not
checked"). A compilation does not read `U.mli`, `U.lean-user` or `U.o` of
an imported module. With directories, it also reads the `.lean-deps` file
of every module in `O` and in the directories of the load path, whatever
the file imports: it takes their digests before Lean runs, to notice a
module that changes while the command runs. It does not read those of
`L`. The content of such a file has no effect unless the file needs its
module.

*With directories.* When the command is given no manifest, Lean, the
exporter and the driver look for the files that they read, under either
name, in `O`, then in the directories of OxCaml's load path, then in `L`.
The load path consists of the current directory unless `-nocwd` is given,
then the directories of `-I`, the standard library and the directories of
`-H`. OxCaml looks for `U.cmi` and `U.cmx` in its load path, in which `L`
and `O` come after the directories of `-I`.

- Lean looks for the modules of a root (`Models.*`) in the first of these
  directories that contains a directory or an `.olean` file of that name.
  All the modules below one root must therefore be compiled into the same
  directory.
- A module that the file imports directly, or whose code it uses, must be
  compiled in exactly one of these directories, since Lean and OxCaml
  could otherwise each read a different one. For a module that is only
  imported through others, the files that are read are compared with the
  record of its compilation (see "The files of one compilation").
- The name of a searched directory must not contain a colon.
- The driver sets `LEAN_PATH` to these directories. A Lean package that
  is installed elsewhere can therefore be neither imported nor put in a
  library.

*With manifests.* `-I-manifest` and `-H-manifest` name manifests, and
`-H-file NAME:PATH` lists one file.

```
MANIFEST_FILES_ROOT=. ocamlopt -O3 -c -nocwd -lean-library lean_lib \
  -lean-root src -I-manifest report.manifest \
  -o obj/models__Report.cmx src/Models/Report.lean
```

Here `report.manifest` lists the files of `Models.Shape`:

```
f Models.Shape.olean obj/Models/Shape.olean
f models__Shape.lean-deps obj/models__Shape.lean-deps
f models__Shape.lcnf obj/models__Shape.lcnf
f models__Shape.cmi obj/models__Shape.cmi
f models__Shape.cmx obj/models__Shape.cmx
```

- A line `f NAME PATH` lists the file `PATH` under the name `NAME` of the
  third column of the table. Only `NAME` matters: the file can have any
  name and be in any directory. A line `m LABEL PATH` includes another
  manifest. Each `PATH`, and the path of a manifest given to the command,
  is relative to the directory named by the environment variable
  `MANIFEST_FILES_ROOT`, which must be set. OxCaml reads the first entry
  for a path and ignores a later entry for the same path, under any name:
  each listed file needs a path of its own.
- Lean finds the user modules through these entries only: `O` and the
  directories of `-I` and `-H` are not searched for them. Lean reports a
  module that is imported and not listed. In OxCaml's load path, a
  directory of `-I` comes before an entry of `-H-manifest` or `-H-file`,
  and a directory of `-H` before an entry of `-H-manifest`. The driver and
  OxCaml then read the file of the directory, which must be a copy of the
  listed file (see "The files of one compilation").
- The entries of `-I-manifest` are intended for the modules that the file
  imports itself, and the others for the modules that these need. The
  driver does not check this: any file of the table can be listed by
  either kind.
- The command fails, before it writes anything, if a manifest lists
  `A.B.olean` and no manifest lists `U.lean-deps`, `U.lcnf` or `U.cmi`. It
  also fails if no manifest lists `U.cmx` and OxCaml finds `U.cmx` in a
  directory that it searches. Give `-nocwd`, since the current directory
  is otherwise one of these.
- Lean, the exporter and the driver read the file that OxCaml's load
  path gives for a name. For Lean, the driver creates a temporary
  directory of symbolic links to these files, and removes it when the
  command exits. The two rules above about the directory of a module do
  not apply.
- Without `-lean-library`, Lean reads the user modules from the Lean
  directory, and only OxCaml uses the manifests.

*The files of one compilation.* For each user module that the file needs,
the files that the command reads must be those that one compilation of
the module wrote. The driver reads the `U.lean-deps` file of the module,
which has the digests of the other files, and compares them with
`A/B.olean` and the files beside it where Lean finds the module, with the
`U.lcnf` file that it reads, and with the `U.cmi` and `U.cmx` files that
OxCaml finds. The command fails if one of them differs, with an error
that names the unit, that file and the `U.lean-deps` file. It also fails
if `U.lean-deps` has no digests: the compilation of the module did not
finish, or was made by another version of the compiler. The modules
checked are the user modules that Lean loaded for the file, which are
those that it imports directly or indirectly, and those that their
`.lean-deps` files name. The units of `L` are not checked.

Lean inlines code of a module into the modules that import it, and that
code can contain code of a third module. Each of these modules must
therefore also have been compiled against the compilation of every other
one that the command reads. `U.lean-deps` names the compilations against
which `U` was compiled, each by the digest of its `.lean-deps` file. The
command fails if one of them is not the file that the command reads, with
an error that names the module to compile again. A compilation and a link
thus keep one rule. For every command, each user module that Lean loads,
directly or through others, is one compilation. Every `.cmx` file that a
link is given was compiled against the same compilation of each user
module.

A compilation also **fails** in these cases:

- An output would be in `L`, or the path given with `-o` has a `..`
  component.
- `-lean-module` is missing for a file that starts with `module`, or is
  given for a file that does not.
- `-lean-module` is not given and one of the four files that it declares
  exists. The command then writes nothing and leaves the file in place.
- A hand-written interface exists at `P.mli` or beside the source.
- The source is a symbolic link to a file that is not below the Lean
  root: Lean resolves the link.
- The file needs a module that is not found. The error names the module.
- The file `U.lean-deps` or `U.lcnf` of a module that the file imports,
  directly or indirectly, is not found. The error names the unit and the
  file.
- A searched directory contains, or the manifests list, both
  `U.lean-deps` and `u.lean-deps`, or both `U.lcnf` and `u.lcnf`, of a
  unit that the compilation needs. OxCaml uses the first `.cmi` or `.cmx`
  file that it finds, as for any unit.

Commands for different modules can run at the same time, under two
conditions that the build system must guarantee, since the driver cannot.
Each module is compiled by one command at a time, to one output prefix.
The files of a module do not change while a command runs that needs the
module, directly or indirectly. The driver rejects what it observes of a
breach, with an error that names a file that "changed while the command
ran". It compares the `.lean-deps` file of each module that the file
needs, before Lean runs and afterwards, and the other files of these
modules that it checked, when it checked them and before it writes its
own records. Of its own outputs, it takes the digests of `O/A/B.olean`
and of the files beside it when Lean returns, and those of `P.lcnf` and
`P.mli` from its own copies, and fails if one of these files was replaced
before it writes its records. The digests of `P.cmi` and `P.cmx` in
`P.lean-deps`, and those of `P.cmx` and `P.o` in `P.lean-user`, are taken
when these records are written. A change that is undone, or that falls
between two of these comparisons, is not seen.

Before Lean runs, the command reads every `.lean-deps` file of the
directories that it searches for user modules, since it does not know yet
which modules the file needs. A file of a module that the file does not
need has no effect on the command, also when it cannot be read, and a
rule need not depend on it. A build whose commands must read only the
files that their rules declare lists the files in manifests, or gives each
command directories that contain only its inputs.

When one command
compiles several Lean files, the output directory of one is not searched
for the next. The directories that the driver adds to the search path
for a Lean file (`O`, `L` and that of the runtime) are searched for the
OxCaml files that follow.

An OxCaml file that uses a Lean unit is compiled as usual. It needs the
`.cmi` and `.cmx` files of the unit, `-I +lean_runtime` if it uses
`Lean_program` or `Lean_types`, and `-I L` if it names a unit of Lean's
libraries.

**Making an archive.**

```
ocamlopt -a obj/models__Shape.cmx -o obj/models.cmxa
```

Units compiled from Lean are archived as any others are. The command
reads `P.cmx` and `P.o` of each unit, and writes `obj/models.cmxa` and
`obj/models.a`. It needs neither `-lean-library` nor `P.lean-user`. List
a unit after the units of the modules that its module imports.

**Linking.**

```
ocamlopt -lean-library lean_lib obj/models__Shape.cmx \
  obj/models__Report.cmx -o prog
ocamlopt -lean-library lean_lib obj/models.cmxa \
  obj/models__Report.cmx -o prog
```

The link examines each `.cmx` and `.cmxa` file that it is given. A unit
is compiled from Lean if its `.cmx` file has the sign that the compilation
of a Lean module writes, and is not a pack. The sign is an imported
interface named `compiled_from_lean`, without a digest, which
`ocamlobjinfo` lists. No OxCaml unit has it: the name of a unit, and of a
module in a source file, starts with an upper-case letter. The linker
ignores an imported interface without a digest. If one of the files is
such a unit,
or an archive that contains one, the link adds `unix.cmxa`,
`lean_runtime.cmxa` and `L/lean_lib.cmxa`, and sets the size of fiber
stacks (see `-no-lean-task-fibers` in "Options").

- A library that the command gives is not added again. A library is
  given by a file named `unix.cmxa`, `lean_runtime.cmxa` or
  `lean_lib.cmxa`, in any directory or through a manifest. It is also
  given by an archive of any name that contains the unit `Unix`, the unit
  `Lean_runtime` or a unit of Lean's libraries, respectively. The runtime
  is also given by the `.cmx` file of its unit `Lean_runtime`. A unit of
  Lean's libraries is a unit compiled from Lean that is named `Init`,
  `Std` or `Lean`, or whose name starts with `Init__`, `Std__` or
  `Lean__`. An OxCaml unit with such a name is not one.
- A link in which no unit has the sign is a link of OxCaml units. It
  reads neither a record nor a Lean runtime, whatever its modules are
  named: a project can have its own modules `Lean_from_lcnf` and
  `Lean_runtime`.
- The record `P.lean-user` of a `.cmx` file compiled from Lean is
  required, whatever else the link is given and whatever runtime it
  finds. A unit of an archive has no record.
- Each unit compiled from Lean must have been compiled with the runtime of
  the link. This is the runtime that the command gives or, if it gives
  none, the archive `lean_runtime.cmxa` that the load path has. The link
  fails if a unit was compiled with another runtime, or if there is no
  runtime.
- Each library uses those before it in the order `unix`, `lean_runtime`,
  `lean_lib`. A library that the driver adds is placed after the last
  given library that precedes it in that order, and before all the files
  if there is none. The files of the command must be in an order that
  links, as for any link.
- `-lean-library` is needed if a `.cmx` file compiled from Lean is given,
  or if the driver has to add `lean_lib.cmxa`. The link then reads `L`
  and runs Lean to check it. A link whose Lean code is all in archives,
  and which is given `lean_lib.cmxa`, needs neither `-lean-library` nor
  Lean. If it is given neither `lean_lib.cmxa` nor `-lean-library`, the
  driver adds `_lean/lean_lib.cmxa` if the directory `_lean` exists.
- If the last file is a `.cmx` file compiled from Lean whose module
  defines `main`, the driver generates the entry point of the program,
  which is OxCaml code that names that unit. The `.cmi` file of the unit
  must be beside its `.cmx` file, or be listed by an entry of
  `-I-manifest`. A `main` in an archive is not run: give the unit whose
  `main` is to be run last, as a `.cmx` file. If the last file is OxCaml
  code, that code is the program.

**Reads** the files given, the object file of each (`P.o`, or `X.a` for
`X.cmxa`) and, for each `.cmx` file compiled from Lean, its record
`P.lean-user`. The object file and the record are beside the `.cmx` file,
with the same base name. However, if a manifest maps the name of the
`.cmx` file to a path that does not end in `.cmx`, they are looked up
in the load path, under that name with `.o` and `.lean-user` in place of
`.cmx`. A manifest can list them, and a directory of the load path can
have them: list both files where the link must read only the files that
its rule declares. The linker has the same rule for
`.o`, and for the `.a` file of a `.cmxa` file. The unit of a `.cmx` file
is read from the file, not taken from its name. With `-nocwd`, a file
given by a relative path that does not start with `./` is looked up in
the load path only, as for any link.

The link **writes** `prog` only. It **fails** if the record of a `.cmx`
file compiled from Lean is missing, or does not contain the digests of
the `.cmx` file and of the object file given. It also fails if one `.cmx`
file given was compiled against another version of the unit of another,
or if `prog` would be in `L`. With `-lean-library`, the record of a unit
names the compilation of each user module that Lean loaded for the unit,
by the digest of its `U.lean-deps` file. Without it, the record names
the same modules, each by a digest of the files that its compilation
wrote. A record that another version of
the compiler wrote in another form is rejected. The link fails if a `.cmx`
file that it is
given comes from another compilation of that unit, also under `-opaque`,
where the `.cmi` and `.cmx` files of two compilations can be equal. It
also fails if two `.cmx` files that it is given name two compilations of
one unit, whether that unit is given as a file, is in an archive, or is
not given because Lean inlined all of its code that is used. It fails as
well if a unit that a `.cmx` file compiled from Lean needs is given as a
`.cmx` file that was not compiled from Lean. The code of a Lean module
reads the values of the modules that it needs as Lean lays them out, and
a generated interface can make their type abstract, so an OxCaml unit
with the same interface must not take the place of such a unit. A
command without `-c` that is given Lean files compiles them as above, then
links.

**What is not checked.**

- That OxCaml finds the `U.cmx` file of a module that the file needs. If
  it does not, the unit is compiled without that file, as an OxCaml unit
  is, and its `.cmx` file records no digest of the implementation of `U`.
  The record `P.lean-user` still names the compilation of `U`, which the
  link compares, also when Lean inlined all the code of `U` that is used.
- That the units of an archive are the files that the compilations
  wrote. No record is read for them, and only OxCaml's own consistency
  checks apply. In particular, the link does not compare a unit of an
  archive with the compilation that another unit needs, nor two units of
  archives with each other. It only checks that the `.cmx` files that it
  is given need one compilation of it. The rule for a module must
  therefore run again when a file of any module that it imports, directly
  or indirectly, changes.
- That a unit inside a pack is the compilation that its importers need.
  `ocamlopt -pack` reads no record of its members, and a link reads no
  record for a `.cmx` file that defines more than one unit. A unit
  compiled from Lean with `-for-pack` is therefore not compared with the
  compilation that another unit needs, neither when it is packed nor when
  the pack is linked: two units compiled against two compilations of one
  module are packed and linked without an error. `ocamlopt -shared` reads
  no record either, of the units that it puts in a plugin. Compare the
  units before they are packed, by a link of the loose `.cmx` files, or do
  not pack units compiled from Lean.
- That an OxCaml unit does not take the place of a unit compiled from
  Lean, where the link reads no record that names that unit. The link
  rejects an OxCaml unit given as a `.cmx` file whose name is that of a
  unit that a `.cmx` file compiled from Lean needs. It does not look for
  such a unit in an archive or in a pack, and it does not notice one that
  is needed only by a unit of an archive or of a pack. The records name no
  unit of the library `L`, so an OxCaml unit with the name and the
  interface of a unit of `L` is not rejected in this way either. Only
  OxCaml's own consistency checks then apply, and they compare
  interfaces, which can hide the layout of a type.
- A record that was cut short. The driver writes a record under another
  name and then renames it, so this needs a file damaged from outside. A
  record `P.lean-user` that still has its line `compilation` and has lost
  lines `needs` is not recognised: it is read as a complete record.
- Without `-lean-library`, a record removed from the Lean directory. The
  driver takes a module that Lean finds in the Lean directory for a user
  module only if the directory has the record `U.lean-user` of its unit.
  Without the record, it takes the module for one of Lean's libraries,
  compiles its unit into the Lean directory, and records no compilation
  of it (see "The Lean directory is a cache for interactive use" under
  "Limitations").
- An option given with `-leanopt` that changes the files that Lean reads
  or writes. `--setup=FILE` names the `.olean` file of each import, so
  Lean can read a compilation of a module that is not the one of the Lean
  directory or of the library. The record of the unit then names the
  compilation that the directory has, and not the one whose code the unit
  contains. `--deps` makes Lean print the imports and write no `.olean`
  file, and the driver then records the files of an earlier compilation
  as those of this one. In both cases a program can contain code of two
  compilations of a module. Give `-leanopt` only options that set an
  option of Lean (`-D...`).
- A unit that a compiler without the sign compiled from Lean. Its `.cmx`
  file has no sign, so the link takes it for an OxCaml unit, and reads no
  record for it. The linker refuses it together with the Lean runtime of
  this compiler, whose interface `Lean_from_lcnf` has another digest. If
  the unit needs nothing of the runtime and the link has no runtime, the
  link succeeds, and the program does not run the `main` of the unit. The
  same holds for a unit that needs the runtime, if the command gives the
  runtime and the archive of Lean's libraries of the earlier compiler
  explicitly (`unix.cmxa`, that compiler's `lean_runtime.cmxa` and its
  `lean_lib.cmxa`): the link succeeds, and the program runs no `main`,
  prints nothing and exits with status 0.
  Compile again every unit that an earlier compiler compiled.

**Rules for Dune.** A Dune project with one module `Foo.lean`, which
defines `main`, can use these rules, with
`(using directory-targets 0.1)` in its `dune-project`:

```
(rule
 (targets (dir lean_lib))
 (action (run %{ocamlopt} -O3 -lean-make-library lean_lib -lean-modules Init)))

(rule
 (targets Foo.olean Foo.lcnf Foo.mli Foo.lean-deps Foo.lean-user
          Foo.cmi Foo.cmx Foo.o)
 (deps Foo.lean lean_lib)
 (action (run %{ocamlopt} -O3 -c -lean-library lean_lib Foo.lean)))

(rule
 (targets prog)
 (deps Foo.cmx Foo.o Foo.lean-user Foo.cmi lean_lib)
 (action (run %{ocamlopt} -lean-library lean_lib Foo.cmx -o prog)))
```

The rule for a module that imports `Foo` lists `Foo.olean`,
`Foo.lean-deps`, `Foo.lcnf`, `Foo.cmi` and `Foo.cmx` among its `deps`.

Rules of this form are for modules whose names have one component. The
compilation of `Models.Shape` writes `Models/Shape.olean`, and Dune does
not accept a file target in a subdirectory. It accepts the directory
target `(dir Models)`, but only in one rule. All the modules of a root
can therefore be compiled by one rule, whose action runs one command for
each module and whose targets include `(dir ROOT)`.

The library can be made in steps instead, with `(lang dune 3.14)` or
later. Dune reads the rules of a directory before it builds anything, and
the units are not known before the export is made. The rules for the
units are therefore generated from `UNITS`, and read with
`dynamic_include`, which requires the generated file to be in another
directory than the `dune` file that includes it. The rules below make the
units in the directory `obj`. They replace the first rule above. In
`dune`:

```
(rule
 (targets (dir lean_export))
 (action
  (run %{ocamlopt} -lean-export-library lean_export -lean-modules Init)))

(rule
 (targets (dir lean_lib))
 (deps lean_export (glob_files obj/*.{cmi,cmx,o,lean-unit}))
 (action
  (run %{ocamlopt} -lean-make-library lean_lib -lean-from-export
   lean_export -I obj)))
```

In `gen/dune`:

```
(rule
 (deps ../lean_export)
 (action
  (with-stdout-to units.inc
   (run awk -f %{dep:rules.awk} ../lean_export/UNITS))))
```

In `obj/dune`:

```
(dynamic_include ../gen/units.inc)
```

`gen/rules.awk` prints the rule of each unit. A unit is listed after the
units on which it depends, so the script knows, for each of these, the
units that it needs in turn:

```
function lower(unit) { return tolower(substr(unit, 1, 1)) substr(unit, 2) }
{
  unit = substr($1, 1, length($1) - 1)
  split("", seen)
  needed[unit] = ""
  for (i = 2; i <= NF; i++) {
    count = split($i " " needed[$i], units, " ")
    for (j = 1; j <= count; j++)
      if (!(units[j] in seen)) {
        seen[units[j]] = 1
        needed[unit] = needed[unit] " " units[j]
      }
  }
  name = lower(unit)
  printf "(rule\n (targets %s.cmi %s.cmx %s.o %s.lean-unit)\n", \
    name, name, name, name
  printf " (deps ../lean_export"
  count = split(needed[unit], units, " ")
  for (j = 1; j <= count; j++)
    printf " %s.cmi %s.cmx", lower(units[j]), lower(units[j])
  printf ")\n (action\n  (run %%{ocamlopt} -O3 -c -lean-library-unit"
  printf " -o %s.cmx ../lean_export/%s.lcnf)))\n\n", name, unit
}
```

The rule that it prints for `Init__Core` is:

```
(rule
 (targets init__Core.cmi init__Core.cmx init__Core.o init__Core.lean-unit)
 (deps ../lean_export init__Prelude.cmi init__Prelude.cmx)
 (action
  (run %{ocamlopt} -O3 -c -lean-library-unit -o init__Core.cmx
   ../lean_export/Init__Core.lcnf)))
```

## What works

- **The language**: inductive types, structures, type classes, pattern
  matching, closures, monads, `partial` and mutually recursive definitions,
  `initialize`, and any other construct that Lean's compiler lowers to its
  intermediate code.
- **Lean's libraries**, compiled from their Lean sources: lists, arrays,
  strings, hash maps and tree maps, arbitrary-precision `Nat` and `Int`,
  fixed-width integers, floats, JSON, formatting, dates and times
  (`Std.Time`).
- **IO**: files, directories, standard streams, processes, environment,
  the monotonic clock and the wall clock, random numbers.
- **Parallelism**: Lean's `Task`s (`Task.spawn`, `IO.asTask`, `Task.map`,
  `bind`, promises, cancellation) run on OxCaml domains. The locks and
  condition variables of `Std.Sync` (`Std.Mutex`, `Std.Condvar`,
  `Std.RecursiveMutex`, `Std.SharedMutex`) work with them, as do the
  barriers and channels built on them. The task code of the runtime is
  checked by OxCaml's `portable`/`contended` modes.
- **Arrays without reference counting**: Lean updates an array in place
  when there is only one reference to it. Here an array is an immutable
  tree. An update of one element copies the blocks on the path to that
  element, in time logarithmic in the size of the array, whether or not
  the old array is used again.
- **Debugging**: `-g` backtraces name Lean source lines.

Performance was measured against Lean's own compiler on the benchmarks of
Lean's test suite (`handover/benchmarks` in the history of the branch,
December 2026). The running times were:

- down to a quarter of Lean's time for the bit and iterator benchmarks;
- about the same for red-black trees and maps;
- 2 to 15 times Lean's for formatting, IO and hash maps;
- 40 to 226 times Lean's where Lean code builds strings or converts large
  numbers to decimal, which is quadratic here.

Two benchmarks of very large numbers failed. A ray tracer written in Lean
rendered its 500x333 test scene in 128s on ten tasks (arm64 macOS),
whereas Lean's build took 596s. However, Lean's build of that program is
slowed by a known problem in Lean's reset and reuse of objects, which a
borrow annotation avoids, and the comparison has not been made with that
annotation.

## Limitations

- **No reference counts.** Lean code that relies on destructive updates of
  anything other than arrays (building a string in place, for instance)
  copies instead, and can take quadratic time where Lean takes linear
  time.
- **Lean's `String.length` takes linear time.** It returns the number of
  characters (Unicode code points) of a string, not its number of bytes.
  Lean stores this number in each string. Here a Lean string is an OxCaml
  string, encoded in UTF-8, which stores only its number of bytes, so each
  call of Lean's `String.length` goes through the whole string to count
  the characters. A Lean loop that asks for the length of the same long
  string at each iteration (`while i < s.length`) therefore takes
  quadratic time. Compute the length once before the loop, or use
  `String.utf8ByteSize`, which takes constant time. OxCaml's own
  `String.length`, which returns the number of bytes, is not affected.
- **`ShareCommon.shareCommon` does not share.** It returns its argument,
  which is a correct result, and so does `withShareCommon` in
  `ShareCommonM`. A program that relies on the sharing uses more memory,
  and more time where a later traversal would have visited a shared
  subterm once. Of the five benchmarks of Lean's formatter, which call
  it once for each document, the one that loses most takes 8% more
  instructions and 11% more memory. The value may contain mutable values
  of an OxCaml client, which must not be merged (D2 in
  `LEAN-KNOWN-ISSUES.md`).
- **Deep recursion is slow.** Lean programs often recurse very deeply, and
  the OxCaml collector scans the whole stack at each minor collection. The
  main stack is 8 MiB by default, whereas Lean runs `main` and each task on
  a stack of 1 GiB. Non-tail recursion deeper than a few hundred thousand
  frames therefore needs a larger stack (`ulimit -s`, and
  `OCAMLRUNPARAM=Xmain_stack_size=...`).
- **Array-heavy code is slower** than Lean's. An update of one element
  copies a few small blocks, where Lean writes one word, and a read follows
  a few pointers. Both cost more as the array grows. On arrays of a
  thousand, a million and ten million elements:
  - a read (`a[i]!`, `for`, `foldl`, `any`, `==`) costs 1.5 to 3 times, 2
    to 6 times and 4 to 13 times as much as in Lean;
  - `push` costs 6 to 8 times as much, and 2.5 times at ten million
    elements, where Lean has to obtain new memory;
  - `set!` costs about 11, 26 and 15 times as much;
  - `map`, `modify`, `swap` and `reverse` cost 15 to 22 times as much on a
    thousand elements, and 35 to 45 times as much on a million;
  - `ByteArray.set!` costs 13, 32 and 41 times as much.

  Lean's `qsort` benchmark, which does little but swap elements, takes 5
  times as long as when Lean compiles it, and sorting ten million numbers
  takes 20 times as long. No operation takes quadratic time.
- **`Array Float` holds boxed floats**, as it does in Lean: each element is
  an object of its own. Use `FloatArray` for numerical code. Its floats are
  unboxed here, as they are in Lean. An `Array Float` could hold unboxed
  floats too, which Lean does not do. This has not been done (see
  "Decisions for the owner" in `LEAN-KNOWN-ISSUES.md`).
- **The first build is slow**: a minute or two to compile the modules of
  Lean's library that a program uses.
- **Importing all of `Lean`.** A program that contains `import Lean` is
  linked with about 1,570 modules of Lean's library, whatever it uses of
  them. Lean initialises every imported module that has `initialize`
  declarations, and these modules refer to most of the others. The first
  build compiles them all, which takes about an hour, during which the
  compiler needs up to 18 GB of memory. (It needs about half of that, and
  several hours, with `-heap-reduction-threshold 62500000`.) A later build
  takes about 40 seconds, most of them in the linker, and the executable
  is 455 MB, where Lean's is 170 MB. Where possible, import the modules
  that the program uses (`import Lean.Data.Json`, `import Lean.Expr`). The
  program is then built in a minute or two and is under 20 MB.

  Such a program starts, and the parts of `Lean` that are ordinary Lean
  code work as with Lean: expressions, names and levels, JSON, formatting,
  the persistent data structures, the options that Lean's modules register
  when they are initialised, and Lean's parser with its builtin syntax. A
  program that contains `import Lake` starts in the same way. What needs
  Lean's kernel, its interpreter, `.olean` files or the elaborator does
  not work (see "Not available" below): `importModules`,
  `Environment.addDecl` and `Meta.isDefEq`, for example. Each of these
  fails when it is reached, with the message described under "Options".
- **Initialisation order.** As with OxCaml units, Lean modules are
  initialised in the order in which their units are linked: first the
  modules of Lean's libraries, in a fixed order, then the program's own
  modules in command-line order. A module is always initialised after
  those of its imports, direct or indirect, that it refers to or that have
  `initialize` declarations. Lean itself initialises the imports of each
  module in the order in which they are written. Two modules, neither of
  which imports the other, may therefore be initialised here in the
  opposite order from Lean.
- **Initialisers of a module.** Declare the initialisers of a module with
  `initialize`, each in a command of its own. A module is rejected if it
  has both an initialiser with `[init]` (which `initialize` gives) and one
  with `[builtin_init]` (which `builtin_initialize` gives, as do
  attributes such as `[builtin_term_elab]`): Lean does not record the
  order in which it runs two such initialisers. Put the initialisers of
  the two kinds in separate modules. A module is also rejected if the
  order in which its initialisers were given `[init]` is not that of their
  positions: after an `attribute` command that adds `[init]` to an earlier
  declaration, under a macro that reorders its arguments, and in a
  `mutual` block or a `where` clause. Two initialisers that refer to each
  other are rejected too, as is a module with several initialisers if the
  internal option `compiler.postponeCompile` postponed the compilation of
  one of them.
- **Lean packages with C code** (`@[extern]` to C written against `lean.h`)
  do not work, because Lean objects here are OxCaml values, not Lean's C
  objects. A name that starts with `lean_` is taken for a primitive of
  Lean's runtime, so a C function of the program cannot have such a name.
- **Not available**: Lean's elaborator, kernel and interpreter (hence no
  metaprogramming at run time), compacted regions, and the asynchronous IO
  of `Std.Internal`, with `Std.Async` and `Std.Http`, which are built on
  it. `instantiateMVars` and `instantiateLevelMVars` are not available
  either. Lean implements them in C++ over the metavariable context of the
  elaborator, which that code reads and updates by calling functions
  compiled from Lean. Of the rest of `Init` and `Std`, the runtime lacks
  `Std.Net.interfaceAddresses`, and the primitive of `Init.Data.Nat.Big`,
  the arithmetic of Lean's own big numbers, which no other compiled
  module uses. As with any primitive that the runtime lacks, a call to one of
  these in a module of Lean's libraries fails only when it is reached (see
  "Options"). `Init.Data.Nat.BigRuntime`, which implements the big numbers
  of Lean's own runtime with that arithmetic, is not compiled, because it
  reads a big number as Lean represents it. A module that refers to one of
  its declarations is rejected. An `@[extern]` function of the program
  with the C name of one of its functions, such as `lean_nat_big_add`, is
  a primitive that the runtime lacks, unless the OxCaml runtime implements
  that primitive itself, as it does `lean_nat_pow`. Programs that depend on
  registrations made by Lean modules that they do not import (Lean's own
  parser, for example) do not work.
- **Casts between types with different representations** are rejected,
  because OxCaml does not represent every Lean value as Lean does. The
  message is, for example, "module M, declaration f: unsafeCast changes the
  type of a value from Shape to Paint. OxCaml does not represent these two
  types in the same way, so the value would be read wrongly." The casts
  that are examined are `unsafeCast` and the casts by a proof of equality
  (`cast`, `Eq.mp`, `h ▸ e`), which only change a representation when the
  proof is `sorry` or an axiom. An `unsafeCast` between two types that
  cannot be compared, such as two type variables, is rejected too. A cast
  by a proof between two such types is rejected only if the proof depends
  on `sorry` or on an axiom other than Lean's three standard axioms: a
  hypothesis of a `match` or a theorem shows that the two types are one.
  "Casts" in `LEAN-SEMANTIC-DIFFERENCES.md` defines when two types have
  the same representation, and lists the casts that are accepted and
  those that are not detected. To compile such a module:
  - replace the cast by a function that converts the value;
  - or, for a value that is only stored and read back at its own type,
    cast it to an opaque type such as `NonScalar`, as Lean's libraries do;
  - or compile the module with `-lean-allow-unsafe-casts`, if the two
    types are known to have the same representation in OxCaml. The
    behaviour is undefined if they do not.
- **Interfaces are conservative, and not everything is checked**: a type
  whose values OxCaml code could build wrongly is abstract, private or
  `Lean_value.t`, and a declaration that takes a proof is not exported (see
  "What OxCaml code may build"). OxCaml code cannot supply the bound of a
  `Fin n`, the property of a subtype `{ x // p x }` or the invariant of a
  structure, so it obtains such values from Lean code. Three things are
  not checked. A value passed with `Lean_value.unchecked` must have the
  Lean type that the Lean code expects. A function passed with
  `Lean_value.unchecked_pure` must be pure (see "Values that OxCaml code
  supplies" for both). A string should be valid
  UTF-8, as described below. A value of type `unit` that Lean code gives
  to OxCaml code is not always `()`. Where the Lean type is
  a type, a proof or the state of the world of an `IO` action, the value is
  one that OxCaml code must ignore. It must not be compared, hashed or
  serialised (see "Erased values" in `LEAN-SEMANTIC-DIFFERENCES.md`). A
  string passed to Lean code should be valid UTF-8, including a string in a
  field or returned as the result of a function. Lean code that receives
  any other string terminates and does not crash, but what it computes is
  not specified: a byte that is not part of the encoding of a character is
  read as the character `A` (see "Strings that are not valid UTF-8" in
  `LEAN-SEMANTIC-DIFFERENCES.md`).
- **Use `Lean_types` and `Lean_program`, not the runtime's other
  modules.** The modules called by compiled Lean code (`Lean_runtime`,
  `Lean_array` and others) are installed beside `Lean_types`,
  and OxCaml code can refer to them. They are not an interface for OxCaml code. Their functions do not
  check their arguments, and misuse can break invariants on which Lean
  code relies. Generated interfaces also name `Lean_value.t`, the type
  that the runtime gives to a Lean value of any type, and the two types of
  `Lean_value` for values that OxCaml code supplies.
- **A constructor index that has no type.** The compiler needs the type of
  each value whose constructor index is computed (`T.ctorIdx`, which
  derived instances also use), and Lean's compiled code does not name it.
  The compiler takes the type from a rerun of Lean's own compiler passes
  on the code that Lean stored before it erased the types, and checks that
  the rerun gives the code that Lean compiled. A declaration for which
  this fails is rejected, with an error that states its location and the
  cause:
  - "takes the constructor indices of two types at one call": Lean
    merged the code that computes the constructor indices of values of
    two types, because the compiled code of the two is the same. This
    happens for two alternatives of a match in which the type of the
    value depends on the value matched, and for two lambdas that differ
    only in the type of a value that they capture. The compiler compiles
    such a declaration from the rerun, which keeps the two apart. The
    declaration is rejected where the rerun cannot replace Lean's code:
    - the separate code uses a parameter that the merged code does not,
      and Lean has removed that parameter;
    - the compiler cannot show that the separate code makes the same
      computations as Lean's code (the message says so). It compares the
      two as they stand. They differ where the value matched on is the
      result of a call, which Lean has removed with the match: the
      separate code would make that call. They also differ, without any
      computation added, in these forms: Lean takes the fields of a
      second value before the first index and the separate code after it
      (the sum of two such indices); the index is used after an `if`
      that follows the match; the match is in a local function with a
      second parameter that the code after the match uses; the match has
      three alternatives of which Lean merged two; an alternative that
      cannot run does not have Lean's code. The comparison is abandoned
      after 100,000 steps (the message says so): its work doubles with
      each match of a chain of such matches of which each takes the
      result of the one before, so a chain of more than about twelve is
      rejected;
    - the merged index does not depend on the parameters, and Lean has
      moved it into a constant that is computed once (the message is
      then "Lean shares the closed term ... between two computations
      that take the constructor index of two different types");
    - Lean has inlined the declaration into another one, which is then
      rejected with "does not give the code that Lean stored";
    - one of the two indices is of a value whose type a proof of
      equality rewrites (see "of a value of type P as that of a value of
      type Q" below).

    In each case, compute each index in a
    `@[noinline]` function of its own, such as
    `@[noinline] def index (s : Shape) : Nat := s.ctorIdx`, and call that
    function: the two pieces of code then differ.
  - "at a type that is not an inductive type": the program calls
    `getObjTagNat` itself, at a type variable.
  - "which the runtime represents in its own way": the program calls
    `getObjTagNat` itself on a `Nat`, an `Int`, a `String`, an array, a
    `Thunk`, a `Task`, a floating-point number or a fixed-width integer.
    The objects of these types do not have the tags that Lean gives them.
  - "which Lean represents as the only field of the structure": the
    program calls `getObjTagNat` itself on a structure whose other fields
    do not exist at run time, such as the result of an `ST` action
    (`ST.Out`). Lean returns the tag of the field. Take the field first,
    as in `x.val.ctorIdx`.
  - "uses getObjTagNat as a function": the program passes `getObjTagNat`
    itself to another function, as in `apply getObjTagNat x`. Write the
    call with its value, as in `apply (fun x => getObjTagNat x) x`.
  - "takes the constructor index of a value of type P as that of a value
    of type Q": the program has cast the value from one inductive type to
    another. The same happens without a cast where a proof of equality
    rewrites the type of a value (`h ▸ x`) in an alternative of a match
    that cannot run: the compiler cannot tell that the alternative is
    dead.
  - "does not give the code that Lean stored": the rerun did not
    reproduce Lean's compilation. The rerun uses Lean's default compiler
    options, since Lean does not record those under which it compiled a
    declaration. A declaration that computes a constructor index under an
    option that changes what Lean inlines, such as
    `set_option compiler.small 0`, is therefore rejected: remove the
    option for that declaration. The rerun also reads the attributes as
    they are at the end of the module. A function that is marked
    `never_extract` after the declarations that call it
    (`attribute [never_extract] f` later in the file) makes these
    declarations differ in the rerun, which keeps two equal calls that
    Lean merged: give the attribute where the function is defined. A
    module compiled with compiler passes of its own (`@[cpass]`) is
    rejected too.
- **Functions with more than 126 parameters** are rejected, with an error
  that names the function.
- **A constructor with a scalar field can have at most 254 other fields.**
  Lean stores some fields of a constructor as scalars, after the others.
  These are the fields of type `UInt8`, `UInt16`, `UInt32`, `UInt64`,
  `USize`, `Float`, `Float32`, `Char` or `Bool`, of a signed integer type
  of fixed width, or of another enumeration. An OxCaml block can have at
  most 254 values before its scalars. A structure or constructor with a
  scalar field and 255 or more fields that are not scalars is therefore
  rejected, with an error that names the type. Types and proofs do not
  count, since Lean does not store them. Without a scalar field, any
  number of fields is supported.
- **A very long declaration can exhaust the stack of the compiler.** The
  compiler uses stack in proportion to the length and to the nesting depth
  of a declaration, as it does for OxCaml code. When the stack is
  exhausted, `ocamlopt` stops with `Fatal error: exception Stack overflow`.
  A `do` block of 1000 statements compiles with a stack of 8 MB, and one of
  2000 statements does not. Raise the limit on the size of the stack
  (`ulimit -s`) and compile again. With `ulimit -s unlimited`, the block of
  2000 statements compiles in about five minutes, and needs 19 GB of
  memory. Lean's own compiler has no such limit.
- **Module names.** The unit of a module joins the components of its name
  with two underscores, so the name of the unit must be an OxCaml module
  name. Each component of the name of a module must therefore consist of
  ASCII letters, digits, underscores and apostrophes, and the first
  component must start with a letter. A later component may start with a
  digit: `Year/2022.lean` is the module `Year.2022`, which another module
  imports as `Year.«2022»`. A component must not start or end with an
  underscore, or contain two consecutive underscores, since the unit could
  then also be that of another module (`A.B__C` and `A__B.C`). The
  following modules are also rejected:
  - two modules whose names differ only in the case of letters, since
    their files would have the same names on a file system that does not
    distinguish case. With `-lean-library`, the check is made among the
    user modules that one compilation loads. With the Lean directory, it
    is made among the modules whose units the compilation needs: a module
    all of whose code Lean inlined is not among them, so a module that
    imports two such modules and only inlines their code is compiled. The
    link does not make this check: two such units that no Lean module
    loads together can be linked into one program;
  - a module whose unit has the name of a unit of OxCaml's libraries or of
    the Lean runtime (`Stdlib`, `Unix`, `Obj`, `Lean_...`);
  - a module whose first component is `Init`, `Std`, `Lean`,
    `LcnfInterface` or `LcnfExport`, whatever the case of its first letter. Lean's own
    libraries and the exporter have modules with these names, and Lean
    would look for them where the files of the user's module are written.

  Each of these errors names the module. Lean's own compiler accepts such
  files (`hello-world.lean`, `Std.lean`).
- **`.lcnf` files are the compiler's own.** The driver compiles the files
  written by the exporter. A file written or modified manually is not fully
  checked, and no interface is checked against it.
- **Build integration is basic**: a build system can use `-lean-library`
  (see "Compiling under a build system"), but no Dune or Lake support
  generates the rules. No prebuilt Lean library is shipped.
- **The Lean directory is a cache for interactive use.** It is not safe
  for two compilers to use it at the same time. An interrupted command can
  leave it inconsistent, in which case remove it. Remove it also if the
  record `UNIT.lean-user` of one of the user's modules has been lost: the driver
  then takes the module for one of Lean's libraries, and a later link can
  use the code of an earlier compilation of it. The directory records
  the versions of Lean, of the Lean runtime and of the exporter, the
  digest of the compiler's executable, and the format of `.cmx` files.
  (That format stays the same across versions of the compiler that can
  read each other's files.) A command that compiles a Lean file rejects
  the directory when one of these has changed, so one build of the compiler
  cannot compile into a directory filled by another. A command that only
  links does not compare them. A library made by `-lean-make-library` is
  rejected in the same way, both by a command that compiles a Lean file
  against it and by a command that links with it. The directory does not
  record the options with which the units of Lean's libraries were
  compiled. After changing options such as `-O3`, `-g`, `-opaque` or `-lean-stub-missing-externs`,
  remove the directory or name another one with `-lean-dir`. (`-for-pack`
  does not apply to these units.) A unit compiled from Lean keeps its
  `.cmx` file when a later file of the same command fails to compile, so
  the units of Lean's libraries are compiled once even if the first
  commands fail. Two compilations of a unit do not produce the same files.
  If one of the compiled files of a unit of Lean's libraries is missing
  from the directory, for example because it was deleted, the driver
  therefore compiles that unit again, together with every unit of the
  directory that depends on it. The user's units that were compiled
  against the earlier files must then be compiled again too, and the link
  rejects them until they are. A unit depends on everything that Lean
  reads of the modules that its module imports: the code that Lean
  inlines, and facts such as the positions of the fields of a structure.
  Neither the `.cmi` nor the `.cmx` file of an imported unit need change
  when these change. After a module is compiled again, the modules that
  import it, directly or indirectly, must therefore be compiled again.
  The record `D/U.lean-user` names the compilation of each user module
  that Lean loaded for the module of `U`: the user modules that it
  imports, directly or through other modules. A module all of whose code
  Lean inlined into its importers is among them, as with `-lean-library`.
  A compilation fails if one of these modules was compiled against another
  compilation of a module than the one that the directory has now, if its
  last compilation did not finish, or if a file of that module in the
  directory is not the file that its compilation wrote. A link fails if a
  unit was compiled against another compilation of a unit than the one
  that the link is given, or if two units were compiled against two
  compilations of one unit. Each error names the module to compile again.
  The `.cmx` file of a module is compared with the one that its last
  compilation produced only if the code of the importer names the unit of
  the module, since OxCaml reads it only then.
  The directory is not protected against commands that run at the same
  time: builds that run commands in parallel should use `-lean-library`.
- **Only programs are linked with what Lean code needs.** The driver adds
  the libraries needed by Lean code, and the entry point that runs a Lean
  `main`, when it links an executable, or an object file with
  `-output-obj`. With `-a`, `-pack` or `-shared`, units made from Lean are
  treated like other units. Lean modules compiled with the same `-for-pack`
  can import each other. When a program is linked later, the driver looks
  for units made from Lean inside the archives that the link is given (see
  "Link against an archive"), but not inside a pack. A program whose Lean
  code is all in packs needs `unix.cmxa`, `lean_runtime.cmxa` and the
  archive `lean_lib.cmxa` of the Lean directory or library, given
  explicitly, and `-lean-task-fibers` to set the size of fiber stacks. The
  program does not run a Lean `main` contained in an archive or a pack.
- **Some options do not apply to Lean files**: `-i`, `-stop-after`,
  `-Oclassic`, `-as-parameter`, `-parameter`, `-as-argument-for` and
  targets other than native code are rejected. The backend
  passes with which Lean files are compiled (see "Options") are enabled
  by default, and a setting of them in `OCAMLPARAM` has no effect on Lean
  files.
- **Native code only.**
- Lean's internal compiler interfaces are not stable. The exporter is tied
  to one version of Lean.
