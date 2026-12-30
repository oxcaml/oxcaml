# Compiling Lean code with OxCaml

`ocamlopt` accepts Lean source files. A Lean module is compiled to an
OxCaml compilation unit with a typed interface, and linked into an OxCaml
program as any unit is. The backend is a prototype: read "Limitations"
before relying on it. It is therefore enabled only by the option
`-experimental-lean`: see "Enabling the backend".

## Quick start

A Lean program, `Hello.lean`:

```lean
def main (args : List String) : IO UInt32 := do
  IO.println s!"hello, {args}"
  return 0
```

```
ocamlopt -experimental-lean -O3 Hello.lean -o hello
./hello world
```

Lean code called from OxCaml, `Hi.lean` and `main.ml`:

```lean
def fib : Nat → Nat
  | 0 => 0
  | 1 => 1
  | n + 2 => fib n + fib (n + 1)

def greet (name : String) : String := s!"hello, {name}"
```

```ocaml
let () =
  Lean_program.start ();
  print_endline (Hi.greet "OxCaml");
  let n = Hi.fib (Lean_types.Nat.of_int 30) in
  print_endline (Lean_types.Nat.to_string n)
```

```
ocamlopt -experimental-lean -O3 Hi.lean main.ml -o hi
./hi
```

- If the last file of a program is a Lean module that defines `main`,
  the compiler adds an entry point. It calls `main` with the command-line
  arguments and exits with the code that `main` returns. An uncaught
  error is reported as in Lean.
- The `main` of an earlier Lean module is not run. If the last file is a
  Lean module, a warning names each such module. If the last file is
  OxCaml code, that code is the program, and it can call a Lean `main`
  as `Foo.main args Lean_value.token` (or `Foo.main Lean_value.token`).
- List a Lean file after the Lean files that it imports, or compile
  those first.
- The link adds `unix`, `lean_runtime` and `_lean/lean_lib.cmxa`. Their
  directories, and those of the Lean files already compiled, are added
  to the include path of the later files of the command (with
  `-lean-library`, of the OxCaml files only).
- `ocamlopt -experimental-lean -c Hi.lean` writes `Hi.cmi`, `Hi.cmx` and
  `Hi.o`. An OxCaml file compiled separately needs `-I +lean_runtime -I
  _lean`, and not `-experimental-lean`.

## What you need

- The Lean 4 toolchain named in `lean/VERSION` of the compiler's sources,
  which `ocamlopt -lean-version` prints. `lean` is found in `PATH`, or
  given with `-lean <command>`. It is an error if `lean --version`
  reports another version or another commit. A Lean built from the
  sources of that toolchain is accepted. `<command>` must not change
  `LEAN_PATH` (see "Driver" in `LEAN-KNOWN-ISSUES.md`). Lean's
  libraries, or a link to them, must be at `../lib/lean` from the
  directory of the real executable, whatever `LEAN_SYSROOT` names.
- An OxCaml compiler. For Lean tasks to run in parallel, it must be
  configured with `--enable-multidomain --enable-poll-insertion`.

## How it works, briefly

The driver runs Lean to elaborate `Foo.lean`, and exports Lean's
intermediate code (LCNF, after Lean's own optimisations). That code is
translated to Flambda 2 and compiled as any OxCaml unit is, so OxCaml's
optimisations apply, including inlining in both directions between Lean
and OxCaml code.

### The Lean directory

The modules of Lean's libraries that a file uses are compiled in the same
way, once, into the Lean directory (`_lean`, or the directory of
`-lean-dir`), and collected in its archive `lean_lib.cmxa`. This takes a
minute or two for a few dozen library modules.

The compiler writes, replaces and removes files in this directory. The
directory must be empty or have been created by the compiler, in which
case it contains `MADE-BY-OCAMLOPT`. Any other directory is an error. Use
a dedicated directory, not `-lean-dir .`. The interface of a module that
the command compiles never replaces a hand-written `.mli` file in the
directory: the command fails. That of a unit of Lean's libraries that a
later compilation needs replaces one, without a message. The path of the
directory must not contain a colon.

### The files of a module

The name of a module is the path of its file below the Lean root
directory, which is the directory of the file unless `-lean-root` names
another. With `-lean-root .`, `Render/Vec3.lean` is the module
`Render.Vec3`, of unit `Render__Vec3` (see "Module names").

The compilation of `Foo.lean` with `-c` writes `Foo.cmi`, `Foo.cmx` and
`Foo.o` at the output prefix, as for an `.ml` file. An output named with
`-o` must have the name of the unit, or that name with a lower-case first
letter (`models__Foo.cmx`, as dune names object files). The other files are
written in the Lean directory, among them the generated interface
`Foo.mli` and the record `Foo.lean-user`, which identifies this
compilation and those of the user modules that the module imports. No
`.mli` file is written anywhere else.

A hand-written interface is an error, whether it is `Foo.mli` beside
`Foo.lean` or at the path of the interface of the unit (`Foo__Bar.mli`
for `Foo/Bar.lean` under `-lean-root .`). Remove or rename the file.

## Using Lean definitions from OxCaml

The generated interface (`_lean/Foo.mli`) gives the OxCaml name and type
of each exported declaration. Lean values are OxCaml values, managed by
OxCaml's garbage collector: a Lean list is an OxCaml list. OxCaml code
builds Lean data with the constructors of an interface, matches on it,
and passes functions where Lean code expects them, through a conversion
of `Lean_value`.

### Types

| Lean | OxCaml |
|---|---|
| module `A.B.C` | unit `A__B__C` |
| `def fooBar`, `Shape.area` | `foo_bar`, `shape_area` |
| inductive type `Shape` | variant type `shape`, with the constructors in the same order, each named after the last component of its Lean name (`Shape.circle` is `Circle`) |
| structure | record, with the fields named as declarations are |
| structure whose fields are all `Float` | variant type with one constructor: `Mk of float# * float#` |
| structure with one field | record with the attribute `[@@unboxed]`, or an abstract type |
| `List α`, `Option α`, `α × β` | `'a list`, `'a option`, `'a * 'b` |
| `Bool`, `Unit`, `String` | `bool`, `unit`, `string` |
| `Nat`, `Int` | `Lean_types.Nat.t`, `Lean_types.Int.t` (arbitrary precision) |
| `Array α` | `'a Lean_types.Array.t` |
| `Float`, `Float32` | `float`, `float32` |
| `UInt64`, `USize` | `int64`, `nativeint` |
| `Int64`, `ISize` | records with one field, of type `int64` and `nativeint` |
| `UInt8`, `UInt16`, `UInt32`, `Int8`, `Int16`, `Int32` | `Lean_types.Uint8.t`, `Lean_types.Uint16.t`, `Lean_types.Uint32.t`, `Lean_types.Int8.t`, `Lean_types.Int16.t`, `Lean_types.Int32.t` |
| `Char` | `Lean_types.Char.t`, which is `Uchar.t` |
| `IO α` | `Lean_value.token -> ('a, io_error) result` from Lean code, `(Lean_value.token -> ('a, io_error) result) Lean_value.action0` from OxCaml code |
| a function `α → β` | `'a -> 'b` from Lean code, `('a -> 'b) Lean_value.unchecked_pure` from OxCaml code |
| `Fin n`, `Vector α n`, `{ x // p x }`, `Std.HashMap α β` | `Lean_value.t` from Lean code, `Lean_value.unchecked` from OxCaml code |
| `IO.Ref α` | `(Lean_types.Real_world.t, 'a) Init__System__ST.st_ref` |
| a type that OxCaml cannot express | an abstract type or `Lean_value.t` |

### Fields

A record or a constructor has all the fields of the Lean declaration. A
field that Lean stores unboxed has an unboxed type, and comes after the
other fields, in the order in which Lean lays the unboxed fields out.

| Lean type of the field | OxCaml type |
|---|---|
| `Float` | `float#` |
| `Float32` | `float32_u` |
| `UInt64`, `Int64` | `int64_u` |
| `USize`, `ISize` | `nativeint_u` |
| `Bool`, `Char`, an enumeration, an integer of at most 32 bits | `int#` |

A field whose type is a structure that Lean represents by one of these
numbers has the unboxed type of the number. A field of type `Int8`,
`Int16` or `Int32` contains the unsigned number with the same bits: 255
for the `Int8` -1.

### Structures with one field

Lean represents a structure with one field by the value of that field.
The OxCaml type is a record with the attribute `[@@unboxed]`, which has
the same representation and is a distinct type:
`structure Department where name : String` is
`type department = { name : string } [@@unboxed]`. The same holds for an
inductive type with one constructor that has one field
(`Mk of string [@@unboxed]`), and for `Int64` and `ISize`, which are
structures of a `UInt64` and of a `USize`: the `Int64` -1 is
`{ Init__Data__SInt__Basic.to_uint64 = -1L }`.

The structure is abstract if it has a field or a constructor that makes a
type abstract, or if the field does not determine its type parameters
(see "What OxCaml code may build"). Otherwise, where the type of the
field contains a function type or `Lean_value.t` for the arguments
given, a value of the structure has the type of the field: an argument
`[BEq α]` is `('a -> 'a -> bool) Lean_value.unchecked_pure`.

### What OxCaml code may build

Compiled Lean code relies on the properties that Lean's type checker has
established. OxCaml code can therefore build a value of a type only where
every value that it can build is a value of the Lean type.

- **No OxCaml type** (`Lean_value.t`): a type with a parameter that is
  not a type. Such a parameter is a value (`n` in `Fin n`), an instance
  (`Std.HashMap α β` has two), a proposition or a predicate (`p` in
  `{ x // p x }`), or a family of types (`m` in a class of monads).
  `Decidable p`, and a type applied to a sort or to a family of types
  (`List Prop`), are `Lean_value.t` too. A parameter of a function that
  is a type or a family is `Lean_value.erased`, and OxCaml code passes
  the value `Lean_value.erased` for it.
- **Abstract**: a type whose parameters are all types and that has a
  field that is a proof, a type or a proposition, a private constructor,
  or a field whose type contains `Lean_value.t`. A declared type keeps
  all its type parameters, and is also abstract if its representation
  does not mention one of them, or mentions it only inside something
  that OxCaml cannot express (`structure Tagged (α : Type) where n : Nat`
  is `'a tagged`). OxCaml code obtains the values of an abstract type
  from Lean functions and passes them back. Lean's projections are not
  exported: to read a field, call a Lean function that returns it.
- **Private**: a type with an unboxed field, of any Lean type (a
  `Decidable p` that Lean stores as a `Bool` is an `int#`). The exception
  is a type whose unboxed fields are each, in Lean, a `Float`, a
  `Float32`, a `UInt64`, a `USize`, or a structure of one of them that
  OxCaml code may build from its field (`Int64`,
  `structure Meters where v : Float`). A type with a field whose type
  contains a function type is private too, whether the function is pure
  or an action: `IO.FS.Stream` is private. OxCaml code reads the fields
  of a private type and matches on its constructors, and obtains its
  values from Lean functions.
- **Not exported**: a declaration that takes a proof, as a hypothesis
  (`h : i < xs.size`) or as an instance of a class of propositions
  (`[LawfulBEq α]`). Call a Lean function that checks the condition
  instead (`if h : i < xs.size then ... else ...`). A declaration marked
  `unsafe` is not exported either, except `main`, and neither is an
  instance whose type contains `Lean_value.t` or `Lean_value.unchecked`.
  A function type that takes a proof is `Lean_value.t` as the type of an
  argument or of a field.
- **Type variables.** In the type of a value, a type variable that also
  occurs in a part of the Lean type that OxCaml cannot express is
  `Lean_value.t` throughout (`Lean_value.unchecked` from OxCaml code).

### Values that OxCaml code supplies

Lean code supplies the value of a declaration and the result of a Lean
function. OxCaml code supplies the arguments of a Lean function. For a
function that OxCaml code passes, it is the reverse. The parts of a
tuple, a list, an option, an array, a thunk, a task and the result of an
`IO` action are supplied as the whole is.

Three kinds of value have a second type where OxCaml code supplies them.
OxCaml code obtains it only by a conversion of `Lean_value`. The first
two conversions assert a property that compiled Lean code relies on and
nothing checks. If the assertion is false, the program can end with an
internal panic, crash or wait indefinitely.

- **A value whose Lean type has no OxCaml type** is passed as
  `Lean_value.unchecked v`. This asserts that `v` has the Lean type that
  the Lean code expects, with the same parameters: a `Fin 3`, not a
  `Fin 9`.
- **A pure function** is passed as `Lean_value.unchecked_pure f`, also
  if Lean code supplied `f`. This asserts that `f` returns the same
  result whenever it is applied to the same arguments, has no effect
  that the program observes, and does not raise an exception. Code that
  may raise is passed as an action, where the Lean type is one.
- **An action**, or a function that returns one, is passed as
  `Lean_value.actionN f` (see "Actions").

#### Actions

An action is a function that takes the token of the state of `IO` and
returns `ST.Out` or `EST.Out` for that state, as `IO α`, `BaseIO α` and
`EIO ε α` do: these are `Lean_value.token -> ...`. An action may have
effects. From Lean code it is an OxCaml function, which OxCaml code runs
by applying it to the value `Lean_value.token`. The token is not a
`unit`, which is Lean's `Unit` only, so an action (`BaseIO String`) is
rejected where Lean code expects a function of a `Unit`
(`Unit → String`).

Where OxCaml code supplies an action, or a function that returns one,
the type is `Lean_value.actionN`, where N is the number of the
parameters before the token, from 0 to 15: `Nat → IO Unit` is a
`Lean_value.action1`. A parameter of the type of the token that comes
before the action is counted as the others are: with `Tok` for the type
of the token, `Nat → Tok → BaseIO Nat` is a `Lean_value.action2`. The
value of an action is converted separately: `BaseIO (BaseIO Nat)` is a
`Lean_value.action0` of a function that returns a `Lean_value.action0`,
which is not the type of `Unit → BaseIO Nat`. A function with more than
15 parameters before the token is a `Lean_value.unchecked`.

OxCaml code passes `Lean_value.actionN f`, also if Lean code supplied
`f`. The conversion asserts nothing. It returns a function that calls
`f` when the token arrives, and not before. Compiled Lean code may
compute `f n` once and run the action twice, or compute it twice, and no
code of `f` runs at that point: `fun n -> incr calls; fun _ -> ...`
counts the runs of the action. If `f` raises, the program ends (see
"Exceptions").

`ST.Out σ α` and `EST.Out ε σ α` have the type of their value (for
`EST.Out`, a `result` with the error `ε`) only as the result of a
function that takes the token of the same state: the two states are one
expression, or both are the state of `IO`. Anywhere else they are
`Lean_value.t`.

#### Other states

An action of `ST` for every state (`∀ σ, ST σ α`), or of `ST σ` or
`EST ε σ` for a state other than that of `IO`, is a pure function. A
function that takes the token of the state of `IO` and does not return
`ST.Out` or `EST.Out` for that state is one too. Its token is a
`Lean_value.token`, as that of an action is. From Lean code such a
function therefore has the type of an action, and OxCaml code can pass
it, through `Lean_value.action0`, where Lean code expects an action,
which then has no effect.

OxCaml code has the token of no state other than that of `IO`: any other
token is a `Lean_value.t`. It therefore uses a reference of `IO` through
Lean functions written for `IO`: `IO.mkRef`, and those that the Lean
module exports, such as `def get (r : IO.Ref Nat) : BaseIO Nat := r.get`.

#### Containers

A declared type applied to a type that has no OxCaml type or to a
function type (`IO.Ref (Fin 3)`, `Named (Nat → Nat)`,
`IO.Ref (IO Unit)`) is `Lean_value.t` as a whole, unless it is a
structure that has the type of its field (see "Structures with one
field"). This holds also in the type of a field, and a field of type
`Named (Nat → Nat)` makes its type private, not abstract. Pass such a
value back with `Lean_value.unchecked`, and call a Lean function to read
it. In a list, an array, a thunk or a task, convert each value: with
`List.map Lean_value.unchecked l` (`List.map Lean_value.action0 l` for a
list of actions), through `Lean_types.Array.to_list` and
`Lean_types.Array.of_list`, with `Init__Core.thunk_map`, and with
`Init__Task.task_map_list` applied to a list of one task. The last two
take the converting function as a `Lean_value.unchecked_pure`. A program
has the unit of a module of Lean's library only if its Lean code refers
to that module. Otherwise the Lean module exports its own converting
function.

### Names

When several declarations of a module would have the same OxCaml name,
the one whose Lean name is spelt as that name keeps it. Each of the
others has that name followed by `_Lean_` and its Lean name as Lean
writes it in the names of C functions: beside `foo_bar`, `fooBar` and
`Foo.bar` are `foo_bar_Lean_fooBar` and `foo_bar_Lean_Foo_bar`. A name
therefore changes when the module gains a declaration with the same
OxCaml name. If the new declaration is spelt as that name, OxCaml code
that used the name refers to the new declaration, without an error. Types
and fields are named in the same way. The declaration `main` is always
`main`.

A keyword of OxCaml is followed by an underscore (`open_`), and so is a
type name that is the name of a predefined type of OxCaml (`Box` is
`box_`). A second underscore follows where the result is a keyword
(`Addr` is `addr__`).

### Small integers

`UInt8`, `UInt16`, `UInt32`, `Int8`, `Int16` and `Int32` are abstract
types of `Lean_types`, each with two conversions. `of_int` raises
`Invalid_argument` for a number outside the range of the Lean type, as
in `Lean_types.Uint8.of_int 256` and `Lean_types.Int8.of_int 128`.
`to_int` returns the number. For a signed type, both use the signed
number, whereas an unboxed field contains the number that Lean stores
(see "Fields"). Every `int64` is a `UInt64` and every `nativeint` is a
`USize`: the `int64` -1 is the `UInt64` 18446744073709551615.

### Starting Lean code

A program whose entry point is OxCaml code calls `Lean_program.start ()`
once, after the Lean modules have been initialised and before it calls
Lean code: in a unit that is linked after the Lean units. If the call is
made earlier, the initialisers of the Lean modules run as if
initialisation had finished: `IO.initializing` is false in them, and
their tasks run on other domains.

A program that keeps its own process settings (its handler for uncaught
exceptions, its signal handling and its minor heap) calls
`Lean_program.start_in_host ()` instead. Lean code that starts a process
before that call, for example in an initialiser, sets `SIGPIPE` to be
ignored and `SIGCHLD` to its default action. The host can restore its
own settings after the call.

### What OxCaml code must not do

The types of an interface do not rule out the following, and compiled
Lean code does not check for it.

1. **A conversion whose assertion is false** (see "Values that OxCaml
   code supplies").
2. **A cyclic value**, such as `let rec c = Link (c, n)`. Lean values
   are finite.
3. **A function that waits for itself.** A function passed to Lean code
   must not force the thunk that it computes, or wait for the task that
   runs it.
4. **An exception that escapes from a pure function passed to Lean
   code** (`Lean_value.unchecked_pure`), including the `Invalid_argument`
   of a conversion of `Lean_types`. An action that raises ends the
   program. An action reports a failure by returning one, as in
   `Error (Init__System__IOError.io_user_error "no such entry")`. See
   "Exceptions" below.
5. **A call of Lean code from asynchronous code**: a signal handler, a
   finaliser, a function given to `Gc.create_alarm` or a memprof
   callback. The same holds for a function registered with `at_exit`
   when such code calls `exit`.
6. **A `Mutex`, or the state of a thread, kept across a wait in a task**
   (see "The thread of a task" below).
7. **An effect** outside the conditions of "Effects" below.
8. **Continuing after an asynchronous exception** (`Stack_overflow`, or
   `Sys.Break` raised by a signal handler) has passed through Lean code.
9. **A wait at exit for a Lean task, or for a domain, that may call
   `IO.Process.exit`, panic or run an action that raises**, in a function
   registered with `at_exit`, or after the program catches an exception
   that escaped from `Lean_program.run`. Neither can terminate the
   process once the main domain has begun to exit.
10. **A value made by `Obj`, an `external` declaration or `Marshal`** at
    an abstract type of `Lean_types` or `Lean_value`, which the
    conversions of that type would not return. It has the effect of a
    false assertion.
11. **A use of the other modules of the runtime** (`Lean_runtime`,
    `Lean_array` and others), which are installed beside `Lean_types`,
    `Lean_program` and `Lean_value`. Their functions do not check their
    arguments.
12. **A use of a token or of an erased value**, other than to pass it
    on. A value of type `Lean_value.token` or `Lean_value.erased` from
    Lean code can be a closure. It must not be compared, hashed or
    serialised (see "Compilation" in `LEAN-SEMANTIC-DIFFERENCES.md`).
13. **`compare`, `=` or `Hashtbl.hash` on a handle, a child process, a
    lock or a condition variable of Lean** (`IO.FS.Handle`,
    `IO.Process.Child`, `Std.BaseMutex`, `Std.Condvar`). The result is
    not stable: a hash table loses the key after a collection. Compare
    with `==`, and keep a key of your own.
14. **A lazy value passed for a type parameter.** Once it is forced, the
    collector can replace it by its content, whose number for Lean code
    (`withPtrAddr`, `ptrAddrUnsafe`) can then change. Pass the content.
15. **A string that is not valid UTF-8**, also in a field or as the
    result of a function. Lean's string functions terminate on such a
    string and stay inside it, but their results are not specified (see
    "Values and functions that OxCaml code supplies" in
    `LEAN-SEMANTIC-DIFFERENCES.md`).

### What OxCaml code may do around Lean code

Lean functions may be called from several domains at once, and from
several threads of one domain (`Thread`): references, thunks, tasks and
locks are synchronised as they are between Lean's threads. Lean functions
may also be called before `Lean_program.start`, without it, and from a
function registered with `at_exit`. Until `Lean_program.start`, Lean code
runs as it does while the modules are initialised: `IO.initializing` is
true, and a task runs in the domain that creates it, where it is created.

#### Exceptions

Compiled Lean code has no exception handlers, and the conversions do
not catch an asynchronous exception (item 8 above).

**An action.** The function that `Lean_value.actionN` returns ends the
program if the action raises. The program prints one line on standard
error,

    Lean runtime: an OxCaml function called by Lean code raised Failure("boom")

followed by the backtrace if one was recorded, and exits with status 2
without waiting for its tasks. `Out_of_memory` ends the program with the
message of Lean's internal panic instead. The program then exits with
status 1, or aborts if `LEAN_ABORT_ON_PANIC` is set.

No handler around the call of the Lean function runs at this stop, no
function registered with `at_exit` and no printer registered with
`Printexc.register_printer`. Asynchronous code of the client (item 5
above) can still run: a handler of `SIGPIPE` does if the flush of
standard output raises that signal. The Lean code that ran the action is
abandoned part of the way through, and code of the client could wait
indefinitely for a reference or a lock of that Lean code. Output that
the client has buffered is lost, except in standard output and standard
error. If another domain has already begun to end the process, the
domain of the action prints the line and then blocks. The process ends
when that other domain ends it, with its status, and never if it waits
for the domain of the action (item 9 above).

**A pure function.** `Lean_value.unchecked_pure` installs no handler: a
pure function must not raise (item 4 above). If it does, the exception
passes through the Lean code to the OxCaml code that called it. No
`finally` or `catch` of Lean code runs. A thunk that was being forced
runs again when it is next forced. Nothing else is restored. A lock of
`Std.Sync` stays locked, and a redirected standard stream stays
redirected in that thread. A reference that was being modified
(`IO.Ref.modify`, `modifyGet`) stays taken: every later use of it waits,
in any thread, domain or task. If the exception reaches the function of
a task, the program ends as it does for an action, with a line that
names the task.

#### Effects

An action passed to Lean code may perform an effect whose handler is
outside the Lean code, under these conditions:

- The handler resumes the continuation once, with `continue` or
  `discontinue`, in the same thread, and the thread runs no other Lean
  code before it does. A handler that starts or resumes another
  computation with Lean code in that thread, as a scheduler written with
  effects does, does not meet this condition: the runtime keeps the state
  of the running Lean code for each thread.
- Until the continuation is resumed, the Lean code keeps its locks, the
  thunks that it is forcing and the references that it is modifying, and
  other uses of them wait.
- An effect of a function passed with `Lean_value.unchecked_pure`, and
  the actions of the handler before it resumes, must not be observable by
  the program. This does not apply to a function passed with
  `Lean_value.actionN`.
- The function that `modify` applies to the value of a reference, and a
  handler that it reaches, must not use that reference: the use would
  wait for the end of the `modify`.
- A function or an action that Lean code runs in a task (`Task.spawn`,
  `Task.map`, `IO.asTask`) must handle its own effects. The handlers of
  the caller are not on the stack of a task: the function raises
  `Effect.Unhandled`, which ends the program.

#### The thread of a task

A function or an action that Lean code runs in a task can continue in
another domain, and so in another thread, after any call of Lean code
that can wait: a wait for a task or a promise, a lock of `Std.Sync`, and
a use of a reference or of a thunk that other code holds at that moment.
It must not hold a `Mutex` across such a call: the `Mutex.unlock` fails
with `Sys_error` in the other thread, and the mutex stays locked. It must
not rely on `Domain.DLS`, on thread-local state or on `Thread.self` being
the same after the call. No setting prevents this: where tasks do not
otherwise run in fibers, a waiting worker still runs a queued task in a
fiber once the pool cannot grow (see "Tasks" in
`LEAN-SEMANTIC-DIFFERENCES.md`).

OxCaml's modes do not check this obligation. A `portable` function may
lock a `Mutex`, call `Thread.self` and read thread-local state, and every
function of a generated interface is `unyielding` for the type checker
although a call of it can suspend the caller. The functions of a
generated interface are not `portable`, and must not be declared so while
tasks run in fibers.

## Options

| Option | Meaning |
|---|---|
| `-experimental-lean` | enable the backend (default: `-no-experimental-lean`) |
| `-lean <command>` | the Lean executable (default `lean`) |
| `-leanopt <opt>` | pass `<opt>` to each run of Lean that elaborates a `.lean` file of the command, and to no other. A command that is given a `.lean` file is rejected unless each `<opt>` has the form `-Dname=value`, which sets an option of Lean, with a name that is not empty. Any other command ignores `-leanopt` |
| `-lean-allow-unsupported-options` | accept any argument of `-leanopt` (see "What is not checked") |
| `-lean-dir <dir>` | the Lean directory (default `_lean`) |
| `-lean-root <dir>` | the directory relative to which modules are named |
| `-lean-stub-missing-externs` | compile what the runtime or the translator lacks as code that fails when run (default: `-no-lean-stub-missing-externs`) |
| `-lean-allow-unsafe-casts` | accept a module that is otherwise rejected for a cast or for a proof |
| `-lean-task-fibers`, `-no-lean-task-fibers` | set, or do not set, the size of fiber stacks at a link |
| `-lean-version` | print the name of the Lean toolchain that the compiler needs, and do nothing else |
| `-lean-library <dir>` | use a prebuilt library instead of the Lean directory |
| `-lean-module` | with `-lean-library`: the file starts with `module` |
| `-lean-deps` | print the imports of each `.lean` file, and do nothing else |
| `-lean-make-library <dir>` | build a library, and do nothing else |
| `-lean-modules <m1>,<m2>,...` | the modules of the library or export |
| `-lean-export-library <dir>` | export the units of a library, to be compiled one by one, and do nothing else |
| `-lean-library-unit` | compile the `.lcnf` file of a unit of an export |
| `-lean-from-export <dir>` | with `-lean-make-library`: build the library from an export and its compiled units |

`LEAN-BUILD-RULES.md` describes the last eight options.

`OCAMLPARAM` accepts five of these options, without the initial dash:
`experimental-lean=1`, `lean=<command>`, `lean-root=<dir>`,
`lean-allow-unsafe-casts=1` and `lean-stub-missing-externs=1`. An option
on the command line overrides a setting before the `_`, but no option
turns `-lean-allow-unsafe-casts` off again. A setting after the `_`
overrides the command line, but is read only when a file is compiled or a
program is linked: `-lean-deps`, `-lean-make-library` and
`-lean-export-library` do not see it.

### Enabling the backend

Without `-experimental-lean`, `ocamlopt` rejects:

- a `.lean` or `.lcnf` file;
- `-lean-deps`, `-lean-make-library` and `-lean-export-library`;
- a link that is given a unit compiled from Lean, or an archive or a pack
  that contains one, and a link with `-lean-task-fibers`.

Other commands do not need the option, even if they read files made from
Lean code: the compilation of OxCaml code that uses a Lean module, `-a`,
`-pack` and `-shared`. Neither does `-lean-version`.

The backend is an experimental feature, in the sense of
`scrutiny/README.md`. `-experimental-universe=ai-reviewed` therefore
enables it too, and so does `experimental-lean=1` in `OCAMLPARAM`.

### Missing primitives

A module is rejected if it calls a primitive of Lean's runtime that the
OxCaml runtime lacks, or contains a construct that the translator does
not support. The error names the primitive and the declaration that
calls it. A primitive is an `@[extern]` function of a module of the Lean
toolchain (`Init`, `Std`, `Lean`, `Lake`), or of another module if its
name starts with `lean_` or is that of a function of the C mathematical
library. A call to any other `@[extern]` function is compiled as a call
to a C function of the same name, which the program must define to link.
An `@[extern c inline "..."]` declaration, with a C expression in place
of a name, is not supported: write a named C function.

With `-lean-stub-missing-externs`, such a module compiles, and the
program fails only if it reaches that code. Warning 223
(`lean-unsupported`, enabled by default) reports each missing primitive
and each unsupported construct, once for each declaration that uses it,
and each declaration that the module uses for which Lean provided no
code. A second one on the same path through a declaration is not
reported: the translator stops at the first.

In a module of Lean's libraries, such a call always compiles, without a
warning, and fails when it is reached, with a message that names the
primitive and the declaration that calls it. A constant whose computation
reaches such a call stops the program before `main`, whether or not the
program uses the constant.

### Unsafe casts

`-lean-allow-unsafe-casts` accepts a module with a cast that is otherwise
rejected, and a module that depends on a proof that is not genuine (see
"Rejected modules"). The behaviour of the program is undefined where it
reads the value at the new type, or a value after a cast by such a proof.
The option applies to the Lean files of the command, and to the modules
of a library that the command makes. The compiled files do not record it:
other modules and OxCaml code can use a module whose casts were not
checked, without a diagnostic.

### Fibers and the minor heap

When a link is given a unit compiled from Lean, or an archive that
contains one, it adds `Xfiber_stack_size=1M` to `-ocamlrunparam`, unless
that parameter is set there. The tasks of the pool then run in fibers,
unless the main stack is larger than a fiber stack (see "Tasks" in
`LEAN-SEMANTIC-DIFFERENCES.md`). `-lean-task-fibers` requests this for
any link, and `-no-lean-task-fibers` for none. A command that does not
link a program rejects both options, before it compiles anything.

When the driver generates the entry point of the program, the link also
gives every domain, from its start, the minor heap that
`Lean_program.start` sets: it adds `s=8M` to `-ocamlrunparam`, unless `s`
is already set there.

### Options of OxCaml

Some options are treated differently for a Lean file.

- **Optimisation level**: Lean files are compiled at `-O3` unless the
  command line or `OCAMLPARAM` gives another level, such as `-O2` (see
  "Options" for the settings of `OCAMLPARAM` that `-lean-make-library`
  does not see). The
  OxCaml files of the same command keep their own default, so the examples
  of this guide give `-O3` for them.
- **Defaults**: `-no-float-op-fusion`, as Lean's results require,
  `-cfg-block-layout`, `-cfg-merge-blocks`, `-cfg-copy-propagation`,
  `-cfg-value-propagation-float`, `-cfg-value-propagation-flow`,
  `-align-loops` and `-heap-reduction-threshold -1`. An option on the
  command line, or its `-no-` form, replaces a default. A setting in
  `OCAMLPARAM` does not. Lean code that is inlined into an OxCaml unit is
  compiled with the options of that unit (see "Compilation" in
  `LEAN-SEMANTIC-DIFFERENCES.md`).
- **Rejected**: `-i`, `-stop-after`, `-Oclassic`, `-as-parameter`,
  `-parameter`, `-as-argument-for` and targets other than native code.
- **Not applied to the generated interface and entry point**: `-open`,
  `-open-cmi`, `-open-global`, `-bind`, `-nopervasives`, `-pp`, `-ppx`,
  `-keywords` and `-unboxed-types`. Warnings are disabled for these
  files.
- **Language extensions.** A generated interface can need `layouts`
  (unboxed fields) and `small_numbers` (`float32`). A command that
  compiles a Lean file is therefore rejected, before Lean runs, with
  `-no-extension layouts`, `-no-extension small_numbers`,
  `-extension-universe no_extensions`,
  `-extension-universe upstream_compatible` or `-disable-all-extensions`
  (also as `disable-all-extensions=1` in `OCAMLPARAM`).

## What works

Lean code is compiled from the intermediate code of Lean's own compiler,
within the limits below, and Lean's libraries from their Lean sources.
The runtime provides IO and Lean's tasks, which run on OxCaml domains,
with the locks and condition variables of `Std.Sync`. With `-g`,
backtraces name Lean source lines.

## Limitations

`LEAN-SEMANTIC-DIFFERENCES.md` lists the cases in which a program behaves
differently from one built by Lean's own compiler, such as the order in
which modules are initialised.

### Performance

Programs that build trees and do not update arrays were measured at
about half to three quarters of the processor time of Lean's own
executables.

- **No reference counts.** Lean code that relies on a destructive update
  of anything other than an array, such as building a string in place,
  copies instead, and can take quadratic time.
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
- **Arrays** are immutable trees (see "No reference counts" in
  `LEAN-SEMANTIC-DIFFERENCES.md`). No operation takes quadratic time. A
  read was measured at about 3 times Lean's cost, an update of an
  unshared array at about 40 times and a `swap` at about 100 times. An
  update of a shared array costs less than in Lean, which copies the
  array.
- **`ShareCommon.shareCommon` returns its argument** (see "Object
  identity" in `LEAN-SEMANTIC-DIFFERENCES.md`).
- **Deep recursion is slow**: OxCaml's collector scans the whole stack at
  each minor collection. The main stack is 8 MiB by default (1 GiB in
  Lean). Non-tail recursion deeper than a few hundred thousand frames
  needs a larger stack (`ulimit -s`, and
  `OCAMLRUNPARAM=Xmain_stack_size=...`).
- **Conversion of large numbers to decimal** is quadratic. It was
  measured at about 60 times slower than Lean's for a number of about
  850,000 digits, and is worse beyond.

### Importing all of `Lean`

A program that contains `import Lean` is linked with about 1,570 modules
of Lean's library, however few it uses. The first build takes about an
hour and up to 18 GB of memory. Where possible, import the modules that
the program uses (`import Lean.Data.Json`): the program then builds in a
minute or two.

Such a program runs, as does one that contains `import Lake`, until it
reaches code that needs Lean's kernel, its interpreter, `.olean` files or
the elaborator (`importModules`, `Environment.addDecl`, `Meta.isDefEq`).

### Not supported

- **Lean's elaborator, kernel and interpreter** (hence no metaprogramming
  at run time), compacted regions, and the asynchronous IO of
  `Std.Internal`, with `Std.Async` and `Std.Http`.
- **`instantiateMVars`, `instantiateLevelMVars`,
  `Std.Net.interfaceAddresses`** and the primitive of
  `Init.Data.Nat.Big`. A call to one of these in a module of Lean's
  libraries fails when it is reached.
- **`Init.Data.Nat.BigRuntime`** is not compiled, and a module that
  refers to one of its declarations is rejected. An `@[extern]` function
  of the program with the C name of one of its functions
  (`lean_nat_big_add`) is a missing primitive, unless the runtime
  implements it itself (`lean_nat_pow`).
- **Registrations made by Lean modules that the program does not
  import**, such as those of Lean's own parser.
- **Lean packages with C code** written against `lean.h`: Lean objects
  are OxCaml values here. A C function of the program cannot have a name
  that starts with `lean_`, which is taken for a primitive of Lean's
  runtime.
- **Generated build rules.** No Dune or Lake support generates the rules
  of `LEAN-BUILD-RULES.md`, and no prebuilt Lean library is shipped.
- **`.lcnf` files written or modified manually.** Such a file is not
  fully checked, and no interface is checked against it.

### Rejected modules

- **Casts.** A cast between two types that OxCaml does not represent in
  the same way is rejected, and so is an `unsafeCast` between two types
  that cannot be compared (see "Casts" in
  `LEAN-SEMANTIC-DIFFERENCES.md`). To compile such a module:
  - replace the cast by a function that converts the value;
  - or, for a value that is only stored and read back at its own type,
    cast it to an opaque type such as `NonScalar`;
  - or compile the module with `-lean-allow-unsafe-casts`, if the two
    types are known to have the same representation in OxCaml.
- **Proofs that are not genuine.** A cast by a hypothesis is accepted, so
  every proof of a program must be genuine. A module is rejected if one
  of its declarations that has code, or a declaration of the program
  that it uses, depends on `sorry` or on an axiom other than Lean's three
  standard axioms. A proof by `native_decide` declares one, and so does a
  proof by `bv_decide` that simplification alone does not finish. A
  module is also rejected for a reference to the definition
  `f._unsafe_rec` of another function, for a declaration that takes a
  name of that form, which is reserved for the definition that Lean
  makes, and for a declaration with the attribute `[init f]` or
  `[builtin_init f]` that is not an opaque constant. Lean's libraries
  and proofs in `unsafe` code are not examined. See "The proofs of a
  program" in `LEAN-SEMANTIC-DIFFERENCES.md`. Each message states the
  remedy, and `-lean-allow-unsafe-casts` accepts the module.
- **Names that Lean's compiler makes.** A constant whose name has a
  component such as `_redArg`, `_lam_0`, `_closed_0`, `_boxed`, `_at_` or
  `spec_0` is rejected: rename it. "Compilation" in
  `LEAN-SEMANTIC-DIFFERENCES.md` lists the forms.
- **Initialisers.** A module is rejected if it has both an initialiser
  with `[init]` and one with `[builtin_init]`, or if the order in which
  Lean ran its initialisers cannot be recovered. Declare the initialisers
  with `initialize`, each in a separate command, and put those of the two
  kinds in separate modules. "Compilation" in
  `LEAN-SEMANTIC-DIFFERENCES.md` lists the rejected forms.
- **A function with more than 126 parameters.** The error names the
  function.
- **A structure or constructor with a scalar field and 255 or more fields
  that are not scalars.** The error names the type. The scalar fields are
  those of type `UInt8`, `UInt16`, `UInt32`, `UInt64`, `USize`, `Float`,
  `Float32`, `Char` or `Bool`, of a signed integer type of fixed width,
  or of another enumeration. Types and proofs do not count.
- **A very long or deeply nested declaration** can exhaust the stack of
  the compiler, which stops with `Fatal error: exception Stack overflow`.
  A `do` block of 2000 statements does so with a stack of 8 MB. Raise the
  limit on the stack (`ulimit -s`) and compile again.

### Constructor indices

The compiler needs the type of each value whose constructor index is
computed (`T.ctorIdx`, which derived instances also use). It takes the
type from a rerun of Lean's compiler passes, and rejects a declaration
for which the rerun does not give the code that Lean compiled. The error
states the location and the cause. The causes that have a remedy are:

- **"takes the constructor indices of two types at one call".** Lean
  merged the code that computes the indices of values of two types, and
  the compiler could not compile the declaration from the rerun, which
  keeps the two apart. Compute each index in a separate function, such as
  `@[noinline] def index (s : Shape) : Nat := s.ctorIdx`.
- **"which Lean represents as the only field of the structure".** Take
  the field first, as in `x.val.ctorIdx`.
- **"uses getObjTagNat as a function".** Write
  `apply (fun x => getObjTagNat x) x`, not `apply getObjTagNat x`.
- **"does not give the code that Lean stored".** The rerun uses Lean's
  default compiler options, and the attributes as they are at the end of
  the module. Remove an option that changes what Lean inlines
  (`set_option compiler.small 0`) from the declaration. Give
  `never_extract` where a function is defined, not in a later
  `attribute` command. A declaration into which Lean inlined merged code
  of the first kind, and a module compiled with compiler passes of its
  own (`@[cpass]`), are rejected with this message too.

A program cannot call `getObjTagNat` itself at a type variable, or on a
`Nat`, an `Int`, a `String`, an array, a `Thunk`, a `Task`, a
floating-point number or a fixed-width integer. It cannot take the
constructor index of a value that it cast from another inductive type,
or whose type a proof of equality rewrites (`h ▸ x`) in an alternative
of a match that cannot run.

### Module names

The unit of a module joins the components of its name with two
underscores, and must be an OxCaml module name. A module is rejected,
with an error that names it, unless its name follows these rules:

- Each component consists of ASCII letters, digits, underscores and
  apostrophes. The first component starts with a letter. A later
  component may start with a digit: `Year/2022.lean` is the module
  `Year.2022`, which another module imports as `Year.«2022»`.
- No component starts or ends with an underscore, or contains two
  consecutive underscores.
- The name does not differ from that of another module only in the case
  of letters. A compilation makes the check among the modules that it
  loads (with the Lean directory, those whose units it needs). A link
  does not make it.
- The unit does not have the name of a unit of OxCaml's libraries or of
  the Lean runtime (`Stdlib`, `Unix`, `Obj`, `Lean_...`).
- The first component is not that of a module of the Lean toolchain
  (`Init`, `Std`, `Lean`, `Lake`, `LakeMain`, `Leanc`, `LeanChecker`,
  `LeanExport`, `LeanIR`) or of the exporter (`LcnfInterface`,
  `LcnfExport`), with a first letter of either case.

### Archives, packs and plugins

The driver adds the libraries that Lean code needs, and the entry point
that runs a Lean `main`, when it links an executable, or an object file
with `-output-obj`. With `-a`, `-pack` or `-shared`, units compiled from
Lean are treated as other units are. Lean modules compiled with the same
`-for-pack` can import each other.

At a link, the driver looks for units compiled from Lean inside archives
and packs too, and adds the same libraries for them. A program does not
run a Lean `main` contained in an archive or a pack.

### The Lean directory is a cache for interactive use

The Lean directory is not protected against commands that run at the same
time: a build that runs commands in parallel uses `-lean-library`. Remove
the directory, or name another with `-lean-dir`:

- after an interrupted command, which can leave it inconsistent;
- after two commands have run in it at the same time, even if both
  succeeded;
- if the record `.lean-user` of a user module has been lost. The driver
  then takes the module for one of Lean's libraries, and a later link can
  use the code of an earlier compilation of it;
- after a change of the options with which the units of Lean's libraries
  are compiled (`-O2`, `-g`, `-opaque`, `-lean-stub-missing-externs`, but
  not `-for-pack`, which does not apply to them). The directory does not
  record them.

A command that compiles a Lean file rejects a directory, or a library,
that was filled by another compiler executable, or with another version
of Lean, of the runtime, of the exporter or of the format of `.cmx`
files. A link that reads such a library rejects it. No link checks the
directory.

After a module is compiled again, compile again the modules that import
it, directly or indirectly: Lean inlines code of a module into its
importers, and the `.cmi` and `.cmx` files of its unit need not change
when that code changes. A compilation or a link that finds another
compilation of an imported user module than the one that a record names,
an unfinished one, or a file that its compilation did not write, fails
with an error that names the module to compile again. After a compilation
of a module in which Lean fails, Lean rejects each module that imports it
(`unknown module prefix`) until it is compiled again.

Where the code of a module names the unit of an imported user module,
OxCaml must find the `.cmx` file that the last compilation of that module
wrote, and must not find a `.cmi` file of another compilation, in the
current directory or in a directory that `-I` names first. The
compilation fails otherwise. It also fails if the `.cmi` file that OxCaml
finds for a unit of Lean's libraries that the module needs is neither
the file of the Lean directory or library nor a copy of it. A symbolic
link to that file is accepted, even before the file exists.

If a compiled file of a unit of Lean's libraries is missing from the
directory, the driver compiles that unit again, with the units of the
directory that depend on it. The user's units that were compiled against
the earlier files must then be compiled again: the link rejects them
until they are.

## Compiling under a build system

The files that a command writes in the Lean directory depend on those
left by earlier commands, so a build system in which each rule declares
the files that it reads and writes cannot use it. With `-lean-library`,
the modules of Lean's libraries come from a library that is made once
(`-lean-make-library`), and every other command reads and writes only
files that its command line and `OCAMLPARAM` determine.
The compilation of the module `A.B` to the output prefix `P`, in the
directory `O`, writes `O/A/B.olean`, `P.lcnf`, `P.mli`, `P.lean-deps`,
`P.lean-user`, `P.cmi`, `P.cmx` and `P.o`. With `-lean-module`, it also
writes `O/A/B.olean.server`, `O/A/B.olean.private`, `O/A/B.ir` and
`O/A/B.ir.sig`.

`LEAN-BUILD-RULES.md` is the contract for the author of build rules: the
files that each command reads and writes, where it looks for them, and
when it fails.

### What is not checked

A link compares the compilations of the units compiled from Lean that it
is given as `.cmx` files, and no others.

- **The units of an archive.** No record is read for them. Neither `-a`
  nor a link checks that they are the files that one compilation wrote:
  the link does not compare a unit of an archive with the compilation
  that another unit needs, nor two units of archives with each other. The
  rule for a module must therefore run again when a file of any module
  that it imports, directly or indirectly, changes.
- **The units of a pack or of a plugin.** `ocamlopt -pack` and
  `ocamlopt -shared` read no record of their members, and a link reads
  none for a pack. Link the loose `.cmx` files first, or do not pack
  units compiled from Lean.
- **An OxCaml unit in the place of a unit compiled from Lean.** The link
  rejects one only if it is given as a `.cmx` file and a `.cmx` file
  compiled from Lean needs it. It does not find one in an archive or a
  pack, one that only a unit of an archive or of a pack needs, or one
  with the name and the interface of a unit of Lean's libraries. OxCaml's
  own checks compare interfaces, which can hide the layout of a type.
- **That OxCaml finds the `.cmx` file of a module that a file needs**,
  with `-lean-library`. The unit is otherwise compiled without that
  file, and its record still names the compilation of that module.
- **A record cut short after its line `compilation`**, through damage
  from outside. It is read as complete.
- **A record removed from the Lean directory** (see "The Lean directory
  is a cache for interactive use").
- **An argument of `-leanopt` that changes the files that Lean reads or
  writes**, with `-lean-allow-unsupported-options`. With `--setup=FILE`,
  which names the `.olean` file of each import, or `--deps`, which makes
  Lean write no `.olean` file, the record of a unit does not identify the
  code that the unit contains. A program can then contain code of two
  compilations of a module. Every argument of the form `-Dname=value` is
  passed to Lean.
