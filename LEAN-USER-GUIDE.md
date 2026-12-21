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
which it was compiled, and the link rejects any other version.

## What you need

- A Lean 4 toolchain. The `lean` command is found in `PATH`, or can be
  specified with `-lean <command>`.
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
| structure with one field at run time | the type of that field, or an abstract type (see "Type variables" below) |
| `List α`, `Option α`, `α × β` | `'a list`, `'a option`, `'a * 'b` |
| `Bool`, `Unit`, `String` | `bool`, `unit`, `string` |
| `Nat`, `Int` | `Lean_types.Nat.t`, `Lean_types.Int.t` (arbitrary precision) |
| `Array α` | `'a Lean_types.Array.t` |
| `Float`, `UInt64`, ... | `float`, `int64`, ... |
| `IO α` | `unit -> ('a, io_error) result` |
| `Std.HashMap α β` | `('a, 'b) Std__Data__DHashMap__RawDef.std_dhash_map_raw` |
| `IO.Ref α` | `(unit, 'a) Init__System__ST.st_ref` |
| a type OxCaml cannot express | an abstract type or `Lean_value.t` |

**Fields.** A field that is a proof or a type is not part of the record or
of the constructor. A field that Lean stores unboxed has an unboxed type:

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

is `{ name : string; age : Lean_types.Nat.t; score : float#; tall : int# }`.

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

**Type variables.** An OxCaml type variable represents a Lean type
parameter only where the OxCaml type relates its occurrences as the Lean
type does. Otherwise OxCaml code could read a value at the wrong type
without using `Obj`. The interface therefore follows three rules.

- A declared type keeps all its type parameters. The type is abstract if
  its representation does not mention one of them, or mentions it only
  inside something that OxCaml cannot express. The structure
  `structure Tagged (α : Type) where n : Nat` is the abstract type
  `'a tagged`, not `Lean_types.Nat.t`, and `IO.Ref α` is abstract. OxCaml
  code obtains values of such a type from Lean functions and passes them
  back.
- A parameter that is a family of types, such as `β : α → Type` in
  `Std.DHashMap α β`, has an OxCaml type parameter. Where the family is
  constant, the argument is the value of the family, so `Std.HashMap α β`
  keeps `β`. For any other family, the argument is `Lean_value.t`, and so
  are the values whose types the family determines: `Std.DHashMap.get?`
  returns `Lean_value.t option`.
- In the type of a value, a type variable that also occurs in a part of
  the Lean type that OxCaml cannot express is `Lean_value.t` throughout.
  If `Vec α n` is a type indexed by its length,
  `def head : Vec α (n + 1) → α` is
  `unit -> Lean_types.Nat.t -> Lean_value.t -> Lean_value.t`. An instance
  whose type loses a variable in this way is not exported.

An OxCaml type has no parameter for a parameter of a Lean type that is a
value, such as `n` in `Vector α n`. The parameter is dropped where the
representation of the type does not depend on it. This is the case for
`Fin n` and `Vector α n`, and for a structure whose fields mention `n` only
in proofs or in such types. Where the representation depends on the
parameter, the type is not declared, and its values are `Lean_value.t`. The
exporter decides this conservatively. It also treats a type in this way
where the parameter occurs in a part of the type of a field that OxCaml
cannot express, even if that part is erased at run time or does not
determine what is stored. `Std.ExtHashMap α β` is such a type: its field is
a quotient by a relation that names the instances. A structure with the
field `pred : (if b then Nat else String) → Prop` is another. With

```lean
structure Choice (b : Bool) (α β : Type) where
  item : if b then α else β
  tag : String
```

`Choice true α β` and `Choice false α β` are both `Lean_value.t`, and so
are `α` and `β` in the type of a function that takes or returns one. A
structure of this kind with one field at run time, which would otherwise be
the type of that field, is the type of the field for the arguments given:
if `Single k` has the only field `payload : k.Payload`, then `Single .num`
is the type of `Kind.num.Payload`.

A value of type `Lean_value.t` that comes from Lean code may only be passed
back to Lean code where Lean expects a value of the same Lean type.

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
- `D/U.lcnf`, `D/U.mli`, `D/U.lean-main` and `D/U.lean-deps`, written by the
  exporter;
- `D/U.lean-user`, which records the digests of `P.cmx` and `P.o`, and how to
  run the module's `main`.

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
with constructors and pattern-match on it, and OxCaml closures can be
passed where Lean expects functions.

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
| `-lean-deps` | print the imports of each `.lean` file, and do nothing else |
| `-lean-module` | with `-lean-library`: the file starts with `module` |

Given `-lean-root . Render/Vec3.lean`, the file is the module
`Render.Vec3`. The default root is the directory of the file.

A module that calls a primitive of Lean's runtime that the OxCaml runtime
lacks is rejected. A primitive of Lean's runtime is a C function whose
name starts with `lean_`, or a function of the C mathematical library. The
error names the primitive and the declaration that calls it. A call to any
other `@[extern]` function is compiled as a call to a C function of the
same name. As with Lean's own compiler, the program then links only if it
is linked with a definition of that function. A module that contains a
construct that the translator does not support is also rejected.

With `-lean-stub-missing-externs`, such a module compiles, and the program
fails only if it reaches that code. Every `@[extern]` function that the
runtime lacks is then compiled in this way, including a C function of the
program. Each unsupported construct is reported by warning 223
(`lean-unsupported`), which is enabled by default. `-w -223` disables the
warning, and `-warn-error +223` makes it an error.

The modules of Lean's libraries are treated differently. In these modules,
a call to a primitive that the runtime lacks always compiles, and nothing
is reported, so that a program can import the module. The program fails
only if it reaches the call. The message then names the primitive and the
declaration that calls it.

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
`-align-loops` are on. An option given on the command line, or its `-no-`
form, replaces the default for that option. A setting in `OCAMLPARAM` does
not. `-O3` is recommended.

The options that change how OxCaml source is read apply only to the OxCaml
files of a command. The interface generated for a Lean module, and the
entry point generated for its `main`, are compiled without `-open`,
`-open-cmi`, `-open-global`, `-bind`, `-nopervasives`, `-pp`, `-ppx` and
`-unboxed-types`, and with warnings disabled.

## Compiling under a build system

The Lean directory is a cache: the files that one command writes there
depend on those left by earlier commands. A build system such as Dune, in
which each action declares the files that it reads and writes, cannot use
it. With `-lean-library`, the modules of Lean's libraries are instead taken
from a library built once, and each command writes only files determined
by its command line. Below, `P` is the output prefix of a Lean file (as for
an `.ml` file), `O` the directory of `P`, `U` the unit and `A/B` the path
of the module `A.B`.

**Make a library, once.**

```
ocamlopt -O3 -lean-make-library lean_lib -lean-modules Init
```

This command writes the directory `lean_lib` and nothing else. The
directory must either not exist or be empty. The command writes into it:

- for each module named, and each module that they import at run time
  (not with `meta import`), directly or indirectly: `U.lcnf`, `U.mli`,
  `U.lean-main`, `U.lean-deps`, `U.cmi`, `U.cmx` and `U.o`;
- the archive `lean_lib.cmxa` and `lean_lib.a`;
- `LcnfInterface.olean`, `LcnfExport/*.olean`, `VERSION`, `ORDER`,
  `LIBRARY` and `MADE-BY-OCAMLOPT`;
- last, `COMPLETE`.

The units are compiled with the options given (`-O3`, `-g`, ...), except
`-for-pack`. The options and modes that are rejected for a Lean file (see
"Limitations") are rejected here too, before the directory is created.
Files given with `-impl` or `-intf` are ignored. A library is never
changed afterwards. If the command fails, remove the directory before
running the command again. A module whose imports are all in the library
can only use modules of the library, so `-lean-modules Init` provides a
library for every Lean file that imports nothing explicitly.
The units are compiled one after another: for `Init` (687 units) at `-O3`,
this took 24 minutes on a Linux x86-64 machine.

**Compile a module against it.**

```
ocamlopt -O3 -c -lean-library lean_lib [-I dir]... [-lean-root R] \
  [-o P.cmx] Foo.lean
```

On every successful run, this command writes these eight files:
`O/A/B.olean`, `P.lcnf`, `P.mli`, `P.lean-deps`, `P.lean-user`, `P.cmi`,
`P.cmx` and `P.o`. It also writes the files that other options request
(`P.cmti` with `-bin-annot`, `P.s` with `-S`; see below). Any other file is
written to a temporary directory, which is removed. The base name of `P`
must be `U`, or `U` with a lower-case first letter, in which case the seven
files at `P` have that name (see "The names of the files of a unit").

For a file that starts with `module` (Lean's module system), Lean writes
four more files, which a module that imports it needs:
`O/A/B.olean.server`, `O/A/B.olean.private`, `O/A/B.ir` and
`O/A/B.ir.sig`. Compile such a file with `-lean-module`, which declares
these four files as outputs too. Without `-lean-module`, they are not
outputs.

The command reads `Foo.lean`, the library, and the outputs of each user
module that `Foo` imports at run time, directly or indirectly. It looks for
these outputs, under either name, in `O` and in the directories that OxCaml
searches, as given by its load path: the current directory unless `-nocwd`
is given, the directories of `OCAMLPARAM` and `-I`, the standard library,
and the directories of `-H`.

The command fails in these cases:

- The file starts with `module` and `-lean-module` is missing, or
  `-lean-module` is given for a file that does not start with `module`.
- `-lean-module` is not given, and one of the four extra files already
  exists. The command then fails before writing anything, and leaves the
  file in place.
- `Foo` needs a module that is in none of the searched directories. The
  error names the module.
- A module that `Foo` imports directly, or whose code `Foo` uses, is
  compiled in two of the searched directories, since Lean and OxCaml could
  take different ones. Modules that `Foo` imports only through others are
  not checked.

The directories that the command adds to the search path for one Lean file
are not searched for the next Lean file of the same command. Commands for
different modules can run at the same time.

The rule for `Foo` must depend on the outputs of each user module that
`Foo` imports, directly or indirectly, so that the rule is run again when
one of them changes. This is needed because the compiler performs no checks
at link time beyond OxCaml's own consistency checks. `-opaque` disables the
checks on implementations, but not those on interfaces.

The files of one module form one set, which the build system must write
and remove together, because the compiler does not check that the `.olean`
file of an imported module is the one written with the module's other
files. An `.olean` file left by an earlier compilation, or written by Lean
alone, is used without any check. The imports of a unit are not recorded
either. If Lean inlined everything that a module uses from an import, the
unit contains nothing of that import. Linking with a newer version of the
import is then not rejected, with or without `-opaque`.

**Link.**

```
ocamlopt -lean-library lean_lib [-I dir]... Foo.cmx main.cmx -o prog
```

This command writes only `prog`, which must not be in the library. It
reads the objects given, the files `P.o` and `P.lean-user` beside each `.cmx`
file made from Lean, and the library. The objects are found as the linker
finds them. An object that the same command compiles from a Lean file is
passed to the linker by an explicit path. An object that it compiles from
an OxCaml file is looked for as OxCaml does, so with `-nocwd`, name that
OxCaml file with `./`.

The entry point that runs a Lean `main` is compiled in a temporary
directory, as an OxCaml client of the last unit given. It reads the
`P.cmi` of that unit, looking in the directory of the unit's `.cmx` before
any other.

A `.cmx` file is a unit made from Lean if it is not a pack and it imports
the interface of the runtime's module `Lean_from_lcnf`, with the digest
that the `lean_runtime` archive of the link records for that interface.
`Lean_from_lcnf` is a module name of the
runtime, and the compilation of a Lean file rejects a module of the project
with that name. The `P.lean-user` file beside such a `.cmx` contains the digests
of `P.cmx` and `P.o`. The link fails if `P.lean-user` is missing, or if those
digests are not those of the files given. It also fails, naming both
files, if one `.cmx` given was compiled against another version of the
unit of another `.cmx` given.

`ocamlopt -lean-library lean_lib Foo.lean main.ml -o prog` compiles and
links in one command.

**Link against an archive.**

```
ocamlopt -a P1.cmx P2.cmx -o models.cmxa
ocamlopt -lean-library lean_lib [-I dir]... models.cmxa main.cmx -o prog
```

The first command makes an archive of units made from Lean as it does for
other units. The driver adds nothing to it, and the command needs neither
`-lean-library` nor the records `P.lean-user`. It reads `P.cmx` and `P.o`, and
writes `models.cmxa` and `models.a`.

A link examines the units of each `.cmxa` file that it is given. A unit of
an archive is a unit made from Lean by the same test as a `.cmx` file: it
is not a pack, and it imports the interface of the runtime's
`Lean_from_lcnf`. If one of the archives contains such a unit, the link
adds what Lean code needs, as it does when one of the files is a `.cmx`
file made from Lean: `unix.cmxa`, `lean_runtime.cmxa`, the archive
`lean_lib.cmxa` of the library, and the size of fiber stacks.

The driver does not add a library that the command gives. A library is
given by a file of its name (`unix.cmxa`, `lean_runtime.cmxa`,
`lean_lib.cmxa`) in any directory, or by an archive of any name that
contains the unit `Unix`, the unit `Lean_runtime`, or a unit of Lean's
libraries, respectively. A unit of Lean's libraries is one named `Init`,
`Std` or `Lean`, or whose name starts with one of these names followed by
`__`. Each of the three libraries refers to those before it in the order
`unix`, `lean_runtime`, `lean_lib`. A library that the driver adds is
therefore placed after the last of the given libraries that come before it
in that order. If none of these is given, it is placed before all the
files of the command.

The driver reads the library of `-lean-library` (or the Lean directory)
only if it needs it: when one of the files is a `.cmx` file made from
Lean, or when it adds `lean_lib.cmxa`. It then checks the library as
described above. A link that gives `lean_lib.cmxa` itself, and whose Lean
code is all in archives, therefore needs neither `-lean-library` nor Lean.
If such a link does not give `lean_lib.cmxa` and names neither a library
nor a Lean directory, the driver takes `lean_lib.cmxa` from `_lean` if
that directory exists, and otherwise adds no such archive: the linker then
reports the units that are missing.

The driver reads no record for a unit of an archive, since the records are
not in the archive. Two things follow. Nothing checks that the archive
contains the files that the compilations wrote, beyond OxCaml's own
consistency checks. The driver does not run a Lean `main` that is in an
archive, since the record of a unit is what describes how to run its
`main`: give the unit whose `main` is to be run last, as a `.cmx` file.

**Give the search path as manifests.** A build system can name the files
that a command may read with `-I-manifest`, `-H-manifest` and `-H-file`,
where `-I` and `-H` name directories (see `ocamlopt -help`). A compilation
of a Lean file and a link accept these options. The command that makes a
library rejects the first two.

When a compilation against a library has one of these options, the user's
modules that `Foo` imports are found through the entries of the manifests,
and in no directory: `O` and the directories of `-I` and `-H` are not
searched for them. For each user module `A.B`, of unit `U`, that `Foo`
imports directly or indirectly, the manifests list these files:

- `A.B.olean`, under the name of the module followed by `.olean`. For a
  module compiled with `-lean-module`, they also list `A.B.olean.server`,
  `A.B.olean.private`, `A.B.ir` and `A.B.ir.sig`.
- `U.lean-deps`, `U.lcnf`, `U.cmi` and `U.cmx`, under either name of the files
  of the unit.

Only the name of an entry matters: the file itself can have any name and be
in any directory. Lean reads the files of the first group, the exporter and
the driver read `U.lean-deps` and `U.lcnf`, and OxCaml reads `U.cmi` and
`U.cmx`. A compilation reads neither `U.mli`, `U.lean-user` nor `U.o`. The
driver creates a temporary directory of symbolic links to the files that
the manifests list under the names of the first group and as `U.lean-deps` and
`U.lcnf`. Lean, the exporter and the driver look for the user's modules
there, and then in the library. Each link points to the file that OxCaml
uses for the name. Lean and OxCaml therefore read the same compilation of a
module, provided that the entries for the module name the files of one
compilation. The command fails in these cases:

- A manifest lists `A.B.olean`, and no manifest lists `U.lean-deps`, `U.lcnf`
  or `U.cmi`.
- A manifest lists `A.B.olean`, no manifest lists `U.cmx`, and OxCaml finds
  `U.cmx` in a directory that it searches.
- `Foo` imports a module that no manifest lists. Lean then reports that the
  module does not exist, even if its files are in `O` or in a directory of
  `-I`.

The check for a module that is compiled in two of the searched directories
does not apply to manifests: the entry that OxCaml uses for a name is the
one that Lean uses. The modules below one root need not be compiled into
the same output directory either.

As for an OxCaml file, the entries of `-I-manifest` are for the modules
that `Foo` imports itself, and those of `-H-manifest` and `-H-file` are
for the modules that these need. Any of the files above can be listed by a
hidden entry. Lean has a single search path, so the driver does not check
that a module that `Foo` imports itself is listed by a visible entry. The
same holds for the directories of `-H`.

Without `-lean-library`, Lean reads the user's modules from the Lean
directory, and the manifests are only used by OxCaml, for the `.cmi` and
`.cmx` files of their units.

In a link, a `.cmx` file made from Lean can be given by a path or by a name
that a manifest lists. The driver reads `P.o` with it, and `P.lean-user` with
`-lean-library`. As the linker does for `P.o`, it expects both beside the
`.cmx` file. If a manifest names the `.cmx` file by a path that does not
end in `.cmx`, both are instead looked up as the `.cmx` file was, under the
same name with the extensions `.o` and `.lean-user`. The manifest must then
list them. The entry point that runs a Lean `main` is OxCaml code that
names the last unit, so the `.cmi` file of that unit must be beside its
`.cmx` file or be listed by a visible entry.

**Ask what a Lean file imports.**

```
ocamlopt -lean-deps [-lean-root R] Foo.lean Bar.lean ...
```

This command writes no files. It prints one line for each file, in the
format of `ocamldep -modules`: the file, a colon, and the Lean modules that
the file imports directly.

- A space in the name of the file is preceded by a backslash, as
  `ocamldep` writes it.
- The modules are listed in order, each once. `Init` is among them unless
  the file starts with `prelude`.
- A component of a name that is not an identifier is quoted, as in
  `«-lean-module»`. However, `«module»` is printed as `module`, although
  an import would have to quote it.
- For a file that starts with `module`, the modules are preceded by
  `-lean-module`, the option with which the file is compiled.

For instance:

```
Foo.lean: Init Bar
Bar.lean: -lean-module Init Std.Data.HashMap
```

The command reads the files but parses only their headers, with Lean's own
parser, so the imported modules need not have been compiled. A build
system can therefore run it first, to find the order in which to compile
the modules and which of them to compile with `-lean-module`. The module
`A.B` is a user module if it is the file `R/A/B.lean`. Otherwise it must be
in the library.

A Dune project could use the following rules (with
`(using directory-targets 0.1)` in its `dune-project`):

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
 (deps Foo.cmx Foo.o Foo.lean-user main.cmx main.o lean_lib)
 (action
  (run %{ocamlopt} -lean-library lean_lib Foo.cmx main.cmx -o prog)))
```

With `-bin-annot`, compiling a module also writes `P.cmti` for its
interface, as for an OxCaml file. The files written because of such
options (`-bin-annot`, `-S`, dumps) are outputs too. The command checks,
with symbolic links resolved, that none of its outputs is in the library.
This check covers the files of the unit, `P.cmt`, `P.cmti`, `P.s` under
`-S` and the files beside the `.olean` file, but not dumps. An output that
already exists is replaced, not written through. The command rejects the
following, which it could not check or pass to Lean:

- an output path with a `..` component;
- a searched directory whose name contains a colon.

Building against a library has two limitations.

- A library is made from modules that Lean finds in its own toolchain.
  When the library is made, `LEAN_PATH` is set to the library alone. When
  a module is compiled, `LEAN_PATH` is set to the directories of the
  command: the output directory, those of OxCaml's load path as above, and
  the library. The modules of a Lean package located elsewhere can
  therefore be neither put in a library nor imported.
- All the modules below one root, such as `Pkg.A` and `Pkg.B`, must be
  compiled into the same output directory. Lean looks for the modules of a
  root in the first directory that contains a directory of that name.

The rule for a module that imports `Foo` lists the eight files of `Foo`
among its `deps`. If `Foo.lean` starts with `module` (its line in the
output of `-lean-deps` has `-lean-module` after the colon), the rule for
`Foo` also has the targets `Foo.olean.server`, `Foo.olean.private`,
`Foo.ir` and `Foo.ir.sig`, and passes `-lean-module`. When the last unit
linked is a Lean module with a `main` (for example, `Foo.cmx` alone), the
link also depends on the `.cmi` of that module.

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
  time. A string is an OxCaml string, which does not record its number of
  characters. `String.length` therefore counts them at each call, in time
  proportional to the size of the string, where Lean reads a stored
  number. A loop that asks for the length of the same long string at each
  iteration (`while i < s.length`) takes quadratic time. Compute the
  length once before the loop, or use `String.utf8ByteSize`, which takes
  constant time.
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
- **The first build is slow**: a minute or two to compile the modules of
  Lean's library that a program uses.
- **Initialisation order.** As with OxCaml units, Lean modules are
  initialised in the order in which their units are linked: first the
  modules of Lean's libraries, in a fixed order, then the program's own
  modules in command-line order. A module is always initialised after
  those of its imports, direct or indirect, that it refers to or that have
  `initialize` declarations. Lean itself initialises the imports of each
  module in the order in which they are written. Two modules, neither of
  which imports the other, may therefore be initialised here in the
  opposite order from Lean.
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
  `Std.Net.interfaceAddresses`, and the primitives of `Init.Data.Nat.Big`
  and `Init.Data.Nat.BigRuntime`, Lean's own implementation of big
  numbers, which no other module imports. As with any primitive that the
  runtime lacks, a call to one of these in a module of Lean's libraries
  fails only when it is reached (see "Options"). Programs that depend on
  registrations made by Lean modules that they do not import (Lean's own
  parser, for example) do not work.
- **Interfaces are approximate**: types that OxCaml cannot express become
  abstract types or `Lean_value.t`. OxCaml code that uses a Lean module is
  type-checked against the OxCaml translation of its Lean types, and
  nothing more. The propositions in Lean types (the bound of a `Fin n`, the
  property of a subtype `{ x // p x }`, the invariants of a structure) are
  not checked. Values of abstract types or of `Lean_value.t` must come from
  Lean code. A value of type `Lean_value.t` must be passed back only where
  Lean expects a value of the same Lean type. A value of type `unit` that
  Lean code gives to OxCaml code is not always `()`. Where the Lean type is
  a type, a proof or the state of the world of an `IO` action, the value is
  one that OxCaml code must ignore. It must not be compared, hashed or
  serialised (see "Erased values" in `LEAN-SEMANTIC-DIFFERENCES.md`). A
  string passed to Lean code must be valid UTF-8, including a string in a
  field or returned as the result of a function.
- **Use `Lean_types` and `Lean_program`, not the runtime's other
  modules.** The modules called by compiled Lean code (`Lean_runtime`,
  `Lean_array` and others) are installed beside `Lean_types`,
  and OxCaml code can refer to them. They are not an interface for OxCaml code. Their functions do not
  check their arguments, and misuse can break invariants on which Lean
  code relies. Generated interfaces also name `Lean_value.t`, the type
  that the runtime gives to a Lean value of any type.
- **A constructor index whose type is lost.** A constructor index
  (`T.ctorIdx`, which derived instances also use) is rejected at compile
  time if the type of the value is no longer known in the compiled code.
  This happens, for example, when the type comes from a type parameter
  that only an instance argument determines. The error message states the
  location. Compute the index in a `@[noinline]` function whose parameter
  has the inductive type.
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
  - two modules whose names differ only in the case of letters, in one
    program, since their files would have the same names on a file system
    that does not distinguish case;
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
  generates the rules. A library is compiled by one process, one unit
  after another, and no prebuilt Lean library is shipped.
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
  If a unit of Lean's libraries in the directory has lost one of its
  files, the driver therefore compiles it again, together with every unit
  of the directory that depends on it. The user's units that were compiled
  against the earlier files must then be compiled again too, and the link
  rejects them until they are. As with `-lean-library`, a unit keeps no
  trace of an import if Lean inlined everything that the module uses from
  it. Linking that unit with a newer version of the import is then not
  rejected, so compile again the modules that import a module that has
  changed. Builds that must be exact should use `-lean-library`.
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
