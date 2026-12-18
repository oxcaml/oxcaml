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
  Lean_types.Program.start ();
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
added to the include path of the OxCaml files that follow the Lean files on
the same command line. They are not added to the include path of the other
Lean files.

As with OxCaml sources, files can be compiled separately with `-c`:
`ocamlopt -c Hi.lean` produces `Hi.cmi`, `Hi.cmx` and `Hi.o`. An OxCaml
file compiled by a separate command needs `-I +lean_runtime -I _lean`.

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

## Using Lean definitions from OxCaml

Each Lean module has a generated interface, which is written to
`_lean/Foo.mli` and is worth reading:

| Lean | OxCaml |
|---|---|
| module `A.B.C` | unit `A__B__C` |
| `def fooBar`, `Shape.area` | `foo_bar`, `shape_area` |
| inductive type | variant type, constructors in the same order |
| structure | record |
| `List α`, `Option α`, `α × β` | `'a list`, `'a option`, `'a * 'b` |
| `Bool`, `Unit`, `String` | `bool`, `unit`, `string` |
| `Nat`, `Int` | `Lean_types.Nat.t`, `Lean_types.Int.t` (arbitrary precision) |
| `Array α` | `'a Lean_types.Array.t` |
| `Float`, `UInt64`, ... | `float`, `int64`, ... |
| `IO α` | `unit -> ('a, io_error) result` |
| a type OxCaml cannot express | an abstract type or `Obj.t` |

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
- `D/U.lcnf`, `D/U.mli`, `D/U.main` and `D/U.deps`, written by the
  exporter;
- `D/U.user`, which records the digests of `P.cmx` and `P.o`, and how to
  run the module's `main`.

The command never writes an `.mli` file anywhere else. The other files that
it writes in `D` (the units of Lean's library modules, `ORDER`, `LIBRARY`,
the archive and the record of versions) depend on the existing contents of
`D`.

Lean values are ordinary OxCaml heap values, managed by the OxCaml garbage
collector. A Lean list is an OxCaml list. OxCaml code can build Lean data
with constructors and pattern-match on it, and OxCaml closures can be
passed where Lean expects functions.

A program whose entry point is OxCaml code calls
`Lean_types.Program.start ()` once before running Lean code. A Lean `main`
can be called from OxCaml as `Foo.main args ()` (or `Foo.main ()`). An
OxCaml program that keeps its own process settings (its handler for
uncaught exceptions, its signal handling and its minor heap) calls
`Lean_types.Program.start_in_host ()` instead. If Lean code starts a
process before that call, for example in the initialiser of a Lean module,
it sets `SIGPIPE` to be ignored, as Lean does. The host can restore its own
setting after the call.

Once the main domain of the host has begun to exit, a Lean task can no
longer terminate the process. A function that the host registers with
`at_exit` must therefore not wait for a Lean task that may call
`IO.Process.exit` or panic, since the program would then wait
indefinitely. The same applies after the host catches an exception that
escaped from `Lean_types.Program.run`.

When a program consists of several Lean modules, list them on the command
line with imported modules first, as for OxCaml files.

## Options

| Option | Meaning |
|---|---|
| `-lean <command>` | the Lean executable (default `lean`) |
| `-leanopt <opt>` | pass an option to Lean |
| `-lean-dir <dir>` | where compiled library modules are kept (`_lean`) |
| `-lean-root <dir>` | the directory relative to which modules are named |
| `-lean-stub-missing-externs` | fail at run time, not at compile time |
| `-no-lean-task-fibers` | do not set the fiber stack size (link time only) |
| `-lean-library <dir>` | use a prebuilt library instead of `-lean-dir` |
| `-lean-make-library <dir>` | build such a library, and do nothing else |
| `-lean-modules <m1>,<m2>,...` | the modules of the library |
| `-lean-deps` | print the imports of each `.lean` file, and do nothing else |
| `-lean-module` | with `-lean-library`: the file starts with `module` |

Given `-lean-root . Render/Vec3.lean`, the file is the module
`Render.Vec3`. The default root is the directory of the file.

With `-lean-stub-missing-externs`, code that uses a Lean primitive missing
from the runtime, or an unsupported construct, still compiles. It fails
only if that code is run.

By default, the link makes fiber stacks as large as the main stack. Each
task of the pool then runs in a fiber, so a task that waits for another
does not occupy a domain, unless no fiber can be allocated. A dedicated
task runs in its own domain if one can be created, and is otherwise queued
in the pool. `-no-lean-task-fibers` leaves the size of fiber stacks as set
by other means (`OCAMLRUNPARAM`). Tasks then run in fibers only if that
size is as large as the main stack, and otherwise on the stacks of
domains. See `LEAN-SEMANTIC-DIFFERENCES.md`.

When one Lean file imports another, compile the imported file first, or
list it first on the command line.

Some settings are fixed for Lean files, regardless of the command line.
Floating-point operations are not fused (`-no-float-op-fusion`), so that
the results match Lean's. The backend passes enabled by
`-cfg-block-layout`, `-cfg-merge-blocks`, `-cfg-copy-propagation`,
`-cfg-value-propagation-float`, `-cfg-value-propagation-flow` and
`-align-loops` are on. `-O3` is recommended.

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
  `U.main`, `U.deps`, `U.cmi`, `U.cmx` and `U.o`;
- the archive `lean_lib.cmxa` and `lean_lib.a`;
- `LcnfInterface.olean`, `VERSION`, `ORDER`, `LIBRARY` and
  `MADE-BY-OCAMLOPT`;
- last, `COMPLETE`.

The units are compiled with the options given (`-O3`, `-g`, ...). A
library is never changed afterwards. If the command fails, remove the
directory before running the command again. A module whose imports are all
in the library can only use modules of the library, so `-lean-modules Init`
provides a library for every Lean file that imports nothing explicitly.
The units are compiled one after another: for `Init` (687 units) at `-O3`,
this took 24 minutes on a Linux x86-64 machine.

**Compile a module against it.**

```
ocamlopt -O3 -c -lean-library lean_lib [-I dir]... [-lean-root R] \
  [-o P.cmx] Foo.lean
```

On every successful run, this command writes these eight files:
`O/A/B.olean`, `P.lcnf`, `P.mli`, `P.deps`, `P.user`, `P.cmi`, `P.cmx` and
`P.o`. It also writes the files that other options request (`P.cmti` with
`-bin-annot`, `P.s` with `-S`; see below). Any other file is written to
a temporary directory, which is removed. The base name of `P` must be `U`.

For a file that starts with `module` (Lean's module system), Lean writes
four more files, which a module that imports it needs:
`O/A/B.olean.server`, `O/A/B.olean.private`, `O/A/B.ir` and
`O/A/B.ir.sig`. Compile such a file with `-lean-module`, which declares
these four files as outputs too. Without `-lean-module`, they are not
outputs.

The command reads `Foo.lean`, the library, and the outputs of each user
module that `Foo` imports at run time, directly or indirectly. It looks for
these outputs in `O` and in the directories that OxCaml searches, as given
by its load path: the current directory unless `-nocwd` is given, the
directories of `OCAMLPARAM` and `-I`, the standard library, and the
directories of `-H`.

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
reads the objects given, the files `P.o` and `P.user` beside each `.cmx`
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
the interface of the runtime's module `Lean_from_lcnf`, with the digest of
the `lean_from_lcnf.cmi` beside the `lean_runtime` archive that the link
uses (that file must exist). `Lean_from_lcnf` is a module name of the
runtime, and the compilation of a Lean file rejects a module of the project
with that name. The `P.user` file beside such a `.cmx` contains the digests
of `P.cmx` and `P.o`. The link fails if `P.user` is missing, or if those
digests are not those of the files given. It also fails, naming both
files, if one `.cmx` given was compiled against another version of the
unit of another `.cmx` given.

`ocamlopt -lean-library lean_lib Foo.lean main.ml -o prog` compiles and
links in one command.

**Ask what a Lean file imports.**

```
ocamlopt -lean-deps [-lean-root R] Foo.lean Bar.lean ...
```

This command writes no files. It prints one line for each file, in the
format of `ocamldep -modules`: the file, a colon, and the Lean modules that
the file imports directly.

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
 (targets Foo.olean Foo.lcnf Foo.mli Foo.deps Foo.user
          Foo.cmi Foo.cmx Foo.o)
 (deps Foo.lean lean_lib)
 (action (run %{ocamlopt} -O3 -c -lean-library lean_lib Foo.lean)))

(rule
 (targets prog)
 (deps Foo.cmx Foo.o Foo.user main.cmx main.o lean_lib)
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
- `-I-manifest` and `-H-manifest`;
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
  fixed-width integers, floats, JSON, formatting.
- **IO**: files, directories, standard streams, processes, environment,
  clocks, random numbers.
- **Parallelism**: Lean's `Task`s (`Task.spawn`, `IO.asTask`, `Task.map`,
  `bind`, promises, cancellation) run on OxCaml domains. The task code of
  the runtime is checked by OxCaml's `portable`/`contended` modes.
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
- **Deep recursion is slow.** Lean programs often recurse very deeply, and
  the OxCaml collector scans the whole stack at each minor collection. Such
  programs may also need a larger stack (`ulimit -s`, and
  `OCAMLRUNPARAM=Xmain_stack_size=...`).
- **Array-heavy code is slower** than Lean's. An update of one element
  copies a few small blocks, where Lean writes one word. `push` costs 3 to
  4 times as much as in Lean. `set!` costs about 7 times as much on a
  thousand elements, and 25 times as much on a million. Reads cost the same
  on small arrays and 2 to 3 times as much on large ones. Lean's `qsort`
  benchmark, which does little but swap elements, takes 5 times as long as
  when Lean compiles it.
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
  objects.
- **Not available**: Lean's elaborator, kernel and interpreter (hence no
  metaprogramming at run time), and the asynchronous IO of `Std.Internal`.
  Programs that depend on registrations made by Lean modules that they do
  not import (Lean's own parser, for example) do not work.
- **Interfaces are approximate**: types that OxCaml cannot express become
  abstract types or `Obj.t`. OxCaml code that uses a Lean module is
  type-checked against the OxCaml translation of its Lean types, and
  nothing more. The propositions in Lean types (the bound of a `Fin n`, the
  property of a subtype `{ x // p x }`, the invariants of a structure) are
  not checked. Values of abstract types or of `Obj.t` must come from Lean
  code. A string passed to Lean code must be valid UTF-8, including a
  string in a field or returned as the result of a function.
- **Use `Lean_types`, not the runtime's other modules.** The modules called
  by compiled Lean code (`Lean_runtime`, `Lean_share`, `Lean_array` and
  others) are installed beside `Lean_types`, and OxCaml code can refer to
  them. They are not an interface for OxCaml code. Their functions do not
  check their arguments, and misuse can break invariants on which Lean
  code relies.
- **A constructor index whose type is lost.** A constructor index
  (`T.ctorIdx`, which derived instances also use) is rejected at compile
  time if the type of the value is no longer known in the compiled code.
  This happens, for example, when the type comes from a type parameter
  that only an instance argument determines. The error message states the
  location. Compute the index in a `@[noinline]` function whose parameter
  has the inductive type.
- **Functions with more than 126 parameters** are rejected, with an error
  that names the function.
- **`.lcnf` files are the compiler's own.** The driver compiles the files
  written by the exporter. A file written or modified manually is not fully
  checked, and no interface is checked against it.
- **Build integration is basic**: a build system can use `-lean-library`
  (see "Compiling under a build system"), but no Dune or Lake support
  generates the rules. A library is compiled by one process, one unit
  after another, and no prebuilt Lean library is shipped.
- **The Lean directory is a cache for interactive use.** It is not safe
  for two compilers to use it at the same time. An interrupted command can
  leave it inconsistent, in which case remove it. The directory records
  the versions of Lean, of the Lean runtime and of the exporter, and the
  format of `.cmx` files. (That format stays the same across versions of
  the compiler that can read each other's files.) The driver rejects the
  directory when one of these changes. It does not record the options with
  which the units of Lean's libraries were compiled. After changing options
  such as `-O3`, `-g`, `-opaque`, `-for-pack` or
  `-lean-stub-missing-externs`, remove the directory or name another one
  with `-lean-dir`. Builds that must be exact should use `-lean-library`.
- **Only programs are linked with what Lean code needs.** The driver adds
  the libraries needed by Lean code, and the entry point that runs a Lean
  `main`, when it links an executable, or an object file with
  `-output-obj`. With `-a`, `-pack` or `-shared`, units made from Lean are
  treated like other units, as is a pack of them when it is linked. A
  program linked later with such an archive needs `unix.cmxa`,
  `lean_runtime.cmxa` and the archive `lean_lib.cmxa` of the Lean
  directory or library, given explicitly. The program does not run a Lean
  `main` contained in the archive.
- **Some options do not apply to Lean files**: `-i`, `-stop-after`,
  `-Oclassic` and targets other than native code are rejected. The backend
  passes with which Lean files are compiled (see "Options") are enabled
  regardless of the command line.
- **Native code only.**
- Lean's internal compiler interfaces are not stable. The exporter is tied
  to one version of Lean.
