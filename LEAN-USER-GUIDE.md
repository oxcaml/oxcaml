# Compiling Lean code with OxCaml

`ocamlopt` accepts Lean source files. A Lean module becomes an ordinary
OxCaml compilation unit, with a typed interface, that links into an OxCaml
program. This is a prototype: see "Limitations" before relying on it.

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

When the last file of a program is a Lean module that defines `main`, the
compiler adds the entry point: it runs `main` with the command line, exits
with the code it returns, and reports an uncaught error as Lean does.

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

The libraries that Lean code needs (`unix`, `lean_runtime` and
`_lean/lean_lib.cmxa`, below) are added to the link. Their directories,
and those of the Lean files compiled before, are added to the include path
of the OxCaml files that follow the Lean files on the same command line
(not to that of the other Lean files).

Files can also be compiled one at a time with `-c`, as for OxCaml sources:
`ocamlopt -c Hi.lean` leaves `Hi.cmi`, `Hi.cmx` and `Hi.o`. An OxCaml file
compiled by a separate command needs `-I +lean_runtime -I _lean`.

## What you need

- A Lean 4 toolchain. `lean` is taken from the path, or named with
  `-lean <command>`.
- An OxCaml compiler configured with `--enable-multidomain
  --enable-poll-insertion` if Lean tasks are to run in parallel.

## How it works, briefly

For `Foo.lean` the driver runs Lean to elaborate the file, exports Lean's
intermediate code (LCNF, after Lean's own optimisations), translates it
directly to Flambda 2, and from there compiles it like any OxCaml unit, so
the usual optimisations apply, including inlining between Lean and OxCaml
code in both directions.

The modules of Lean's own libraries that `Foo` uses are compiled the same
way, once, into the directory `_lean`, and collected in the archive
`_lean/lean_lib.cmxa`. The first compilation is therefore slow (a minute or
two for a program using a few dozen library modules); later ones reuse the
directory.

That directory belongs to the compiler, which writes, replaces and removes
files there. It is used only if the compiler made it (it then holds a file
`MADE-BY-OCAMLOPT`) or if it is empty; otherwise the compiler stops and
says so. In particular `-lean-dir .` is refused when the current directory
holds anything, such as the Lean source: name a directory of its own. Even
in its own directory, the compiler does not replace a hand-written `.mli` or
`.ml` file where it would put a generated one.

## Using Lean definitions from OxCaml

Each Lean module gets a generated interface (kept in `_lean/Foo.mli`, worth
reading):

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

The interface is always the generated one. A hand-written interface,
`Foo.mli` beside `Foo.lean` or one where the interface of the unit goes
(`Foo__Bar.mli` for `Foo/Bar.lean` under `-lean-root .`), is refused: the
compiler does not yet check one against the Lean code, and would otherwise
ignore it and replace its `.cmi`. Remove or rename it.

What `ocamlopt -c Foo.lean` writes for the module itself follows from the
command line, and from whether the file starts with `module`. With `P` the
output prefix (as for an `.ml` file), `D` the Lean directory, `U` the unit
and `A/B` the path of the module `A.B`, every successful invocation writes:

- `P.cmi`, `P.cmx` and `P.o`;
- `D/A/B.olean`, made by Lean, and for a file that starts with `module`
  also `D/A/B.olean.server`, `D/A/B.olean.private`, `D/A/B.ir` and
  `D/A/B.ir.sig`;
- `D/U.lcnf`, `D/U.mli`, `D/U.main` and `D/U.deps`, made by the exporter;
- `D/U.user`, which records the digests of `P.cmx` and `P.o` and how to
  run the module's `main`.

It never writes an `.mli` elsewhere. What else it writes in `D` (the units
of Lean's library modules, `ORDER`, `LIBRARY`, the archive, the record of
versions) depends on what `D` already holds.

Lean values are ordinary OxCaml heap values, managed by the OxCaml garbage
collector: a Lean list is an OxCaml list, and OxCaml code can build Lean
data with constructors and pattern-match on it. OxCaml closures can be
passed where Lean expects functions.

A program whose entry point is OxCaml code calls
`Lean_types.Program.start ()` once before running Lean code. A Lean `main`
can be called from OxCaml as `Foo.main args ()` (or `Foo.main ()`). An
OxCaml program that keeps its own process settings (its handler of uncaught
exceptions, its signals and its minor heap) calls
`Lean_types.Program.start_in_host ()` instead. Lean code that starts a
process before then, an initialiser of a Lean module say, sets `SIGPIPE`
to be ignored, as Lean does; the host can set it again afterwards.

Once the host's main domain has begun to exit, a Lean task can no longer
end the process. So a function that the host gives to `at_exit` must not
wait for a Lean task that may call `IO.Process.exit` or panic: the
program would wait for ever. The same holds after the host catches an
exception that escaped `Lean_types.Program.run`.

A program made of several Lean modules lists them on the command line with
imported modules first, as for OxCaml files.

## Options

| Option | Meaning |
|---|---|
| `-lean <command>` | the Lean executable (default `lean`) |
| `-leanopt <opt>` | pass an option to Lean |
| `-lean-dir <dir>` | where compiled library modules are kept (`_lean`) |
| `-lean-root <dir>` | the directory that module names are relative to |
| `-lean-stub-missing-externs` | fail at run time, not when compiling |
| `-no-lean-task-fibers` | leave the fiber stack size alone (link time only) |
| `-lean-library <dir>` | use a library made beforehand, not `-lean-dir` |
| `-lean-make-library <dir>` | make such a library, and nothing else |
| `-lean-modules <m1>,<m2>,...` | the modules of the library |
| `-lean-deps` | print what each `.lean` file imports, and nothing else |
| `-lean-module` | with `-lean-library`: the file starts with `module` |

With `-lean-root . Render/Vec3.lean` is the module `Render.Vec3`; the
default root is the directory of the file. With
`-lean-stub-missing-externs`, code that uses a Lean primitive that the
runtime lacks, or a construct that is not supported, compiles, and fails
only if that code is run. By default the link gives fibers a stack as
large as the main one, and then each task of the pool runs in a fiber, so
a task that waits for another does not keep a domain, unless no fiber can
be had (a dedicated task runs in a domain of its own while one can be
made, and is queued in the pool otherwise). `-no-lean-task-fibers` leaves
the size of fiber stacks as it is set otherwise (`OCAMLRUNPARAM`): tasks run in
fibers only if it is as large as the main stack, and on the stacks of
domains otherwise; see `LEAN-SEMANTIC-DIFFERENCES.md`.

When one Lean file imports another, compile the imported one first (or list
it first on the command line).

Lean files are compiled with some settings of their own, whatever the
command line says: floating-point operations are not fused
(`-no-float-op-fusion`), so that results are those of Lean, and the backend
passes `-cfg-block-layout`, `-cfg-merge-blocks`, `-cfg-copy-propagation`,
`-cfg-value-propagation-float`, `-cfg-value-propagation-flow` and
`-align-loops` are on. `-O3` is recommended.

## Compiling under a build system

The Lean directory is a cache: what one command writes there depends on
what earlier commands left. A build system such as Dune, where each action
declares the files it reads and writes, cannot use it. With `-lean-library`
the modules of Lean's libraries come instead from a library made once, and
each command writes only files that follow from its command line. Below,
`P` is the output prefix of a Lean file (as for an `.ml` file), `O` the
directory of `P`, `U` the unit and `A/B` the path of the module `A.B`.

**Make a library, once.**

```
ocamlopt -O3 -lean-make-library lean_lib -lean-modules Init
```

This writes the directory `lean_lib`, which must not exist or be empty, and
nothing else. It gets, for each module named and each module that they
import at run time (not with `meta import`), directly or not, `U.lcnf`,
`U.mli`, `U.main`, `U.deps`, `U.cmi`, `U.cmx` and `U.o`; the archive
`lean_lib.cmxa` and `lean_lib.a`; `LcnfInterface.olean`, `VERSION`, `ORDER`,
`LIBRARY` and `MADE-BY-OCAMLOPT`; and last `COMPLETE`. The units are
compiled with the options given (`-O3`, `-g`, ...). A library is never
changed afterwards: if the command fails, remove the directory before
running it again. A module whose imports are all in the library can only use
modules of the library, so `-lean-modules Init` gives a library for every
Lean file that imports nothing explicitly. The units are compiled one after
another: for `Init` (687 units) at `-O3` this took 24 minutes on a Linux
x86-64 machine.

**Compile a module against it.**

```
ocamlopt -O3 -c -lean-library lean_lib [-I dir]... [-lean-root R] \
  [-o P.cmx] Foo.lean
```

This writes exactly `O/A/B.olean`, `P.lcnf`, `P.mli`, `P.deps`, `P.user`,
`P.cmi`, `P.cmx` and `P.o`, all eight on every success, and those that
other options ask for (`P.cmti` with `-bin-annot`, `P.s` with `-S`, see
below); anything else goes to a temporary directory that is removed. The
base name of `P` must be `U`.
A file that starts with `module` (Lean's module system) makes Lean write
four more files, `O/A/B.olean.server`, `O/A/B.olean.private`, `O/A/B.ir`
and `O/A/B.ir.sig`, which a module that imports it needs: compile it with
`-lean-module`, which says that these are outputs too. The command fails
if `-lean-module` is missing for such a file, or given for another one.
Without `-lean-module` these four files are not outputs: if one of them is
there, the command fails before it writes anything, and leaves the file.

It reads `Foo.lean`, the library, and, for each module of the user that
`Foo` imports at run time, directly or not, its outputs, found in `O` or in
the directories that OxCaml searches, as its load path has them (the
current directory unless `-nocwd`, those of `OCAMLPARAM` and `-I`, the
standard library and those of `-H`). If `Foo` needs a module that
is in none of them, the command fails and names it; if a module that `Foo`
imports directly, or whose code it uses, is compiled in two of them, it
fails too, since Lean and OxCaml could take different ones (the modules
that `Foo` imports only through others are not checked). The directories
that the command adds to the search path for one Lean file are not
searched for the next Lean file of the same command.
Commands for different modules can run at the same time.
The rule for `Foo` has to depend on the outputs of each module of the user
that it imports, directly or not, so that it is run again when one of them
changes: the compiler checks no more at link time than OxCaml's own
consistency checks, of which `-opaque` switches off those of
implementations (those of interfaces remain). The files of one module
are one set, which the build system writes and removes together: the
compiler does not check that the `.olean` file of an imported module is
the one written with its other files, so an `.olean` file left by an
earlier compilation, or written by Lean alone, is taken as it is. Nor are
the imports of a unit recorded: where Lean inlined all that a module uses
of an import, nothing of the import is left in the unit, and a link with a
newer version of the import is not refused, with or without `-opaque`.

**Link.**

```
ocamlopt -lean-library lean_lib [-I dir]... Foo.cmx main.cmx -o prog
```

This writes `prog` only, which must not be in the library. It reads the
objects given, found as the linker finds them (an object that the same
command compiles from a Lean file is given to the linker by an explicit
path; one that it compiles from an OxCaml file is looked for as OxCaml
does, so with `-nocwd` name that file with `./`), with `P.o`
and `P.user` beside each `.cmx` made from Lean, and the library. The entry
point that runs a Lean `main` is compiled, in a temporary directory, as an
OxCaml client of the last unit given: it reads that unit's `P.cmi`, from
the directory of its `.cmx`
before any other. A `.cmx` is a unit made from Lean if it imports the
interface of the runtime's module `Lean_from_lcnf` with the digest of the
`lean_from_lcnf.cmi` beside the `lean_runtime` archive that the link uses
(which must be there), and is not a pack (`Lean_from_lcnf` is a module
name of the runtime, and a Lean compilation refuses a project's module of
that name);
`P.user` beside it holds the digests of `P.cmx` and `P.o`, and the link
fails if `P.user` is missing or if they are not those of the files
given. It also fails, naming both files, if a `.cmx` given was
compiled against another version of the unit of another `.cmx` given.
`ocamlopt -lean-library lean_lib Foo.lean main.ml -o prog` compiles and
links in one command.

**Ask what a Lean file imports.**

```
ocamlopt -lean-deps [-lean-root R] Foo.lean Bar.lean ...
```

This writes nothing. It prints one line for each file, as
`ocamldep -modules` does: the file, a colon, and the Lean modules that the
file imports directly, in order, each once (`Init` among them unless the
file starts with `prelude`), with a part of a name that is not an
identifier quoted, as in `«-lean-module»` (but `«module»` prints as
`module`, which an import would have to quote). For a file
that starts with `module`, the modules are preceded by `-lean-module`, the
option that the file is compiled with. For instance:

```
Foo.lean: Init Bar
Bar.lean: -lean-module Init Std.Data.HashMap
```

It reads the files and parses only their headers, with Lean's own parser,
so the imports need not be compiled: a build system can run it first to
find the order in which to compile the modules, and which of them are
compiled with `-lean-module`. The module
`A.B` is a module of the user if it is the file `R/A/B.lean`; otherwise it
must be in the library.

A Dune project could write (with `(using directory-targets 0.1)` in its
`dune-project`):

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

With `-bin-annot`, compiling a module also writes `P.cmti` for its interface,
as for an OxCaml file. The files that such options make the compiler write
(`-bin-annot`, `-S`, dumps) are outputs too. The command checks that none
of its outputs is in the library, with symbolic links resolved, and
replaces an output that is there rather than writing through it; it checks
the files of the unit, `P.cmt`, `P.cmti`, `P.s` under `-S` and those beside
the `.olean` file, not dumps. It refuses an output path with a `..`
component, `-I-manifest` and `-H-manifest`, and a searched directory whose
name has a colon, which it could not check or give to Lean.

The library way has two limits. A library is made from modules that Lean
finds in its own toolchain: `LEAN_PATH` is set to the library alone when
it is made, and to the directories of the command (the output directory,
those of OxCaml's load path as above, and the library) when a module is
compiled, so modules of a Lean package elsewhere cannot be put in a
library, nor imported. And
all the modules below one root, such as `Pkg.A` and `Pkg.B`, have to be
compiled into one output directory: Lean looks for the modules of a root
in the first directory that has a directory of that name.

A module that imports `Foo` lists Foo's eight files among its `deps`. If
`Foo.lean` starts with `module` (the line of `-lean-deps` for it has
`-lean-module` after the colon), its rule also has the targets
`Foo.olean.server`, `Foo.olean.private`, `Foo.ir` and `Foo.ir.sig`, and
passes `-lean-module`. When the last unit linked is a Lean module with a
`main` (`Foo.cmx` alone, say), the link also depends on its `.cmi`.

## What works

- **The language**: inductive types, structures, type classes, pattern
  matching, closures, monads, `partial` and mutually recursive definitions,
  `initialize`, and whatever else Lean's compiler lowers to its
  intermediate code.
- **Lean's libraries**, compiled from their Lean sources: lists, arrays,
  strings, hash maps and tree maps, arbitrary-precision `Nat` and `Int`,
  fixed-width integers, floats, JSON, formatting.
- **IO**: files, directories, standard streams, processes, environment,
  clocks, random numbers.
- **Parallelism**: Lean's `Task`s (`Task.spawn`, `IO.asTask`, `Task.map`,
  `bind`, promises, cancellation) run on OxCaml domains. The runtime's task
  code is checked by OxCaml's `portable`/`contended` modes.
- **Arrays without reference counting**: Lean updates an array in place when
  it holds the only reference. Here an array is an immutable tree: an update
  of one element copies the blocks on the way to it, in time logarithmic in
  the size, whether or not the old array is used again.
- **Debugging**: `-g` backtraces name Lean source lines.

Measured against Lean's own native compiler, on the benchmarks of Lean's
test suite (`handover/benchmarks` in the history of the branch, December
2026): from a quarter of Lean's time (bit and iterator benchmarks) to about
the same (red-black trees and maps) to 2 to 15 times Lean's (formatting,
IO, hash maps), and 40 to 226 times Lean's where Lean code builds strings
or converts large numbers to decimal, which is quadratic here; two
benchmarks of very large numbers failed. A ray tracer
written in Lean rendered its 500x333 test scene in 128s on ten tasks (arm64
macOS), where Lean's build took 596s; but Lean's build of that program is
slowed by a known problem of Lean's reset and reuse of objects, which a
borrow annotation avoids, and the comparison has not been made with it.

## Limitations

- **No reference counts.** Lean code that relies on destructive updates of
  anything but arrays (in-place string building, for instance) copies
  instead, and can be quadratic where Lean is linear.
- **Deep recursion is slow.** Lean programs often recurse very deeply; the
  OxCaml collector scans the whole stack at each minor collection. Such
  programs may also need a larger stack (`ulimit -s`, and
  `OCAMLRUNPARAM=Xmain_stack_size=...`).
- **Array-heavy code is slower** than Lean's. An update of one element
  copies a few small blocks where Lean writes one word: `push` costs 3 to 4
  times Lean's, and `set!` about 7 times on a thousand elements and 25 times
  on a million. Reads cost the same on small arrays and 2 to 3 times as much
  on large ones. Lean's `qsort` benchmark, which does little but swap
  elements, takes 5 times as long as when Lean compiles it.
- **The first build is slow**: a minute or two to compile the modules of
  Lean's library that a program uses.
- **Initialisation order.** Lean modules are initialised in the order in
  which their units are linked, as OxCaml units are: the modules of Lean's
  libraries first, in a fixed order, then yours in the order of the command
  line. A module always comes after the modules it imports that it refers to
  or that have `initialize` declarations. Lean itself initialises the imports
  of each module in the order in which they are written, so two modules
  neither of which imports the other may be initialised here in the other
  order than under Lean.
- **Lean packages with C code** (`@[extern]` to C written against `lean.h`)
  do not work: Lean objects here are OxCaml values, not Lean's C objects.
- **Not available**: Lean's elaborator, kernel and interpreter (so no
  metaprogramming at run time), and the asynchronous IO of `Std.Internal`.
  Programs that depend on registrations made by Lean modules they do not
  import (Lean's own parser, for example) do not work.
- **Interfaces are approximate**: types that OxCaml cannot express are
  abstract or `Obj.t`. OxCaml code that uses a Lean module is type-checked
  against the OxCaml translation of its Lean types, and nothing more: the
  propositions in Lean types (the bound of a `Fin n`, the property of a
  subtype `{ x // p x }`, the invariants of a structure) are not checked,
  and values of abstract types or of `Obj.t` must come from Lean code. A
  string given to Lean code, also in a field or as the result of a
  function, must be valid UTF-8.
- **Use `Lean_types`, not the runtime's other modules.** The modules that
  compiled Lean code calls (`Lean_runtime`, `Lean_share`, `Lean_array` and
  so on) are installed beside `Lean_types`, and OxCaml code can name them.
  They are not an interface for it: their functions do not check what they
  are given, and misuse can break what Lean code relies on.
- **A constructor index whose type is lost.** A constructor index
  (`T.ctorIdx`, which derived instances also use) of a value whose type the
  compiled code no longer gives, for example because it comes from a type
  parameter that only an instance argument fixes, is refused at compile
  time. The
  error says where; compute the index in a `@[noinline]` function whose
  parameter has the inductive type.
- **Functions with more than 126 parameters** are refused, with an error
  that names the function.
- **`.lcnf` files are the compiler's own.** The driver compiles the files
  that the exporter writes. A file written or changed by hand is not fully
  checked, and no interface is checked against it.
- **Build integration is basic**: a build system can use `-lean-library`
  (see "Compiling under a build system"), but there is no Dune or Lake
  support that writes the rules, a library is compiled by one process, one
  unit after another, and a prebuilt Lean library is not shipped.
- **The Lean directory is a cache for interactive use.** It is not safe for
  two compilers at once, and an interrupted command can leave it
  inconsistent: remove it then. It records the version of Lean, the Lean
  runtime, the exporter and the format of `.cmx` files (which stays the same
  across versions of the compiler that can read each other's files), and
  the driver refuses it when one of them changes. It does not record the
  options that the units of Lean's libraries were compiled with: remove it,
  or name another with `-lean-dir`, after changing options such as `-O3`,
  `-g`, `-opaque`, `-for-pack` or `-lean-stub-missing-externs`. Builds that
  must be exact use `-lean-library`.
- **Only programs are linked with what Lean code needs.** The driver adds
  the libraries that Lean code needs, and the entry point that runs a Lean
  `main`, when it links an executable, or an object file with
  `-output-obj`. With `-a`, `-pack` or `-shared`, units made from Lean are
  taken like other units, and so is a pack of them when it is linked: a
  program linked later with such an archive
  needs `unix.cmxa`, `lean_runtime.cmxa` and the archive `lean_lib.cmxa` of
  the Lean directory or library given explicitly, and does not run a Lean
  `main` in it.
- **Some options do not apply to Lean files**: `-i`, `-stop-after`,
  `-Oclassic` and targets other than native code are refused. The passes of
  the backend that Lean files are compiled with (see "Options") are on
  whatever the command line says.
- **Native code only.**
- Lean's internal compiler interfaces are not stable; the exporter is tied
  to one Lean version.
