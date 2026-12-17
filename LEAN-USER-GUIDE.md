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
`_lean/lean_lib.cmxa`, below) are added to the link, and their directories
to the include path.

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
command line alone. With `P` the output prefix (as for an `.ml` file), `D`
the Lean directory, `U` the unit and `A/B` the path of the module `A.B`,
every successful invocation writes:

- `P.cmi`, `P.cmx` and `P.o`;
- `D/A/B.olean`, made by Lean;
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
can be called from OxCaml as `Foo.main args ()` (or `Foo.main ()`).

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
| `-no-lean-task-fibers` | do not run tasks in fibers (link time only) |

With `-lean-root . Render/Vec3.lean` is the module `Render.Vec3`; the
default root is the directory of the file. With
`-lean-stub-missing-externs`, code that uses a Lean primitive that the
runtime lacks, or a construct that is not supported, compiles, and fails
only if that code is run. By default each task runs in a fiber, so a task
that waits for another does not keep a domain; see
`LEAN-SEMANTIC-DIFFERENCES.md`.

When one Lean file imports another, compile the imported one first (or list
it first on the command line).

Lean files are compiled with some settings of their own, whatever the
command line says: floating-point operations are not fused
(`-no-float-op-fusion`), so that results are those of Lean, and the backend
passes `-cfg-block-layout`, `-cfg-merge-blocks`, `-cfg-copy-propagation`,
`-cfg-value-propagation-float`, `-cfg-value-propagation-flow` and
`-align-loops` are on. `-O3` is recommended.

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
  it holds the only reference. Here arrays are versioned instead: an update
  is still constant time when the old array is not used again.
- **Debugging**: `-g` backtraces name Lean source lines.

Measured on one machine (arm64 macOS), against Lean's own native compiler:
a ray tracer written in Lean renders its 500x333 test scene in 128s on ten
tasks, where Lean's build takes 596s, and single-threaded in 15s against 25s
for a small scene; a red-black tree benchmark is level; array-heavy and
deeply recursive programs are 2 to 5 times slower, some much more.

## Limitations

- **No reference counts.** Lean code that relies on destructive updates of
  anything but arrays (in-place string building, for instance) copies
  instead, and can be quadratic where Lean is linear.
- **Deep recursion is slow.** Lean programs often recurse very deeply; the
  OxCaml collector scans the whole stack at each minor collection. Such
  programs may also need a larger stack (`ulimit -s`, and
  `OCAMLRUNPARAM=Xmain_stack_size=...`).
- **Array-heavy code is slower** than Lean's, by 2 to 5 times: each update
  allocates, and each access goes through an indirection.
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
  abstract or `Obj.t`, and nothing checks that OxCaml code respects Lean
  invariants (a `Fin n` is just a number).
- **Build integration is minimal**: no Dune or Lake support; `_lean` must be
  removed when the Lean toolchain or the compiler changes (the driver says
  so); a prebuilt Lean library is not shipped.
- **Native code only.**
- Lean's internal compiler interfaces are not stable; the exporter is tied
  to one Lean version.
