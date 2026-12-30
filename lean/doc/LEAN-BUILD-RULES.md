# Build rules for Lean code compiled by OxCaml

This document is the contract for the author of build rules: the files
that each command reads and writes, and where it looks for them. A rule
that misses a dependency can link code of two compilations of one module.
`LEAN-USER-GUIDE.md` describes the rest, and lists the cases that a link
does not detect ("What is not checked").

## Terms

- A **user module** is a Lean module of the project, as opposed to a
  module of Lean's libraries (`Init`, `Std`, `Lean`). `Models.Report` is
  the file `Models/Report.lean` below the Lean root (`-lean-root`).
- `U` is the unit of a module (`Models__Report`), and `u` the same name
  with a lower-case first letter. A file of a unit is `U.EXT` or `u.EXT`.
  The driver writes `U.EXT`, unless `-o` names the output `u.EXT`. It
  finds a file of a unit under either name.
- `P` is the output prefix of a compilation and `O` its directory. With
  `-o obj/models__Report.cmx`, `P` is `obj/models__Report`. `A/B` is the
  path of the module `A.B`.
- `L` is a library and `E` an export. Both are directories, whose paths
  must not contain a colon.
- A module **needs** the modules that it imports, directly or through
  others. A unit needs the units on which it depends in the same way.
- The **load path** of OxCaml is the current directory unless `-nocwd` is
  given, the directories of `-I`, the standard library and the
  directories of `-H`, with the entries of the manifests of `-I-manifest`
  and `-H-manifest` and the file of each `-H-file NAME:PATH`.

## Commands

Every command that is given Lean code, and every link of units compiled
from Lean, needs `-experimental-lean` (see "Enabling the backend" in the
guide), which the table leaves out.

| Command | Reads | Writes |
|---|---|---|
| `-lean-version` | nothing: it needs neither Lean nor a library | nothing: it prints the name of the toolchain, in the form that Lean's tools take |
| `-lean-make-library L -lean-modules M` | Lean's toolchain, the compiler's installation | `L` |
| `-lean-export-library E -lean-modules M` | the same | `E` |
| `-c -lean-library-unit -o P E/U.lcnf` | `E`, the compiler's installation, `D.cmi` and `D.cmx` of each unit `D` that `U` needs | `P.cmi`, `P.cmx`, `P.o`, `P.lean-unit` |
| `-lean-make-library L -lean-from-export E` | `E`, Lean's toolchain, the compiler's installation, `U.cmi`, `U.cmx`, `U.o` and `U.lean-unit` of each unit of `E` | `L` |
| `-lean-deps FILES` | `FILES`, of which only the headers are parsed, Lean's toolchain, the compiler's installation | nothing: it prints the imports |
| `-c -lean-library L -o P FILE.lean` | the file, `L`, Lean's toolchain, the compiler's installation, the files of each user module that the file needs (see "Inputs") | `O/A/B.olean`, `P.lcnf`, `P.mli`, `P.lean-deps`, `P.lean-user`, `P.cmi`, `P.cmx`, `P.o`. With `-lean-module`, also `O/A/B.olean.server`, `O/A/B.olean.private`, `O/A/B.ir`, `O/A/B.ir.sig` |
| `-a P.cmx ... -o X.cmxa` | `P.cmx` and `P.o` of each unit | `X.cmxa`, `X.a` |
| `-lean-library L FILES -o prog` | `L`, Lean's toolchain, the compiler's installation, `FILES`, the object file of each (`P.o`, or `X.a` for `X.cmxa`), `P.lean-user` of each `.cmx` file compiled from Lean, `P.cmi` of the last file if the driver generates the entry point | `prog` |

- A compilation also writes `P.cmti` with `-bin-annot` and `P.s` with
  `-S`, and replaces an output that exists. With `-bin-annot-cms` it
  writes `P.cmsi`, and with `-save-ir-after` or `-save-ir-before` saved
  code such as `P.cmir-linear`: further targets of the rule, which the
  driver neither checks nor removes. Lean also writes the file that an
  option given with `-leanopt` names, as `-Dtrace.profiler.output=FILE`
  does: that file is a further target of the rule. No command writes
  anything else, except in a temporary directory. A command that a
  signal ends does not remove that directory, or the directory of links
  that it creates for manifests: give each command its own `TMPDIR`, and
  remove that.
- A setting of `OCAMLPARAM` can change what a command reads and writes
  (`I`, `bin-annot`, `lean`). `lean-root` can change the name of the
  module: the command then fails or, without `-o`, writes other files.
  A rule sets or clears that variable.
- A library or an export is never changed once it is made, and is read
  from the directory itself, not through manifests. A rule that names
  `L` or `E` depends on the directory as a whole.
- A library is rejected by a compiler, a runtime or a version of Lean
  other than those that made it.
- Each command checks the files that it reads, with the exceptions stated
  below and under "What is not checked" in the guide. It fails if one is
  missing, was written with another version of the records or by a
  compilation that did not finish, or is not the file that the
  compilation that it expects wrote. The error names the unit or the
  module to compile again. An error that can be detected before Lean
  runs is reported before anything is written.
- The commands that make a library or an export, or compile a unit of
  one, reject the options that are rejected for a Lean file (see "Options
  of OxCaml" in the guide). They compile the units with the options of
  the command, except `-for-pack`, `-linkall`,
  `-requires-metaprogramming` and `-rectypes`.

## Making the library

```
ocamlopt -experimental-lean -O3 -lean-make-library lean_lib \
  -lean-modules Init
```

`-lean-modules` names the modules of Lean's libraries that user modules
can import. The modules that these import at run time (not with
`meta import`) are included. `Init` is sufficient for a file that imports
nothing explicitly. The units are compiled one after another: `Init`
(687 units) takes about 20 minutes at `-O3`. `L` contains `U.cmi` and
`U.cmx` of each unit, and the archive `lean_lib.cmxa`.

The command fails if `L` exists and is not an empty directory, or if it
is given a file, `-I-manifest` or `-H-manifest`. If it fails after it
has begun to write, remove `L` before running it again.

## Making the library in steps

Three kinds of command make the same library with one process for each
unit: `Init` at `-O3` then takes about 3 minutes with 8 processes.

### Exporting the units

```
ocamlopt -experimental-lean -lean-export-library lean_export \
  -lean-modules Init
```

The command fails as the command of "Making the library" does. It writes
the file `E/UNITS` last, with one line for each unit: the unit, a colon,
and the units on which it depends directly, each preceded by a space.

```
Init__Prelude:
Init__Core: Init__Prelude
Init__Control__Basic: Init__Prelude Init__Core
```

A unit is listed after the units on which it depends, in the order of
the units in the archive of the library. The name of a unit consists of
ASCII letters, digits, underscores and apostrophes. The units are not
known before the command runs, and a generator of rules needs no other
file of `E`.

### Compiling a unit

```
ocamlopt -experimental-lean -O3 -c -lean-library-unit -I obj \
  -o obj/init__Core.cmx lean_export/Init__Core.lcnf
```

The file is `E/U.lcnf`, for a unit `U` of `E/UNITS`. The command needs
`-c`, and does not run Lean. The base name of the output must be `u` or
`U`. `O` must exist, and must not be a library. Give `-o`: without it,
`P` is `E/U`, and the command writes to the export. `P.lean-unit` records
the three compiled files and the files of `E` from which they were
compiled.

The command looks for `D.cmi` and `D.cmx`, under either name, in the load
path. `O` is searched after the directories of `-I`, and not at all if
the command is given a manifest. Give `-nocwd` with manifests. The
command checks only that the two files exist: the command that makes the
library compares the units with each other.

The units of one library can be compiled with different options, and
commands for different units can run at the same time. The compiled files
depend only on the command line and on the files that the command reads.
`P.cmi` records the path of `E/U.mli` as the command line gives it. With
`-g`, `P.o` and `P.s` record the absolute path of the current directory,
and so does `P.cmti` with `-bin-annot`, unless the environment variable
`BUILD_PATH_PREFIX_MAP` maps that path.

### Making the library from the compiled units

```
ocamlopt -experimental-lean -lean-make-library lean_lib \
  -lean-from-export lean_export -I obj
```

The command looks for the four files of each unit, under either name, in
the load path. It accepts `-I-manifest` and `-H-manifest`. It fails,
before it writes anything, if `L` exists and is not an empty directory,
or if a unit was compiled against other files of a unit than those found,
as happens when a unit is compiled again with other options after the
units that depend on it. If it fails after it has begun to write, remove
`L` before running it again.

## Imports of a file

```
ocamlopt -experimental-lean -lean-deps -lean-root src \
  src/Models/Shape.lean src/Models/Report.lean
```

The command prints one line for each file, in the format of
`ocamldep -modules`:

```
src/Models/Shape.lean: Init
src/Models/Report.lean: Init Models.Shape
```

The imported modules need not have been compiled. A line lists the
modules that the file imports directly, each once, with `Init` first
unless the file starts with `prelude`. For a file that starts with
`module`, the modules are preceded by `-lean-module`, the option that its
compilation needs: `Foo.lean: -lean-module Init`. A space in the name of
a file is preceded by a backslash. A component of the name of a module
that is not an identifier is printed between `«` and `»`. An imported
module is a user module if its file is below the Lean root. Otherwise it
must be in the library.

## Compiling a module

```
ocamlopt -experimental-lean -O3 -c -lean-library lean_lib -lean-root src \
  -o obj/models__Report.cmx src/Models/Report.lean
```

The modules that the file imports are compiled first. The base name of
the output must be `u` or `U`, and `O` must exist. Without `-o`, `P` is
`U` in the Lean root directory. Give `-lean-module` if, and only if, the
file starts with `module`. The command fails otherwise. It also fails:

- if `-lean-module` is not given and one of the four files that it
  declares exists. The command leaves that file in place;
- if Lean writes only some of those four files, as it does where its
  option `compiler.postponeCompile` is true at the end of a file that
  starts with `module`. The command removes the files that Lean wrote for
  the module, as it does whenever Lean fails;
- if an output would be in `L`, or the path given with `-o` has a `..`
  component;
- if the source is a symbolic link to a file that is not below the Lean
  root, since Lean resolves the link;
- if a hand-written interface exists at `P.mli` or beside the source.

### Outputs

Lean writes `O/A/B.olean` and the files beside it, and looks for a module
at that path, so their names do not depend on the name given with `-o`.
`P.lean-deps` identifies the compilation: it has the digests of
`O/A/B.olean`, of the files beside it and of `P.lcnf`, `P.mli`, `P.cmi`
and `P.cmx`, and names the compilation of each user module against which
the unit was compiled.

`P.cmi` records the path of `P.mli` as `-o` gives it. The same source
compiled at another output path is therefore another compilation, and a
unit compiled against one is not linked with the other. The same relative
path in another working directory gives the same compilation. A build
that keeps or moves compiled files, as a cache does, must use the same
relative output paths. `P.o` and `P.cmti` can still differ (see
"Compiling a unit").

### Inputs

For each user module `A.B`, of unit `U`, that the file needs, the command
reads these files, and the rule must depend on all of them:

| File | Read by | Name of its entry in a manifest |
|---|---|---|
| `A/B.olean` | Lean | `A.B.olean` |
| `A/B.olean.server`, `A/B.olean.private`, `A/B.ir`, `A/B.ir.sig`, if `A.B` was compiled with `-lean-module` | Lean | `A.B.olean.server`, `A.B.olean.private`, `A.B.ir`, `A.B.ir.sig` |
| `U.lean-deps`, `U.lcnf` | the driver | `U.lean-deps` or `u.lean-deps`, `U.lcnf` or `u.lcnf` |
| `U.cmi`, `U.cmx` | OxCaml | `U.cmi` or `u.cmi`, `U.cmx` or `u.cmx` |

The command does not read `U.mli` or `U.o` of such a module, and tests
only whether `U.lean-user` exists (see "With directories"). The files
read for a module must be those that one compilation of the module wrote,
and each of these modules must have been compiled against the
compilations of the others that the command reads. The driver compares
the files with the digests of `U.lean-deps`, and rejects a `U.lean-deps`
file with another version of the records. A link applies the
same rule to the `.cmx` files that it is given (see "Linking"). For a
unit of `L` that the file needs, the command checks one file: the `.cmi`
file that the load path gives must be the file of `L`, or a copy of it.

### With directories

When the command is given no manifest, Lean and the driver look for these
files, under either name, in `O`, then in the directories of the load
path, then in `L`. OxCaml looks for `U.cmi` and `U.cmx` in the load path,
in which `L` and `O` come after the directories of `-I`.

- Lean looks for the modules of a root (`Models.*`) in the first of these
  directories that contains a directory or an `.olean` file of that name.
  All the modules below one root must therefore be compiled into the same
  directory.
- A module that the file imports directly, or whose code it uses, must be
  compiled in exactly one of these directories. Lean and OxCaml could
  otherwise each read a different one.
- No directory may have both `U.lean-deps` and `u.lean-deps`, or both
  `U.lcnf` and `u.lcnf`, of a unit that the compilation needs. OxCaml
  uses the first `.cmi` or `.cmx` file that it finds.
- The name of a searched directory must not contain a colon.
- No searched directory other than `L` may have a directory or an
  `.olean` file named after a first component of the Lean toolchain (see
  "Module names" in the guide), and no manifest may list the `.olean`
  file of a module with such a name: Lean would take the modules of its
  toolchain from there.
- The command fails if a directory that Lean searches before the one in
  which it finds a module has the record `U.lean-user` or `u.lean-user`
  of the unit of that module, as after a failed compilation of the module
  into that directory. Compile the module again, or remove the record.
- The driver sets `LEAN_PATH` to these directories. A Lean package that
  is installed elsewhere can therefore be neither imported nor put in a
  library.
- Before Lean runs, the command also reads the `.lean-deps` file of every
  module in `O` and in the directories of the load path (not in `L`). A
  file of a module that the file does not need has no effect, and a rule
  need not depend on it. A build whose commands must read only the files
  that their rules declare uses manifests, or gives each command
  directories that contain only its inputs.

### With manifests

- A line `f NAME PATH` of a manifest lists the file `PATH` under the name
  `NAME` of the third column of the table, as in
  `f Models.Shape.olean obj/Models/Shape.olean` and
  `f models__Shape.cmx obj/models__Shape.cmx`. Only `NAME` matters: the
  file can have any name and be in any directory. A line `m LABEL PATH`
  includes another manifest. Each `PATH`, and the path of a manifest
  given to the command, is relative to the directory named by the
  environment variable `MANIFEST_FILES_ROOT`, which must be set.
- OxCaml reads the first entry for a path and ignores a later entry for
  the same path, under any name. No two entries may therefore name one
  path. The command fails if the manifests list both `U.lean-deps` and
  `u.lean-deps`, or both `U.lcnf` and `u.lcnf`, of a unit that the
  compilation needs.
- Lean finds the user modules through these entries only: it does not
  search `O` or the directories of `-I` and `-H` for them. The first two
  rules of "With directories" do not apply.
- The driver and OxCaml read the file that the load path gives for a
  name. In that path, a directory of `-I` comes before an entry of
  `-H-manifest` or `-H-file`, and a directory of `-H` before an entry of
  `-H-manifest`. The file of the directory is then read, and must be a
  copy of the listed file.
- The entries of `-I-manifest` are intended for the modules that the file
  imports directly, and the others for the modules that these need. The
  driver does not check this.
- The command fails if a manifest lists `A.B.olean` and no manifest lists
  `U.lean-deps`, `U.lcnf` or `U.cmi`. It also fails if no manifest lists
  `U.cmx` and OxCaml finds `U.cmx` in a directory that it searches. Give
  `-nocwd`, since the current directory is otherwise one of these.
- Without `-lean-library`, Lean reads the user modules from the Lean
  directory, and only OxCaml uses the manifests.

### Commands that run at the same time

Commands for different modules can run at the same time, under two
conditions that the build system must guarantee:

- each module is compiled by one command at a time, to one output prefix;
- the files of a module do not change while a command runs that needs
  the module.

The driver rejects a breach that it observes, with an error that names a
file that "changed while the command ran". It does not observe every
breach.

### OxCaml files

When one command compiles several Lean files, the output directory of one
is not searched for the next. An OxCaml file that is compiled by another
command needs the `.cmi` and `.cmx` files of the Lean units that it uses,
`-I +lean_runtime` if it uses `Lean_program`, `Lean_types` or
`Lean_value`, and `-I L` if it names a unit of Lean's libraries.

## Making an archive

```
ocamlopt -a obj/models__Shape.cmx -o obj/models.cmxa
```

Units compiled from Lean are archived as any others are, and nothing is
checked: `P.cmx` is archived with the file `P.o` beside it. The command
needs none of `-experimental-lean`, `-lean-library` and `P.lean-user`.
List a unit after the units of the modules that its module imports.

## Linking

```
ocamlopt -experimental-lean -lean-library lean_lib obj/models__Shape.cmx \
  obj/models__Report.cmx -o prog
```

A unit is compiled from Lean if its `.cmx` file says so, in a field that
only the compilation of a Lean module sets. An archive says the same of
each of its units, and the `.cmx` file of a pack says whether it has such
a member. For such a unit or pack, `ocamlobjinfo` prints
`Compiled from Lean: YES`. If one of the files given is such a unit, or
an archive or a pack that contains one, the link adds `unix.cmxa`,
`lean_runtime.cmxa` and `L/lean_lib.cmxa`, and sets the size of fiber
stacks (see "Fibers and the minor heap" in the guide). A link in which no
unit is compiled from Lean is a link of OxCaml units. It reads neither a
`.lean-user` file nor a Lean runtime, even if its modules have the names
of Lean units.

- **Libraries given.** A library that the command gives is not added
  again. A library is given by a file named `unix.cmxa`,
  `lean_runtime.cmxa` or `lean_lib.cmxa`, in any directory or through a
  manifest. It is also given by an archive of any name that contains the
  unit `Unix`, the unit `Lean_runtime` or a unit of Lean's libraries,
  respectively, and the runtime by the `.cmx` file of its unit
  `Lean_runtime`. A unit of Lean's libraries is a unit compiled from Lean
  whose name is a first component that the guide reserves ("Module
  names"), such as `Init`, `Std`, `Lean` or `Lake`, or starts with one
  followed by `__`.
- **Order.** A library that the driver adds is placed after the last
  given library that precedes it in the order `unix`, `lean_runtime`,
  `lean_lib`, and before all the files if there is none.
- **Runtime.** Each unit compiled from Lean must have been compiled with
  the runtime of the link: the runtime that the command gives or, if it
  gives none, the archive `lean_runtime.cmxa` of the load path.
- **`-lean-library`** is needed if a `.cmx` file compiled from Lean is
  given, or if the driver has to add `lean_lib.cmxa`. The link then
  reads `L` and runs Lean to check it. A link that is given
  `lean_lib.cmxa`, and whose Lean code is all in archives, needs neither
  `-lean-library` nor Lean. Without `-lean-library` and `lean_lib.cmxa`,
  the driver adds `_lean/lean_lib.cmxa` if the directory `_lean` exists.
- **Entry point.** If the last file is a `.cmx` file compiled from Lean
  whose module defines `main`, the driver generates the entry point of
  the program, which is OxCaml code that names that unit. The `.cmi`
  file of the unit must be beside its `.cmx` file, or be listed by an
  entry of `-I-manifest`. A `main` in an archive is not run: give the
  unit whose `main` is to be run last, as a `.cmx` file.
- **Object files and records.** The object file and the record
  `P.lean-user` of a `.cmx` file are beside it, with the same base name.
  However, if a manifest maps the name of the `.cmx` file to a path that
  does not end in `.cmx`, they are looked up in the load path, under that
  name with `.o` and `.lean-user` in place of `.cmx`. An entry of a
  manifest or a directory of the load path can provide them: list both in
  the manifest where the link must read only the files that its rule
  declares. The same holds for the `.a` file of a `.cmxa` file. A unit of
  an archive has no record. The unit of a `.cmx` file is read from the
  file, not taken from its name. With `-nocwd`, a file given by a
  relative path that does not start with `./` is looked up in the load
  path only, as for any link. Name such a file with `./`, and likewise an
  OxCaml source file that the command compiles, whose `.cmx` file the
  link looks up in the same way.

The record of a unit names its own compilation and that of each user
module that Lean loaded for the unit, also where Lean inlined all the
code of that module that is used. The link fails:

- if the record of a `.cmx` file compiled from Lean is missing, or does
  not have the digests of the `.cmx` file and of the object file given;
- if a `.cmx` file given comes from another compilation of its unit than
  the one that a record names, also under `-opaque`, where the `.cmi` and
  `.cmx` files of two compilations can be equal;
- if two `.cmx` files given name two compilations of one unit, whether
  that unit is given as a file, is in an archive, or is not given;
- if a `.cmx` file given, compiled from Lean or not, was compiled against
  another version of the unit of another `.cmx` file given;
- if a unit that a `.cmx` file compiled from Lean needs is given as a
  `.cmx` file that was not compiled from Lean;
- if `prog` would be in `L`.

A command without `-c` that is given Lean files compiles them as
described in "Compiling a module", then links.

## Rules for Dune

In Dune, the library is a directory target (`(targets (dir lean_lib))`,
with `(using directory-targets 0.1)` in `dune-project`). A rule with the
outputs of "Commands" as its targets is for a module whose name has one
component. The compilation of `Models.Shape` writes `Models/Shape.olean`,
and Dune does not accept a file target in a subdirectory. It accepts the
directory target `(dir Models)` in one rule only. All the modules of a
root can therefore be compiled by one rule, whose action runs one command
for each module and whose targets include `(dir ROOT)`.

To make the library in steps, with `(lang dune 3.14)` or later, generate
the rules of the units from `E/UNITS` and read them with
`dynamic_include`. The generated file must be in another directory than
the `dune` file that includes it. The rule that makes the library from
the export depends on the export and on
`(glob_files obj/*.{cmi,cmx,o,lean-unit})`.
