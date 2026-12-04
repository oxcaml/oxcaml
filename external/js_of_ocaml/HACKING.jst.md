# Working on JSOO in OxCaml

This is a git subtree of <https://github.com/ocsigen/js_of_ocaml>, with
downstream patches.

## Build

From a configured OxCaml checkout:

```sh
nix develop --command make jsoo-build
```

This builds the `@jsoo-libs` alias of `external/ast-dependent-libs/dune`,
with that directory as the dune root: the js_of_ocaml and wasm_of_ocaml
compilers, PPX and libraries, together with ppxlib and every other
dependency, all compiled with OxCaml. Find the executables under
`external/ast-dependent-libs/_build/default/js_of_ocaml/` and the installed
layout under `external/ast-dependent-libs/_build/install/default/`. Dependencies that are not
part of this repository are provided by Nix; Nix also supplies the Menhir,
Node.js and Binaryen tools. `make ppxlib-build` builds only the ppxlib stack.

The libraries that are only there as dependencies (yojson, menhirLib, sedlex,
gen, cmdliner) are private: Make links them into `oxcaml-private/`, where they
join this project, and each one is a wrapped library with a unique name
(`oxcaml_private_yojson`, ...), installed as a sub-library such as
`js_of_ocaml-compiler.private.yojson`. Its compilation units are
`Oxcaml_private_yojson__*`, so they can't clash with a user's own copy. The
libraries using them see the usual module names through
`-open Oxcaml_private_yojson` (and so on) in their dune flags. default.nix
rewrites the upstream dune files accordingly (see `joinConsumingProject`).
The sedlex PPX and sedlex.utils are only needed while building, and are not
installed. ppxlib's dependencies, ppx_derivers and sexp_type, are shared on
purpose and shipped as their own packages (see
`external/ppxlib/HACKING.jst.md`); they and the test-only dependencies are
symlinked into `external/ast-dependent-libs/deps/`.

Make refreshes the local `_install`. Set `OXCAML_INSTALL` to use an existing
installation without modifying it. Its `bin` and `lib/ocaml` select the
compiler, and an empty findlib configuration keeps host packages out.

`make jsoo-install` (or `ppxlib-install`) installs the packages into
`AST_DEPENDENT_LIBS_PREFIX` (default: `OXCAML_INSTALL`), as findlib packages
under `lib/` and executables under `bin/`. The Nix `jsoo` and `ppxlib`
packages are built this way.

`make compiler WITH_JSOO=1` builds the same packages as part of the compiler
build instead, in its main context, against the compiler being built and its
libraries (see `dune-project`). `make jsoo-install-shipped` installs from
that build, into the compiler's library root (`lib/ocaml/js_of_ocaml` and so
on); it first builds the packages once more in the context of each codegen
variant, and puts each variant's build of the native files in the variant's
tree: see "Codegen variants" in `HACKING.ox.adoc`. `make test` installs
the executables and the standard library for JSIR alone (`make
jsoo-install-jsir`). `make jsoo-install` and `make jsoo-install-shipped`
are not for one prefix: the second removes the copies that the first puts
under `lib/`, and in an installation that make does not refresh (an
`OXCAML_INSTALL` of one's own) a `make jsoo-install` after it leaves each
package twice.

The Nix `oxcaml` compiler package ships most of it, installed by
`make jsoo-install-shipped`: the `js_of_ocaml`, `jsoo_minify`,
`wasm_of_ocaml`, `jsoo_mkcmis` and `jsoo_listunits` executables; the
`js_of_ocaml`, `js_of_ocaml-runtime`, `js_of_ocaml-ppx`,
`js_of_ocaml-compiler`, `wasm_of_ocaml-compiler` and `js_of_ocaml-toplevel`
libraries with their private dependencies; and the ppxlib stack. The Nix
`jsoo-smoke-test` check builds and runs `external/ast-dependent-libs/smoke`
against that package.

Downstream packaging changes:

- `lib/runtime` is its own package, `js_of_ocaml-runtime`, instead of
  upstream's `js_of_ocaml-compiler.runtime`, so that the `js_of_ocaml` library
  installs without the compiler library. `js_of_ocaml-compiler` still provides
  `js_of_ocaml-compiler.runtime` (`lib/runtime-compat`), an empty library that
  re-exports `js_of_ocaml-runtime`, so that code using upstream's name keeps
  working.
- `jsoo_mkcmis` and `jsoo_listunits` build without findlib, and then accept
  only `.cmi`/`.cma` arguments, not findlib package names. `jsoo_mktop`, which
  drives ocamlfind, is not built.
- The `js_of_ocaml-toplevel`, `.common` and `.worker` libraries are bytecode
  only: they need `compiler-libs.toplevel`, which has no native archive.
- `js_of_ocaml-toplevel` doesn't depend on `js_of_ocaml-compiler.dynlink`,
  which registers a JavaScript bytecode compiler at startup and fails under
  wasm. Executables link their backend's dynlink library themselves:
  `js_of_ocaml-compiler.dynlink` for JavaScript,
  `wasm_of_ocaml-compiler.dynlink` for wasm.
- The compiler libraries and executables use yojson, menhirLib, sedlex and
  cmdliner through their private copies (see above).

## Test

```sh
nix develop --command make jsoo-test
```

This runs the core compiler/property tests, PPX harness tests, and library
and runtime regressions for JS and Wasm (the `@jsoo-test` alias in
`external/ast-dependent-libs/dune`), in the main context of the compiler
build, against the js_of_ocaml it ships. The main context sets up what
js_of_ocaml's `dune-workspace` and CPS profile do (see `Makefile.common-ox`);
the programs the tests compile with `ocamlc` are compiled with the local
`_install`. Test dependencies are also built from source with OxCaml.
Failures are not automatically promoted. The Nix `oxcaml` package runs these
tests in its check phase, so a failure fails the compiler package.

Optional-package integrations, browsers, native Wasm effects and C/Wasm
runtime regeneration are outside this target. Run compiler regressions
separately with `nix develop --command make test`.

## Upgrade upstream in a clean PR

1. Start an upgrade branch from up-to-date `main`, with a clean working tree.
2. Once, add the remote:
   `git remote add ocsigen-js_of_ocaml https://github.com/ocsigen/js_of_ocaml.git`.
3. `git fetch ocsigen-js_of_ocaml`, then select a revision:
   `export JSOO_UPSTREAM_REV="$(git rev-parse ocsigen-js_of_ocaml/master)"`.
4. Compare the committed subtree patches against the selected upstream revision:

   ```sh
   git cherry -v "$JSOO_UPSTREAM_REV" \
     "$(git subtree split --ignore-joins --prefix=external/js_of_ocaml)"
   ```

   `-` marks an equivalent upstream patch; `+` means none was found.
   The hashes belong to the synthesized subtree history. Revert the original
   downstream commits whose changes are now present or superseded upstream.
5. `git subtree merge --prefix=external/js_of_ocaml "$JSOO_UPSTREAM_REV"`.
6. Resolve conflicts, build and test, and review the diff against `main`.
   Keep the import merge separate from remaining compatibility fixes and
   preserve patch attribution.
7. Merge the PR **with a merge commit**, never squash or rebase: future subtree
   updates need the imported history and subtree metadata.
