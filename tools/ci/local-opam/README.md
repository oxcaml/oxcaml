# Local Opam Repository

This is a local Opam repository containing a patched OCaml compiler for the OxCaml CI builds.

## Purpose

The GitHub Actions CI needs OCaml 4.14.2 with a specific patch applied. Therefore, we define it as an opam package here so that the `ocaml/setup-ocaml` action can install it directly.

Additionally, if we ever need other dependencies from opam, we can add them here. and they
will be automatically cached by ocaml/setup-ocaml.

## Packages

- `ocaml-base-compiler.5.4.0+oxcaml`: OCaml 5.4.0 with the patch that OxCaml
  needs to bootstrap on arm64. CI builds OxCaml with it (through
  `oxcaml-ci-deps`), and `default.nix` applies the same patch.
- `ocaml-base-compiler.5.4.0+oxcaml+oxmut`: the same with oxcov, the coverage
  support for OxCaml's boot compilers: `ocamlopt -oxmut-coverage` and the
  `oxmut` tool, which it installs. It is for configuring OxCaml with
  `--with-oxmut` (see "Coverage" in `HACKING.ox.adoc`), and only for
  x86_64 Linux, as only amd64 code is instrumented. Its `files` has a copy of
  the `+oxcaml` patch, applied first; `default.nix`, with `oxmut = true`,
  applies the same two patches, and `nix develop .#oxmut` is the dev shell
  with it. With opam, for example in a new switch:

      opam switch create oxcov --empty
      opam repo add oxcaml-local "$PWD/tools/ci/local-opam"
      opam install ocaml-base-compiler.5.4.0+oxcaml+oxmut dune.3.23.1 menhir
