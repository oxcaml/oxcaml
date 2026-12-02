#!/bin/sh
# Link with -link-jsir for wasm_of_ocaml, then replace Link_code_errors_a's
# JSIR with a version that does not export the code Link_code_errors_b
# references and check that linking fails with an error.
#
# Arguments: $1=build_dir $2=ocamlsrcdir

set -eu

BUILD_DIR="$1"
OCAMLSRCDIR="$2"

cd "$BUILD_DIR"

OXCAML_WASM_OF_OCAML="$OCAMLSRCDIR/wasm_of_ocaml"
export OXCAML_WASM_OF_OCAML

compile () {
  "$OCAMLSRCDIR/ocamlopt.opt" -target wasm_of_ocaml -O3 -link-jsir \
    -nostdlib -I "$OCAMLSRCDIR/stdlib" "$@"
}

UNITS="link_code_errors_a.cmx-wasm link_code_errors_b.cmx-wasm \
  link_code_errors.cmx-wasm"

compile $UNITS -o link_code_errors.js

# Replace only Link_code_errors_a.cm-jsir-wasm, keeping the original .cmx-wasm
# that Link_code_errors_b was compiled against to simulate a stale JSIR file.
mkdir -p other
cp link_code_errors_a2.ml other/link_code_errors_a.ml
(cd other && compile -c link_code_errors_a.ml)
cp other/link_code_errors_a.cm-jsir-wasm link_code_errors_a.cm-jsir-wasm

if compile $UNITS -o should_fail.js 2> should_fail.err; then
  echo "ERROR: linked without the code that Link_code_errors_b refers to" >&2
  exit 1
fi
if ! grep -q "Link_code_errors_b refers to the code" should_fail.err \
   || ! grep -q "no linked compilation unit exports" should_fail.err; then
  echo "ERROR: expected an error about the code of another unit, got:" >&2
  cat should_fail.err >&2
  exit 1
fi
