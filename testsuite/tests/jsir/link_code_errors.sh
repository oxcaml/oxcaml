#!/bin/sh
# Link with -link-jsir for wasm_of_ocaml, then replace Link_code_errors_a's
# JSIR with a version that does not export the code Link_code_errors_b
# references and check that linking fails with an error. Also check the
# calling convention when archiving and linking separately compiled units.
#
# Arguments: $1=build_dir $2=ocamlsrcdir

set -eu

BUILD_DIR="$1"
OCAMLSRCDIR="$2"

cd "$BUILD_DIR"

OXCAML_WASM_OF_OCAML="$OCAMLSRCDIR/wasm_of_ocaml"
export OXCAML_WASM_OF_OCAML

separate () {
  "$OCAMLSRCDIR/ocamlopt.opt" -target wasm_of_ocaml -O3 \
    -nostdlib -I "$OCAMLSRCDIR/stdlib" "$@"
}

compile () {
  separate -link-jsir "$@"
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

mkdir -p abi
cp link_code_errors_a.ml link_code_errors_b.ml abi/
cd abi

separate -c link_code_errors_a.ml
separate -c -jsoo-opt-compile --disable=flambda-kinds link_code_errors_b.ml
separate -a -o libb.cmxa-wasm link_code_errors_b.cmx-wasm

expect_mismatch () {
  first="$1"
  second="$2"
  shift 2
  if separate "$@" 2> mismatch.err; then
    echo "ERROR: incompatible calling conventions accepted: $first, $second" >&2
    exit 1
  fi
  if ! grep -Fq "$first: flambda-kinds=true" mismatch.err \
     || ! grep -Fq "$second: flambda-kinds=false" mismatch.err; then
    echo "ERROR: expected a flambda-kinds mismatch, got:" >&2
    cat mismatch.err >&2
    exit 1
  fi
}

expect_mismatch link_code_errors_a.cmo-wasm link_code_errors_b.cmo-wasm \
  -a -o mixed.cmxa-wasm link_code_errors_a.cmx-wasm link_code_errors_b.cmx-wasm
# The diagnostic should name the first JSIR input, not the runtime.
expect_mismatch stdlib.cma-wasm libb.cma-wasm \
  link_code_errors_a.cmx-wasm libb.cmxa-wasm -o archive.js
