#!/bin/sh
set -eu

wasm=$1
js=$2
node=$3
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT

./gen.exe "$dir"
for file in "$dir"/*.cm-jsir-wasm; do
  name=${file##*/}
  case $name in ua.*|ub.*) continue;; esac
  "$wasm" compile --enable=portable-int "$file" -o "$dir/test.js"
  expected=0
  if [ "$name" = failing.cm-jsir-wasm ]; then expected=2; fi
  status=0
  "$node" "$dir/test.js" || status=$?
  if [ "$status" != "$expected" ]; then
    echo "$name: expected exit status $expected, got $status" >&2
    if [ "$status" -gt 0 ]; then
      sed -n "${status}p" "${file%.cm-jsir-wasm}.checks" >&2
    fi
    exit 1
  fi
done

"$wasm" build-runtime --enable=portable-int -o "$dir/runtime.wasma"
for unit in ua ub; do
  "$wasm" compile --enable=portable-int "$dir/$unit.cm-jsir-wasm" -o "$dir/$unit.wasmo"
done
"$wasm" link --enable=portable-int -o "$dir/units.js" "$dir/runtime.wasma" "$dir/ua.wasmo" "$dir/ub.wasmo"
"$node" "$dir/units.js"

JSIR_TARGET=js ./gen.exe "$dir"
for file in "$dir"/*.cm-jsir-js; do
  if "$js" compile "$file" -o "$dir/test.js" 2> "$dir/error"; then
    echo "$file: js_of_ocaml unexpectedly accepted explicit closures" >&2
    exit 1
  fi
  if ! grep -q 'JavaScript backend does not support the explicit closure representation' "$dir/error"; then
    cat "$dir/error" >&2
    exit 1
  fi
done
