#!/usr/bin/env bash

# OxCaml
# Jane Street
#
# MIT License
#
# Copyright (c) 2026 Jane Street Group LLC
# opensource-contacts@janestreet.com
#
# Permission is hereby granted, free of charge, to any person obtaining a
# copy of this software and associated documentation files (the "Software"),
# to deal in the Software without restriction, including without limitation
# the rights to use, copy, modify, merge, publish, distribute, sublicense,
# and/or sell copies of the Software, and to permit persons to whom the
# Software is furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included
# in all copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
# THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
# FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
# DEALINGS IN THE SOFTWARE.

# Compiles the Unix library and the Lean runtime into DIR with the boot
# compiler, which has no Unix library (dune builds that library only in the
# main context). The outputs are unix.cmxa, libunix_stubs.a,
# lean_runtime.cmxa, liblean_runtime_stubs.a and their interfaces. Programs
# are then linked with
#   ocamlopt -I DIR unix.cmxa lean_runtime.cmxa ...
#
# Usage: build_runtime.sh OXCAML_ROOT DIR [RUNTIME_SOURCE_DIR]
# (Run after "make boot-compiler" in OXCAML_ROOT. RUNTIME_SOURCE_DIR defaults
# to OXCAML_ROOT/lean/runtime.)
#
# Environment: CC, the C compiler for the stubs (default: cc).

set -eu -o pipefail

if [ $# -lt 2 ] || [ $# -gt 3 ]; then
  echo "usage: $0 OXCAML_ROOT DIR [RUNTIME_SOURCE_DIR]" >&2
  exit 2
fi
# Absolute, since they are used after changing to DIR.
root=$(cd "$1" && pwd)
dir=$2
runtime=$(cd "${3:-$root/lean/runtime}" && pwd)
unix=$root/otherlibs/unix

ocamlopt="$root/_build/_bootinstall/bin/ocamlopt -nostdlib \
  -I $root/_build/default/stdlib/build -I $root/_build/default/runtime"
cc=${CC:-cc}

mkdir -p "$dir"
cd "$dir"

# The C stubs are those listed in otherlibs/unix/dune.
stubs=$(awk '/foreign_stubs/ { f = 1; next }
  f && /^ *\)$/ { exit }
  f { print $1 }' "$unix/dune")
objects=
for stub in $stubs; do
  $cc -c -O2 -fno-strict-aliasing -fwrapv -D_FILE_OFFSET_BITS=64 \
    -I "$root/runtime" -I "$unix" -o "$stub.o" "$unix/$stub.c"
  objects="$objects $stub.o"
done
ar rc libunix_stubs.a $objects
ranlib libunix_stubs.a

cp "$unix/unix.mli" "$unix/unix.ml" .
$ocamlopt -c -g unix.mli
$ocamlopt -c -g unix.ml
$ocamlopt -a -o unix.cmxa unix.cmx -cclib -lunix_stubs

cp "$runtime"/*.ml "$runtime"/*.mli "$runtime"/*.c .
objects=
for stub in lean_error_stubs lean_file_stubs lean_process_stubs \
  lean_sleep_stubs lean_platform; do
  $cc -c -O2 -fno-strict-aliasing -fwrapv -I "$root/runtime" -I "$unix" \
    -o "$stub.o" "$stub.c"
  objects="$objects $stub.o"
done
ar rc liblean_runtime_stubs.a $objects
ranlib liblean_runtime_stubs.a
# The file that lean/runtime/dune generates.
$ocamlopt -config | awk '
  $1 == "architecture:" { printf "let architecture = \"%s\"\n", $2 }
  $1 == "system:" { printf "let system = \"%s\"\n", $2 }' > lean_target.ml
modules="lean_value lean_mark lean_target lean_exit lean_version \
  lean_from_lcnf lean_identity lean_prim lean_hash lean_nat_intf lean_nat \
  lean_vector lean_sarray lean_array lean_share lean_exn lean_backoff \
  lean_collect lean_task_sleep lean_task_scheduler lean_task_cell \
  lean_task_context lean_task_dropped lean_task_pool lean_task lean_ref \
  lean_thunk lean_sync lean_block lean_copy lean_share_common lean_io_error \
  lean_stream lean_handle lean_file_system lean_process lean_io_intf lean_io \
  lean_name lean_level lean_expr_core lean_expr_eq lean_expr_order \
  lean_expr_print lean_expr lean_panic lean_float lean_fixed_int lean_string \
  lean_arrays lean_tasks lean_runtime lean_program"
objects=
for m in $modules; do
  if [ -f "$m.mli" ]; then $ocamlopt -c -O3 "$m.mli"; fi
  # A module without an implementation only declares signatures.
  if [ -f "$m.ml" ]; then
    $ocamlopt -c -O3 "$m.ml"
    objects="$objects $m.cmx"
  fi
done
$ocamlopt -c -O3 lean_types.mli
$ocamlopt -c -O3 lean_types.ml
$ocamlopt -a -o lean_runtime.cmxa $objects lean_types.cmx \
  -cclib -llean_runtime_stubs
