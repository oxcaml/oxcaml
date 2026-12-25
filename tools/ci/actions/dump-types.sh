#!/usr/bin/env bash

#**************************************************************************#
#*                                                                        *#
#*                                 OCaml                                  *#
#*                                                                        *#
#*                  Jacob Van Buren, Jane Street, New York                *#
#*                                                                        *#
#*   Copyright 2026 Jane Street Group LLC                                 *#
#*                                                                        *#
#*   All rights reserved.  This file is distributed under the terms of    *#
#*   the GNU Lesser General Public License version 2.1, with the          *#
#*   special exception on linking described in the file LICENSE.          *#
#*                                                                        *#
#**************************************************************************#

# Write the types that the bootstrap compiler gave the sources in _build/default
# to OUTPUT, as JSON compressed with zstd. dump_types.ml describes the format.
# Run it from the root of the repository, after make boot-compiler.

set -euo pipefail
[ $# = 1 ] || { echo "Usage: $0 OUTPUT" >&2; exit 1; }
output=$(realpath -- "$1")
script_dir=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp "$script_dir/dump_types.ml" "$work/"
# The .cmt files can only be read with the compiler that wrote them.
(cd "$work" && ocamlfind ocamlopt \
  -package compiler-libs.common,yojson -linkpkg dump_types.ml -o dump_types.exe)
commit=$(git rev-parse HEAD)
git ls-tree -r HEAD > "$work/blobs"
cd _build/default
find . -path '*objs/byte/*' \( -name '*.cmt' -o -name '*.cmti' \) -print \
  | sort > "$work/cmts"
mapfile -t cmts < "$work/cmts"
"$work/dump_types.exe" "$commit" "${cmts[@]}" < "$work/blobs" \
  | zstd -10 -q -f -o "$output"
