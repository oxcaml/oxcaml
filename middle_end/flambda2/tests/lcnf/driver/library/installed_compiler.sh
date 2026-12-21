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

# Sourced by the checks that run the compiler as a user runs an installed
# one: as ocamlopt, with lean on the path, and with no option for the unix
# library, the Lean runtime or the exporter. The other checks run the
# compiler through ocamlopt_lean, which gives these options (see
# ../../tools/ocamlopt_lean.ml).
#
# The standard library of the build has none of the three directories. The
# directory installed/lib/ocaml, which OCAMLLIB then names, has a link to
# each file of that standard library and, beside them, the three
# directories, as the standard library of an installed compiler has them.
# The directories of the unix library and of the Lean runtime are links. The
# directory of the exporter is a copy, because Lean rejects a source file
# that is a link to a file outside the directory. installed/bin/ocamlopt is
# a link to the compiler of the build, which is found as ocamlopt_lean finds
# it.
staged=
saved_ifs=$IFS
IFS=:
for dir in $PATH; do
  if [ -z "$staged" ] && [ -x "$dir/ocamlopt.opt" ] \
      && [ -d "$dir/../lib/ocaml/lean_runtime" ]; then
    staged=$dir/..
  fi
done
IFS=$saved_ifs
if [ -z "$staged" ] || [ -z "${OCAMLLIB:-}" ]; then
  echo "installed_compiler.sh: no compiler of the build, or no OCAMLLIB" >&2
  exit 2
fi
mkdir -p installed/bin installed/lib/ocaml
ln -s "$staged/bin/ocamlopt.opt" installed/bin/ocamlopt
ln -s "$OCAMLLIB"/* "$staged/lib/ocaml/unix" "$staged/lib/ocaml/lean_runtime" \
  installed/lib/ocaml
cp -R -L "$staged/lib/ocaml/lean_export" installed/lib/ocaml
OCAMLLIB=$PWD/installed/lib/ocaml
case ${LEAN:-lean} in
  */*) PATH=$(dirname "$LEAN"):$PATH ;;
esac
PATH=$PWD/installed/bin:$PATH
export OCAMLLIB PATH
