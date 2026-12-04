#!/bin/sh

# usage: sh root_lookups.sh <library root> <variant>
#
# Makes a library root (see library_root.sh) in which the root and
# the tree of <variant> hold different files under the same names, and
# prints, for each way to name such a file, which of the two the compiler
# takes when it compiles for <variant>.  When <variant> is base,
# there is only one tree, and its files are the variant's.  What the
# compilers say is shown only if one of them fails where it should not.

set -eu

. "$(dirname "$0")/library_root.sh"
make_library_root "$1" "$2"
here=$(pwd -P)
default=$here/root
selected=$here/$selected
log=$here/compilers.log
failed=false
trap '$failed && cat "$log" >&2' EXIT

# The compiler compiles for <variant> without being told: ocamltest runs
# this script with the variant of the block as the default of the compilers
# that it starts.
ocamlopt () {
  echo "+ ocamlopt $*" >> "$log"
  "$ocamlsrcdir/ocamlopt.opt" "$@" >> "$log" 2>&1
}

# trees <command> <argument>...: runs the command for the root and
# then for the tree of the variant, with the tree and what a file of it
# says of itself as the first two arguments.
trees () {
  if [ "$selected" != "$default" ]; then "$@" "$default" "the root"; fi
  "$@" "$selected" "the variant's tree"
}

# The files of the trees, compiled outside them.
mkdir build out
OCAMLLIB=$default; export OCAMLLIB
unit () { # <unit> <tree> <text>: <tree>/pkg/<unit>.cmx and so on
  rm -rf build/unit; mkdir -p build/unit "$2/pkg"
  echo "let () = print_endline \"$3\"" > "build/unit/$1.ml"
  (cd build/unit && ocamlopt -c "$1.ml" \
   && ocamlopt -a -o "$1_lib.cmxa" "$1.cmx")
  # By name: a compiler may leave other things next to its outputs.
  for file in "$1.cmi" "$1.cmx" "$1.o" "$1_lib.cmxa" "$1_lib.a"; do
    cp "build/unit/$file" "$2/pkg/"
  done
}
c_object () { # <tree> <text>: <tree>/probe.o, for probe_user.ml
  if [ "$2" = "the variant's tree" ]; then value=3; else value=1; fi
  printf 'long probe(long unit) { (void)unit; return %s; }\n' $value \
    > build/probe.c
  ${cc} -c build/probe.c -o "$1/probe.o"
}
trees unit marker
trees c_object
cat > out/probe_user.ml <<'EOT'
external probe : unit -> bool = "probe"
let () =
  print_endline (if probe () then "the variant's tree" else "the root")
EOT
(cd out && ocamlopt -c probe_user.ml)

# from_here <description> <argument>...: links a program and runs it.
from_here () {
  description=$1; shift
  rm -f program.exe
  if ocamlopt "$@" -o program.exe && result=$(./program.exe 2>> "$log"); then
    echo "$description: $result"
  else
    failed=true; echo "$description: failed"
  fi
}

from_here "A .cmx file named by its path" "$default/pkg/marker.cmx"
from_here "A .cmx file in a directory given to -I" -I "$default/pkg" marker.cmx
from_here "An archive named by its path" -linkall \
  "$default/pkg/marker_lib.cmxa"
from_here "A C object named by its path" "$default/probe.o" out/probe_user.cmx

# An interface that -open-cmi-x names, next to a directory given to -H.
interface () { # <tree> <text>
  rm -rf build/order; mkdir -p build/order "$1/order"
  if [ "$2" = "the variant's tree" ]; then
    echo 'type t = Variant_tree | Default_tree' > build/order/order.ml
  else
    echo 'type t = Default_tree | Variant_tree' > build/order/order.ml
  fi
  (cd build/order && ocamlopt -c order.ml)
  cp build/order/order.cm* "$1/order/"
}
trees interface
cat > out/first.ml <<'EOT'
let () =
  print_endline
    (if Variant_tree < Default_tree
     then "the variant's tree"
     else "the root")
EOT
from_here "An interface given to -open-cmi-x" -H "$default/order" \
  -open-cmi-x "$default/order/order.cmi" out/first.ml

# A manifest inside the root, named by a manifest outside it: each tree's
# copy names another unit.
MANIFEST_FILES_ROOT=/; export MANIFEST_FILES_ROOT
manifest () { # <tree> <text>
  dir=build/which-$(basename "$1"); mkdir -p "$dir" "$1/manifests"
  echo "let message = \"$2\"" > "$dir/which.ml"
  (cd "$dir" && ocamlopt -c which.ml)
  for file in which.cmi which.cmx; do
    echo "file $file ${here#/}/$dir/$file"
  done > "$1/manifests/inner.manifest"
}
trees manifest
echo "manifest inner ${default#/}/manifests/inner.manifest" > outer.manifest
echo 'let () = print_endline Which.message' > out/which_user.ml
from_here "A manifest inside the root" -I-manifest "$here/outer.manifest" \
  which.cmx out/which_user.ml

# The same by relative paths, from this directory, which is outside the
# root, with the root named by an absolute path and by a relative one.
relatively () {
  from_here "  a .cmx file" root/pkg/marker.cmx
  from_here "  a .cmx file in a directory given to -I" -I root/pkg marker.cmx
  from_here "  a C object" ./root/probe.o out/probe_user.cmx
  from_here "  an interface given to -open-cmi-x" -H root/order \
    -open-cmi-x root/order/order.cmi out/first.ml
}
echo "By relative paths:"
relatively
echo "The same when OCAMLLIB is a relative path:"
OCAMLLIB=root; relatively
from_here "  a .cmx file named by its absolute path" "$default/pkg/marker.cmx"
OCAMLLIB=$default

# Inside the root nothing changes: a root that is named relatively is not
# looked at from there, and a path into it names the root's own file.
if [ "$selected" = "$default" ]; then own="the variant's tree"
else own="the root"; fi
inside () { # <directory> <OCAMLLIB from there> <path of pkg/marker.cmx>
  rm -f program.exe
  if (cd "$1" && OCAMLLIB=$2 && export OCAMLLIB \
      && ocamlopt -nocwd "$3" -o "$here/program.exe") \
     && [ "$(./program.exe 2>> "$log")" = "$own" ]; then
    echo "From inside the root, with OCAMLLIB as \"$2\": the root's own file"
  else
    failed=true; echo "From inside the root, with OCAMLLIB as \"$2\": failed"
  fi
}
inside "$default" . "$default/pkg/marker.cmx"
inside "$default/pkg" .. ../pkg/marker.cmx
