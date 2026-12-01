#!/bin/sh

# usage: sh root_diagnostics.sh <library tree> <compiler> <argument>...
#
# <library tree> is the tree that serves the codegen variant that OCAMLPARAM
# selects, and OCAMLLIB the library root of the installation. The tree must
# be a variant's own (root/variants/<name>), and the runtime of the variant
# must not be that of base. Tries compilations and links under library
# roots of its own, and writes whether each is refused, and what its error
# says, to the file diagnostics.output; see root_diagnostics.ml.

tree=$1
shift
case $tree in
  */variants/*) ;;
  *) echo "$tree is not the tree of a variant" >&2; exit 2 ;;
esac
root=$OCAMLLIB

# A unit compiled for the base variant, and the same for the selected
# one. The errors are tried for a variant whose object files refer to
# another guard of the runtime than those of base.
guard_of() {
  nm "$1" | grep -o 'caml_runtime_codegen_variant_is_[a-z_]*' | sort -u
}
( unset OCAMLPARAM; "$@" -c link_guard_unit.ml ) || exit 2
"$@" -c -o selected_unit.cmx link_guard_unit.ml || exit 2
if [ "$(guard_of link_guard_unit.o)" = "$(guard_of selected_unit.o)" ]; then
  echo "the variant of $tree has the runtime of base" >&2
  exit 2
fi

describe() {
  text=$(tr '\n' ' ' < "$1" | sed -e 's/  */ /g')
  case $text in
    *"was compiled with codegen configuration"*)
      echo "  the error is about a file compiled for another variant" ;;
    *"Cannot find file"*libasmrunlocal_*)
      echo "  the error is about the runtime library of the variant" ;;
    *"Cannot find file libasmrun_"*)
      echo "  the error is about the default runtime library of the variant" ;;
    *)
      echo "  the error is about something else: $text" ;;
  esac
  case $text in
    *"does not contain codegen variant"*)
      echo "  it notes that the root lacks the variant" ;;
    *)
      echo "  it says nothing of the root" ;;
  esac
}

refused() {
  description=$1
  log=$2
  shift 2
  echo "$description:"
  if "$@" > "$log" 2>&1; then
    echo "  not refused"
  else
    describe "$log"
  fi
}

# ./root: a library root with the tree of the variant (see library_root.sh),
# and with directories of its own. pkg and plain are the root's alone: a
# unit compiled for base, and what does not depend on the variant, an
# interface and a C header. The root and the tree both have a directory
# both, whose interfaces differ.
. "$(dirname "$0")/library_root.sh"
make_library_root "$root" "$(basename "$tree")" || exit 2
mkdir root/pkg root/plain root/both "$selected/both"
echo 'let f x = x + 1' > root/pkg/p.ml
echo 'type t = int' > root/plain/i.mli
echo '#define PLAIN 1' > root/plain/plain.h
echo 'type t = Root' > root/both/w.mli
echo 'type t = Tree' > "$selected/both/w.mli"
for file in root/pkg/p.ml root/plain/i.mli root/both/w.mli \
            "$selected/both/w.mli"; do
  ( unset OCAMLPARAM
    cd "$(dirname "$file")" && "$@" -c "$(basename "$file")" ) || exit 2
done

# What the cases compile. alone.ml uses nothing of the standard library:
# a link of it takes no unit from the library root.
echo 'let () = print_int (P.f 1)' > uses_p.ml
echo 'let id (x : I.t) = x' > uses_i.ml
echo 'let tree = W.Tree' > uses_w.ml
printf '#include "plain.h"\nint plain(void) { return PLAIN; }\n' > uses_h.c
echo 'let unused = ()' > alone.ml

# A runtime library that only exists for the base variant.
mkdir flavor
cp "$root"/libasmrun.a flavor/libasmrunlocal.a

{
  # A unit compiled for the base variant, linked for the selected one, and
  # one that is imported. (In a subshell: whether an assignment in front
  # of a function call outlives the call depends on the shell.)
  ( OCAMLLIB=$tree
    refused "the root is the tree of the variant" tree.log \
      "$@" link_guard_unit.cmx -o tree.exe
    refused "the same root, and a unit that is imported" import.log \
      "$@" -I root/pkg -c uses_p.ml
    refused "the same root, and a runtime library that it lacks" \
      tree-flavor.log \
      "$@" -I flavor -runtime-variant local alone.ml -o tree-flavor.exe )
  mkdir bare
  for file in "$root"/*; do
    case $(basename "$file") in
      variants) ;;
      *) ln -s "$file" bare/ ;;
    esac
  done
  ( OCAMLLIB=$PWD/bare
    refused "the root has no tree for the variant" bare.log \
      "$@" link_guard_unit.cmx -o bare.exe
    refused "the same root, and a link that takes no unit from it" \
      lacking.log "$@" -output-complete-obj alone.ml -o lacking.o )
  # Directories that are named with "+". The library of the root alone is
  # compiled against and linked: whichever reads p.cmx first refuses it.
  ( OCAMLLIB=$PWD/root
    refused "+both, which the tree of the variant has" both.log \
      "$@" -I +both -c uses_w.ml
    refused "+pkg, a library of the root alone" pkg.log \
      "$@" -I +pkg p.cmx uses_p.ml -o uses_p.exe
    refused "+plain, of the root alone: an interface" interface.log \
      "$@" -I +plain -c uses_i.ml
    refused "+plain, of the root alone: a C header" header.log \
      "$@" -I +plain -c uses_h.c )
  refused "a runtime library of the base variant alone" flavor.log \
    "$@" -I flavor -runtime-variant local root_diagnostics.ml -o flavor.exe
} > diagnostics.output 2>&1
