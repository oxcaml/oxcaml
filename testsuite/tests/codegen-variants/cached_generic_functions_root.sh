#!/bin/sh

# usage: sh cached_generic_functions_root.sh root <library root> <copy>
#        sh cached_generic_functions_root.sh links <library tree>
#          <directory of the generator> <compiler> <argument>...
#
# "root" makes a library root that the test can write to: a directory of
# symbolic links to the files of an installation's library root and of its
# variant trees, without their archives of cached generic functions.
#
# "links" generates, in that root, which is OCAMLLIB, the archive of the
# codegen variant that OCAMLPARAM selects, whose tree in the installation
# is <library tree>, and runs the links described in
# cached_generic_functions_root.ml.

archive=cached-generic-functions.a
cached=-use-cached-generic-functions
source=cached_generic_functions_root.ml

link_tree() {
  mkdir -p "$2"
  for file in "$1"/*; do
    case $(basename "$file") in
      variants | "$archive") ;;
      *) ln -s "$file" "$2/" ;;
    esac
  done
}

mode=$1
shift
case $mode in
  root)
    link_tree "$1" "$2"
    for tree in "$1"/variants/*; do
      [ -d "$tree" ] && link_tree "$tree" "$2/variants/$(basename "$tree")"
    done
    ;;
  links)
    case $1 in
      */variants/*)
        variant=$(basename "$1")
        tree=$OCAMLLIB/variants/$variant ;;
      *)
        variant=base
        tree=$OCAMLLIB ;;
    esac
    PATH=$2:$PATH
    shift 2
    generate_cached_generic_functions.exe -codegen-variant "$variant" \
      "$tree/$archive" || exit 2
    "$@" $cached $source -o default-path.exe && ./default-path.exe || exit 2
    "$@" $cached -cached-generic-functions-path "$OCAMLLIB/$archive" \
      $source -o root-path.exe && ./root-path.exe
    ;;
  *)
    echo "cached_generic_functions_root.sh: unknown mode $mode"
    exit 2
    ;;
esac
