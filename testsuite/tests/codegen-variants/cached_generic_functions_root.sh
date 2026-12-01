#!/bin/sh

# usage: sh cached_generic_functions_root.sh root <library root> <copy>
#        sh cached_generic_functions_root.sh links <library tree>
#          <directory of the generator> <compiler> <argument>...
#        sh cached_generic_functions_root.sh flat <library tree> <compiler>
#          <argument>...
#
# "root" makes a library root that the test can write to: a directory of
# symbolic links to the files of an installation's library root and of its
# variant trees, without their archives of cached generic functions.
#
# "links" runs, in that root, which is OCAMLLIB, and for the codegen variant
# that OCAMLPARAM selects, whose tree in the installation is <library tree>,
# the links described in cached_generic_functions_root.ml.
#
# "flat" links the unit that "links" compiled with a copy of <library tree>,
# the tree of a variant under variants/, as the library root.

archive=cached-generic-functions.a
cached=-use-cached-generic-functions
source=cached_generic_functions_root.ml
unit=cached_generic_functions_root.cmx

link_tree() {
  mkdir -p "$2"
  for file in "$1"/*; do
    case $(basename "$file") in
      variants | "$archive") ;;
      *) ln -s "$file" "$2/" ;;
    esac
  done
}

# The text of a log on one line.
text_of() {
  sed -e 's/^ *//' "$1" | tr '\n' ' ' | sed -e 's/ $//'
}

# refused <description> <error> <compiler> <argument>...: a link that must
# fail for want of an archive, with exactly that error.
refused() {
  description=$1
  expected=$2
  shift 2
  if "$@" -o refused.exe > refused.log 2>&1; then
    echo "$description: linked"
    return 1
  fi
  if [ "$(text_of refused.log | sed -e 's/^.*Error: //')" = "$expected" ]; then
    echo "$description: refused"
    return 0
  fi
  echo "$description: not the error $expected:"
  cat refused.log
  return 1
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
        tree=$OCAMLLIB/variants/$variant
        counterpart=", nor $tree/$archive, where a path inside the"
        counterpart="$counterpart standard library directory is looked up"
        counterpart="$counterpart first for the selected codegen variant" ;;
      *)
        variant=base
        tree=$OCAMLLIB
        counterpart= ;;
    esac
    PATH=$2:$PATH
    shift 2
    "$@" -c $source || exit 2
    # The link fails for want of the archive, before it generates the
    # startup code, with the command that generates the archive in the
    # tree of the variant.
    if "$@" $cached -dstartup $unit -o missing.exe > missing.log 2>&1; then
      echo "linked without an archive"
      exit 2
    fi
    command=$(text_of missing.log | sed -n \
      -e 's/.*generate it with \(.*\) (make install .*/\1/p')
    case $command in
      "generate_cached_generic_functions.exe -codegen-variant $variant "*) ;;
      *)
        echo "the error gives no command for $variant:"
        cat missing.log
        exit 2 ;;
    esac
    if ls missing.exe.startup.* > /dev/null 2>&1; then
      echo "the startup code was generated before the error"
      exit 2
    fi
    # The same link with a missing archive that is named: the archive of
    # the library root, which for a variant with a tree of its own is looked
    # up in that tree first, where the command above writes it; and a file
    # elsewhere. The error gives no command: one for the first would write
    # the archive of this variant in the place of that of base. (The root
    # may have its archive by now, from the same links for base: it is set
    # aside for this.)
    named="the cached-generic-functions archive that"
    named="$named -cached-generic-functions-path names"
    if [ -e "$OCAMLLIB/$archive" ]; then
      mv "$OCAMLLIB/$archive" root-archive.aside
    fi
    refused "a missing archive that is named, in the root" \
      "Cannot find $OCAMLLIB/$archive, $named$counterpart" \
      "$@" $cached -cached-generic-functions-path "$OCAMLLIB/$archive" $unit
    status=$?
    if [ -e root-archive.aside ]; then
      mv root-archive.aside "$OCAMLLIB/$archive"
    fi
    [ $status -eq 0 ] || exit 2
    refused "a missing archive that is named, elsewhere" \
      "Cannot find elsewhere/$archive, $named" \
      "$@" $cached -cached-generic-functions-path "elsewhere/$archive" $unit \
      || exit 2
    # The command of the error, run as it is printed.
    if sh -c "$command" > generate.log 2>&1 && [ -e "$tree/$archive" ]; then
      echo "the command of the error message generates the archive"
    else
      echo "the command of the error message fails: $command"
      cat generate.log
      exit 2
    fi
    "$@" $cached $unit -o default-path.exe && ./default-path.exe || exit 2
    "$@" $cached -cached-generic-functions-path "$OCAMLLIB/$archive" \
      $unit -o root-path.exe && ./root-path.exe
    ;;
  flat)
    # The root has no tree for the variant under variants/, and is one: the
    # archive is the root's own, and nothing tells the compiler that a
    # command would generate it in the right place.
    variant=$(basename "$1")
    link_tree "$1" flat-root
    OCAMLLIB=$PWD/flat-root
    export OCAMLLIB
    shift
    expected="Cannot find $OCAMLLIB/$archive, the cached-generic-functions"
    expected="$expected archive for codegen variant '$variant': the standard"
    expected="$expected library directory has no variants/$variant directory,"
    expected="$expected and its own archive is used; name another with"
    expected="$expected -cached-generic-functions-path or drop $cached"
    refused "a missing archive of a root that is the tree of the variant" \
      "$expected" "$@" $cached $unit
    ;;
  *)
    echo "cached_generic_functions_root.sh: unknown mode $mode"
    exit 2
    ;;
esac
