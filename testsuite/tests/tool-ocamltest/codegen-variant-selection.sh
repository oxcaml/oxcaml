#!/bin/sh

# Helper for codegen_variant_selection.ml: runs ocamltest on tests under
# values of codegen_variant that must make them fail, and checks what
# ocamltest says.

ocamltest="$1"

# fails <value of codegen_variant> <text> [<statements>]: the test, which
# is made of the statements (by default, a script alone), fails, and
# ocamltest says <text>
fails () {
  statements=${3:-'script = "true"; script;'}
  cat > selection.ml <<TEST
(* TEST
 codegen_variant = "$1";
 $statements
*)
TEST
  if "$ocamltest" selection.ml > output 2>&1; then
    echo "codegen_variant = \"$1\": the test did not fail:"
    cat output
    exit 1
  fi
  if ! grep -q -F "$2" output; then
    echo "codegen_variant = \"$1\": the test failed without saying '$2':"
    cat output
    exit 1
  fi
}

# excludes <value of codegen_variant> <predicate>: the predicate does not
# hold for the variant that the value selects, whether or not the compiler
# under test has that variant: the test stops there, before a script that
# fails.
excludes () {
  cat > selection.ml <<TEST
(* TEST
 codegen_variant = "$1";
 $2;
 script = "false";
 script;
*)
TEST
  if ! "$ocamltest" selection.ml > output 2>&1 \
     || ! grep -q -F "is not satisfied" output
  then
    echo "codegen_variant = \"$1\": the predicate $2 is satisfied:"
    cat output
    exit 1
  fi
}

# includes <value of codegen_variant> <predicate>: the predicate holds for
# the variant that the value selects, whether or not the compiler under
# test has that variant: the test goes on, and fails, on its script or for
# a variant that the compiler lacks.
includes () {
  cat > selection.ml <<TEST
(* TEST
 codegen_variant = "$1";
 $2;
 script = "false";
 script;
*)
TEST
  if "$ocamltest" selection.ml > output 2>&1 \
     || grep -q -F "is not satisfied" output
  then
    echo "codegen_variant = \"$1\": the predicate $2 is not satisfied:"
    cat output
    exit 1
  fi
}

# A value that starts with a sign is requirements: signed axes, with
# blanks between them and in any order. These ask for frame
# pointers on and stack checks off.
for value in "+fp -sc" "-sc +fp"; do
  excludes "$value" no-frame_pointers
  excludes "$value" stack-checks
  includes "$value" frame_pointers
  includes "$value" no-stack-checks
done

# A value that does not start with a sign is the name of a variant, hyphens
# included: this one has frame pointers and stack checks on.
excludes "fp-sc" no-frame_pointers
excludes "fp-sc" no-stack-checks
includes "fp-sc" frame_pointers
includes "fp-sc" stack-checks

# The same axes in another order are not a name. That is an error wherever
# the selection is read: in variant_available, which skips for a variant
# that the compiler under test lacks, in a block that has only a script,
# and in predicates that the value would otherwise satisfy.
misspelled='codegen_variant "sc-fp" is neither the name of a codegen variant'
fails "sc-fp" "$misspelled" 'variant_available; native;'
fails "sc-fp" "$misspelled"
fails "sc-fp" "$misspelled" 'no-frame_pointers; no-stack-checks; bytecode;'

# These requirements ask for AddressSanitizer and stack checks, which no
# compiler has together, and for the two other axes off: the variant that
# the test fails for lacking shows how the value was read.
fails "+asan +sc -fp -poll" 'has no codegen variant asan-sc ('
fails " -poll +sc -fp +asan" 'has no codegen variant asan-sc ('

# These start with a sign, and are not requirements: the error says what
# is wrong with them, after what it says of every such value. "+fp-sc" is
# a sign before the name of a variant.
fails "+fpp" 'off): "fpp" is not an axis (the axes are asan, fp, poll, sc)'
fails "+base" '"base" is the name of a variant, not an axis'
fails "+fp-sc" '"fp-sc" is the name of a variant, not an axis'
fails "+fp +fp" 'the axis fp is given twice'
fails "+fp -fp" 'the axis fp is given twice'
fails "+fp sc" '"sc" has no sign in front'
fails "+fp -" 'a sign has no axis after it'

# These do not start with a sign, and are not names.
for value in "fp -sc" "fp+sc" "fp sc"; do
  fails "$value" 'is neither the name of a codegen variant'
done
