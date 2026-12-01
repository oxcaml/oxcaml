#!/bin/sh

# Helper for nested_ocamltest.ml, which runs it with and without a codegen
# variant and with settings of its own in OCAMLPARAM, the second argument:
# runs ocamltest on tests of its own, and checks what OCAMLPARAM is for
# them.

ocamltest="$1"
settings="$2"

echo 'let f () = 42' > helper.ml

# nested <name> <selection> <text>: the test passes, or ocamltest says
# <text>. The test compiles a unit from a script, whose compiler takes its
# variant from OCAMLPARAM, and links it with the compiler that ocamltest
# runs for the variant of the test: the link refuses a unit compiled for
# another one.
nested () {
  cat > "$1.ml" <<TEST
(* TEST
 readonly_files = "helper.ml";
 $2
 setup-ocamlopt.byte-build-env;
 script = "\${ocamlrun} \${ocamlopt_byte} -nostdlib -I \${stdlib} -c helper.ml";
 script;
 binary_modules = "helper";
 ocamlopt.byte;
 check-ocamlopt.byte-output;
*)
let () = assert (Helper.f () = 42)
TEST
  env -u OCAMLTESTDIR "$ocamltest" "$1.ml" > "$1.output" 2>&1
  if ! grep -q -F -e "=> passed" -e "$3" -e "native compilers disabled" \
       "$1.output"
  then
    echo "$1: ocamltest did not run the test for its own variant:"
    cat "$1.output"
    exit 1
  fi
}

# No selection: the base variant of the compiler under test.
nested unselected "" "=> passed"

# Poll insertion off and stack checks on, where the compiler under test
# has such a variant.
nested selected 'codegen_variant = "-poll +sc"; variant_available;' \
  'codegen variant meeting -poll +sc available" is not satisfied'

# A test of that run still declares OCAMLPARAM itself.
nested declares 'set OCAMLPARAM = "_,g=1";' "=> passed"

# sees <value>: ocamltest, started with OCAMLPARAM as it is here, gives
# <value> to its tests as their OCAMLPARAM, and nothing as what an
# ocamltest put in front of it
cat > sees.ml <<'TEST'
(* TEST
 script = "env";
 stdout = "${test_source_directory}/sees.output";
 script;
*)
TEST
sees () {
  rm -f sees.output
  env -u OCAMLTESTDIR "$ocamltest" sees.ml > sees.log 2>&1
  if ! grep -q -x -F "OCAMLPARAM=$1" sees.output \
     || grep -q "^OCAMLTEST_OCAMLPARAM_PREFIX=." sees.output
  then
    echo "OCAMLPARAM is not $1 alone for a test:"
    cat sees.log
    grep OCAMLPARAM sees.output
    exit 1
  fi
}

# What the variant of the block of nested_ocamltest.ml put in OCAMLPARAM
# is gone for these tests, and the other settings are as they were. So is
# a value that ocamltest put nothing in front of.
sees "$settings"
(OCAMLPARAM="_,O3=1"; export OCAMLPARAM; sees "$OCAMLPARAM") || exit 1

# refused <value> <settings>: ocamltest does not run with the value in
# OCAMLPARAM, and names the value, the settings of axes that it has and
# where they are.
refused () {
  if OCAMLPARAM="$1" \
       env -u OCAMLTESTDIR "$ocamltest" unselected.ml > refused.output 2>&1
  then
    echo "ocamltest ran with OCAMLPARAM=$1:"
    cat refused.output
    exit 1
  fi
  if ! grep -q -F "OCAMLPARAM=$1 in the environment has a setting for an \
axis of the codegen variant ($2)" refused.output; then
    echo "ocamltest does not name what it refuses in OCAMLPARAM=$1:"
    cat refused.output
    exit 1
  fi
}

# Defaults, before the '_', and settings that the compilers obey whatever
# their command line says, after it.
refused "asan=0,verbose=0,_,stack-checks=1" \
  "asan=0 before its '_', stack-checks=1 after its '_'"
refused ":poll-insertion=0:_:verbose=0:frame-pointers=1" \
  "poll-insertion=0 before its '_', frame-pointers=1 after its '_'"
