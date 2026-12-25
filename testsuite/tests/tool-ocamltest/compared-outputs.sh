#!/bin/sh

# Helper for compared_outputs.ml. With -no-diff, ocamltest does not compare an
# output with its reference: it keeps a copy of the output, under a name that
# the dune rule of the test repeats, and dune compares the two. The rule is
# written in one directory and the test runs in another. This script does
# both for a test with two references, one of them in a subdirectory, and
# prints what the run kept under each name of the rule.

ocamltest="$ocamlsrcdir/ocamltest/ocamltest"

# As in a dune rule: the build directory of a test is beside the test.
unset OCAMLTESTDIR

for dir in run/here rule/somewhere/else; do
  mkdir -p $dir/sub || exit 1
  echo one > $dir/one.reference
  echo two > $dir/sub/two.reference
  cat > $dir/child.ml <<'END'
(* TEST
 setup-simple-build-env;
 output = "${test_build_directory}/out";
 {
   reference = "${test_source_directory}/one.reference";
   script = "echo one";
   script;
   check-program-output;
 }
 {
   reference = "${test_source_directory}/sub/two.reference";
   script = "echo two";
   script;
   check-program-output;
 }
*)
END
done

(cd rule/somewhere/else &&
 "$ocamltest" -no-ocamlsrcdir -dune -list-tests . > rules) || cat rules
cd run/here || exit 1
"$ocamltest" -no-diff child.ml > log 2>&1 || cat log
for kept in $(tr -s ' ()' '\n\n\n' < ../../rule/somewhere/else/rules \
              | grep __ | sort); do
  if [ -f "$kept" ]; then
    echo "$(dirname "$kept"): $(cat "$kept")"
  else
    echo "$(dirname "$kept"): the run kept nothing under the rule's name"
  fi
done
