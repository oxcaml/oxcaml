#!/bin/sh

# Helper for shell_env.ml: prints a test as a shell script with
# "ocamltest -shell", and shows what the lines of that script about two
# variables do to the environment, and where its command sends its output.

ocamltest="$1"

# The test that this script writes, in the build directory of shell_env.ml.
inner=shell_env_inner

cat > $inner.ml <<'TEST'
(* TEST
 unset REMOVED;
 set SPACED = "two words; and more";
 stdout = "out.txt";
 stderr = "err.txt";
 script = "true";
 script;
*)
TEST

REMOVED=inherited
export REMOVED
if ! "$ocamltest" -shell $inner.ml > $inner.sh; then
  echo "ocamltest -shell failed"
  exit 1
fi

grep -E '^(unset REMOVED$|export SPACED=)' $inner.sh > $inner.env
. ./$inner.env
echo "REMOVED is ${REMOVED-not set}"
echo "SPACED is $SPACED"
sed -n 's/^true /the command has /p' $inner.sh
