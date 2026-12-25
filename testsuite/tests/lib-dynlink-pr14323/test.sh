#!/bin/sh

set -eu

# Arguments: $1=ocamlopt.opt $2=stdlib $3=otherlibs/dynlink $4=otherlibs/unix
# The test names them on the command line of the script, rather than leaving
# the script to find them from ocamlsrcdir, so that ocamltest knows what the
# test depends on.

ocamlopt_opt="$1"
stdlib_dir="$2"
dynlink_dir="$3"
unix_dir="$4"

ocamlopt () {
  "$ocamlopt_opt" \
    -nostdlib \
    -I "$stdlib_dir" \
    -I "$dynlink_dir" \
    -I "$unix_dir" \
    "$@"
}

cat >lib.ml <<EOF
let s = "Hello natdynlink!"
EOF

# Build toto.cmxs against the original lib.cmi

ocamlopt -c lib.ml
ocamlopt -shared -o toto.cmxs toto.ml

# Update lib.cmi

echo 'let x = 42' >>lib.ml
ocamlopt -c lib.ml
ocamlopt -o main.exe dynlink.cmxa unix.cmxa lib.cmx main.ml

# At this point, toto.cmxs no longer loads as the lib.cmi that has been recorded
# in main.exe does not match the one used when building toto.cmxs

./main.exe &
PID=$!

# Rebuild toto.cmxs against the updated lib.cmi

sleep 1
ocamlopt -shared -o toto.cmxs toto.ml

if wait $PID; then
  exit ${TEST_PASS}
else
  exit ${TEST_FAIL}
fi
