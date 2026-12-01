#!/bin/sh

# usage: sh overflow_growable.sh <directory of the runtime>
#
# Passes where the runtime can grow a stack and gives it a guard page
# otherwise, which is what overflow.ml tests. A runtime configured with
# --enable-mmap-map-stack does neither, in any codegen variant: it
# allocates each stack once, at its initial size (see alloc_for_stack and
# caml_try_realloc_stack in runtime/fiber.c), which the first recursion of
# the test exceeds.
#
# Where the header that says so is not there to read, the script passes
# and the test runs: ocamltest also runs this script when it writes the
# dune rules of the tests that run on the boot compiler (make testing),
# where the directory is only a placeholder.

header=$1/caml/m.h
if [ -r "$header" ] && grep -q '^#define USE_MMAP_MAP_STACK' "$header"; then
  echo "stacks cannot grow: configured with --enable-mmap-map-stack" \
    > "$ocamltest_response"
  exit "${TEST_SKIP:-125}"
fi
exit "${TEST_PASS:-0}"
