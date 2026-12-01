#!/bin/sh

# The codegen fingerprint depends on the codegen variant that the test runs
# under, so strip it before comparing against the reference.  It is checked
# by codegen_fingerprint.ml.

grep -v -e '^Codegen fingerprint: ' "$1" > "$1.tmp"
mv "$1.tmp" "$1"
