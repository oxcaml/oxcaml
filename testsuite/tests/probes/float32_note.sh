#!/bin/sh
set -eu
# Print the arguments recorded in the probe notes.
grep -o '"[0-9][^"]*@%[^"]*"' "$1"
