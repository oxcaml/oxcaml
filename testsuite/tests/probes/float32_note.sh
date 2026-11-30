#!/bin/sh
# Print the arguments recorded in the probe notes.
grep -o '"[0-9][^"]*@%[^"]*"' "$1"
