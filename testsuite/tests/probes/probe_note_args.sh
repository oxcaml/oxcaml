#!/bin/sh
set -eu
# Print the name of each probe in the probe notes, with the number of
# arguments that its note describes.
awk '
  /\.ascii\t"ocaml_2\\0"/ { state = 1; next }
  state == 1 { name = $0; state = 2; next }
  state == 2 {
    args = $0
    sub(/^[ \t]*\.ascii[ \t]*/, "", name)
    sub(/^[ \t]*\.ascii[ \t]*/, "", args)
    gsub(/^"|\\0"$/, "", name)
    gsub(/^"|\\0"$/, "", args)
    n = (args == "") ? 0 : split(args, parts, " ")
    print name ": " n
    state = 0
  }
' "$1" | sort
