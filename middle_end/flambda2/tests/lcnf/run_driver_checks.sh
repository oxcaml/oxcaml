#!/usr/bin/env bash

# OxCaml
# Jane Street
#
# MIT License
#
# Copyright (c) 2026 Jane Street Group LLC
# opensource-contacts@janestreet.com
#
# Permission is hereby granted, free of charge, to any person obtaining a
# copy of this software and associated documentation files (the "Software"),
# to deal in the Software without restriction, including without limitation
# the rights to use, copy, modify, merge, publish, distribute, sublicense,
# and/or sell copies of the Software, and to permit persons to whom the
# Software is furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included
# in all copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
# THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
# FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
# DEALINGS IN THE SOFTWARE.

# Checks of how the driver compiles and links Lean modules, and of what the
# interfaces that OxCaml code sees let it do, for what run.sh, which compares
# the output of programs, cannot express.
#
# Usage: run_driver_checks.sh WORK_DIR
#
# Environment: OCAMLOPT, LEAN, LEAN_TEST_LIBS and LEAN_TEST_TIMEOUT, as for
# run.sh.
#
# The checks run in WORK_DIR/driver_checks and keep what is compiled from
# Lean's libraries in WORK_DIR/_lean, as run.sh does. Each command that a
# check runs leaves its output in a file of its own there, named after the
# check.

set -eu -o pipefail

if [ $# -ne 1 ]; then
  echo "usage: $0 WORK_DIR" >&2
  exit 2
fi
work=$1
here=$(cd "$(dirname "$0")" && pwd)
. "$here/common.sh"
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}
libs=${LEAN_TEST_LIBS:-}
timeout=${LEAN_TEST_TIMEOUT:-300}
positive_integer LEAN_TEST_TIMEOUT "$timeout" || exit 2
flags="-O3 -I ../_lean -lean-dir ../_lean -lean $lean"

mkdir -p "$work/driver_checks"
cd "$work/driver_checks"

# The checks are functions called as conditions, where a failing command does
# not end the script: each step that has to succeed is followed by
# [|| return 1]. [check] is the name of the check that runs.

# Sets [log] to the name of a new file for the output of a command of the
# check: NAME after the check and the number of the command.
logs=0
new_log() {
  logs=$((logs + 1))
  log=$check.$logs.$1
  # What an earlier run of the script left under that name.
  rm -f "$log" "$log".*
}

compile() {
  local log status=0
  new_log compile.log
  $ocamlopt $flags "$@" > "$log" 2>&1 || status=$?
  if [ "$status" != 0 ]; then
    echo "  $check: ocamlopt $* exited $status, expected 0; see $PWD/$log"
    return 1
  fi
}

# Runs a command that has to exit with a nonzero status and a diagnostic
# containing the given text.
fails_with() {
  local text=$1 log ending
  shift
  new_log failure.log
  run_limited "$timeout" "$log.ending" "$@" > "$log" 2>&1 || return 1
  ending=$(cat "$log.ending") || return 1
  case $ending in
    "exit 0" | signal* | timeout | not*) ;;
    *) if grep -q -F -e "$text" "$log"; then return 0; fi ;;
  esac
  echo "  $check: $* $(describe_ending "$timeout" "$ending"), expected a" \
    "nonzero exit and a diagnostic containing \"$text\"; see $PWD/$log"
  return 1
}

# Runs ./EXE with the arguments given, which has to exit with STATUS and to
# print exactly EXPECTED, read with printf's escapes (\n), on standard output.
runs() {
  local exe=$1 status=$2 expected=$3 log out ending
  shift 3
  new_log "$exe.out"
  out=$log
  printf '%b' "$expected" > "$out.expected" || return 1
  run_limited "$timeout" "$out.ending" "./$exe" "$@" < /dev/null \
    > "$out" 2> "$out.stderr" || return 1
  ending=$(cat "$out.ending") || return 1
  if [ "$ending" != "exit $status" ] || ! cmp -s "$out.expected" "$out"; then
    echo "  $check: $exe${*:+ $*} $(describe_ending "$timeout" "$ending")," \
      "stdout \"$(escaped < "$out")\"; expected exit $status, stdout" \
      "\"$(escaped < "$out.expected")\"; see $PWD/$out.stderr"
    return 1
  fi
}

# Its standard input with backslashes and newlines escaped.
escaped() {
  perl -0777 -p -e 's/\\/\\\\/g; s/\n/\\n/g'
}

# A client compiled against an interface of a Lean module that has changed
# since cannot be linked with the module, even under -opaque.
check_stale_interface() {
  echo 'def word : String := "hello"' > Swap.lean
  compile -c -opaque Swap.lean || return 1
  cat > swap_client.ml <<END
let () =
  Lean_types.Program.start ();
  print_endline Swap.word
END
  compile -c swap_client.ml || return 1
  echo 'def word : Bool := true' > Swap.lean
  compile -c -opaque Swap.lean || return 1
  fails_with "inconsistent assumptions over interface Swap" \
    $ocamlopt $flags $libs Swap.cmx swap_client.cmx -o swap.exe
}

# Several Lean modules, or several files of their code, can be compiled by
# one command; with -c -o they are refused, like several OxCaml files.
check_several_inputs() {
  echo 'def squareSucc (n : Nat) : Nat := n * n + 1' > Multia.lean
  echo 'def cubeSucc (n : Nat) : Nat := n * n * n + 1' > Multib.lean
  compile -c Multia.lean Multib.lean || return 1
  cat > multi_client.ml <<END
let () =
  Lean_types.Program.start ();
  let n = Lean_types.Nat.of_int 3 in
  print_endline (Lean_types.Nat.to_string (Multia.square_succ n));
  print_endline (Lean_types.Nat.to_string (Multib.cube_succ n))
END
  compile $libs Multia.cmx Multib.cmx multi_client.ml -o multi.exe || return 1
  runs multi.exe 0 '10\n28\n' || return 1
  cp ../_lean/Multia.lcnf ../_lean/Multib.lcnf . || return 1
  # What is compiled from the LCNF files is all that there is.
  rm -f Multia.cmx Multia.o Multib.cmx Multib.o || return 1
  compile -c Multia.lcnf Multib.lcnf || return 1
  if ! [ -f Multia.cmx ] || ! [ -f Multia.o ] || ! [ -f Multib.cmx ] \
      || ! [ -f Multib.o ]; then
    echo "  $check: compiling Multia.lcnf and Multib.lcnf did not make" \
      "their .cmx and .o files"
    return 1
  fi
  fails_with "incompatible with compiling multiple files" \
    $ocamlopt $flags -c -o multi.cmx Multia.lcnf Multib.lcnf || return 1
  fails_with "incompatible with compiling multiple files" \
    $ocamlopt $flags -c -o multi.cmx Multia.lean Multib.lean
}

# The units of an archive, in order.
archived_units() {
  ar t "$1" > archive.members || return 1
  grep '\.o$' archive.members | sed 's/\.o$//'
}

# The order of the units in the archive of Lean's libraries, which is the
# order in which they are initialised, depends only on which units there are:
# every unit comes after those it depends on, and making the archive again
# from a record of the units in another order (the reverse) gives the same
# archive order.
check_archive_order() {
  local unit import imports objinfo
  echo 'def probe : Nat := 1' > Orderprobe.lean
  compile -c Orderprobe.lean || return 1
  archived_units ../_lean/lean_lib.a > archive.first || return 1
  if [ "$(wc -l < archive.first)" -lt 2 ]; then
    echo "  the archive has fewer than two units; see $PWD/archive.first"
    return 1
  fi
  # The record of the units is what the archive has.
  if ! sort ../_lean/LIBRARY | cmp -s - <(sort archive.first); then
    echo "  ../_lean/LIBRARY does not list the units of" \
      "../_lean/lean_lib.a; compare it with $PWD/archive.first"
    return 1
  fi
  # And the units of the library of OxCaml are in the same order.
  objinfo=$(dirname "$(command -v "${ocamlopt%% *}")")/ocamlobjinfo
  "$objinfo" ../_lean/lean_lib.cmxa > cmxa.info || return 1
  sed -n 's/^Name: //p' cmxa.info > cmxa.units || return 1
  if ! cmp -s archive.first cmxa.units; then
    echo "  the units of ../_lean/lean_lib.cmxa are not in the order of" \
      "../_lean/lean_lib.a; compare $PWD/cmxa.units and $PWD/archive.first"
    return 1
  fi
  while read -r unit; do
    if ! imports=$(sed 's/\./__/g' "../_lean/$unit.deps"); then
      echo "  $unit: cannot read ../_lean/$unit.deps"
      return 1
    fi
    for import in $imports; do
      # Unit names start with a capital letter.
      import=$(echo "$import" | cut -c1 | tr a-z A-Z)$(echo "$import" \
        | cut -c2-)
      # One process reads the archive: of two joined by a pipe, the one
      # that finds the import can leave before the other has written all
      # it has, and the signal that stops the writer fails the pipeline.
      if ! awk -v unit="$unit" -v import="$import" '
          $0 == import { found = 1 }
          $0 == unit { exit }
          END { exit !found }' archive.first
      then
        echo "  $unit: $import missing or not earlier in ../_lean/lean_lib.a"
        return 1
      fi
    done
  done < archive.first
  sort -r ../_lean/LIBRARY > LIBRARY.reversed || return 1
  if cmp -s LIBRARY.reversed ../_lean/LIBRARY; then
    echo "  ../_lean/LIBRARY is already sorted in reverse: the check would" \
      "not change the order of its input"
    return 1
  fi
  mv ../_lean/lean_lib.a lean_lib.first.a || return 1
  mv LIBRARY.reversed ../_lean/LIBRARY || return 1
  compile -c Orderprobe.lean || return 1
  archived_units ../_lean/lean_lib.a > archive.second || return 1
  if ! cmp -s archive.first archive.second; then
    echo "  the archive order changed; compare $PWD/archive.first and" \
      "$PWD/archive.second"
    return 1
  fi
}

# A module imported only for what its initialiser does has to be linked, and
# is initialised before the module that imports it.
check_imported_initialisers() {
  echo 'initialize seen : IO.Ref (List String) ← IO.mkRef []' > Seen.lean
  printf 'import Seen\ninitialize seen.modify ("one" :: ·)\n' > Seenone.lean
  cat > Seenmain.lean <<END
import Seen
import Seenone
def main : IO Unit := do IO.println (← seen.get)
END
  compile -c Seen.lean || return 1
  compile -c Seenone.lean || return 1
  compile -c Seenmain.lean || return 1
  compile $libs Seen.cmx Seenone.cmx Seenmain.cmx -o seen.exe || return 1
  runs seen.exe 0 '[one]\n' || return 1
  fails_with "No implementations provided" \
    $ocamlopt $flags $libs Seen.cmx Seenmain.cmx -o seen.exe
}

# A Lean type whose OxCaml name would be that of the type of an unboxed
# field does not take its place in the interface, which would then say
# that the field holds a value of the Lean type, a pointer, and not the
# scalar that is there.
check_scalar_type_names() {
  cat > Scalarnames.lean <<END
inductive Int64U where
  | boxed (name : String)
  | absent

inductive NativeintU where
  | sized (name : String)
  | unsized

inductive Float32U where
  | single (name : String)
  | double

structure Scalars where
  name : String
  wide : UInt64
  size : USize
  single : Float32

def scalars : Scalars :=
  { name := "scalars", wide := 5000000000, size := 6, single := 7.5 }

def describe (a : Int64U) (b : NativeintU) (c : Float32U) : String :=
  let a := match a with | .boxed name => name | .absent => "absent"
  let b := match b with | .sized name => name | .unsized => "unsized"
  let c := match c with | .single name => name | .double => "double"
  s!"{a} {b} {c}"
END
  cat > scalarnames_client.ml <<END
external box_int64 : int64_u -> int64 = "%box_int64"

external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

external box_float32 : float32_u -> float32 = "%box_float32"

external float_of_float32 : float32 -> float = "%floatoffloat32"

let () =
  Lean_types.Program.start ();
  let s = Scalarnames.scalars in
  Printf.printf "%s %Ld %nd %g %s\\n" s.Scalarnames.name
    (box_int64 s.Scalarnames.wide)
    (box_nativeint s.Scalarnames.size)
    (float_of_float32 (box_float32 s.Scalarnames.single))
    (Scalarnames.describe (Scalarnames.Boxed "a") Scalarnames.Unsized
       Scalarnames.Double)
END
  compile -c Scalarnames.lean || return 1
  compile $libs Scalarnames.cmx scalarnames_client.ml -o scalarnames.exe \
    || return 1
  runs scalarnames.exe 0 'scalars 5000000000 6 7.5 a unsized double\n' \
    || return 1
}

# The arrays in the interface of the runtime all say what they hold, so
# OxCaml code that reads an element of an array as something else than what
# was stored there is not well typed; nor is code that takes the elements of
# an array for bytes or floats when they are not.
check_array_element_types() {
  local use
  cat > elements_arrays.ml <<END
module R = struct
  include Lean_runtime

  external untag : int -> int# = "%untag_int"

  external unbox_float : float -> float# = "%unbox_float"

  let nat_of_int = Lean_nat.nat_of_int
end

let zero = R.nat_of_int 0

let first = R.lean_usize_of_nat zero

let bytes = R.lean_byte_array_replicate (R.nat_of_int 1) (R.untag 3)

let floats =
  R.lean_float_array_push (R.lean_mk_empty_float_array zero)
    (R.unbox_float 1.5)

let strings = R.lean_array_mk ["a"; "b"]

let entries = R.lean_io_read_dir "."
END
  cat elements_arrays.ml - > elements_typed.ml <<END

let (_ : int) =
  R.lean_array_fget_borrowed (R.lean_byte_array_data bytes) zero

let (_ : float) =
  R.lean_array_uget_borrowed (R.lean_float_array_data floats) first

let (_ : string R.lean_array) = R.lean_array_fswap strings zero zero

let (_ : R.byte_array) = R.lean_byte_array_mk (R.lean_byte_array_data bytes)

let (_ : R.float_array) =
  R.lean_float_array_mk (R.lean_float_array_data floats)

let (_ : (string * string) option) =
  Result.to_option (Result.map (fun a -> R.lean_array_fget a zero) entries)
END
  compile -c elements_typed.ml || return 1
  while IFS= read -r use; do
    { cat elements_arrays.ml; echo "let _ = $use"; } > elements_ill_typed.ml
    fails_with "but an expression was expected of type" \
      $ocamlopt $flags -c elements_ill_typed.ml || return 1
  done <<END
(R.lean_array_fget_borrowed (R.lean_byte_array_data bytes) zero : string)
(R.lean_array_uget_borrowed (R.lean_float_array_data floats) first : string)
(R.lean_array_fswap strings zero zero : int R.lean_array)
R.lean_byte_array_mk strings
R.lean_float_array_mk strings
Result.map (fun a -> (R.lean_array_fget_borrowed a zero : int)) entries
END
}

# The program made of a Lean module runs the declaration that Lean calls
# [main], with the command line and the exit status if it has them, whatever
# other declaration would be named [main] in OxCaml: OxCaml code calls that
# one by another name. A module that does not declare [main] is not a
# program, even if it has such a declaration.
check_entry_point() {
  cat > Entry.lean <<END
def Main : IO Unit := IO.println "not the entry point"

def main : IO Unit := IO.println "the entry point"
END
  compile -c Entry.lean || return 1
  compile $libs Entry.cmx -o entry.exe || return 1
  runs entry.exe 0 'the entry point\n' || return 1
  cat > entry_client.ml <<END
let () =
  Lean_types.Program.start ();
  let first = Entry.main_2 () in
  let second = Entry.main () in
  match first, second with
  | Ok (), Ok () -> ()
  | (Ok () | Error _), (Ok () | Error _) -> exit 1
END
  compile $libs Entry.cmx entry_client.ml -o entry_client.exe || return 1
  runs entry_client.exe 0 'not the entry point\nthe entry point\n' \
    || return 1
  cat > Entryargs.lean <<END
def Main (args : List String) : IO UInt32 := do
  IO.println s!"not the entry point {args}"
  return 3

def main (args : List String) : IO UInt32 := do
  IO.println s!"the entry point {args}"
  return 7
END
  compile -c Entryargs.lean || return 1
  compile $libs Entryargs.cmx -o entryargs.exe || return 1
  runs entryargs.exe 7 'the entry point [a, b]\n' a b || return 1
  echo 'def Main : IO Unit := IO.println "not the entry point"' > Entry.lean
  compile -c Entry.lean || return 1
  compile $libs Entry.cmx -o entry.exe || return 1
  # A module with no main: the program runs no declaration.
  runs entry.exe 0 '' || return 1
}

# A Lean type with computed fields is abstract in the interface: Lean stores
# the computed values in its blocks as extra fields, which its constructors
# do not have, so OxCaml code that matched on a value would read the wrong
# field and code that built one would make a block too small. Values of the
# type can still be passed around, also in fields of other types. [Lean.Name]
# is such a type.
check_computed_field_types() {
  local use
  cat > Computedtype.lean <<END
inductive Node where
  | leaf
  | mark (s : String)
with
  @[computed_field] desc : Node → String
    | .leaf => "leaf"
    | .mark _ => "cached"

structure Holder where
  node : Node
  count : Nat

@[noinline] def make (s : String) : Node := .mark s

def holder (s : String) : Holder := { node := make s, count := 1 }

def text : Node → String
  | .leaf => "leaf"
  | .mark s => s
END
  compile -c Computedtype.lean || return 1
  cat > computedtype_client.ml <<END
let () =
  Lean_types.Program.start ();
  let h = Computedtype.holder "x" in
  print_endline (Computedtype.text h.Computedtype.node);
  print_endline (Computedtype.node_desc (Computedtype.make "y"))
END
  compile $libs Computedtype.cmx computedtype_client.ml \
    -o computedtype.exe || return 1
  runs computedtype.exe 0 'x\ncached\n' || return 1
  while IFS= read -r use; do
    echo "let _ = $use" > computedtype_ill_typed.ml
    fails_with "Unbound constructor" \
      $ocamlopt $flags -c computedtype_ill_typed.ml || return 1
  done <<END
match Computedtype.make "x" with Computedtype.Mark s -> s | _ -> ""
Computedtype.text (Computedtype.Mark "x")
(Init__Prelude.Anonymous : Init__Prelude.lean_name)
END
}

# The interface of a Lean module has no value for a declaration marked
# unsafe, whose type does not say what it can do: [unsafeCast] would cast
# anything to anything. A safe declaration implemented by an unsafe one is
# there, with its own type.
check_unsafe_declarations() {
  local use
  cat > Unsafedecls.lean <<END
unsafe def forge (n : Nat) : String := unsafeCast n

unsafe def countImpl (s : String) : Nat := s.length

@[implemented_by countImpl] def count (s : String) : Nat := s.length

def word : String := "safe"
END
  compile -c Unsafedecls.lean || return 1
  cat > unsafedecls_client.ml <<END
let () =
  Lean_types.Program.start ();
  print_endline Unsafedecls.word;
  print_endline (Lean_types.Nat.to_string (Unsafedecls.count "four"))
END
  compile $libs Unsafedecls.cmx unsafedecls_client.ml -o unsafedecls.exe \
    || return 1
  runs unsafedecls.exe 0 'safe\n4\n' || return 1
  while IFS= read -r use; do
    echo "let _ = $use" > unsafedecls_ill_typed.ml
    fails_with "Unbound value" \
      $ocamlopt $flags -c unsafedecls_ill_typed.ml || return 1
  done <<END
Unsafedecls.forge
Unsafedecls.count_impl
Init__Prelude.unsafe_cast
END
}

# The driver writes only into a Lean directory that it made, or found empty:
# not into one that holds other files, as the current directory does when it
# holds the Lean source, and even into its own it does not replace a source
# file that it did not generate. The entry point of a program is made
# elsewhere.
check_lean_directory_owner() {
  rm -rf handwritten handwritten.orig || return 1
  mkdir handwritten || return 1
  echo 'def main : IO Unit := IO.println "compiled"' > handwritten/Hand.lean
  echo 'let () = print_endline "handwritten"' \
    > handwritten/Lean_main_of_Hand.ml
  cp -R handwritten handwritten.orig || return 1
  fails_with "has no file MADE-BY-OCAMLOPT" \
    sh -c "cd handwritten && $ocamlopt -O3 -lean $lean -lean-dir . \
      Hand.lean -o hand.exe" || return 1
  if ! diff -r handwritten handwritten.orig > /dev/null; then
    echo "  compiling with -lean-dir . changed the current directory"
    return 1
  fi
  if [ ! -f ../_lean/MADE-BY-OCAMLOPT ]; then
    echo "  the Lean directory ../_lean is not marked as made by ocamlopt"
    return 1
  fi
  echo 'def main : IO Unit := IO.println "compiled"' > Handmain.lean
  echo 'val my_function : unit -> string' > handmain.mli
  cp handmain.mli ../_lean/Handmain.mli || return 1
  fails_with "Handmain.mli was not generated by ocamlopt" \
    $ocamlopt $flags -c Handmain.lean || return 1
  if ! cmp -s handmain.mli ../_lean/Handmain.mli; then
    echo "  compiling replaced ../_lean/Handmain.mli"
    return 1
  fi
  rm ../_lean/Handmain.mli || return 1
  compile -c Handmain.lean || return 1
  echo 'let () = print_endline "handwritten"' > handmain.ml
  cp handmain.ml ../_lean/Lean_main_of_Handmain.ml || return 1
  compile $libs Handmain.cmx -o handmain.exe || return 1
  if ! cmp -s handmain.ml ../_lean/Lean_main_of_Handmain.ml; then
    echo "  linking replaced ../_lean/Lean_main_of_Handmain.ml"
    return 1
  fi
  rm ../_lean/Lean_main_of_Handmain.ml || return 1
  runs handmain.exe 0 'compiled\n' || return 1
}

# How a program runs the [main] of a Lean module is recorded with the digests
# of the .cmx and object files that the compilation made, and checked against
# both when they are linked: under -opaque, modules with different [main]s
# can have the same .cmx, and the files of one are not linked as the program
# of the other. Nothing else is needed to run [main].
check_entry_point_record() {
  echo 'def main : IO Unit := IO.println "first"' > Record.lean
  compile -c -opaque Record.lean || return 1
  rm -rf saved || return 1
  mkdir saved || return 1
  cp Record.cmx Record.cmi Record.o saved/ || return 1
  echo 'def Main : IO Unit := IO.println "second"' > Record.lean
  compile -c -opaque Record.lean || return 1
  fails_with "are not the files that it made then" \
    $ocamlopt $flags $libs -I saved saved/Record.cmx -o record.exe || return 1
  cp Record.cmx Record.cmi Record.o saved/ || return 1
  echo 'def main : IO Unit := IO.println "third"' > Record.lean
  compile -c -opaque Record.lean || return 1
  fails_with "are not the files that it made then" \
    $ocamlopt $flags $libs -I saved saved/Record.cmx -o record.exe || return 1
  rm ../_lean/Record.main || return 1
  compile $libs Record.cmx -o record.exe || return 1
  runs record.exe 0 'third\n' || return 1
  echo 'cmx 0' > ../_lean/Record.user
  fails_with "Record.user: not what ocamlopt writes" \
    $ocamlopt $flags $libs Record.cmx -o record.exe
}

# The position before a position of a string is found by going back to the
# first byte of a character, and not before the start of the string, which
# OxCaml code can give with no such byte.
check_string_scan_bound() {
  cat > scan_bound.ml <<END
let () =
  let three = Lean_nat.nat_of_int 3 in
  let before = Lean_runtime.lean_string_utf8_prev "\\x80\\x80\\x80" three in
  print_endline
    (if Obj.is_int before then string_of_int (Obj.obj before) else "big")
END
  compile unix.cmxa lean_runtime.cmxa scan_bound.ml -o scan_bound.exe \
    || return 1
  # The position before 3 in three continuation bytes.
  runs scan_bound.exe 0 '0\n' || return 1
}

# A hand-written interface of a Lean module, beside the source or where the
# interface of its unit goes, is refused before anything is written: the
# interface is generated from the Lean code, and nothing yet checks a
# hand-written one against it.
check_handwritten_interface() {
  local mli log
  local command="cd handiface && $ocamlopt -O3 -I ../../_lean \
    -lean-dir ../../_lean -lean $lean -lean-root . -c Handdir/Iface.lean"
  rm -rf handiface || return 1
  # What an earlier run compiled.
  rm -rf ../_lean/Handdir ../_lean/Handdir__* || return 1
  mkdir -p handiface/Handdir || return 1
  echo 'def word : String := "generated"' > handiface/Handdir/Iface.lean
  for mli in Handdir/Iface.mli Handdir__Iface.mli; do
    echo 'val word : int' > "handiface/$mli"
    cp "handiface/$mli" handiface.mli || return 1
    (cd handiface && find . | sort) > handiface.before || return 1
    fails_with "$mli for this Lean module" \
      sh -c "$command" || return 1
    (cd handiface && find . | sort) > handiface.after || return 1
    if ! cmp -s handiface.before handiface.after \
        || ! cmp -s handiface.mli "handiface/$mli" \
        || [ -n "$(ls ../_lean | grep '^Handdir')" ]; then
      echo "  compiling with $mli there wrote something"
      return 1
    fi
    rm "handiface/$mli" || return 1
  done
  new_log compile.log
  if ! sh -c "$command" > "$log" 2>&1; then
    echo "  $check: $command failed; see $PWD/$log"
    return 1
  fi
  if ! grep -q '^val word : string$' ../_lean/Handdir__Iface.mli; then
    echo "  the generated interface ../_lean/Handdir__Iface.mli is not used"
    return 1
  fi
}

# The Lean library for the checks of -lean-library, made once in each run
# of the script, in WORK_DIR/driver_checks, under a name that only these
# checks use: one left by an earlier run may have been made by another
# compiler. It is small, so as to be made quickly (Init is much larger): the
# Lean modules of the checks start with prelude and import only modules of
# it.
test_library_made=false
make_test_library() {
  if $test_library_made && [ -f checks_lean_library/COMPLETE ]; then
    return 0
  fi
  if [ -d checks_lean_library ]; then
    chmod -R u+w checks_lean_library || return 1
  fi
  rm -rf checks_lean_library || return 1
  if ! $ocamlopt -lean $lean -lean-make-library checks_lean_library \
      -lean-modules Init.Data.Repr > make_library.log 2>&1; then
    echo "  it fails: making the library checks_lean_library; see" \
      "$PWD/make_library.log"
    return 1
  fi
  test_library_made=true
}

# -lean-make-library makes a complete library, and only into a directory
# that does not exist or is empty.
check_library_make() {
  make_test_library || return 1
  if [ ! -f checks_lean_library/lean_lib.cmxa ] \
      || [ ! -f checks_lean_library/Init__Prelude.cmx ]; then
    echo "  the library checks_lean_library is not complete"
    return 1
  fi
  rm -rf notempty || return 1
  mkdir notempty || return 1
  echo file > notempty/file
  fails_with "notempty exists and is not an empty directory" \
    $ocamlopt -O3 -lean $lean -lean-make-library notempty \
      -lean-modules Init.Prelude || return 1
  if [ "$(ls notempty)" != file ]; then
    echo "  making a library into notempty wrote there"
    return 1
  fi
}

# The files of a directory, below it.
files_below() {
  (cd "$1" && find . -type f | sed 's|^\./||' | sort)
}

# Runs a command in a directory, which has to succeed.
run_in() {
  local dir=$1 log
  shift
  new_log command.log
  if ! (cd "$dir" && "$@") > "$log" 2>&1; then
    echo "  $check: $* in $dir failed; see $PWD/$log"
    return 1
  fi
}

# Runs ocamlopt in a directory, as [compile] does in this one.
compile_in() {
  local dir=$1 log
  shift
  new_log compile.log
  if ! (cd "$dir" && $ocamlopt "$@") > "$log" 2>&1; then
    echo "  $check: ocamlopt $* in $dir failed; see $PWD/$log"
    return 1
  fi
}

# The eight files that compiling the Lean module A.B into P writes, with
# its source, in the directory of P.
module_files() {
  local unit=$1 path=$2 extension
  for extension in cmi cmx deps lcnf mli o user; do
    echo "$unit.$extension"
  done
  echo "$path.lean"
  echo "$path.olean"
}

compile_and_link_with_library() {
  local lflags="-O3 -lean $lean -lean-library ../checks_lean_library"
  local output expected
  compile_in libuse $lflags -lean-root a -c a/Text/Greeting.lean || return 1
  compile_in libuse $lflags -I a -c b/Greet.lean || return 1
  compile_in libuse $lflags -I b -c main.ml || return 1
  compile_in libuse $lflags $libs a/Text__Greeting.cmx b/Greet.cmx main.cmx \
    -o bin/greet.exe || return 1
  if [ "$(files_below libuse/a)" \
        != "$(module_files Text__Greeting Text/Greeting | sort)" ] \
      || [ "$(files_below libuse/b)" != "$(module_files Greet Greet | sort)" ] \
      || [ "$(files_below libuse/bin)" != greet.exe ]; then
    echo "  compiling and linking wrote other files than the outputs:" \
      "see $PWD/libuse"
    return 1
  fi
  output=$(libuse/bin/greet.exe) || return 1
  expected=$(cd libuse && LEAN_PATH=a:b "$lean" --run Run.lean) || return 1
  if [ "$output" != "$expected" ]; then
    echo "  greet.exe prints something else than Lean"
    return 1
  fi
}

# With -lean-library, a module is compiled against the library, finding the
# modules of the user that it imports in the directories of -I, and its
# outputs, and nothing else, are written beside its output prefix; linking
# writes the program only. The library is not written to.
check_library_compile_link() {
  local status=0
  make_test_library || return 1
  rm -rf libuse || return 1
  mkdir -p libuse/a/Text libuse/b libuse/bin || return 1
  cat > libuse/a/Text/Greeting.lean <<END
prelude
import Init.Data.Repr
def square (n : Nat) : Nat := n * n + 1
END
  cat > libuse/b/Greet.lean <<END
prelude
import Text.Greeting
import Init.Data.Repr
def message : String :=
  Std.Format.pretty (repr [square 3, square 40000000000, 2])
END
  cat > libuse/main.ml <<END
let () =
  Lean_types.Program.start ();
  print_endline Greet.message
END
  cat > libuse/Run.lean <<END
import Greet
def main : IO Unit := IO.println message
END
  chmod -R a-w checks_lean_library || return 1
  compile_and_link_with_library || status=1
  chmod -R u+w checks_lean_library || return 1
  return $status
}

# With -lean-library, what is missing or out of date is an error: a module
# of Lean's libraries that the library does not have, an object that is not
# the one compiled, a library that is not complete, a library named as the
# directory of -lean-dir.
check_library_errors() {
  local lflags="-O3 -lean $lean -lean-library checks_lean_library"
  make_test_library || return 1
  rm -rf liberr || return 1
  mkdir liberr || return 1
  cat > liberr/Table.lean <<END
import Std.Data.HashMap
def table : Std.HashMap Nat Nat := ({} : Std.HashMap Nat Nat).insert 1 2
def size : Nat := table.size
END
  fails_with "which is not in the Lean library checks_lean_library" \
    $ocamlopt $lflags -c liberr/Table.lean || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef changed : Nat := 1\n' \
    > liberr/Changed.lean
  compile_in . $lflags -c liberr/Changed.lean || return 1
  echo >> liberr/Changed.o
  fails_with "are not the files that it made then" \
    $ocamlopt $lflags $libs liberr/Changed.cmx -o liberr/changed.exe \
    || return 1
  fails_with "is not a complete Lean library" \
    $ocamlopt -O3 -lean $lean -lean-library ../_lean -c liberr/Changed.lean \
    || return 1
  fails_with "is a Lean library made by -lean-make-library" \
    $ocamlopt -O3 -lean $lean -lean-dir checks_lean_library \
      -c liberr/Changed.lean || return 1
  fails_with "-lean-library cannot be given with -lean-dir" \
    $ocamlopt $lflags -lean-dir ../_lean -c liberr/Changed.lean || return 1
  # An output in the library, which is never changed.
  fails_with "would be in the Lean library" \
    $ocamlopt $lflags -o checks_lean_library/Changed.cmx \
      -c liberr/Changed.lean || return 1
  # An imported module that Lean compiled but ocamlopt did not, even when
  # its only use is optimised away.
  printf 'prelude\nimport Init.Data.Repr\n@[inline] def k : Nat := 42\n' \
    > liberr/Inline.lean
  printf 'prelude\nimport Inline\ndef cont : Nat := k\n' > liberr/Cont.lean
  "$lean" -o liberr/Inline.olean liberr/Inline.lean || return 1
  fails_with "but not by ocamlopt -c" \
    $ocamlopt $lflags -I liberr -c liberr/Cont.lean || return 1
  # A library of another version, at link time too.
  rm -rf vlib && cp -R checks_lean_library vlib && chmod -R u+w vlib \
    || return 1
  echo 'lean another version' >> vlib/VERSION
  compile_in . $lflags -c liberr/Changed.lean || return 1
  fails_with "was made by another version" \
    $ocamlopt -O3 -lean $lean -lean-library vlib $libs liberr/Changed.cmx \
      -o liberr/changed.exe
}

# Modules can be compiled against a library at the same time, even when
# each makes the same directory for its .olean file.
check_library_parallel() {
  local lflags="-O3 -lean $lean -lean-library ../checks_lean_library"
  local name pids=() pid failed=0
  make_test_library || return 1
  rm -rf libpar || return 1
  mkdir -p libpar/src/Para libpar/out || return 1
  for name in One Two Three; do
    printf 'prelude\nimport Init.Data.Repr\ndef name%s : String := "%s"\n' \
      "$name" "$name" > "libpar/src/Para/$name.lean"
  done
  for name in One Two Three; do
    (cd libpar && $ocamlopt $lflags -lean-root src -o out/Para__$name.cmx \
      -c src/Para/$name.lean > $name.log 2>&1) &
    pids+=($!)
  done
  for pid in "${pids[@]}"; do wait "$pid" || failed=1; done
  if [ "$failed" != 0 ] || [ "$(ls libpar/out/Para)" != "One.olean
Three.olean
Two.olean" ]; then
    echo "  compiling at the same time fails; see $PWD/libpar/*.log"
    return 1
  fi
}

# -lean-deps prints the modules that each Lean file imports, as
# ocamldep -modules does, and writes nothing, even where nothing that the
# files import is compiled and there is no Lean directory or library.
check_lean_deps() {
  local output expected
  rm -rf deps || return 1
  mkdir deps || return 1
  printf 'import Std.Data.HashMap\nimport Mine.Helper\ndef x : Nat := 1\n' \
    > deps/Two.lean
  printf 'def y : Nat := 2\n' > deps/None.lean
  printf 'prelude\nimport Init.Core\ndef z : Nat := 3\n' > deps/Prelude.lean
  printf 'module\nimport Init.Core\npublic def w : Nat := 4\n' \
    > deps/Modfile.lean
  printf 'module\npublic import allowed\n' > deps/Allowed.lean
  printf 'prelude\nimport «module»\n' > deps/Quoted.lean
  files_below deps > deps.before || return 1
  output=$(cd deps && $ocamlopt -lean $lean -lean-deps Two.lean None.lean \
    Prelude.lean Modfile.lean Allowed.lean Quoted.lean 2> ../deps.log) \
    || { echo "  -lean-deps fails; see $PWD/deps.log"; return 1; }
  expected="Two.lean: Init Std.Data.HashMap Mine.Helper
None.lean: Init
Prelude.lean: Init.Core
Modfile.lean: -lean-module Init Init.Core
Allowed.lean: -lean-module Init allowed
Quoted.lean: module"
  if [ "$output" != "$expected" ]; then
    echo "  -lean-deps prints something else than the imports"
    return 1
  fi
  files_below deps > deps.after || return 1
  if ! cmp -s deps.before deps.after; then
    echo "  -lean-deps wrote into $PWD/deps"
    return 1
  fi
  printf 'import\n' > deps/Bad.lean
  fails_with "Bad.lean" \
    sh -c "cd deps && $ocamlopt -lean $lean -lean-deps None.lean Bad.lean"
}

# A standard stream that is closed when a program starts is connected to the
# null device, as in Lean: otherwise a pipe to a child made later would take
# its number, and the child would be given that pipe as the stream.
check_closed_standard_streams() {
  local log ending
  cat > Closedstreams.lean <<END
def main : IO Unit := do
  let child ← IO.Process.spawn {
    cmd := "sh"
    args := #["-c", "if test -c /dev/stdin; then exit 42; else exit 43; fi"]
    stdout := .piped }
  IO.println (← child.wait)
END
  compile -c Closedstreams.lean || return 1
  compile $libs Closedstreams.cmx -o closed_streams.exe || return 1
  new_log closed_streams.out
  run_limited "$timeout" "$log.ending" \
    sh -c 'exec ./closed_streams.exe <&-' > "$log" 2>&1 || return 1
  ending=$(cat "$log.ending") || return 1
  if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != 42 ]; then
    echo "  $check: closed_streams.exe with standard input closed" \
      "$(describe_ending "$timeout" "$ending"), output" \
      "\"$(escaped < "$log")\"; expected exit 0 and 42, the status of a" \
      "child whose standard input is the null device; see $PWD/$log"
    return 1
  fi
}

# A program that starts many children one after the other, as Lean programs
# do, does not run out of descriptors: Lean closes the pipes of a child as
# soon as the program drops them, and here they are closed when descriptors
# run out. Under a limit of 64 descriptors, the 28th child failed.
check_descriptors_of_dropped_children() {
  local log ending
  cat > Manychildren.lean <<END
def main : IO Unit := do
  for i in [0:200] do
    try
      let out ← IO.Process.output { cmd := "true" }
      if out.exitCode != 0 then throw (IO.userError "true failed")
    catch e => IO.println s!"failed at {i}: {e}"; return
  IO.println "done"
END
  compile -c Manychildren.lean || return 1
  compile $libs Manychildren.cmx -o many_children.exe || return 1
  new_log many_children.out
  LEAN_NUM_THREADS=1 run_limited "$timeout" "$log.ending" \
    sh -c 'ulimit -n 64 && exec ./many_children.exe' > "$log" 2>&1 \
    || return 1
  ending=$(cat "$log.ending") || return 1
  if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != done ]; then
    echo "  $check: many_children.exe under ulimit -n 64" \
      "$(describe_ending "$timeout" "$ending"), output" \
      "\"$(escaped < "$log")\"; expected exit 0 and done; see $PWD/$log"
    return 1
  fi
}

# Handles and pipes that the main thread dropped are closed when a task runs
# out of descriptors, while the main thread sleeps: a collection on the
# domain of the task could not run the finalisers of what the main domain
# had made, and the task failed with EMFILE under a limit of 64 descriptors.
# Across drops handles of files, Handover the pipes of children. In Raceopen,
# tasks that run out at once each collect and try again: one used to try
# while another was still closing what both had found, and failed.
check_descriptors_across_domains() {
  local log ending
  cat > Across.lean <<END
@[noinline] def readOnce : IO Unit := discard <| IO.FS.readFile "across.txt"

def main : IO Unit := do
  IO.FS.writeFile "across.txt" "small"
  let start ← IO.mkRef false
  let t ← IO.asTask (prio := .dedicated) do
    while !(← start.get) do IO.sleep 1
    IO.sleep 40
    let result ← IO.Process.output { cmd := "true" }
    IO.println s!"child: {result.exitCode}"
  for _ in [0:55] do readOnce
  start.set true
  IO.sleep 500
  IO.ofExcept (← IO.wait t)
END
  cat > Handover.lean <<END
@[noinline] def runOne : IO Unit := do
  let out ← IO.Process.output { cmd := "true" }
  unless out.exitCode == 0 do throw <| IO.userError "child failed"

def main : IO Unit := do
  let start ← IO.mkRef false
  let t ← IO.asTask (prio := .dedicated) do
    while !(← start.get) do IO.sleep 1
    IO.sleep 40
    runOne
  for _ in [0:28] do runOne
  start.set true
  IO.sleep 500
  IO.ofExcept (← IO.wait t)
  IO.println "done"
END
  cat > Raceopen.lean <<END
/-- Opens as many handles as it can, and drops them when it returns. -/
@[noinline] def acquire : IO Unit := do
  let mut keep := #[]
  repeat
    try keep := keep.push (← IO.FS.Handle.mk "/dev/null" .read)
    catch _ => break
  for h in keep do h.flush

/-- How many of 8 tasks fail to open a file once [acquire] has returned. -/
def round : IO Nat := do
  let go ← IO.mkRef false
  let tasks ← (List.range 8).mapM fun _ => IO.asTask (prio := .dedicated) do
    while !(← go.get) do IO.sleep 1
    (← IO.FS.Handle.mk "/dev/null" .readWrite).flush
  acquire
  go.set true
  let results ← tasks.mapM fun t => IO.wait t
  return (results.filter fun r => r.toOption.isNone).length

def main : IO Unit := do
  let mut failed := 0
  for _ in [0:10] do failed := failed + (← round)
  IO.println s!"failed: {failed}"
END
  compile -c Across.lean || return 1
  compile $libs Across.cmx -o across.exe || return 1
  compile -c Handover.lean || return 1
  compile $libs Handover.cmx -o handover.exe || return 1
  compile -c Raceopen.lean || return 1
  compile $libs Raceopen.cmx -o raceopen.exe || return 1
  for case in "across.exe child: 0" "handover.exe done" \
      "raceopen.exe failed: 0"; do
    set -- $case
    local exe=$1 wanted=${case#* }
    new_log "$exe.out"
    LEAN_NUM_THREADS=1 run_limited "$timeout" "$log.ending" \
      sh -c "ulimit -n 64 && exec ./$exe" > "$log" 2>&1 || return 1
    ending=$(cat "$log.ending") || return 1
    if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != "$wanted" ]; then
      echo "  $check: $exe under ulimit -n 64" \
        "$(describe_ending "$timeout" "$ending"), output" \
        "\"$(escaped < "$log")\"; expected exit 0 and $wanted; see $PWD/$log"
      return 1
    fi
  done
}

# Starting a child flushes standard output first, so that the output of the
# child comes after it. As in Lean, a flush that fails does not stop the
# child: with standard output on /dev/full, the Sys_error of the flush ended
# the program with status 2, and on a full pipe that does not block, its
# Sys_blocked_io. (The program ends with forceExit, which does not flush:
# what happens to what is left at the end is another matter.)
check_spawn_after_failed_flush() {
  local log ending where
  cat > Fullstdout.lean <<END
def main : IO Unit := do
  IO.print "queued"
  try
    let child ← IO.Process.spawn { cmd := "true" }
    IO.eprintln s!"child: {← child.wait}"
  catch e => IO.eprintln s!"error: {e}"
  IO.Process.forceExit 0
END
  compile -c Fullstdout.lean || return 1
  compile $libs Fullstdout.cmx -o full_stdout.exe || return 1
  for where in device pipe; do
    new_log "full_stdout_$where.out"
    case $where in
      device)
        test -w /dev/full || continue
        run_limited "$timeout" "$log.ending" \
          sh -c 'exec ./full_stdout.exe > /dev/full' > "$log" 2>&1 \
          || return 1 ;;
      pipe)
        run_limited "$timeout" "$log.ending" perl -MFcntl=F_SETFL,O_NONBLOCK \
          -e 'pipe(STDIN, STDOUT) or die $!;
            fcntl(STDOUT, F_SETFL, O_NONBLOCK) or die $!;
            while (syswrite(STDOUT, "x" x 4096)) {}
            die $! unless $!{EAGAIN}; exec @ARGV' ./full_stdout.exe \
          2> "$log" || return 1 ;;
    esac
    ending=$(cat "$log.ending") || return 1
    if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != "child: 0" ]; then
      echo "  $check: full_stdout.exe with standard output on a full $where" \
        "$(describe_ending "$timeout" "$ending"), standard error" \
        "\"$(escaped < "$log")\"; expected exit 0 and child: 0; see" \
        "$PWD/$log"
      return 1
    fi
  done
}

# A last line without a newline is returned at the end of the input, from a
# pipe or from a terminal, as in Lean. On a terminal, where the end of the
# input (Ctrl-D twice) can be followed by more, getLine used to read again
# after it, and so waited, and joined the text to the next line. The
# terminal is made with Perl's IO::Pty, where there is one.
check_last_line_without_newline() {
  local log ending where
  cat > Lastline.lean <<END
def main : IO Unit := do
  IO.println (repr (← (← IO.getStdin).getLine))
END
  cat > on_terminal.pl <<'END'
use strict;
use IO::Pty;
my $pty = IO::Pty->new or die $!;
my $terminal = $pty->slave;
my $pid = fork() // die $!;
if (!$pid) {
  open(STDIN, '<&', $terminal) or die $!;
  close $pty;
  exec @ARGV or die $!;
}
close $terminal;
$pty->close_slave;
syswrite($pty, "abc\x04\x04") == 5 or die $!;
# What a getLine that waits for more after the end of the input gets.
sleep 1;
syswrite($pty, "def\n");
waitpid $pid, 0;
exit($? >> 8);
END
  compile -c Lastline.lean || return 1
  compile $libs Lastline.cmx -o last_line.exe || return 1
  for where in pipe terminal; do
    new_log "last_line_$where.out"
    case $where in
      pipe)
        run_limited "$timeout" "$log.ending" \
          sh -c 'printf abc | ./last_line.exe' > "$log" 2>&1 || return 1 ;;
      terminal)
        perl -MIO::Pty -e 1 2> /dev/null || continue
        run_limited "$timeout" "$log.ending" \
          perl on_terminal.pl ./last_line.exe > "$log" 2>&1 || return 1 ;;
    esac
    ending=$(cat "$log.ending") || return 1
    if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != '"abc"' ]; then
      echo "  $check: last_line.exe reading abc and the end from a $where" \
        "$(describe_ending "$timeout" "$ending"), output" \
        "\"$(escaped < "$log")\"; expected exit 0 and \"abc\"; see $PWD/$log"
      return 1
    fi
  done
}

# Polling a child with tryWait, while its standard input is open, does work
# that does not grow with the number of handles that the program has open:
# with 4,096 open handles, 1,000 polls allocated 24.6 million words, as each
# one went through the list of open handles and made it again. The bound is
# on the words allocated (what Lean's heartbeats count here), at most 100 a
# poll.
check_polling_cost() {
  local log ending handles words
  cat > Pollscale.lean <<END
@[noinline] def polling (count : Nat) : IO Unit := do
  let child ← IO.Process.spawn
    { cmd := "cat", stdin := .piped, stdout := .null }
  let start ← IO.getNumHeartbeats
  for _ in [0:count] do
    if (← child.tryWait).isSome then throw (IO.userError "cat exited")
  IO.println ((← IO.getNumHeartbeats) - start)
  child.kill
  discard child.wait

def main (args : List String) : IO Unit := do
  let keep ← (List.range (args.headD "0").toNat!).mapM
    fun _ => IO.FS.Handle.mk "/dev/null" .read
  polling 1000
  for h in keep do h.flush
END
  compile -c Pollscale.lean || return 1
  compile $libs Pollscale.cmx -o pollscale.exe || return 1
  handles=$(ulimit -n)
  case $handles in
    unlimited) handles=4096 ;;
    *) handles=$((handles > 4196 ? 4096 : handles - 100)) ;;
  esac
  new_log pollscale.out
  run_limited "$timeout" "$log.ending" ./pollscale.exe "$handles" \
    > "$log" 2>&1 || return 1
  ending=$(cat "$log.ending") || return 1
  words=$(cat "$log") || return 1
  case $words in
    '' | *[!0-9]*) words=-1 ;;
  esac
  if [ "$ending" != "exit 0" ] || [ "$words" -lt 0 ] \
      || [ "$words" -gt 100000 ]; then
    echo "  $check: pollscale.exe $handles" \
      "$(describe_ending "$timeout" "$ending"), output" \
      "\"$(escaped < "$log")\"; expected exit 0 and at most 100000 words" \
      "allocated by 1000 polls; see $PWD/$log"
    return 1
  fi
}

# Opening a handle costs the same however many the program keeps open: with
# 16,000 open, each open went through all of them, and the program took
# 2.1s where it takes 0.16s. The time for 16,000 opens, the best of three
# runs, must be at most 64 times that for 1,000 (16 times for a cost that
# does not grow); a limit on descriptors too low for 16,000 skips the check.
check_opening_cost() {
  local log ending count best took run
  cat > Opens.lean <<END
def main (args : List String) : IO Unit := do
  let count := (args.headD "1000").toNat!
  let start ← IO.monoMsNow
  let mut keep := #[]
  for _ in [0:count] do keep := keep.push (← IO.FS.Handle.mk "/dev/null" .read)
  IO.println ((← IO.monoMsNow) - start)
  for h in keep do h.flush
END
  compile -c Opens.lean || return 1
  compile $libs Opens.cmx -o opens.exe || return 1
  (ulimit -n 16200) 2> /dev/null || return 0
  local times=
  for count in 1000 16000; do
    best=
    for run in 1 2 3; do
      new_log "opens_$count.out"
      run_limited "$timeout" "$log.ending" \
        sh -c 'ulimit -n 16200 && exec ./opens.exe "$1"' sh "$count" \
        > "$log" 2>&1 || return 1
      ending=$(cat "$log.ending") || return 1
      took=$(cat "$log") || return 1
      case $ending:$took in
        "exit 0:"*[!0-9]* | "exit 0:") took=-1 ;;
        "exit 0:"*) ;;
        *) took=-1 ;;
      esac
      if [ "$took" -lt 0 ]; then
        echo "  $check: opens.exe $count" \
          "$(describe_ending "$timeout" "$ending"), output" \
          "\"$(escaped < "$log")\"; expected exit 0 and a number of" \
          "milliseconds; see $PWD/$log"
        return 1
      fi
      if [ -z "$best" ] || [ "$took" -lt "$best" ]; then best=$took; fi
    done
    times="$times $best"
  done
  set -- $times
  if [ "$2" -gt $((64 * ($1 > 4 ? $1 : 4))) ]; then
    echo "  $check: opening 16000 handles took ${2}ms, and 1000 ${1}ms;" \
      "expected at most 64 times as long; see $PWD/$log"
    return 1
  fi
}

# Reading a standard input that does not block, with nothing to read yet,
# fails with EAGAIN as in Lean; the read used to raise Sys_blocked_io out of
# the program. A read that has some bytes when the next would block returns
# them, as in Lean: they used to be lost, with the read failing. A getLine
# that has part of a line fails, as in Lean, and leaves it for the next: it
# used to return the part. (Lean's next getLine fails too, for ever.)
#
# The writer and the program take turns through two FIFOs: the writer says
# on nonblocking.go when it has written a part, and waits on nonblocking.ack
# until the program has read.
check_nonblocking_standard_input() {
  local log ending eagain wanted mode
  cat > Nonblocking.lean <<END
def main (args : List String) : IO Unit := do
  let mode := args.headD "empty"
  let go ← IO.FS.Handle.mk "nonblocking.go" .read
  let ack ← IO.FS.Handle.mk "nonblocking.ack" .write
  let s ← IO.getStdin
  for _ in [0:if mode == "empty" then 1 else 2] do
    discard go.getLine
    try
      if mode == "partial" then IO.println (← s.read 8)
      else IO.println (repr (← s.getLine))
    catch e => IO.println s!"caught: {e}"
    ack.putStrLn "read"
END
  cat > nonblocking_writer.sh <<'END'
exec 3> nonblocking.go 4< nonblocking.ack
turn() { echo go >&3 && read -r answer <&4; }
case $1 in
  empty) turn ;;
  *) printf 123 && turn && printf '4567\n' && turn ;;
esac
END
  compile -c Nonblocking.lean || return 1
  compile $libs Nonblocking.cmx -o nonblocking.exe || return 1
  eagain="caught: resource exhausted (error code: 11, resource temporarily \
unavailable)"
  for mode in empty partial line; do
    case $mode in
      empty) wanted=$eagain ;;
      partial) wanted=$(printf '[49, 50, 51]\n[52, 53, 54, 55, 10]') ;;
      line) wanted=$(printf '%s\n"1234567\\n"' "$eagain") ;;
    esac
    rm -f nonblocking.go nonblocking.ack
    mkfifo nonblocking.go nonblocking.ack || return 1
    new_log "nonblocking_$mode.out"
    run_limited "$timeout" "$log.ending" sh -c 'sh nonblocking_writer.sh "$1" |
      perl -MFcntl=F_SETFL,O_NONBLOCK -e "fcntl(STDIN, F_SETFL, O_NONBLOCK)
      or die; exec @ARGV" ./nonblocking.exe "$1"' sh "$mode" \
      > "$log" 2>&1 || return 1
    ending=$(cat "$log.ending") || return 1
    if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != "$wanted" ]; then
      echo "  $check: nonblocking.exe $mode" \
        "$(describe_ending "$timeout" "$ending"), output" \
        "\"$(escaped < "$log")\"; expected exit 0 and" \
        "\"$(printf '%s' "$wanted" | escaped)\"; see $PWD/$log"
      return 1
    fi
  done
}

# A host that starts the runtime with Program.start_in_host keeps its own
# handling of SIGPIPE when Lean code starts a child: it used to be set to
# ignored at each child.
check_host_sigpipe() {
  cat > Hostchild.lean <<END
def startChild : IO UInt32 := do
  let child ← IO.Process.spawn { cmd := "true" }
  child.wait
END
  cat > host_child.ml <<END
let () =
  Sys.Safe.set_signal Sys.sigpipe Sys.Signal_default;
  Lean_types.Program.start_in_host ();
  (match Hostchild.start_child () with
   | Ok _ -> ()
   | Error _ -> print_endline "the child failed");
  print_endline
    (if Sys.Safe.signal Sys.sigpipe Sys.Signal_default = Sys.Signal_default
     then "default"
     else "changed")
END
  compile -c Hostchild.lean || return 1
  compile $libs Hostchild.cmx host_child.ml -o host_child.exe || return 1
  runs host_child.exe 0 'default\n' || return 1
}

# A file of LCNF code that is not what the exporter writes is refused, with a
# message that points at the offending form, whatever the options.
malformed_lcnf_case() {
  local text=$1 body=$2 extra=${3:-}
  {
    echo '(lcnf 8 "Badlcnf")'
    echo "(decl \"test\" dep ((0 \"n\" \"tobj\")) \"tobj\" (noloc) default"
    echo " $body)"
    echo '(inductive "T" (ctor "T.a" 0 0 0 0 (scalars))'
    echo ' (ctor "T.b" 1 1 0 1 (scalars (0 "UInt8"))))'
    echo "$extra"
  } > Badlcnf.lcnf
  fails_with "$text" $ocamlopt $flags -c Badlcnf.lcnf || return 1
  fails_with "$text" \
    $ocamlopt $flags -lean-stub-missing-externs -c Badlcnf.lcnf
}

check_malformed_lcnf() {
  local ret='(code (ret 0))'
  : > Badlcnf.mli
  compile -c Badlcnf.mli || return 1
  malformed_lcnf_case "Expected root or dep, got rot" \
    "$ret" '(decl "other" rot () "tobj" (noloc) default (code (unreach)))' \
    || return 1
  malformed_lcnf_case 'Expected a decimal UInt8 in [0, 255], got 300' \
    '(code (let 1 "i" "UInt8" (u8 300) (ret 0)))' || return 1
  malformed_lcnf_case "Expected a decimal variable, got 0x1" \
    '(code (ret 0x1))' || return 1
  malformed_lcnf_case "Expected a quoted decimal number" \
    '(code (let 1 "i" "tobj" (nat "-42") (ret 1)))' || return 1
  malformed_lcnf_case "Literal of type obj bound to variable 1 of type UInt64" \
    '(code (let 1 "i" "UInt64" (nat "1") (ret 0)))' || return 1
  malformed_lcnf_case "Unknown escape in a string" \
    '(code (let 1 "s" "tobj" (str "a\q") (ret 1)))' || return 1
  malformed_lcnf_case "Variable 0 is bound twice in this declaration" \
    '(code (let 0 "e" "tobj" (erased) (ret 0)))' || return 1
  malformed_lcnf_case "Type T is given twice" "$ret" \
    '(inductive "T" (ctor "T.c" 0 0 0 0 (scalars)))' || return 1
  malformed_lcnf_case "init-order names nonesuch, which is not declared" \
    "$ret" '(init-order "nonesuch")' || return 1
  malformed_lcnf_case "Expected a decimal tag in [0, 243], got 300" \
    '(code (let 1 "v" "tobj" (object 300 0) (ret 1)))' || return 1
  malformed_lcnf_case "Constructor T.a has 0 object fields; got 1" \
    '(code (let 1 "v" "tobj" (mk "T.a" 0) (ret 1)))' || return 1
  malformed_lcnf_case "T.b has no scalar of type UInt8 at byte 700" \
    '(code (let 1 "v" "obj" (mk "T.b" 0) (sset 1 1 700 0 "UInt8" (ret 1))))' \
    || return 1
  malformed_lcnf_case "sset of T.b with base 0; expected 1" \
    '(code (let 1 "v" "obj" (mk "T.b" 0) (sset 1 0 0 0 "UInt8" (ret 1))))' \
    || return 1
  malformed_lcnf_case "Call to test expects 1 argument, got 2" \
    '(code (let 1 "v" "tobj" (fap "test" 0 0) (ret 1)))' || return 1
  malformed_lcnf_case "Partial application of test to 1 argument" \
    '(code (let 1 "v" "tobj" (pap "test" 0) (ret 1)))' || return 1
  malformed_lcnf_case "Second alternative for T.a in this match" \
    '(code (cases 0 "T" (alt "T.a" (ret 0)) (alt "T.a" (ret 0))))' \
    || return 1
  malformed_lcnf_case "Alternative T.c is a constructor of U, not of T" \
    '(code (cases 0 "T" (alt "T.c" (ret 0))))' \
    '(inductive "U" (ctor "T.c" 0 0 0 0 (scalars)))' || return 1
  malformed_lcnf_case "Second default in this match" \
    '(code (cases 0 "T" (default (ret 0)) (default (ret 0))))' || return 1
  malformed_lcnf_case "Unknown type Typo: not in the file" \
    '(code (cases 0 "Typo" (alt "T.a" (ret 0))))' || return 1
  malformed_lcnf_case "Unknown constructor T.z: no type of the file has it" \
    '(code (let 1 "v" "tobj" (mk "T.z") (ret 1)))' || return 1
  malformed_lcnf_case \
    "The initialiser act must take one parameter (the IO world); it has 2" \
    "$ret" '(decl "act" dep ((0 "a" "tobj")(1 "b" "tobj")) "tobj" (noloc)
 default (code (ret 0)))
(decl "x" dep () "tobj" (noloc) default (init "act"))'
}

# A function with more parameters than OxCaml allows is refused with a message
# that names it.
check_too_many_parameters() {
  local i params="" sum="0"
  for i in $(seq 1 130); do
    params="$params (x$i : Nat)"
    sum="$sum + x$i"
  done
  echo "@[noinline] def wide$params : Nat := $sum" > Wideparams.lean
  fails_with "declaration wide has 130 parameters; at most 126 are supported" \
    $ocamlopt $flags -c Wideparams.lean
}

# Under -lean-stub-missing-externs, a call of a function that the runtime
# lacks compiles, and fails when it is run with a message that names the
# function, where it is used and the option.
check_stubbed_extern() {
  cat > Stubbed.lean <<END
@[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
def main : IO Unit := IO.println (noSuchFunction 3)
END
  compile -lean-stub-missing-externs -c Stubbed.lean || return 1
  compile $libs Stubbed.cmx -o stubbed.exe || return 1
  fails_with "lean_no_such_function, used in main (Stubbed.lean:2), is not \
implemented in the OxCaml Lean runtime; it was compiled with \
-lean-stub-missing-externs\")" ./stubbed.exe
}

# A unit of the Lean directory, or its archive, that has lost one of its
# files is made again; an error that can be found before anything is written
# leaves the earlier build of a module as it was.
check_cache_repairs() {
  echo 'def main : IO Unit := IO.println "repaired"' > Repair.lean
  compile -c Repair.lean || return 1
  rm ../_lean/lean_lib.a ../_lean/Init__System__IOError.o || return 1
  compile -c Repair.lean || return 1
  if [ ! -f ../_lean/lean_lib.a ] \
      || [ ! -f ../_lean/Init__System__IOError.o ]; then
    echo "  $check: a file removed from the Lean directory is not made again"
    return 1
  fi
  fails_with "must be named after its unit Repair" \
    $ocamlopt $flags -c -o Other.cmx Repair.lean || return 1
  compile $libs Repair.cmx -o repair.exe || return 1
  runs repair.exe 0 'repaired\n'
}

# The module of a file is its path below -lean-root, whether the two are
# named by relative or absolute paths; a file that is not below the root is
# refused.
check_root_paths() {
  rm -rf rooted || return 1
  mkdir -p rooted/Deep || return 1
  echo 'def deep : Nat := 7' > rooted/Deep/Absolute.lean
  compile -lean-root rooted -c "$PWD/rooted/Deep/Absolute.lean" || return 1
  compile -lean-root "$PWD/rooted" -c rooted/Deep/Absolute.lean || return 1
  if [ ! -f rooted/Deep__Absolute.cmx ]; then
    echo "  $check: rooted/Deep/Absolute.lean is not the module Deep.Absolute"
    return 1
  fi
  fails_with "is not below the Lean root directory rooted/Deep" \
    $ocamlopt $flags -lean-root rooted/Deep -c Repair.lean
}

# What the driver cannot do with a Lean or LCNF file is refused before
# anything is run or written.
check_unsupported_modes() {
  rm -f ../_lean/Unsupported.* || return 1
  echo 'def value : Nat := 123' > Unsupported.lean
  fails_with "Unsupported.lean: -i is not supported for Lean files" \
    $ocamlopt $flags -i -c Unsupported.lean || return 1
  fails_with "Unsupported.lean: -stop-after typing is not supported" \
    $ocamlopt $flags -stop-after typing -c Unsupported.lean || return 1
  fails_with "Unsupported.lean: Lean files cannot be compiled in classic" \
    $ocamlopt $flags -Oclassic -c Unsupported.lean || return 1
  if ls ../_lean/Unsupported.* > /dev/null 2>&1; then
    echo "  $check: a refused compilation wrote into the Lean directory"
    return 1
  fi
  compile -c Unsupported.lean || return 1
  cp ../_lean/Unsupported.lcnf . || return 1
  fails_with "-stop-after typing is not supported for LCNF files" \
    $ocamlopt $flags -stop-after typing -c Unsupported.lcnf
}

# Linking finds a unit made from Lean in the load path, as the linker does,
# and the libraries that Lean code needs come before the OxCaml code that
# precedes the first such unit, which can use them too.
check_link_lookup() {
  rm -rf lookup || return 1
  mkdir lookup || return 1
  echo 'def main : IO Unit := IO.println "looked up"' > lookup/Lookup.lean
  compile -c lookup/Lookup.lean || return 1
  echo 'let () = ignore (Lean_types.Nat.of_int 1)' > early.ml
  compile $libs -I lookup early.ml Lookup.cmx -o lookup.exe || return 1
  runs lookup.exe 0 'looked up\n' || return 1
  # Also when the current directory is not searched.
  compile $libs -nocwd -I lookup Lookup.cmx -o lookup_nocwd.exe || return 1
  runs lookup_nocwd.exe 0 'looked up\n' || return 1
  # The entry point is compiled against the interface beside the unit, not
  # one of the same name in the current directory.
  rm -rf lookup_cwd || return 1
  mkdir lookup_cwd || return 1
  echo 'val unrelated : int' > lookup_cwd/Lookup.mli
  compile_in lookup_cwd -c Lookup.mli || return 1
  compile_in lookup_cwd -O3 -I ../../_lean -lean-dir ../../_lean -lean $lean \
    $libs ../lookup/Lookup.cmx -o lookup_entry.exe || return 1
  (cd lookup_cwd && runs lookup_entry.exe 0 'looked up\n') || return 1
  # Nor one in a directory of OCAMLPARAM.
  (cd lookup_cwd && OCAMLPARAM=I=.,_ $ocamlopt -O3 -I ../../_lean \
    -lean-dir ../../_lean -lean $lean $libs ../lookup/Lookup.cmx \
    -o lookup_param.exe) > lookup_param.log 2>&1 || {
    echo "  $check: linking with OCAMLPARAM=I=. failed; see" \
      "$PWD/lookup_param.log"
    return 1
  }
  (cd lookup_cwd && runs lookup_param.exe 0 'looked up\n')
}

# The two initialisers that one use of a macro declares, one with
# [initialize] and one with [builtin_initialize], run in the order in which
# the macro declares them, as in Lean (which prints first, second, main).
check_macro_initialisers() {
  cat > Bothinits.lean <<'END'
macro "makeBoth" : command => `(
    initialize IO.println "first"
    builtin_initialize IO.println "second")
makeBoth
def main : IO Unit := IO.println "main"
END
  compile -c Bothinits.lean || return 1
  compile $libs Bothinits.cmx -o bothinits.exe || return 1
  runs bothinits.exe 0 'first\nsecond\nmain\n'
}

# A module that is imported with [meta import] is only needed to compile the
# module that imports it: a program made of the latter does not contain it
# and does not run its initialisers, as in Lean (which prints hello). (Not
# yet where a [meta def] of the latter refers to it: the unit then needs it.)
check_meta_imports() {
  cat > Metadep.lean <<'END'
module
initialize IO.println "not runtime"
public def dep := 2
END
  cat > Metamain.lean <<'END'
module
meta import Metadep
public def main : IO Unit := IO.println "hello"
END
  compile -c Metadep.lean || return 1
  compile -c Metamain.lean || return 1
  if grep -qx Metadep ../_lean/Metamain.deps; then
    echo "  $check: Metamain.deps lists Metadep, which it only meta-imports"
    return 1
  fi
  compile $libs Metamain.cmx -o metamain.exe || return 1
  runs metamain.exe 0 'hello\n'
}

# [runtimeExports] in LcnfExport.lean lists exactly the functions of
# [Lean_runtime] that have the name under which a declaration of Lean's
# libraries is exported ([@[export name]]): for those the runtime is called
# in place of the Lean declaration.
check_runtime_exports() {
  local root=$here/../../../..
  cat > Exportnames.lean <<'END'
import Lean
open Lean
def main : IO Unit := do
  initSearchPath (← findSysroot)
  let env ← importModules #[{ module := `Lean }] {} (loadExts := false)
  for idx in [0:env.header.moduleNames.size] do
    for (_, n) in exportAttr.ext.getModuleEntries env idx do
      IO.println (n.toString (escape := false))
END
  PATH="$(dirname "$lean"):$PATH" "$lean" --run Exportnames.lean \
    > exportnames.out || return 1
  sort -u exportnames.out > exported.names || return 1
  grep -ohE '^\s*(val|external) lean_[a-z0-9_]*' \
    "$root/lean/runtime/lean_runtime.mli" | awk '{ print $2 }' \
    | sort -u > runtime.names || return 1
  comm -12 exported.names runtime.names > expected.names || return 1
  sed -n '/^def runtimeExports/,/]$/p' "$root/lean/tools/LcnfExport.lean" \
    | grep -o '"lean_[a-z0-9_]*"' | tr -d '"' | sort > listed.names \
    || return 1
  if ! diff expected.names listed.names > runtime_exports.diff; then
    echo "  $check: runtimeExports in LcnfExport.lean is not the set of" \
      "exported names that Lean_runtime defines; see" \
      "$PWD/runtime_exports.diff"
    return 1
  fi
}

# A module whose unit cannot be an OxCaml unit is refused with a message
# that names the module and the unit and says what to do.
check_unit_names() {
  echo 'def x : Nat := 1' > Lean_probe.lean
  fails_with "unit Lean_probe, a name reserved for OxCaml's libraries" \
    $ocamlopt $flags -c Lean_probe.lean || return 1
  echo 'def x : Nat := 1' > _probe.lean
  fails_with "module _probe maps to the OxCaml unit _probe; expected" \
    $ocamlopt $flags -c _probe.lean
}

# Compiling a module does not run its own initialisers, as Lean's own
# compiler does not; the program does.
check_export_runs_nothing() {
  rm -f note.txt || return 1
  printf '%s\n' 'initialize IO.FS.writeFile "note.txt" "initialised"' \
    'def main : IO Unit := IO.println "start"' > Initprobe.lean
  compile -c Initprobe.lean || return 1
  if [ -e note.txt ]; then
    echo "  $check: compiling Initprobe.lean ran its initialiser"
    return 1
  fi
  compile $libs Initprobe.cmx -o initprobe.exe || return 1
  runs initprobe.exe 0 'start\n' || return 1
  if [ "$(cat note.txt)" != initialised ]; then
    echo "  $check: initprobe.exe did not run its initialiser"
    return 1
  fi
}

# A file under [module] (Lean's module system) makes Lean write four more
# files beside the .olean file, which a module that imports it needs: they
# are kept with the cache, and with -lean-library they are outputs that
# -lean-module declares.
check_module_files() {
  local lflags="-O3 -lean $lean -lean-library ../checks_lean_library"
  local extension
  printf '%s\n' module prelude 'public import Init.Data.Repr' \
    'public def square (n : Nat) : Nat := n * n + 1' > Modone.lean
  printf '%s\n' module prelude 'public import Modone' \
    'public import Init.Data.Repr' \
    'public def message : String := Std.Format.pretty (repr [square 3])' \
    > Modtwo.lean
  echo 'let () = Lean_types.Program.start (); print_endline Modtwo.message' \
    > modmain.ml
  compile -c Modone.lean Modtwo.lean || return 1
  compile $libs Modone.cmx Modtwo.cmx modmain.ml -o modcache.exe || return 1
  runs modcache.exe 0 '[10]\n' || return 1
  make_test_library || return 1
  rm -rf libmod || return 1
  mkdir -p libmod/a libmod/b || return 1
  cp Modone.lean libmod/a/ && cp Modtwo.lean libmod/b/ \
    && cp modmain.ml libmod/ || return 1
  fails_with "Give -lean-module" \
    sh -c "cd libmod && $ocamlopt $lflags -c a/Modone.lean" || return 1
  compile_in libmod $lflags -lean-module -c a/Modone.lean || return 1
  compile_in libmod $lflags -lean-module -I a -c b/Modtwo.lean || return 1
  compile_in libmod $lflags -I b -c modmain.ml || return 1
  compile_in libmod $lflags $libs a/Modone.cmx b/Modtwo.cmx modmain.cmx \
    -o ../modlib.exe || return 1
  if [ "$(files_below libmod/b)" != "$( { module_files Modtwo Modtwo
      for extension in olean.server olean.private ir ir.sig; do
        echo "Modtwo.$extension"
      done; } | sort)" ]; then
    echo "  $check: compiling a module under module wrote other files than" \
      "its outputs: see $PWD/libmod/b"
    return 1
  fi
  runs modlib.exe 0 '[10]\n' || return 1
  printf '%s\n' prelude 'import Init.Data.Repr' 'def plain : Nat := 1' \
    > libmod/Plain.lean
  fails_with "the file does not start with module" \
    sh -c "cd libmod && $ocamlopt $lflags -lean-module -c Plain.lean"
}

# An interface whose first line only looks like that of a generated one is
# taken for a hand-written one, and refused.
check_lookalike_interface() {
  echo 'def myValue : Bool := true' > Lookalike.lean
  printf '%s\n' \
    '(* The Lean module Lookalike is maintained by our project. *)' \
    'val my_value : bool' > Lookalike.mli
  cp Lookalike.mli lookalike.expected || return 1
  fails_with "Lookalike.mli for this Lean module" \
    $ocamlopt $flags -c Lookalike.lean || return 1
  if ! cmp -s Lookalike.mli lookalike.expected; then
    echo "  $check: Lookalike.mli was changed"
    return 1
  fi
  rm Lookalike.mli
}

# A unit that was made from Lean, but whose record is missing, is not linked
# as if it were not from Lean (without its libraries and its main). What
# shows that it was made from Lean is its .cmx file, which imports
# Lean_from_lcnf, and nothing else: files named as those of a Lean module
# do not make an OxCaml unit one.
check_missing_record() {
  local lflags="-O3 -lean $lean -lean-library checks_lean_library"
  echo 'def main : IO Unit := IO.println "recorded"' > Missrec.lean
  compile -c Missrec.lean || return 1
  rm ../_lean/Missrec.user ../_lean/Missrec.lcnf ../_lean/Missrec.deps \
    || return 1
  fails_with "Missrec.user, the record of how it was compiled, is missing" \
    $ocamlopt $flags $libs Missrec.cmx -o missrec.exe || return 1
  echo 'let () = print_endline "plain"' > Plainrec.ml
  : > ../_lean/Plainrec.user || return 1
  : > ../_lean/Plainrec.deps || return 1
  : > ../_lean/Plainrec.olean || return 1
  compile $libs Plainrec.ml -o plainrec.exe || return 1
  rm ../_lean/Plainrec.user ../_lean/Plainrec.deps ../_lean/Plainrec.olean \
    || return 1
  runs plainrec.exe 0 'plain\n' || return 1
  make_test_library || return 1
  rm -rf libmiss || return 1
  mkdir -p libmiss/only || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef missing : Nat := 1\n' \
    > libmiss/Libmiss.lean
  compile_in . $lflags -c libmiss/Libmiss.lean || return 1
  cp libmiss/Libmiss.cmx libmiss/Libmiss.o libmiss/only || return 1
  fails_with "Libmiss.user, the record of how it was compiled, is missing" \
    $ocamlopt $lflags $libs libmiss/only/Libmiss.cmx -o libmiss.exe \
    || return 1
  echo 'let () = print_endline "plain"' > libmiss/Plainlib.ml
  : > libmiss/Plainlib.user || return 1
  : > libmiss/Plainlib.deps || return 1
  compile_in libmiss -O3 -lean $lean -lean-library ../checks_lean_library \
    $libs Plainlib.ml -o plainlib.exe || return 1
  (cd libmiss && runs plainlib.exe 0 'plain\n')
}

# A module that is compiled in two directories of the search path is not
# imported: Lean and OxCaml could each take another of the two.
check_library_duplicates() {
  local lflags="-O3 -lean $lean -lean-library ../checks_lean_library"
  local dir
  make_test_library || return 1
  rm -rf libdup || return 1
  mkdir -p libdup/dupi libdup/dupo || return 1
  for dir in dupi dupo; do
    printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' \
      > libdup/$dir/Dupa.lean
    compile_in libdup $lflags -c $dir/Dupa.lean || return 1
  done
  printf 'prelude\nimport Dupa\ndef two : Nat := one + 1\n' \
    > libdup/dupo/Dupb.lean
  fails_with "which is compiled in both dupo and dupi" \
    sh -c "cd libdup && $ocamlopt $lflags -I dupi -c dupo/Dupb.lean" \
    || return 1
  # A directory of OCAMLPARAM is searched as one of -I is.
  fails_with "which is compiled in both dupo and dupi" \
    sh -c "cd libdup && OCAMLPARAM=I=dupi,_ \
      $ocamlopt $lflags -c dupo/Dupb.lean"
}

# With -lean-library, a file of the name of one that Lean writes for a file
# under module is not an output of a command without -lean-module: it is
# neither removed nor replaced, even when the compilation fails.
check_undeclared_companions() {
  local lflags="-O3 -lean $lean -lean-library checks_lean_library"
  make_test_library || return 1
  rm -rf libcomp || return 1
  mkdir libcomp || return 1
  echo original > libcomp/Comp.ir
  printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := "x"\n' \
    > libcomp/Comp.lean
  fails_with "libcomp/Comp.ir is there" \
    $ocamlopt $lflags -c libcomp/Comp.lean || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := 1\n' \
    > libcomp/Comp.lean
  fails_with "libcomp/Comp.ir is there" \
    $ocamlopt $lflags -c libcomp/Comp.lean || return 1
  if [ "$(cat libcomp/Comp.ir)" != original ]; then
    echo "  $check: libcomp/Comp.ir, not an output, was changed"
    return 1
  fi
  rm libcomp/Comp.ir || return 1
  compile_in . $lflags -c libcomp/Comp.lean
}

# The directories that the compilation of one file of a command adds to
# the search path are not searched for the next file; one directory named
# twice is searched once; the current directory, which OxCaml searches
# too, is searched for modules compiled twice.
check_search_scope() {
  local lflags="-O3 -lean $lean -lean-library ../checks_lean_library"
  local dir
  make_test_library || return 1
  rm -rf libscope || return 1
  mkdir -p libscope/other libscope/sub || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef a : Nat := 1\n' \
    > libscope/Scopea.lean
  printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := 2\n' \
    > libscope/other/Scopen.lean
  compile_in libscope $lflags -c Scopea.lean other/Scopen.lean || return 1
  compile_in libscope $lflags -I ../checks_lean_library \
    -c Scopea.lean other/Scopen.lean || return 1
  for dir in . sub; do
    printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' \
      > libscope/$dir/Scopec.lean
    compile_in libscope $lflags -c $dir/Scopec.lean || return 1
  done
  printf 'prelude\nimport Scopec\ndef two : Nat := one + 1\n' \
    > libscope/sub/Scoped.lean
  fails_with "which is compiled in both sub and ." \
    sh -c "cd libscope && $ocamlopt $lflags -c sub/Scoped.lean"
}

# With -lean-library, no file that a command writes is in the library: nor
# the .olean file of the module, below the directory of the output.
check_outputs_outside_library() {
  local lflags="-O3 -lean $lean -lean-library checks_lean_library"
  make_test_library || return 1
  rm -rf libout || return 1
  mkdir -p libout/checks_lean_library || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' \
    > libout/checks_lean_library/Inlib.lean
  files_below checks_lean_library > libout.before || return 1
  fails_with "checks_lean_library/Inlib.olean would be in the Lean library" \
    $ocamlopt $lflags -lean-root libout -o Checks_lean_library__Inlib.cmx \
    -c libout/checks_lean_library/Inlib.lean || return 1
  # Nor through a symbolic link to the library.
  mkdir -p libout/input/Srcpkg || return 1
  ln -s ../checks_lean_library libout/Srcpkg || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef y : Nat := 1\n' \
    > libout/input/Srcpkg/Inlink.lean
  fails_with "Srcpkg/Inlink.olean would be in the Lean library" \
    sh -c "cd libout && $ocamlopt -O3 -lean $lean \
      -lean-library ../checks_lean_library -lean-root input \
      -o Srcpkg__Inlink.cmx -c input/Srcpkg/Inlink.lean" || return 1
  # Nor through an output that is a symbolic link to a file of the library.
  cp checks_lean_library/Init__Data__Repr.deps libout.deps || return 1
  ln -s ../checks_lean_library/Init__Data__Repr.deps libout/Leaf.deps \
    || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef z : Nat := 1\n' \
    > libout/Leaf.lean
  fails_with "Leaf.deps would be in the Lean library" \
    $ocamlopt $lflags -c libout/Leaf.lean || return 1
  # An output that is a hard link to a file of the library is replaced, not
  # written through; -S makes the assembly file an output too; and an
  # output path with .. is refused (a link before it could lead into the
  # library).
  ln checks_lean_library/Init__Data__Repr.deps libout/Hard.deps || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef h : Nat := 1\n' \
    > libout/Hard.lean
  compile_in . $lflags -c libout/Hard.lean || return 1
  ln -s ../checks_lean_library/Init__Data__Repr.deps libout/Asm.s || return 1
  cp libout/Hard.lean libout/Asm.lean || return 1
  fails_with "Asm.s would be in the Lean library" \
    $ocamlopt $lflags -S -c libout/Asm.lean || return 1
  fails_with "has a .. component" \
    $ocamlopt $lflags -o libout/../Hard.cmx -c libout/Hard.lean || return 1
  fails_with "checks_lean_library/prog would be in the Lean library" \
    $ocamlopt $lflags $libs libout/Hard.cmx -o checks_lean_library/prog \
    || return 1
  # Nor through a link followed by .., which is resolved physically.
  mkdir -p checks_lean_library/sub || return 1
  ln -s ../checks_lean_library/sub libout/via || return 1
  fails_with "would be in the Lean library" \
    $ocamlopt $lflags $libs libout/Hard.cmx -o libout/via/../prog \
    || return 1
  rmdir checks_lean_library/sub || return 1
  # The .cmt and .cmti files are outputs only with -bin-annot: without it,
  # they are left alone.
  echo kept > libout/Hard.cmt
  compile_in . $lflags -c libout/Hard.lean || return 1
  if [ "$(cat libout/Hard.cmt)" != kept ]; then
    echo "  $check: libout/Hard.cmt, not an output, was changed"
    return 1
  fi
  if ! cmp -s libout.deps checks_lean_library/Init__Data__Repr.deps; then
    echo "  $check: the command changed a file of checks_lean_library"
    return 1
  fi
  files_below checks_lean_library > libout.after || return 1
  if ! cmp -s libout.before libout.after; then
    echo "  $check: the command wrote into checks_lean_library"
    return 1
  fi
}

# A unit compiled against another version of a unit of the link than the
# one given is refused, with the two files named.
check_unit_versions() {
  local lflags="-O3 -lean $lean -lean-library ../checks_lean_library"
  make_test_library || return 1
  rm -rf libver || return 1
  mkdir libver || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' \
    > libver/Vera.lean
  echo 'let x = Vera.one' > libver/client.ml
  compile_in libver $lflags -c Vera.lean || return 1
  compile_in libver $lflags -c client.ml || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 5\n' \
    > libver/Vera.lean
  compile_in libver $lflags -c Vera.lean || return 1
  fails_with "client.cmx was compiled against another version of unit Vera" \
    sh -c "cd libver && $ocamlopt $lflags $libs Vera.cmx client.cmx -o v.exe"
}

# A compilation whose elaboration fails leaves the record of the unit
# empty: the files of the compilation before are not linked as if they were
# made from the new source.
check_failed_elaboration() {
  echo 'def main : IO Unit := IO.println "first"' > Flip.lean
  compile -c Flip.lean || return 1
  echo 'def main : IO Unit := IO.println (1 +)' > Flip.lean
  fails_with "Flip.lean" $ocamlopt $flags -c Flip.lean || return 1
  fails_with "started to compile the Lean module of unit Flip" \
    $ocamlopt $flags $libs Flip.cmx -o flip.exe
}

# A constructor index whose type the exporter cannot recover (here a type
# parameter fixed only by an instance argument) is refused with a message
# that names the declaration and says how to avoid it.
check_lost_ctoridx_type() {
  cat > Lostindex.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
class Source (α : Type) where get : Nat → α
instance : Source Mixed := ⟨fun n => .one n⟩
@[noinline, nospecialize] def fetch {α : Type} [Source α] (n : Nat) : α :=
  Source.get n
@[noinline] def idx (n : Nat) : Nat := (fetch (α := Mixed) n).ctorIdx
END
  fails_with "declaration idx: cannot compile a constructor index" \
    $ocamlopt $flags -c Lostindex.lean || return 1
  local hint="@[noinline] function whose parameter has the inductive type"
  if ! grep -q -F "$hint" "$check.$logs.failure.log"; then
    echo "  $check: the message gives no way round; see" \
      "$PWD/$check.$logs.failure.log"
    return 1
  fi
}

# Handles sent through promises that have been resolved and dropped are
# closed when descriptors run out: the promises that may yet be dropped do
# not keep the values of the others alive. Under a limit of 64 descriptors,
# the program used to fail with EMFILE.
check_handles_sent_through_promises() {
  local log ending
  cat > Handlebatch.lean <<END
@[noinline] def receive : IO Unit := do
  let p ← IO.Promise.new (α := Option IO.FS.Handle)
  let h ← IO.FS.Handle.mk "/dev/null" .read
  p.resolve (some h)
  if let some (some f) ← IO.wait p.result? then
    discard <| f.read 1

def main : IO Unit := do
  for _ in [0:200] do receive
  IO.println "done"
END
  compile -c Handlebatch.lean || return 1
  compile $libs Handlebatch.cmx -o handle_batch.exe || return 1
  new_log handle_batch.out
  LEAN_NUM_THREADS=1 run_limited "$timeout" "$log.ending" \
    sh -c 'ulimit -n 64 && exec ./handle_batch.exe' > "$log" 2>&1 \
    || return 1
  ending=$(cat "$log.ending") || return 1
  if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != done ]; then
    echo "  $check: handle_batch.exe under ulimit -n 64" \
      "$(describe_ending "$timeout" "$ending"), output" \
      "\"$(escaped < "$log")\"; expected exit 0 and done; see $PWD/$log"
    return 1
  fi
}

# The commands of the guide's quick start, as the guide gives them, with the
# Lean directory and with a library: a Lean program, and Lean code called
# from OxCaml, compiled with one command and with -c.
check_quick_start() {
  local bare=${ocamlopt%% *} dir
  rm -rf quick || return 1
  mkdir -p quick/cache quick/library || return 1
  # A copy of the cache of the other checks, so that the modules of Lean's
  # libraries are not compiled again; the commands are those of the guide.
  if [ -d ../_lean ]; then cp -R ../_lean quick/cache/_lean || return 1; fi
  cat > quick/cache/Hello.lean <<'END'
def main (args : List String) : IO UInt32 := do
  IO.println s!"hello, {args}"
  return 0
END
  cat > quick/cache/Hi.lean <<'END'
def fib : Nat → Nat
  | 0 => 0
  | 1 => 1
  | n + 2 => fib n + fib (n + 1)

def greet (name : String) : String := s!"hello, {name}"
END
  # The library of the checks has Init.Data.Repr, not all of Init, which
  # has string interpolation.
  { printf 'prelude\nimport Init.Data.Repr\n'
    sed 's/s!"hello, {name}"/Std.Format.pretty (repr name)/' \
      quick/cache/Hi.lean; } \
    > quick/library/Hi.lean || return 1
  for dir in cache library; do
    cat > quick/$dir/main.ml <<'END'
let () =
  Lean_types.Program.start ();
  print_endline (Hi.greet "OxCaml");
  let n = Hi.fib (Lean_types.Nat.of_int 30) in
  print_endline (Lean_types.Nat.to_string n)
END
  done
  make_test_library || return 1
  (
    export PATH="$(dirname "$lean"):$PATH"
    lib=../../checks_lean_library
    run_in quick/cache $bare -O3 Hello.lean -o hello || exit 1
    (cd quick/cache && runs hello 0 'hello, [world]\n' world) || exit 1
    run_in quick/cache $bare -O3 Hi.lean main.ml -o hi || exit 1
    (cd quick/cache && runs hi 0 'hello, OxCaml\n832040\n') || exit 1
    rm quick/cache/Hi.cm* quick/cache/Hi.o quick/cache/main.cm* \
      quick/cache/main.o quick/cache/hi || exit 1
    run_in quick/cache $bare -c Hi.lean || exit 1
    run_in quick/cache $bare -c -I +lean_runtime -I _lean main.ml \
      || exit 1
    run_in quick/cache $bare Hi.cmx main.cmx -o hi || exit 1
    (cd quick/cache && runs hi 0 'hello, OxCaml\n832040\n') || exit 1
    # The archive of the Lean directory is found without the current
    # directory in the search path.
    run_in quick/cache $bare -nocwd ./Hi.cmx ./main.cmx -o hi_nocwd || exit 1
    (cd quick/cache && runs hi_nocwd 0 'hello, OxCaml\n832040\n') || exit 1
    run_in quick/library $bare -O3 -lean-library $lib Hi.lean main.ml \
      -o hi || exit 1
    (cd quick/library && runs hi 0 '"OxCaml"\n832040\n') || exit 1
    rm quick/library/Hi.cm* quick/library/Hi.o quick/library/main.cm* \
      quick/library/main.o quick/library/hi || exit 1
    run_in quick/library $bare -O3 -c -lean-library $lib Hi.lean \
      || exit 1
    run_in quick/library $bare -c -I +lean_runtime -I $lib main.ml \
      || exit 1
    run_in quick/library $bare -lean-library $lib Hi.cmx main.cmx \
      -o hi || exit 1
    (cd quick/library && runs hi 0 '"OxCaml"\n832040\n')
  )
}

# Units that import the runtime's Lean_from_lcnf without being units made
# from Lean are linked as other units are: a pack of a unit made from Lean,
# which the guide says is taken like other units (with the libraries given
# explicitly), and a unit of a project that has its own Lean_from_lcnf.
check_lookalike_units() {
  local lflags="-O3 -lean $lean -lean-library ../checks_lean_library"
  make_test_library || return 1
  rm -rf lookalike || return 1
  mkdir -p lookalike/project || return 1
  echo 'let value = 23' > lookalike/project/Lean_from_lcnf.ml
  echo 'let () = print_int Lean_from_lcnf.value' > lookalike/project/Client.ml
  compile_in lookalike/project -O3 Lean_from_lcnf.ml Client.ml -o ordinary \
    || return 1
  (cd lookalike/project && runs ordinary 0 '23') || return 1
  compile_in lookalike/project -O3 -opaque Lean_from_lcnf.ml Client.ml \
    -o opaque || return 1
  (cd lookalike/project && runs opaque 0 '23') || return 1
  mkdir -p lookalike/lower || return 1
  echo 'let value = 23' > lookalike/lower/lean_from_lcnf.ml
  echo 'let () = print_int Lean_from_lcnf.value' > lookalike/lower/client.ml
  compile_in lookalike/lower -O3 lean_from_lcnf.ml client.ml -o lower \
    || return 1
  (cd lookalike/lower && runs lower 0 '23') || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef hello : Nat := 42\n' \
    > lookalike/N.lean
  echo 'let () = print_endline (Lean_types.Nat.to_string P.N.hello)' \
    > lookalike/client.ml
  compile_in lookalike $lflags -for-pack P -c N.lean || return 1
  compile_in lookalike $lflags -I ../checks_lean_library -pack N.cmx \
    -o P.cmx || return 1
  compile_in lookalike $lflags -I ../checks_lean_library unix.cmxa \
    lean_runtime.cmxa ../checks_lean_library/lean_lib.cmxa P.cmx client.ml \
    -o packed || return 1
  (cd lookalike && runs packed 0 '42\n') || return 1
  # A unit made from Lean is one, also under -opaque and when a module of
  # the marker's name comes first in the search path.
  printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' \
    > lookalike/Opq.lean
  compile_in lookalike $lflags -opaque -c Opq.lean || return 1
  rm lookalike/Opq.user || return 1
  # A Lean file is not compiled against a project's Lean_from_lcnf, which
  # would make its unit pass for one of OxCaml.
  fails_with "Lean_from_lcnf is a module of the Lean runtime" \
    sh -c "cd lookalike && ${ocamlopt%% *} -I project -I +unix \
      -I +lean_runtime $lflags -c Opq.lean" || return 1
  compile_in lookalike $lflags -opaque -c Opq.lean || return 1
  rm lookalike/Opq.user || return 1
  # A runtime archive without the runtime's interfaces is refused.
  mkdir -p lookalike/bundle || return 1
  cp "$("${ocamlopt%% *}" -where)/lean_runtime/lean_runtime.cmxa" \
    lookalike/bundle || return 1
  fails_with "has no readable lean_from_lcnf.cmi" \
    sh -c "cd lookalike && ${ocamlopt%% *} -I bundle -I +unix \
      -I +lean_runtime $lflags $libs Opq.cmx -o reloc.exe" || return 1
  fails_with "Opq.user, the record of how it was compiled, is missing" \
    sh -c "cd lookalike && $ocamlopt $lflags -I project $libs Opq.cmx \
      -o opq.exe"
}

# At the end of the program, the dropped promises are found before what is
# queued is run on the main domain, where it may block: here a second reader
# of standard input, while the program that writes waits for the callback of
# a dropped promise to say that it is ready. That used to wait forever.
check_queued_reader_at_the_end() {
  local log ending
  cat > Queueread.lean <<END
@[noinline] def announceOnDrop : IO Unit := do
  let p ← IO.Promise.new (α := Unit)
  IO.chainTask p.result? (sync := true) fun _ => do
    IO.println "ready"
    (← IO.getStdout).flush

@[noinline] def receive (ready : IO.Promise Unit) : IO Unit := do
  ready.resolve ()
  let line ← (← IO.getStdin).getLine
  IO.println s!"received {line.trimAscii}"
  (← IO.getStdout).flush

def main : IO Unit := do
  let ready ← IO.Promise.new (α := Unit)
  let _ ← IO.asTask (receive ready)
  discard <| IO.wait ready.result?
  let _ ← IO.asTask (receive ready)
  announceOnDrop
END
  compile -c Queueread.lean || return 1
  compile $libs Queueread.cmx -o queue_read.exe || return 1
  new_log queue_read.out
  rm -f queue_read.in queue_read.lines || return 1
  mkfifo queue_read.in || return 1
  LEAN_NUM_THREADS=1 run_limited "$timeout" "$log.ending" sh -c '
    ./queue_read.exe < queue_read.in > queue_read.lines &
    exec 3> queue_read.in
    i=0
    while ! grep -q ready queue_read.lines && [ $i -lt 200 ]; do
      sleep 0.05; i=$((i + 1))
    done
    grep -q ready queue_read.lines || echo "not ready before its input"
    printf "one\ntwo\n" >&3
    exec 3>&-
    wait $!' > "$log" 2>&1 || return 1
  ending=$(cat "$log.ending") || return 1
  sort queue_read.lines >> "$log" || return 1
  if [ "$ending" != "exit 0" ] \
       || [ "$(cat "$log")" != "$(printf 'ready\nreceived one\nreceived two')" ]
  then
    echo "  $check: queue_read.exe $(describe_ending "$timeout" "$ending")," \
      "output \"$(escaped < "$log")\"; expected exit 0 and ready, then each" \
      "line received; see $PWD/$log"
    return 1
  fi
}

# Search paths that the driver cannot check are refused for Lean code:
# manifests, and a directory whose name LEAN_PATH cannot hold. An object
# that the command compiles is linked as it is, not looked up in the search
# path, where another of the same name could come first.
check_search_path_limits() {
  local lflags="-O3 -lean $lean -lean-library ../checks_lean_library"
  make_test_library || return 1
  rm -rf limits || return 1
  mkdir -p 'limits/col:on' limits/pkg/pkg || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' \
    > limits/Lim.lean
  : > limits/manifest || return 1
  fails_with "-I-manifest and -H-manifest cannot be used with Lean code" \
    sh -c "cd limits && MANIFEST_FILES_ROOT=. \
      $ocamlopt $lflags -I-manifest manifest -c Lim.lean" || return 1
  fails_with "has a colon in its name" \
    sh -c "cd limits && $ocamlopt $lflags -I col:on -c Lim.lean" || return 1
  printf 'prelude\nimport Init.Data.Repr\ndef which : Nat := 1\n' \
    > limits/pkg/Nest.lean
  printf 'prelude\nimport Init.Data.Repr\ndef which : Nat := 2\n' \
    > limits/pkg/pkg/Nest.lean
  compile_in limits $lflags -c pkg/pkg/Nest.lean || return 1
  echo 'let () = print_endline (Lean_types.Nat.to_string Nest.which)' \
    > limits/usenest.ml
  compile_in limits $lflags -c pkg/Nest.lean || return 1
  compile_in limits $lflags -I pkg -c usenest.ml || return 1
  compile_in limits $lflags -nocwd pkg/Nest.lean ./usenest.cmx -o nest \
    || return 1
  (cd limits && runs nest 0 '1\n')
}

failed=0
for check in stale_interface several_inputs archive_order \
    imported_initialisers scalar_type_names array_element_types \
    entry_point computed_field_types unsafe_declarations \
    lean_directory_owner entry_point_record string_scan_bound \
    handwritten_interface library_make library_compile_link library_errors \
    library_parallel lean_deps closed_standard_streams malformed_lcnf \
    too_many_parameters stubbed_extern descriptors_of_dropped_children \
    descriptors_across_domains spawn_after_failed_flush polling_cost \
    last_line_without_newline opening_cost \
    nonblocking_standard_input host_sigpipe cache_repairs root_paths \
    unsupported_modes link_lookup macro_initialisers meta_imports \
    runtime_exports unit_names export_runs_nothing module_files \
    lookalike_interface missing_record library_duplicates \
    undeclared_companions search_scope outputs_outside_library \
    unit_versions failed_elaboration lost_ctoridx_type \
    handles_sent_through_promises quick_start lookalike_units \
    search_path_limits \
    queued_reader_at_the_end; do
  if "check_$check"; then
    echo "PASS $check"
  else
    echo "FAIL $check"
    failed=1
  fi
done
exit $failed
