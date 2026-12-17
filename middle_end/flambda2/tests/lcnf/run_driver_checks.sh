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
# Environment: OCAMLOPT, LEAN and LEAN_TEST_LIBS, as for run.sh.
#
# The checks run in WORK_DIR/driver_checks and keep what is compiled from
# Lean's libraries in WORK_DIR/_lean, as run.sh does.

set -eu -o pipefail

if [ $# -ne 1 ]; then
  echo "usage: $0 WORK_DIR" >&2
  exit 2
fi
work=$1
ocamlopt=${OCAMLOPT:-ocamlopt -I +unix -I +lean_runtime}
lean=${LEAN:-lean}
libs=${LEAN_TEST_LIBS:-}
flags="-O3 -I ../_lean -lean-dir ../_lean -lean $lean"

mkdir -p "$work/driver_checks"
cd "$work/driver_checks"

# The checks are functions called as conditions, where a failing command does
# not end the script: each step that has to succeed is followed by
# [|| return 1].
compile() {
  if ! $ocamlopt $flags "$@" > compile.log 2>&1; then
    echo "  it fails: ocamlopt $*; see $PWD/compile.log"
    return 1
  fi
}

# Runs a command that has to fail with a message containing the given text.
fails_with() {
  local text=$1
  shift
  if "$@" > failure.log 2>&1; then
    echo "  it succeeds: $*"
    return 1
  fi
  if ! grep -q -e "$text" failure.log; then
    echo "  it fails otherwise than with \"$text\"; see $PWD/failure.log"
    return 1
  fi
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
  if [ "$(./multi.exe | tr '\n' ' ')" != "10 28 " ]; then
    echo "  multi.exe prints something else than 10 and 28"
    return 1
  fi
  cp ../_lean/Multia.lcnf ../_lean/Multib.lcnf . || return 1
  compile -c Multia.lcnf Multib.lcnf || return 1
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
  local unit import
  echo 'def probe : Nat := 1' > Orderprobe.lean
  compile -c Orderprobe.lean || return 1
  archived_units ../_lean/lean_lib.a > archive.first || return 1
  if [ "$(wc -l < archive.first)" -lt 2 ]; then
    echo "  the archive has fewer than two units; see $PWD/archive.first"
    return 1
  fi
  while read -r unit; do
    for import in $(sed 's/\./__/g' "../_lean/$unit.deps"); do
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
        echo "  $unit is archived before $import, which it depends on"
        return 1
      fi
    done
  done < archive.first
  sort -r ../_lean/LIBRARY > LIBRARY.reversed || return 1
  if cmp -s LIBRARY.reversed ../_lean/LIBRARY; then
    echo "  reversing the record of the units does not change it"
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
  if [ "$(./seen.exe)" != "[one]" ]; then
    echo "  seen.exe prints something else than [one]"
    return 1
  fi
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
  if [ "$(./scalarnames.exe)" != "scalars 5000000000 6 7.5 a unsized double" ]
  then
    echo "  scalarnames.exe prints something else than the fields and names"
    return 1
  fi
}

# The arrays in the interface of the runtime all say what they hold, so
# OxCaml code that reads an element of an array as something else than what
# was stored there is not well typed; nor is code that takes the elements of
# an array for bytes or floats when they are not.
check_array_element_types() {
  local use
  cat > elements_arrays.ml <<END
module R = Lean_runtime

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
  local output status=0
  cat > Entry.lean <<END
def Main : IO Unit := IO.println "not the entry point"

def main : IO Unit := IO.println "the entry point"
END
  compile -c Entry.lean || return 1
  compile $libs Entry.cmx -o entry.exe || return 1
  if [ "$(./entry.exe)" != "the entry point" ]; then
    echo "  entry.exe does not run main, and only main"
    return 1
  fi
  cat > entry_client.ml <<END
let () =
  Lean_types.Program.start ();
  match Entry.main_2 (), Entry.main () with
  | Ok (), Ok () -> ()
  | (Ok () | Error _), (Ok () | Error _) -> exit 1
END
  compile $libs Entry.cmx entry_client.ml -o entry_client.exe || return 1
  output=$(./entry_client.exe | tr '\n' ' ')
  if [ "$output" != "not the entry point the entry point " ]; then
    echo "  entry_client.exe does not run Main and then main"
    return 1
  fi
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
  output=$(./entryargs.exe a b) || status=$?
  if [ "$output" != "the entry point [a, b]" ] || [ "$status" != 7 ]; then
    echo "  entryargs.exe does not run main with its arguments and exit" \
      "with 7"
    return 1
  fi
  echo 'def Main : IO Unit := IO.println "not the entry point"' > Entry.lean
  compile -c Entry.lean || return 1
  compile $libs Entry.cmx -o entry.exe || return 1
  if [ -n "$(./entry.exe)" ]; then
    echo "  entry.exe runs a declaration of a module that has no main"
    return 1
  fi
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
  if [ "$(./computedtype.exe | tr '\n' ' ')" != "x cached " ]; then
    echo "  computedtype.exe prints something else than x and cached"
    return 1
  fi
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
  if [ "$(./unsafedecls.exe | tr '\n' ' ')" != "safe 4 " ]; then
    echo "  unsafedecls.exe prints something else than safe and 4"
    return 1
  fi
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
# file that it did not generate.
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
  fails_with "Lean_main_of_Handmain.ml was not generated by ocamlopt" \
    $ocamlopt $flags $libs Handmain.cmx -o handmain.exe || return 1
  if ! cmp -s handmain.ml ../_lean/Lean_main_of_Handmain.ml; then
    echo "  linking replaced ../_lean/Lean_main_of_Handmain.ml"
    return 1
  fi
  rm ../_lean/Lean_main_of_Handmain.ml || return 1
  compile $libs Handmain.cmx -o handmain.exe || return 1
  if [ "$(./handmain.exe)" != compiled ]; then
    echo "  handmain.exe prints something else than compiled"
    return 1
  fi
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
  if [ "$(./record.exe)" != third ]; then
    echo "  record.exe prints something else than third"
    return 1
  fi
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
  let three = Lean_runtime.nat_of_int 3 in
  let before = Lean_runtime.lean_string_utf8_prev "\\x80\\x80\\x80" three in
  print_endline
    (if Obj.is_int before then string_of_int (Obj.obj before) else "big")
END
  compile unix.cmxa lean_runtime.cmxa scan_bound.ml -o scan_bound.exe \
    || return 1
  if [ "$(./scan_bound.exe)" != 0 ]; then
    echo "  the position before 3 in three continuation bytes is not 0"
    return 1
  fi
}

# A hand-written interface of a Lean module, beside the source or where the
# interface of its unit goes, is refused before anything is written: the
# interface is generated from the Lean code, and nothing yet checks a
# hand-written one against it.
check_handwritten_interface() {
  local mli
  local command="cd handiface && $ocamlopt -O3 -I ../../_lean \
    -lean-dir ../../_lean -lean $lean -lean-root . -c Handdir/Iface.lean"
  rm -rf handiface || return 1
  mkdir -p handiface/Handdir || return 1
  echo 'def word : String := "generated"' > handiface/Handdir/Iface.lean
  for mli in Handdir/Iface.mli Handdir__Iface.mli; do
    echo 'val word : int' > "handiface/$mli"
    cp "handiface/$mli" handiface.mli || return 1
    (cd handiface && find . | sort) > handiface.before || return 1
    fails_with "there is an interface .*$mli for this Lean module" \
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
  if ! sh -c "$command" > compile.log 2>&1; then
    echo "  it fails: $command; see $PWD/compile.log"
    return 1
  fi
  if ! grep -q '^val word : string$' ../_lean/Handdir__Iface.mli; then
    echo "  the generated interface ../_lean/Handdir__Iface.mli is not used"
    return 1
  fi
}

failed=0
for check in stale_interface several_inputs archive_order \
    imported_initialisers scalar_type_names array_element_types \
    entry_point computed_field_types unsafe_declarations \
    lean_directory_owner entry_point_record string_scan_bound \
    handwritten_interface; do
  if "check_$check"; then
    echo "PASS $check"
  else
    echo "FAIL $check"
    failed=1
  fi
done
exit $failed
