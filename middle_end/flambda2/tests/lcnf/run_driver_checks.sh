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

# Checks that run.sh, which only compares the output of programs, cannot
# express. They cover how the driver compiles and links Lean modules, and
# what OxCaml code can do through the interfaces that it sees.
#
# Usage: run_driver_checks.sh WORK_DIR
#
# Environment: OCAMLOPT, LEAN, LEAN_TEST_LIBS and LEAN_TEST_TIMEOUT, as for
# run.sh.
#
# The checks run in WORK_DIR/driver_checks. As in run.sh, the code compiled
# from Lean's libraries is kept in WORK_DIR/_lean. The output of each command
# run by a check is written to a separate file in WORK_DIR/driver_checks,
# named after the check.
#
# A check that cannot run on this machine, or that has a case that cannot,
# is reported as SKIP with the reason, and does not change the exit status.

# The checks are called through the list [checks], which shellcheck does not
# follow.
# shellcheck disable=SC2329
set -eu -o pipefail

if [ $# -ne 1 ]; then
  echo "usage: $0 WORK_DIR" >&2
  exit 2
fi
work=$1
here=$(cd "$(dirname "$0")" && pwd)
. "$here/common.sh"
read_settings || exit 2
flags=(-O3 -I ../_lean -lean-dir ../_lean -lean "$lean")
# The options of a link: [flags], then the libraries of LEAN_TEST_LIBS.
link_flags=("${flags[@]}" ${libs[@]+"${libs[@]}"})

mkdir -p "$work/driver_checks"
cd "$work/driver_checks"

# Each check is a function, run by run_check in a subshell under set -e, so
# that any command of the check that fails ends the check. A function that a
# check calls must therefore not be called as the condition of an if, or in a
# list with && or ||, where bash ignores set -e. [check] is the name of the
# running check.

# Sets [log] to the name of a new file for the output of a command of the
# check. The name is made of the name of the check, the number of the
# command and NAME.
logs=0
new_log() {
  logs=$((logs + 1))
  log=$check.$logs.$1
  # Files left under that name by an earlier run of the script.
  rm -f "$log" "$log".*
}

compile() {
  local log status=0
  new_log compile.log
  "${ocamlopt[@]}" "${flags[@]}" "$@" > "$log" 2>&1 || status=$?
  if [ "$status" != 0 ]; then
    echo "  $check: ocamlopt $* exited $status, expected 0; see $PWD/$log"
    return 1
  fi
}

# Runs ocamlopt as [compile] does, with the libraries of LEAN_TEST_LIBS before
# the arguments.
link() {
  compile ${libs[@]+"${libs[@]}"} "$@"
}

# Runs a command that must exit with a nonzero status and print a diagnostic
# containing the given text.
fails_with() {
  local text=$1 log ending
  shift
  new_log failure.log
  run_limited "$timeout" "$log.ending" "$@" > "$log" 2>&1
  ending=$(cat "$log.ending")
  case $ending in
    "exit 0" | signal* | timeout | not*) ;;
    *) if grep -q -F -e "$text" "$log"; then return 0; fi ;;
  esac
  echo "  $check: $* $(describe_ending "$timeout" "$ending"), expected a" \
    "nonzero exit and a diagnostic containing \"$text\"; see $PWD/$log"
  return 1
}

# Prints the text of the error that the compiler reports for a use of an
# interface: a value of another type than the one expected (type), a
# function where a pure function is expected (function), or a record field
# (field), a constructor (constructor) or a value (value) that the interface
# does not have, or a value of a private type that OxCaml code builds
# (private).
error_text() {
  case $1 in
    type) echo "but an expression was expected of type" ;;
    function) echo "This expression should not be a function" ;;
    field) echo "Unbound record field" ;;
    constructor) echo "Unbound constructor" ;;
    value) echo "Unbound value" ;;
    private) echo "Cannot create values of the private type" ;;
  esac
}

# Runs a command that must succeed and print a diagnostic containing the
# given text.
succeeds_with() {
  local text=$1 log
  shift
  new_log warning.log
  if "$@" > "$log" 2>&1 && grep -q -F -e "$text" "$log"; then
    return 0
  fi
  echo "  $check: $* failed, or did not print \"$text\"; see $PWD/$log"
  return 1
}

# Runs ./EXE with the given arguments. The program must exit with STATUS and
# print exactly EXPECTED on standard output, where EXPECTED is interpreted
# with the escapes of printf (\n).
runs() {
  local exe=$1 status=$2 expected=$3 log out ending
  shift 3
  new_log "$exe.out"
  out=$log
  printf '%b' "$expected" > "$out.expected"
  run_limited "$timeout" "$out.ending" "./$exe" "$@" < /dev/null \
    > "$out" 2> "$out.stderr"
  ending=$(cat "$out.ending")
  if [ "$ending" != "exit $status" ] || ! cmp -s "$out.expected" "$out"; then
    echo "  $check: $exe${*:+ $*} $(describe_ending "$timeout" "$ending")," \
      "stdout \"$(escaped < "$out")\"; expected exit $status, stdout" \
      "\"$(escaped < "$out.expected")\"; see $PWD/$out.stderr"
    return 1
  fi
}

# Copies standard input to standard output, escaping backslashes and
# newlines.
escaped() {
  perl -0777 -p -e 's/\\/\\\\/g; s/\n/\\n/g'
}

# Records that the running check cannot run, or cannot run one of its cases,
# and why. The check is then reported as skipped, and not as passed. The
# reasons are kept in a file, since the check runs in a subshell.
skip() {
  echo "$*" >> "$check.skipped"
}

# Whether one of the given paths exists. A symbolic link counts, even if it
# dangles. A pattern that matches no file is passed as it is, and does not
# exist.
any_exists() {
  local path
  for path; do
    if [ -e "$path" ] || [ -L "$path" ]; then return 0; fi
  done
  return 1
}

# A command that runs a command in a directory: "${in_dir[@]}" DIR COMMAND
# [ARGUMENT...]. It is a command, and not a function, so that fails_with can
# run it.
in_dir=(sh -c 'cd "$1" && shift && exec "$@"' sh)

# A client compiled against the interface of a Lean module cannot be linked
# with the module once the module has changed, even under -opaque.
check_stale_interface() {
  echo 'def word : String := "hello"' > Swap.lean
  compile -c -opaque Swap.lean
  cat > swap_client.ml <<END
let () =
  Lean_program.start ();
  print_endline Swap.word
END
  compile -c swap_client.ml
  echo 'def word : Bool := true' > Swap.lean
  compile -c -opaque Swap.lean
  fails_with "inconsistent assumptions over interface Swap" \
    "${ocamlopt[@]}" "${link_flags[@]}" Swap.cmx swap_client.cmx -o swap.exe
}

# Several Lean modules, or the LCNF files of several modules, can be
# compiled by one command. With -c -o, several such inputs are rejected, as
# several OxCaml files are.
check_several_inputs() {
  echo 'def squareSucc (n : Nat) : Nat := n * n + 1' > Multia.lean
  echo 'def cubeSucc (n : Nat) : Nat := n * n * n + 1' > Multib.lean
  compile -c Multia.lean Multib.lean
  cat > multi_client.ml <<END
let () =
  Lean_program.start ();
  let n = Lean_types.Nat.of_int 3 in
  print_endline (Lean_types.Nat.to_string (Multia.square_succ n));
  print_endline (Lean_types.Nat.to_string (Multib.cube_succ n))
END
  link Multia.cmx Multib.cmx multi_client.ml -o multi.exe
  runs multi.exe 0 '10\n28\n'
  cp ../_lean/Multia.lcnf ../_lean/Multib.lcnf .
  # The .cmx and .o files checked below must come from the LCNF files.
  rm -f Multia.cmx Multia.o Multib.cmx Multib.o
  compile -c Multia.lcnf Multib.lcnf
  if ! [ -f Multia.cmx ] || ! [ -f Multia.o ] || ! [ -f Multib.cmx ] \
      || ! [ -f Multib.o ]; then
    echo "  $check: compiling Multia.lcnf and Multib.lcnf did not make" \
      "their .cmx and .o files"
    return 1
  fi
  fails_with "incompatible with compiling multiple files" \
    "${ocamlopt[@]}" "${flags[@]}" -c -o multi.cmx Multia.lcnf Multib.lcnf
  fails_with "incompatible with compiling multiple files" \
    "${ocamlopt[@]}" "${flags[@]}" -c -o multi.cmx Multia.lean Multib.lean
}

# A Lean unit compiled after an OxCaml file by the same command does not
# refer to the C primitives that the OxCaml file declares.
check_primitives_of_earlier_files() {
  echo 'external stub : int -> int = "c_stub_defined_nowhere"' \
    > primitives.ml
  echo 'def main : IO Unit := IO.println "no stub"' > Afterprims.lean
  compile -c primitives.ml Afterprims.lean
  link Afterprims.cmx -o afterprims.exe
  runs afterprims.exe 0 'no stub\n'
}

# The units of an archive, in order.
archived_units() {
  ar t "$1" > archive.members
  grep '\.o$' archive.members | sed 's/\.o$//'
}

# The order of the units in the archive of Lean's libraries, which is their
# order of initialisation, depends only on the set of units. Every unit comes
# after the units that it depends on. Rebuilding the archive from a list of
# the units in a different order (the reverse) produces the same order in
# the archive.
check_archive_order() {
  local unit import imports objinfo
  echo 'def probe : Nat := 1' > Orderprobe.lean
  compile -c Orderprobe.lean
  archived_units ../_lean/lean_lib.a > archive.first
  if [ "$(wc -l < archive.first)" -lt 2 ]; then
    echo "  the archive has fewer than two units; see $PWD/archive.first"
    return 1
  fi
  # ../_lean/LIBRARY lists exactly the units of the archive.
  if ! sort ../_lean/LIBRARY | cmp -s - <(sort archive.first); then
    echo "  ../_lean/LIBRARY does not list the units of" \
      "../_lean/lean_lib.a; compare it with $PWD/archive.first"
    return 1
  fi
  # The units of the OxCaml library lean_lib.cmxa are in the same order.
  objinfo=$(dirname "$(command -v "${ocamlopt[0]}")")/ocamlobjinfo
  "$objinfo" ../_lean/lean_lib.cmxa > cmxa.info
  sed -n 's/^Name: //p' cmxa.info > cmxa.units
  if ! cmp -s archive.first cmxa.units; then
    echo "  the units of ../_lean/lean_lib.cmxa are not in the order of" \
      "../_lean/lean_lib.a; compare $PWD/cmxa.units and $PWD/archive.first"
    return 1
  fi
  while read -r unit; do
    # The imports end where the description of the interface starts.
    if ! imports=$(sed '/^(/,$d; s/\./__/g' "../_lean/$unit.lean-deps"); then
      echo "  $unit: cannot read ../_lean/$unit.lean-deps"
      return 1
    fi
    for import in $imports; do
      # Unit names start with a capital letter.
      import=$(echo "$import" | cut -c1 | tr a-z A-Z)$(echo "$import" \
        | cut -c2-)
      # A single process reads the archive. With two processes joined by a
      # pipe, the reader could exit on finding the import before the writer
      # had written everything, and the signal that then stops the writer
      # would make the pipeline fail.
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
  sort -r ../_lean/LIBRARY > LIBRARY.reversed
  if cmp -s LIBRARY.reversed ../_lean/LIBRARY; then
    echo "  ../_lean/LIBRARY is already sorted in reverse: the check would" \
      "not change the order of its input"
    return 1
  fi
  mv ../_lean/lean_lib.a lean_lib.first.a
  mv LIBRARY.reversed ../_lean/LIBRARY
  compile -c Orderprobe.lean
  archived_units ../_lean/lean_lib.a > archive.second
  if ! cmp -s archive.first archive.second; then
    echo "  the archive order changed; compare $PWD/archive.first and" \
      "$PWD/archive.second"
    return 1
  fi
}

# A module imported only for the effect of its initialiser must be linked,
# and is initialised before the module that imports it. The driver learns
# from the .lcnf file of an imported module whether the module has
# initialisers. A compilation fails if that file is missing, since the
# module would otherwise not be linked from an archive.
check_imported_initialisers() {
  echo 'initialize seen : IO.Ref (List String) ← IO.mkRef []' > Seen.lean
  printf 'import Seen\ninitialize seen.modify ("one" :: ·)\n' > Seenone.lean
  cat > Seenmain.lean <<END
import Seen
import Seenone
def main : IO Unit := do IO.println (← seen.get)
END
  compile -c Seen.lean
  compile -c Seenone.lean
  compile -c Seenmain.lean
  link Seen.cmx Seenone.cmx Seenmain.cmx -o seen.exe
  runs seen.exe 0 '[one]\n'
  fails_with "No implementations provided" \
    "${ocamlopt[@]}" "${link_flags[@]}" Seen.cmx Seenmain.cmx -o seen.exe
  mv ../_lean/Seenone.lcnf Seenone.lcnf.kept
  fails_with "Seenone.lcnf, a file of the Lean unit Seenone, is missing" \
    "${ocamlopt[@]}" "${flags[@]}" -c Seenmain.lean
  mv Seenone.lcnf.kept ../_lean/Seenone.lcnf
  compile -c Seenmain.lean
}

# A module that is imported only for the effect of its initialiser is
# linked from an archive, even if Lean quotes a component of its name.
check_quoted_module_in_archive() {
  rm -rf quoted
  mkdir -p quoted/Plug
  echo 'initialize IO.println "plug"' > quoted/Plug/2022.lean
  printf '%s\n' 'import Plug.«2022»' \
    'def main : IO Unit := IO.println "main"' > quoted/Plugmain.lean
  compile -lean-root quoted -c quoted/Plug/2022.lean quoted/Plugmain.lean
  compile -a quoted/Plug__2022.cmx -o quoted/plug.cmxa
  link quoted/plug.cmxa quoted/Plugmain.cmx -o plugmain.exe
  runs plugmain.exe 0 'plug\nmain\n'
}

# A Lean type whose OxCaml name would be the name of the type of an unboxed
# field does not replace that type in the interface. Otherwise the interface
# would state that the field contains a value of the Lean type, which is a
# pointer, instead of the scalar stored there.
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
  Lean_program.start ();
  let s = Scalarnames.scalars in
  Printf.printf "%s %Ld %nd %g %s\\n" s.Scalarnames.name
    (box_int64 s.Scalarnames.wide)
    (box_nativeint s.Scalarnames.size)
    (float_of_float32 (box_float32 s.Scalarnames.single))
    (Scalarnames.describe (Scalarnames.Boxed "a") Scalarnames.Unsized
       Scalarnames.Double)
END
  compile -c Scalarnames.lean
  link Scalarnames.cmx scalarnames_client.ml -o scalarnames.exe
  runs scalarnames.exe 0 'scalars 5000000000 6 7.5 a unsized double\n'
}

# The types of all the arrays in the interface of the runtime specify the
# type of their elements. OxCaml code that reads an element of an array at a
# type different from that of the stored value is therefore ill typed, as is
# code that treats the elements of an array as bytes or floats when they are
# not.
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
  compile -c elements_typed.ml
  while IFS= read -r use; do
    { cat elements_arrays.ml; echo "let _ = $use"; } > elements_ill_typed.ml
    fails_with "but an expression was expected of type" \
      "${ocamlopt[@]}" "${flags[@]}" -c elements_ill_typed.ml
  done <<END
(R.lean_array_fget_borrowed (R.lean_byte_array_data bytes) zero : string)
(R.lean_array_uget_borrowed (R.lean_float_array_data floats) first : string)
(R.lean_array_fswap strings zero zero : int R.lean_array)
R.lean_byte_array_mk strings
R.lean_float_array_mk strings
Result.map (fun a -> (R.lean_array_fget_borrowed a zero : int)) entries
END
}

# The interface of a Lean module relates the type variables of a declaration
# as its Lean type does. Where part of a Lean type has no OxCaml type, a
# type variable that occurs in it is [Lean_value.t] elsewhere in the
# declaration, and a type that does not determine one of its parameters is
# abstract.
# OxCaml code that reads a value at a type other than its own, through a
# reference, an indexed family or a phantom parameter, is therefore ill
# typed. A hash map has parameters that are instances, and a structure can
# have a parameter that is a family of types. Such a type has no OxCaml type
# (see check_value_parameters), so its values are [Lean_value.t], as are the
# type variables of the functions that take them. The ordinary polymorphic
# declarations remain usable.
check_type_variables() {
  local use
  cat > Typevars.lean <<'END'
import Std.Data.HashMap

def table : Std.HashMap String Nat := Std.HashMap.ofList [("a", 1), ("b", 2)]

def lookup {α β : Type} [BEq α] [Hashable α] (m : Std.HashMap α β) (k : α) :
    Option β :=
  m[k]?

def find (k : String) : Option Nat := lookup table k

def stringEq (a b : String) : Bool := a == b

def stringHash (s : String) : UInt64 := hash s

def mapList {α β : Type} (f : α → β) (l : List α) : List β := l.map f

def newRef (n : Nat) : IO (IO.Ref Nat) := IO.mkRef n

def readRef {α : Type} (r : IO.Ref α) : IO α := r.get

inductive Term : Type → Type 1 where
  | lit : Nat → Term Nat
  | pair : Term α → Term β → Term (α × β)

def Term.eval : Term α → α
  | .lit n => n
  | .pair a b => (a.eval, b.eval)

def term : Term (Nat × Nat) := .pair (.lit 1) (.lit 2)

structure Held (m : Type → Type) (α : Type) where
  val : m α
  count : Nat

def held : Held Option Nat := ⟨some 3, 4⟩

def Held.get {α : Type} (h : Held Option α) : Option α := h.val

structure Tagged (α : Type) where
  id : Nat

def tagged (α : Type) (n : Nat) : Tagged α := ⟨n⟩

def Tagged.same {α : Type} (a b : Tagged α) : Bool := a.id == b.id
END
  cat > typevars_values.ml <<'END'
module T = Typevars

let nat = Lean_types.Nat.of_int

let found = T.find "b"

let cell =
  match T.new_ref (nat 5) () with Ok r -> r | Error _ -> assert false

let read = T.read_ref () cell ()

let first : string T.tagged = T.tagged () (nat 1)
END
  cat typevars_values.ml - > typevars_client.ml <<'END'

let show n = Lean_types.Nat.to_string n

let () =
  Lean_program.start ();
  (match found with
   | Some n -> print_endline (show n)
   | None -> print_endline "none");
  (match read with
   | Ok n -> print_endline (show n)
   | Error _ -> print_endline "error");
  print_endline
    (String.concat " "
       (T.map_list () () (Lean_value.unchecked_pure show) [nat 6; nat 7]));
  Printf.printf "%b\n" (T.tagged_same () first (T.tagged () (nat 1)))
END
  compile -c Typevars.lean
  link Typevars.cmx typevars_client.ml -o typevars.exe
  runs typevars.exe 0 '2\n5\n6 7\ntrue\n'
  while IFS= read -r use; do
    { cat typevars_values.ml; echo "let _ = $use"; } > typevars_ill_typed.ml
    fails_with "but an expression was expected of type" \
      "${ocamlopt[@]}" "${flags[@]}" -c typevars_ill_typed.ml
  done <<'END'
(found : string option)
(read : (string, Init__System__IOError.io_error) result)
(T.term_eval () T.term : string)
(T.held_get () T.held : string option)
T.tagged_same () first (T.tagged () (nat 1) : int T.tagged)
T.lookup () () T.string_eq T.string_hash T.table "b"
END
  echo 'let _ = { Typevars.val_ = Typevars.held; count = 1 }' \
    > typevars_ill_typed.ml
  fails_with "Unbound record field" \
    "${ocamlopt[@]}" "${flags[@]}" -c typevars_ill_typed.ml
  for use in table held; do
    if ! grep -q -x "val $use : Lean_value.t" ../_lean/Typevars.mli; then
      echo "  $check: in ../_lean/Typevars.mli, the type of $use is not" \
        "Lean_value.t"
      return 1
    fi
  done
}

# An OxCaml type has a parameter for each parameter of a Lean type that is a
# type, and for no other. A Lean type that has a parameter that is a value
# or a family of types is therefore not declared, and its values are
# [Lean_value.t], whether or not the parameter occurs in its fields. OxCaml
# code that builds a value of such a type, or reads its fields, is then ill
# typed. It can only pass a [Lean_value.t] from one Lean function to another.
# This also holds for a structure with one field at run time, which is not
# the type of that field for the parameters given.
check_value_parameters() {
  local kind use
  cat > Valueparams.lean <<'END'
structure Choice (b : Bool) (α β : Type) where
  item : if b then α else β
  tag : String

def rightChoice {α β : Type} (x : β) : Choice false α β := ⟨x, "right"⟩

def getLeft {α β : Type} (x : Choice true α β) : α := x.item

inductive Kind where
  | num
  | text

def Kind.Payload : Kind → Type
  | .num => Nat
  | .text => String

structure Single (k : Kind) where
  payload : k.Payload

def single (n : Nat) : Single .num := ⟨n⟩

def Single.text (s : Single .text) : String := s.payload

structure Wrapped (b : Bool) (α : Type) where
  x : if b then α else Nat

def wrapped (n : Nat) : Wrapped false String := ⟨n⟩

def Wrapped.get {α : Type} (w : Wrapped true α) : α := w.x

inductive Tree (b : Bool) where
  | leaf (x : if b then Nat else String)
  | node (children : List (Tree b))

def tree : Tree true := .node [.leaf (1 : Nat)]

def Tree.text : Tree false → String
  | .leaf x => x
  | .node _ => "node"

structure Holder (b : Bool) where
  inner : Choice b Nat String
  count : Nat

def holder : Holder false := ⟨⟨"s", "t"⟩, 2⟩

def Holder.left (h : Holder true) : Nat := h.inner.item

structure Bounded (n : Nat) where
  val : Fin n
  name : String

def bounded : Bounded 5 := ⟨3, "three"⟩

def Bounded.get {n : Nat} (b : Bounded n) : Nat := b.val

structure Pool (n : Nat) where
  items : Array (Bounded n)
  tag : String

def pool : Pool 5 := ⟨#[bounded], "pool"⟩

inductive Rose (n : Nat) where
  | node (label : Fin n) (children : List (Rose n))

def rose : Rose 3 := .node 1 [.node 2 []]

abbrev Slot (b : Bool) : Type 1 := if b then Type else PUnit

structure Row (slots : (b : Bool) → Slot b) where
  item : slots true
  tag : String

structure Packet (ok : Bool) (α : Type) where
  Body : Prop → Type → Type
  payload : Body (ok = true) α
  tag : String

structure Store (n : Nat) (α : Type) where
  Data : Type → Type → Type
  seq : Data (Fin n) α
  tag : String

structure Boxed (ok : Bool) (α : Type) (Body : Prop → Type → Type) where
  payload : Body (ok = true) α
  label : String

structure Parcel (ok : Bool) (α : Type) where
  Body : Prop → Type → Type
  boxed : Boxed ok α Body
  tag : String

structure Envelope (ok : Bool) (α : Type) where
  Body : Prop → Type → Type
  custom : Bool
  payload : (if custom then Body else fun _ t => t) (ok = true) α
  tag : String

structure Tied (b : Bool) where
  T : Type
  h : T = if b then Nat else String
  x : T
  tag : String

def tied : Tied false := ⟨String, rfl, "five", "text"⟩

structure Shelf (α : Type) (F : Type → Type) where
  items : F α
  tag : String

def shelf : Shelf Nat Option := ⟨some 1, "shelf"⟩

structure Level (n : Nat) where
  name : String
  rank : Nat

def level : Level 2 := ⟨"second", 2⟩
END
  cat > valueparams_values.ml <<'END'
module V = Valueparams

let nat = Lean_types.Nat.of_int

let show = Lean_types.Nat.to_string

let one = V.single (nat 1)
END
  cat valueparams_values.ml - > valueparams_client.ml <<'END'

let () =
  Lean_program.start ();
  print_endline (show (V.bounded_get (nat 5) (Lean_value.unchecked V.bounded)))
END
  compile -c Valueparams.lean
  link Valueparams.cmx valueparams_client.ml -o valueparams.exe
  runs valueparams.exe 0 '3\n'
  while IFS='|' read -r kind use; do
    { cat valueparams_values.ml; echo "let _ = $use"; } \
      > valueparams_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c valueparams_ill_typed.ml
  done <<'END'
type|V.right_choice () () (nat 1)
type|show one
type|V.single_text "text"
type|(V.wrapped_get () (V.wrapped (nat 1)) : string)
field|V.bounded.name
field|V.pool.tag
constructor|V.Node (nat 1, [])
field|V.tied.tag
field|V.shelf.tag
field|{ V.name = "first"; rank = nat 1 }
END
  for use in choice single wrapped tree holder row packet store boxed parcel \
    envelope bounded pool rose tied shelf level
  do
    if grep -q -E "^(type|and) ([^=]* )?$use( |\$)" ../_lean/Valueparams.mli
    then
      echo "  $check: ../_lean/Valueparams.mli declares the type $use"
      return 1
    fi
  done
}

# OxCaml code may build a value of a Lean type only where every value that it
# can build is a value of that type. A type that has a field that is a proof
# or a type, a private constructor, or a field whose type has no OxCaml type,
# is therefore abstract: OxCaml code obtains its values from Lean code. A
# type whose parameters are not all types has no OxCaml type: a [Fin] is not
# a number that OxCaml code can supply, and a decision of a proposition is
# not a [bool]. A type without such parts is declared with its fields or
# constructors, also where a field has an abstract type.
check_types_with_invariants() {
  local kind use
  cat > Invariants.lean <<'END'
structure Positive where
  val : Nat
  pos : 0 < val

def seven : Positive := ⟨7, by decide⟩

def Positive.pred (p : Positive) : Nat := p.val - 1

structure Table where
  cells : Array String
  full : cells.size = 4

def table : Table := ⟨#["a", "b", "c", "d"], rfl⟩

def Table.third (t : Table) : String :=
  t.cells[2]'(by have := t.full; omega)

def pick (i : Fin 3) : String := #["x", "y", "z"][i]

def last : Fin 3 := 2

structure Slot where
  index : Fin 3
  name : String

def slot : Slot := ⟨1, "slot"⟩

def Slot.label (s : Slot) : String := s.name ++ pick s.index

structure Dyn where
  T : Type
  item : T
  render : T → String

def number : Dyn := ⟨Nat, (5 : Nat), fun n => toString (n + 1)⟩

def text : Dyn := ⟨String, "five", fun s => s ++ "!"⟩

def Dyn.show (d : Dyn) : String := d.render d.item

structure Sealed where
  private mk ::
  level : Nat

def Sealed.ofNat (n : Nat) : Sealed := ⟨n % 3⟩

def Sealed.name (s : Sealed) : String := #["low", "mid", "high"][s.level]!

inductive Chain where
  | start
  | link (prev : Chain) (weight : Nat) (light : weight < 3)

def Chain.weights : Chain → List Nat
  | .start => []
  | .link prev weight _ => weight :: prev.weights

def chain : Chain := .link .start 2 (by decide)

structure Counted (α : Type) [BEq α] where
  seen : List α

def Counted.size {α : Type} [BEq α] (c : Counted α) : Nat := c.seen.length

def choose (n : Nat) [Decidable (n < 3)] : String :=
  if h : n < 3 then #["p", "q", "r"][n] else "none"

def chooseTwo : String := choose 2

structure Point where
  x : Nat
  y : Nat

def Point.sum (p : Point) : Nat := p.x + p.y

structure Named (α : Type) where
  name : String
  item : α

def named : Named Positive := ⟨"seven", seven⟩

def Named.pred (n : Named Positive) : Nat := n.item.pred
END
  cat > invariants_values.ml <<'END'
module I = Invariants

let nat = Lean_types.Nat.of_int

let show = Lean_types.Nat.to_string

let strings = Lean_types.Array.of_list ["a"]
END
  cat invariants_values.ml - > invariants_client.ml <<'END'

let () =
  Lean_program.start ();
  print_endline (show (I.positive_pred I.seven));
  print_endline (I.table_third I.table);
  print_endline (I.pick (Lean_value.unchecked I.last));
  print_endline (I.slot_label I.slot);
  print_endline (I.dyn_show I.number);
  print_endline (I.sealed_name (I.sealed_of_nat (nat 7)));
  print_endline (String.concat " " (List.map show (I.chain_weights I.chain)));
  print_endline I.choose_two;
  print_endline (show (I.point_sum { I.x = nat 1; y = nat 2 }));
  print_endline (show (I.named_pred { I.named with name = "other" }))
END
  compile -c Invariants.lean
  link Invariants.cmx invariants_client.ml -o invariants.exe
  runs invariants.exe 0 '6\nc\nz\nsloty\n6\nmid\n2\nr\n3\n6\n'
  while IFS='|' read -r kind use; do
    { cat invariants_values.ml; echo "let _ = $use"; } \
      > invariants_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c invariants_ill_typed.ml
  done <<'END'
type|I.positive_pred (nat 0)
type|I.table_third strings
type|I.pick (nat 7)
field|I.slot_label { I.index = nat 7; name = "slot" }
field|I.dyn_show { I.number with render = I.text.render }
type|I.sealed_name (nat 7)
constructor|I.chain_weights (I.Link (I.Start, nat 7))
type|I.choose (nat 7) true
type|I.counted_size () (Lean_value.unchecked_pure String.equal) ["a"; "b"]
type|I.named_pred { I.name = "zero"; item = nat 0 }
END
  for use in positive table slot dyn sealed chain; do
    if ! grep -q -x -E "(type|and) $use" ../_lean/Invariants.mli; then
      echo "  $check: in ../_lean/Invariants.mli, the type $use is not" \
        "abstract"
      return 1
    fi
  done
}

# Compiled Lean code relies on the proofs that it takes, and OxCaml code
# would pass [()] for them. A declaration that takes a proof therefore has no
# value in the interface, also where the proof is an instance or relates two
# type variables. OxCaml code calls a Lean function that checks the
# condition instead. A function that takes a proof has the type
# [Lean_value.t] where it is an argument. A structure that contains nothing
# but a proof for the arguments given is a proof, and a type argument that
# is a proposition is [Lean_value.t], not [unit].
check_proof_parameters() {
  local kind use
  cat > Proofparams.lean <<'END'
def convert {α β : Type} (eq : α = β) (x : α) : β := eq ▸ x

def nth (xs : Array String) (i : Nat) (h : i < xs.size) : String := xs[i]

def nth? (xs : Array String) (i : Nat) : Option String :=
  if h : i < xs.size then some (nth xs i h) else none

def first (l : List Nat) (h : l ≠ []) : Nat := l.head h

def same {α : Type} [BEq α] [LawfulBEq α] (a b : α) : Bool := a == b

def atOne (f : (i : Nat) → i < 3 → String) : String := f 1 (by decide)

def keep {α : Type} (x : α) : α := x

def names : Array String := #["a", "b"]

structure Box (α : Sort u) where
  item : α

def impossible {β : Type} (b : Box False) : β := b.item.elim

def unbox (b : Box Nat) : Nat := b.item

def both (p : PProd Nat (1 = 2)) : Nat := p.fst
END
  cat > proofparams_values.ml <<'END'
module P = Proofparams

let nat = Lean_types.Nat.of_int

let one _ () = "one"
END
  cat proofparams_values.ml - > proofparams_client.ml <<'END'

let () =
  Lean_program.start ();
  print_endline (Option.value (P.nth_opt P.names (nat 1)) ~default:"none");
  print_endline (Option.value (P.nth_opt P.names (nat 7)) ~default:"none");
  print_endline (P.keep () "kept");
  print_endline (Lean_types.Nat.to_string (P.unbox { P.item = nat 3 }))
END
  compile -c Proofparams.lean
  link Proofparams.cmx proofparams_client.ml -o proofparams.exe
  runs proofparams.exe 0 'b\nnone\nkept\n3\n'
  while IFS='|' read -r kind use; do
    { cat proofparams_values.ml; echo "let _ = $use"; } \
      > proofparams_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c proofparams_ill_typed.ml
  done <<'END'
value|(P.convert () () () 5 : string)
value|P.nth P.names (nat 7) ()
value|P.first [] ()
value|P.same () String.equal () "a" "b"
type|P.at_one one
value|(P.impossible () () : string)
type|P.both { Init__Prelude.fst = nat 1; snd = () }
END
}

# A field that Lean stores unboxed in at most 32 bits has the type [int#],
# which has more values than the field can contain. A type that has such a
# field is private: OxCaml code reads its values and matches on them, and
# only Lean code builds them. A type whose unboxed fields have the range of
# their OxCaml types is not private.
check_small_unboxed_fields() {
  local kind use
  cat > Smallfields.lean <<'END'
inductive Color where
  | red
  | green
  | blue

def Color.name : Color → String
  | .red => "red"
  | .green => "green"
  | .blue => "blue"

structure Pixel where
  color : Color
  on : Bool
  level : UInt8
  name : String

def Pixel.describe (p : Pixel) : String :=
  s!"{p.name} {p.color.name} {if p.on then "on" else "off"} {p.level}"

def pixel : Pixel := ⟨.green, true, 7, "px"⟩

def mkPixel (color : Color) (on : Bool) (name : String) : Pixel :=
  ⟨color, on, 0, name⟩

inductive Shape where
  | dot
  | tagged (color : Color) (name : String)

def shape : Shape := .tagged .blue "shape"

structure Wide where
  size : UInt64
  ratio : Float
  name : String

def Wide.label (w : Wide) : String := s!"{w.name} {w.size} {w.ratio}"
END
  cat > smallfields_values.ml <<'END'
module S = Smallfields

external tag : int# -> int = "%tag_int"

external untag : int -> int# = "%untag_int"
END
  cat smallfields_values.ml - > smallfields_client.ml <<'END'

let () =
  Lean_program.start ();
  let p = S.pixel in
  Printf.printf "%s %d %d %d\n" p.name (tag p.color) (tag p.on) (tag p.level);
  print_endline (S.pixel_describe (S.mk_pixel S.Red false "made"));
  (match S.shape with
   | S.Tagged (name, color) -> Printf.printf "%s %d\n" name (tag color)
   | S.Dot -> ());
  print_endline (S.wide_label { S.size = #5L; ratio = #1.5; name = "wide" })
END
  compile -c Smallfields.lean
  link Smallfields.cmx smallfields_client.ml -o smallfields.exe
  runs smallfields.exe 0 \
    'px 1 1 7\nmade red off 0\nshape 2\nwide 5 1.500000\n'
  while IFS='|' read -r kind use; do
    { cat smallfields_values.ml; echo "let _ = $use"; } \
      > smallfields_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c smallfields_ill_typed.ml
  done <<'END'
private|{ S.pixel with color = untag 1000 }
private|{ S.pixel with on = untag 7 }
private|S.Tagged ("shape", untag 1000)
END
}

# A value whose Lean type has no OxCaml type is a [Lean_value.t] where Lean
# code supplies it, and a [Lean_value.unchecked] where OxCaml code supplies
# it: as an argument of a Lean function, as the result of a function that
# OxCaml code passes, and inside a tuple, a list, an option, an array or a
# result of [IO] in such a position. Compiled Lean code relies on the Lean
# type of such a value. OxCaml code that passes one therefore names the
# conversion [Lean_value.unchecked], and without it a [Fin 9] does not pass
# for a [Fin 3]. A declared type applied to such a type is [Lean_value.t] as
# a whole. OxCaml code can then not write a [Fin 9] to a reference to a
# [Fin 3] through a polymorphic Lean function.
check_unchecked_values() {
  local use line
  cat > Unchecked.lean <<'END'
def small : Fin 3 := 2

def big : Fin 9 := 7

def pick (i : Fin 3) : String := #["x", "y", "z"][i]

def pickWith (f : Nat → Fin 3) : String := pick (f 1)

def withBig (f : Fin 9 → String) : String := f big

def picker (n : Nat) : Fin 3 → String := fun i => pick i ++ toString n

def twice (k : (Fin 3 → String) → String) : String := k pick ++ k pick

def smalls : List (Fin 3) := [0, 1]

def pickAll (l : List (Fin 3)) : String := String.join (l.map pick)

def pickSome (o : Option (Fin 3)) : String := (o.map pick).getD "none"

def pickPair (p : Fin 3 × Nat) : String := pick p.1 ++ toString p.2

def smallArray : Array (Fin 3) := #[1, 2]

def pickArray (a : Array (Fin 3)) : String := String.join (a.toList.map pick)

def smallIO : IO (Fin 3) := pure 1

def pickIO (act : IO (Fin 3)) : IO String := do return pick (← act)

def smallThunk : Thunk (Fin 3) := Thunk.mk fun _ => 1

def pickThunk (t : Thunk (Fin 3)) : String := pick t.get

def mapThunk {α β : Type} (f : α → β) (t : Thunk α) : Thunk β := t.map f

structure Named (α : Type) where
  name : String
  item : α

def namedSmall : Named (Fin 3) := ⟨"small", 1⟩

def Named.pick (n : Named (Fin 3)) : String := n.name ++ _root_.pick n.item

def Named.get {α : Type} (n : Named α) : α := n.item

def smallRef : IO (IO.Ref (Fin 3)) := IO.mkRef 2

def setRef {α : Type} (r : IO.Ref α) (x : α) : IO Unit := r.set x

def pickRef (r : IO.Ref (Fin 3)) : IO String := do return pick (← r.get)

structure Handler (α : Type) where
  run : α → String
  name : String

def handler : Handler (Fin 3) := ⟨pick, "pick"⟩

def upper (name : String) : Handler String := ⟨String.toUpper, name⟩

def Handler.apply {α : Type} (h : Handler α) (x : α) : String := h.run x

structure Wrapper (α : Type) where
  items : List α

def wrapper : Wrapper (Fin 3) := ⟨[1, 2]⟩

def Wrapper.pick (w : Wrapper (Fin 3)) : String := pickAll w.items

structure Tied (b : Bool) where
  T : Type
  h : T = if b then Nat else String
  x : T

def tied : Tied false := ⟨String, rfl, "five"⟩

def Tied.get (t : Tied true) : Nat := cast t.h t.x
END
  cat > unchecked_values.ml <<'END'
module U = Unchecked

let nat = Lean_types.Nat.of_int

let ok = function Ok x -> x | Error _ -> failwith "error"

let cell = ok (U.small_ref ())

let pure = Lean_value.unchecked_pure
END
  cat unchecked_values.ml - > unchecked_client.ml <<'END'

let pass = Lean_value.unchecked

let () =
  Lean_program.start ();
  print_endline (U.pick (pass U.small));
  print_endline (U.pick_with (pure (fun _ -> pass U.small)));
  print_endline (U.with_big (pure (fun _ -> "big")));
  print_endline (U.picker (nat 1) (pass U.small));
  print_endline (U.twice (pure (fun pick -> pick (pass U.small))));
  print_endline (U.pick_all (List.map pass U.smalls));
  print_endline (U.pick_some (Some (pass U.small)));
  print_endline (U.pick_pair (pass U.small, nat 1));
  print_endline
    (U.pick_array
       (Lean_types.Array.of_list
          (List.map pass (Lean_types.Array.to_list U.small_array))));
  print_endline
    (ok (U.pick_io (fun () -> Result.map pass (U.small_io ())) ()));
  print_endline (U.pick_thunk (U.map_thunk () () (pure pass) U.small_thunk));
  print_endline (U.named_pick (pass U.named_small));
  print_endline (U.named_get () { U.name = "own"; item = "item" });
  print_endline (ok (U.pick_ref (pass cell) ()));
  print_endline (U.handler_apply () (U.upper "up") "up");
  print_endline (U.wrapper_pick (List.map pass U.wrapper))
END
  compile -c Unchecked.lean
  link Unchecked.cmx unchecked_client.ml -o unchecked.exe
  runs unchecked.exe 0 \
    'z\nz\nbig\nz1\nzz\nxy\nz\nz1\nyz\ny\ny\nsmally\nitem\nz\nUP\nyz\n'
  while IFS= read -r use; do
    { cat unchecked_values.ml; echo "let _ = $use"; } \
      > unchecked_ill_typed.ml
    fails_with "$(error_text type)" \
      "${ocamlopt[@]}" "${flags[@]}" -c unchecked_ill_typed.ml
  done <<'END'
U.pick U.big
U.pick U.small
U.pick_with (pure (fun _ -> U.small))
U.with_big (pure U.pick)
U.picker (nat 1) U.small
U.twice (pure (fun pick -> pick U.small))
U.pick_all U.smalls
U.pick_some (Some U.small)
U.pick_pair (U.small, nat 1)
U.pick_array U.small_array
U.pick_io U.small_io
U.pick_thunk U.small_thunk
U.named_pick U.named_small
U.named_get () U.named_small
U.pick_ref cell
U.set_ref () cell U.big
U.handler_apply () U.handler U.big
U.wrapper_pick U.wrapper
U.tied_get U.tied
END
  while IFS= read -r line; do
    if ! grep -q -x -F -e "$line" ../_lean/Unchecked.mli; then
      echo "  $check: ../_lean/Unchecked.mli does not have the line: $line"
      return 1
    fi
  done <<'END'
val small : Lean_value.t
val pick : Lean_value.unchecked -> string
val with_big : (Lean_value.t -> string) Lean_value.unchecked_pure -> string
val picker : Lean_types.Nat.t -> Lean_value.unchecked -> string
  ((Lean_value.unchecked -> string) -> string) Lean_value.unchecked_pure ->
val smalls : Lean_value.t list
val pick_all : Lean_value.unchecked list -> string
val small_thunk : Lean_value.t Lean_types.Thunk.t
val named_small : Lean_value.t
val named_pick : Lean_value.unchecked -> string
val handler : Lean_value.t
val wrapper : Lean_value.t list
END
}

# An integer of at most 32 bits has an abstract type of [Lean_types], whose
# conversion from [int] rejects a number outside the range of the Lean type.
# Compiled Lean code relies on that range: it reads an array of 256 elements
# at a [UInt8] without a check. An OxCaml [int] is therefore not accepted
# where Lean code expects such an integer, and an integer of one of these
# types is not accepted for another. A signed integer is stored as the
# unsigned integer with the same bits. Its conversions take and return the
# signed number, as an argument, as a result and in a function that Lean
# code calls. A field contains the stored number. The unsigned integers of
# 64 bits and the characters have OxCaml types with the same values. A
# signed integer of 64 bits is a structure with one field, as it is in Lean
# (see check_structures_with_one_field). The interfaces of Lean's library
# do not declare these integers, which would be a second type for them.
check_small_integers() {
  local use
  cat > Smallints.lean <<'END'
structure Tab where
  cells : Array Nat
  full : cells.size = 256

def tab : Tab := ⟨Array.range 256, by simp⟩

def Tab.get (t : Tab) (x : UInt8) : Nat :=
  t.cells[x.toNat]'(by have := x.toNat_lt; have := t.full; omega)

def u8ToNat (x : UInt8) : Nat := x.toNat

def u16ToNat (x : UInt16) : Nat := x.toNat

def u32ToNat (x : UInt32) : Nat := x.toNat

def u8Succ (x : UInt8) : UInt8 := x + 1

def i8ToInt (x : Int8) : Int := x.toInt

def i16ToInt (x : Int16) : Int := x.toInt

def i32ToInt (x : Int32) : Int := x.toInt

def i8Neg (x : Int8) : Int8 := -x

def i8 : Int8 := -1

def i16 : Int16 := -300

def i32 : Int32 := -70000

def i8Apply (f : Int8 → Int8) : String := toString (f (-3))

structure Signed where
  a : Int8
  b : Int16
  c : Int32
  name : String

def minus : Signed := ⟨-1, -1, -1, "minus"⟩

def mkSigned (a : Int8) (b : Int16) (c : Int32) : Signed := ⟨a, b, c, "made"⟩

def Signed.show (s : Signed) : String := s!"{s.name} {s.a} {s.b} {s.c}"

def Signed.first (s : Signed) : Int8 := s.a

def Signed.second (s : Signed) : Int16 := s.b

def Signed.third (s : Signed) : Int32 := s.c

def wide : Array UInt32 := #[70000]

def sumBytes (a : Array UInt8) : Nat := a.foldl (fun n b => n + b.toNat) 0

def u64ToNat (x : UInt64) : Nat := x.toNat

def i64ToInt (x : Int64) : Int := x.toInt

def usizeToNat (x : USize) : Nat := x.toNat

def code (c : Char) : Nat := c.toNat
END
  cat > smallints_values.ml <<'END'
module S = Smallints
module L = Lean_types

let show = L.Nat.to_string

let int = L.Int.to_string

external tag : int# -> int = "%tag_int"
END
  cat smallints_values.ml - > smallints_client.ml <<'END'

let () =
  Lean_program.start ();
  print_endline (show (S.tab_get S.tab (L.Uint8.of_int 255)));
  print_endline (show (S.u8_to_nat (L.Uint8.of_int 0)));
  print_endline (show (S.u16_to_nat (L.Uint16.of_int 65535)));
  print_endline (show (S.u32_to_nat (L.Uint32.of_int 4294967295)));
  Printf.printf "%d\n" (L.Uint8.to_int (S.u8_succ (L.Uint8.of_int 255)));
  print_endline (int (S.i8_to_int (L.Int8.of_int (-128))));
  print_endline (int (S.i16_to_int (L.Int16.of_int (-32768))));
  print_endline (int (S.i32_to_int (L.Int32.of_int 2147483647)));
  print_endline (int (S.i8_to_int (L.Int8.of_int (-1))));
  print_endline (int (S.i16_to_int (L.Int16.of_int 32767)));
  print_endline (int (S.i32_to_int (L.Int32.of_int (-2147483648))));
  Printf.printf "%d\n" (L.Int8.to_int (S.i8_neg (L.Int8.of_int 127)));
  Printf.printf "%d %d %d\n" (L.Int8.to_int S.i8) (L.Int16.to_int S.i16)
    (L.Int32.to_int S.i32);
  print_endline
    (S.i8_apply
       (Lean_value.unchecked_pure (fun x ->
            L.Int8.of_int (if L.Int8.to_int x = -3 then -128 else 1))));
  print_endline (S.signed_show S.minus);
  print_endline
    (S.signed_show
       (S.mk_signed (L.Int8.of_int (-128)) (L.Int16.of_int (-32768))
          (L.Int32.of_int (-2147483648))));
  print_endline
    (S.signed_show
       (S.mk_signed (L.Int8.of_int 127) (L.Int16.of_int 32767)
          (L.Int32.of_int 2147483647)));
  Printf.printf "%d %d %d\n"
    (L.Int8.to_int (S.signed_first S.minus))
    (L.Int16.to_int (S.signed_second S.minus))
    (L.Int32.to_int (S.signed_third S.minus));
  Printf.printf "%d %d %d\n" (tag S.minus.a) (tag S.minus.b) (tag S.minus.c);
  print_endline
    (show
       (S.sum_bytes (L.Array.of_list (List.map L.Uint8.of_int [200; 100]))));
  print_endline (show (S.u64_to_nat (-1L)));
  print_endline
    (int (S.i64_to_int { Init__Data__SInt__Basic.to_uint64 = -1L }));
  print_endline (show (S.usize_to_nat (-1n)));
  print_endline (show (S.code (Uchar.of_int 0x10FFFF)));
  List.iter
    (fun convert ->
      match convert () with
      | exception Invalid_argument message -> print_endline message
      | () -> print_endline "accepted")
    [ (fun () -> ignore (L.Uint8.of_int 256));
      (fun () -> ignore (L.Uint8.of_int (-1)));
      (fun () -> ignore (L.Uint16.of_int 65536));
      (fun () -> ignore (L.Uint32.of_int 4294967296));
      (fun () -> ignore (L.Uint32.of_int (-1)));
      (fun () -> ignore (L.Int8.of_int 128));
      (fun () -> ignore (L.Int8.of_int (-129)));
      (fun () -> ignore (L.Int16.of_int 32768));
      (fun () -> ignore (L.Int32.of_int (-2147483649))) ]
END
  compile -c Smallints.lean
  link Smallints.cmx smallints_client.ml -o smallints.exe
  runs smallints.exe 0 "255\n0\n65535\n4294967295\n0\n-128\n-32768\n\
2147483647\n-1\n32767\n-2147483648\n-127\n-1 -300 -70000\n-128\n\
minus -1 -1 -1\nmade -128 -32768 -2147483648\nmade 127 32767 2147483647\n\
-1 -1 -1\n255 65535 4294967295\n\
300\n18446744073709551615\n-1\n18446744073709551615\n1114111\n\
Lean_types.Uint8.of_int: expected an integer in 0..255, got 256\n\
Lean_types.Uint8.of_int: expected an integer in 0..255, got -1\n\
Lean_types.Uint16.of_int: expected an integer in 0..65535, got 65536\n\
Lean_types.Uint32.of_int: expected an integer in 0..4294967295, got \
4294967296\n\
Lean_types.Uint32.of_int: expected an integer in 0..4294967295, got -1\n\
Lean_types.Int8.of_int: expected an integer in -128..127, got 128\n\
Lean_types.Int8.of_int: expected an integer in -128..127, got -129\n\
Lean_types.Int16.of_int: expected an integer in -32768..32767, got 32768\n\
Lean_types.Int32.of_int: expected an integer in -2147483648..2147483647, \
got -2147483649\n"
  while IFS= read -r use; do
    { cat smallints_values.ml; echo "let _ = $use"; } \
      > smallints_ill_typed.ml
    fails_with "$(error_text type)" \
      "${ocamlopt[@]}" "${flags[@]}" -c smallints_ill_typed.ml
  done <<'END'
S.tab_get S.tab (-1)
S.u8_to_nat 256
S.u8_to_nat (L.Uint16.of_int 3)
S.u32_to_nat (L.Uint8.of_int 3)
S.i8_to_int (L.Uint8.of_int 3)
S.i8_to_int (-1)
S.sum_bytes S.wide
S.sum_bytes (L.Array.of_list [1; 2])
(S.u8_succ (L.Uint8.of_int 1) : int)
(S.i8 : int)
S.i8_apply (Lean_value.unchecked_pure (fun x -> x + 1))
S.mk_signed (-1) (-1) (-1)
END
  if grep -q -E "^(type|and) u?int(8|16|32)_?( |\$)" \
      ../_lean/Init__Prelude.mli ../_lean/Init__Data__SInt__Basic.mli; then
    echo "  $check: an interface of the library declares a type for an" \
      "integer that has a type of Lean_types"
    return 1
  fi
}

# Compiled Lean code relies on a function being pure: it uses a proof about
# the result of one call for the result of another. A function that OxCaml
# code supplies, and that is not an action of [IO], therefore has the type
# [Lean_value.unchecked_pure], and OxCaml code names the conversion to pass
# one. Without it, an action of [IO] does not pass for a function, and
# neither does an OxCaml function with a counter, which made the Lean code
# read outside an array. An action that OxCaml code supplies and a function
# that Lean code supplies are OxCaml functions. An action of [ST] for every
# state is a pure function, since [runST] runs it as one. So is an action
# of [ST] for a state other than that of [IO], which pure Lean code can run
# with a token of its own. It takes that token as a [Lean_value.t] (see
# check_tokens_of_other_states). A type with a field that is a pure
# function is private, and a declared type applied to the type of a pure
# function is [Lean_value.t]. This holds in a field too, and for the types
# of Lean's libraries whose values can be written: OxCaml code that reads a
# reference to a function, or a promise of one, from a record cannot write
# a function that is not pure to it through a polymorphic Lean function. An
# array of functions is read as it is, since an update returns another
# array.
# The state of [IO] is a type of its own as a type argument. A structure
# that contains an action of [IO] therefore does not pass where pure Lean
# code expects the same structure for the state [Unit], whose action it
# runs with a token of its own. A structure whose only field is an action
# of [ST] for a state that is a parameter is abstract. OxCaml code passes
# the value that Lean code supplies for the state of [IO] without asserting
# that an action is pure.
check_pure_functions() {
  local kind use line
  cat > Purefns.lean <<'END'
structure Stable where
  query : Unit → String
  checked : query () = "1"

def check (query : Unit → String) : Option Stable :=
  if h : query () = "1" then some ⟨query, h⟩ else none

def version (s : Stable) : String := s.query ()

initialize current : IO.Ref String ← IO.mkRef "1"

def readVersion : BaseIO String := current.get

def upgrade : BaseIO Unit := current.set "2"

def gather (f : Nat → Nat) (xs : Array String) (n : Nat) : List String :=
  if h : ∀ i, i < n → f i < xs.size then
    (List.range n).attach.map fun ⟨i, hi⟩ =>
      xs[f i]'(h i (List.mem_range.mp hi))
  else []

def names : Array String := #["a", "b", "c", "d"]

def adder (n : Nat) : Nat → Nat := fun x => x + n

def compose (f g : Nat → Nat) : Nat → Nat := f ∘ g

def each (act : Nat → IO Unit) (n : Nat) : IO Unit := (List.range n).forM act

def runTwice (act : ∀ σ, ST σ Nat) (xs : Array String) : String :=
  if h : runST act < xs.size then xs[runST act] else "none"

def withAdder (k : (Nat → Nat) → Nat) : Nat := k (adder 1)

def fromIO (act : IO (Nat → Nat)) : IO Nat := do return (← act) 1

def fns : List (Nat → Nat) := [adder 1, adder 2]

def applyAll (fs : List (Nat → Nat)) (x : Nat) : List Nat := fs.map (· x)

structure Handler where
  run : Nat → Nat
  name : String

def handler : Handler := ⟨adder 5, "five"⟩

def mkHandler (run : Nat → Nat) (name : String) : Handler := ⟨run, name⟩

def Handler.apply (h : Handler) (x : Nat) : Nat := h.run x

structure Hook where
  act : Nat → IO Unit
  name : String

def Hook.fire (h : Hook) (n : Nat) : IO Unit := h.act n

structure Named (α : Type) where
  name : String
  item : α

def namedFn : Named (Nat → Nat) := ⟨"named", adder 1⟩

def Named.apply (n : Named (Nat → Nat)) (x : Nat) : Nat := n.item x

def fnRef : IO (IO.Ref (Nat → Nat)) := IO.mkRef (adder 1)

def setRef {α : Type} (r : IO.Ref α) (x : α) : IO Unit := r.set x

def runFrom {α : Type} (start : Nat) (act : ST Nat α) : α :=
  (act (ST.Internal.Void.mk start)).val

def gatherST (act : Nat → ST Nat Nat) (xs : Array String) (n : Nat) :
    List String :=
  gather (fun i => runFrom 0 (act i)) xs n

def runUnit {α : Type} (act : ST Unit α) : α :=
  (act (ST.Internal.Void.mk ())).val

structure Supply (σ : Type) where
  next : Nat → ST σ Nat
  title : String

def gatherSupply (s : Supply Unit) (xs : Array String) (n : Nat) :
    List String :=
  gather (fun i => runUnit (s.next i)) xs n

def ioSupply (next : Nat → BaseIO Nat) : Supply IO.RealWorld :=
  ⟨next, "supply"⟩

def Supply.first (s : Supply IO.RealWorld) : BaseIO Nat := s.next 5

structure Source (σ : Type) where
  next : Nat → ST σ Nat

def gatherSource (s : Source Unit) (xs : Array String) (n : Nat) :
    List String :=
  gather (fun i => runUnit (s.next i)) xs n

def ioSource (next : Nat → BaseIO Nat) : Source IO.RealWorld := ⟨next⟩

def Source.first (s : Source IO.RealWorld) : BaseIO Nat := s.next 3

structure Writer (σ : Type) where
  write : ST.Ref σ Nat → Nat → ST σ Unit

def writer : Writer IO.RealWorld := ⟨fun r x => r.set x⟩

def useWriter (w : Writer IO.RealWorld) : BaseIO Nat := do
  let r ← IO.mkRef 0
  w.write r 42
  r.get

def useField (f : IO.Ref Nat → Nat → BaseIO Unit) : BaseIO Nat :=
  useWriter ⟨f⟩

structure Slot where
  cell : IO.Ref (Nat → Nat)
  name : String

def mkSlot : IO Slot := do return ⟨← IO.mkRef (adder 1), "slot"⟩

def Slot.apply (s : Slot) (x : Nat) : IO Nat := do return (← s.cell.get) x

structure Pending where
  promise : IO.Promise (Nat → Nat)
  name : String

def mkPending : BaseIO Pending := do return ⟨← IO.Promise.new, "pending"⟩

def resolve {α : Type} (p : IO.Promise α) (x : α) : BaseIO Unit := p.resolve x

structure Table where
  cells : Array (Nat → Nat)
  name : String

def table : Table := ⟨#[adder 1], "table"⟩

def Table.apply (t : Table) (x : Nat) : Nat := t.cells[0]! x

def setAt {α : Type} (a : Array α) (i : Nat) (x : α) : Array α := a.set! i x
END
  cat > purefns_values.ml <<'END'
module P = Purefns

let nat = Lean_types.Nat.of_int

let int = Lean_types.Nat.to_int

let ok = function Ok x -> x | Error _ -> failwith "error"

let calls = ref 0

let counter _ =
  incr calls;
  nat (if !calls <= 3 then 0 else 1_000_000)

let st_counter i _ = counter i
END
  cat purefns_values.ml - > purefns_client.ml <<'END'

let pure = Lean_value.unchecked_pure

let () =
  Lean_program.start ();
  print_endline
    (String.concat ","
       (P.gather (pure (fun i -> nat (int i mod 4))) P.names (nat 6)));
  (match P.check (pure (fun () -> "1")) with
   | Some stable ->
     P.upgrade ();
     print_endline (P.version stable)
   | None -> print_endline "none");
  print_endline (P.read_version ());
  Printf.printf "%d\n" (int (P.adder (nat 1) (nat 2)));
  let double x = nat (2 * int x) in
  Printf.printf "%d\n"
    (int (P.compose (pure (P.adder (nat 1))) (pure double) (nat 5)));
  let seen = ref 0 in
  let add n () =
    seen := !seen + int n;
    Ok ()
  in
  ok (P.each add (nat 4) ());
  Printf.printf "%d\n" !seen;
  print_endline (P.run_twice (pure (fun () _ -> nat 1)) P.names);
  Printf.printf "%d\n" (int (P.with_adder (pure (fun add -> add (nat 41)))));
  Printf.printf "%d\n"
    (int (ok (P.from_io (fun () -> Ok (pure (P.adder (nat 2)))) ())));
  print_endline
    (String.concat ","
       (List.map
          (fun n -> string_of_int (int n))
          (P.apply_all (List.map pure P.fns) (nat 10))));
  Printf.printf "%s %d\n" P.handler.name (int (P.handler.run (nat 1)));
  Printf.printf "%d\n"
    (int (P.handler_apply (P.mk_handler (pure (fun x -> x)) "id") (nat 7)));
  ok (P.hook_fire { P.act = add; name = "hook" } (nat 9) ());
  Printf.printf "%d\n" !seen;
  Printf.printf "%d\n"
    (int (P.named_apply (Lean_value.unchecked P.named_fn) (nat 1)));
  print_endline
    (String.concat ","
       (P.gather_st (pure (fun i _ -> nat (int i mod 4))) P.names (nat 2)));
  let slot = ok (P.mk_slot ()) in
  Printf.printf "%s %d\n" slot.name (int (ok (P.slot_apply slot (nat 1) ())));
  ignore (P.set_at () P.table.cells (nat 0) counter);
  Printf.printf "%d\n" (int (P.table_apply P.table (nat 1)));
  Printf.printf "%d\n" (int (P.supply_first (P.io_supply (fun i () -> i)) ()));
  Printf.printf "%d\n" (int (P.source_first (P.io_source (fun i () -> i)) ()));
  Printf.printf "%d\n" (int (P.use_writer P.writer ()))
END
  compile -c Purefns.lean
  link Purefns.cmx purefns_client.ml -o purefns.exe
  runs purefns.exe 0 \
    "a,b,c,d,a,b\n1\n2\n3\n11\n6\nb\n42\n3\n11,12\nfive 6\n7\n15\n2\n\
a,b\nslot 2\n2\n5\n3\n42\n"
  while IFS='|' read -r kind use; do
    { cat purefns_values.ml; echo "let _ = $use"; } > purefns_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c purefns_ill_typed.ml
  done <<'END'
type|P.check P.read_version
type|P.gather counter P.names (nat 3)
type|P.compose (P.adder (nat 1)) (P.adder (nat 2))
function|P.run_twice (fun () -> counter) P.names
function|P.with_adder (fun add -> add (nat 1))
type|P.from_io (fun () -> Ok (P.adder (nat 2)))
type|P.apply_all P.fns (nat 1)
type|P.mk_handler counter "counter"
private|P.handler_apply { P.run = counter; name = "counter" } (nat 1)
type|P.named_apply { P.name = "counter"; item = counter } (nat 1)
type|P.named_apply P.named_fn (nat 1)
type|P.set_ref () (ok (P.fn_ref ())) counter
type|P.gather_st st_counter P.names (nat 3)
type|P.gather_supply (P.io_supply st_counter) P.names (nat 3)
type|P.gather_source (P.io_source st_counter) P.names (nat 3)
field|P.use_writer { P.write = (fun _ _ () -> ()) } ()
type|P.set_ref () (ok (P.mk_slot ())).P.cell counter
type|P.resolve () (P.mk_pending ()).P.promise counter ()
private|{ P.table with cells = P.set_at () P.table.cells (nat 0) counter }
END
  while IFS= read -r line; do
    if ! grep -q -x -F -e "$line" ../_lean/Purefns.mli; then
      echo "  $check: ../_lean/Purefns.mli does not have the line: $line"
      return 1
    fi
  done <<'END'
val check : (unit -> string) Lean_value.unchecked_pure -> stable option
val read_version : unit -> string
val adder : Lean_types.Nat.t -> Lean_types.Nat.t -> Lean_types.Nat.t
type handler = private {
val named_fn : Lean_value.t
val supply_first : Lean_types.Real_world.t supply -> unit -> Lean_types.Nat.t
val source_first : Lean_types.Real_world.t source -> unit -> Lean_types.Nat.t
val writer : Lean_types.Real_world.t writer
val use_writer : Lean_types.Real_world.t writer -> unit -> Lean_types.Nat.t
  cell : Lean_value.t;
  promise : Lean_value.t;
  cells : (Lean_types.Nat.t -> Lean_types.Nat.t) Lean_types.Array.t;
END
}

# Several domains of an OxCaml client can modify a Lean reference at once.
# An OxCaml function that Lean code calls inside [IO.Ref.modify] must not
# raise an exception: Lean code compiles [modify] to a [take] and a [put]
# and does not catch the exception, so the reference stays taken, and every
# later use of it waits. A task that reads the reference has therefore not
# finished a tenth of a second later. The client then ends the process
# without waiting for that task, which the end of the program would do.
check_exception_in_modify() {
  cat > Raisingmodify.lean <<'END'
def newRef (x : Nat) : IO (IO.Ref Nat) := IO.mkRef x

def update (r : IO.Ref Nat) (f : Nat → Nat) : IO Unit := r.modify f

def read (r : IO.Ref Nat) : IO Nat := r.get

/-- Whether a task that reads the reference has finished after a tenth of a
second. -/
def readSoon (r : IO.Ref Nat) : IO Bool := do
  let task ← IO.asTask r.get
  IO.sleep 100
  IO.hasFinished task

def sum (n : Nat) : Nat := (List.range n).foldl (· + ·) 0
END
  cat > raisingmodify_client.ml <<'END'
module R = Raisingmodify

let nat = Lean_types.Nat.of_int

let ok = function Ok x -> x | Error _ -> failwith "an IO error"

let show r = Lean_types.Nat.to_string (ok (R.read r ()))

let add k n = Lean_types.Nat.of_int (Lean_types.Nat.to_int n + k)

let succ = Lean_value.unchecked_pure (add 1)

let raising () = Lean_value.unchecked_pure (fun _ -> failwith "raised")

let () =
  Lean_program.start ();
  let r = ok (R.new_ref (nat 1) ()) in
  let spawn = (Domain.spawn [@alert "-unsafe_multidomain" "-use_multicore"]) in
  let work () =
    for _ = 1 to 5_000 do
      ok (R.update r succ ());
      if Lean_types.Nat.to_int (R.sum (Lean_types.Nat.of_int 10)) <> 45
      then failwith "a wrong sum"
    done
  in
  List.iter Domain.join (List.init 4 (fun _ -> spawn work));
  print_endline (show r);
  Printf.printf "a reader has finished: %b\n%!" (ok (R.read_soon r ()));
  (match R.update r (raising ()) () with
  | (_ : (_, _) result) -> print_endline "modify: no exception"
  | exception Failure message -> Printf.printf "modify: %s\n%!" message);
  Printf.printf "a reader has finished: %b\n%!" (ok (R.read_soon r ()));
  Unix._exit 0
END
  compile -c Raisingmodify.lean
  link Raisingmodify.cmx raisingmodify_client.ml -o raisingmodify.exe
  runs raisingmodify.exe 0 "$(printf '%s\\n' 20001 \
    'a reader has finished: true' 'modify: raised' \
    'a reader has finished: false')"
}

# Two threads of one domain run Lean code at once. Each has its own task
# and its own redirected streams, and holds what it has itself taken. A
# reference that one thread is modifying stays taken while the other thread
# enters and leaves a task, and a thread inside a task waits for a reference
# that the other thread has taken. The runtime used to keep the state of the
# running code for each domain, so the threads of a domain shared one task,
# one set of redirected streams and one count of what is held.
check_threads_of_one_domain() {
  cat > Threadrefs.lean <<'END'
def newRef (x : Nat) : IO (IO.Ref Nat) := IO.mkRef x

def read (r : IO.Ref Nat) : IO Nat := r.get

def update (r : IO.Ref Nat) (f : Nat → Nat) : IO Unit := r.modify f

/-- Applies the function in a task that runs where it is created. -/
def inTaskHere (f : Nat → Nat) (n : Nat) : IO Nat := do
  let task := (Task.pure n).map (sync := true) f
  return task.get

/-- Applies the function in a task of the pool. -/
def inTask (f : Nat → Nat) (n : Nat) : IO Nat := do
  let task := Task.spawn fun _ => f n
  return task.get

def say (line : String) : IO Unit := IO.println line

/-- What is printed while standard output is redirected. -/
def captured (f : Nat → Nat) : IO String := do
  let (text, _) ← IO.FS.withIsolatedStreams (IO.println (f 0))
  return text
END
  cat > threadrefs_client.ml <<'END'
module R = Threadrefs

let nat = Lean_types.Nat.of_int

let int = Lean_types.Nat.to_int

let ok = function Ok x -> x | Error _ -> failwith "an IO error"

let read r = int (ok (R.read r ()))

let pure = Lean_value.unchecked_pure

let wait_for flag =
  while not (Atomic.get flag) do
    Thread.yield ()
  done

let attempt what f =
  match f () with
  | (_ : (_, _) result) -> ()
  | exception Failure message -> Printf.printf "%s: %s\n%!" what message

(* The main thread takes the reference. The second thread then enters a
   task, and stays in it until the main thread has put the reference back. *)
let put_beside_a_task () =
  let r = ok (R.new_ref (nat 0) ()) in
  let taken = Atomic.make false in
  let in_task = Atomic.make false in
  let put = Atomic.make false in
  let second =
    Thread.create
      (fun () ->
        wait_for taken;
        let stay n =
          Atomic.set in_task true;
          wait_for put;
          n
        in
        ignore (ok (R.in_task_here (pure stay) (nat 0) ()) : Lean_types.Nat.t))
      ()
  in
  let incr n =
    Atomic.set taken true;
    wait_for in_task;
    nat (int n + 1)
  in
  attempt "put beside a task" (R.update r (pure incr));
  Atomic.set put true;
  Thread.join second;
  Printf.printf "put beside a task: %d\n%!" (read r)

(* The second thread enters a task. The main thread then takes the
   reference, and the second thread reads it inside the task. *)
let read_inside_a_task () =
  let r = ok (R.new_ref (nat 0) ()) in
  let taken = Atomic.make false in
  let in_task = Atomic.make false in
  let seen = ref (-1) in
  let second =
    Thread.create
      (fun () ->
        let read_taken n =
          Atomic.set in_task true;
          wait_for taken;
          seen := read r;
          n
        in
        ignore
          (ok (R.in_task_here (pure read_taken) (nat 0) ())
            : Lean_types.Nat.t))
      ()
  in
  wait_for in_task;
  let incr n =
    Atomic.set taken true;
    Thread.delay 0.05;
    nat (int n + 1)
  in
  attempt "read inside a task" (R.update r (pure incr));
  Thread.join second;
  Printf.printf "read inside a task: %d, then %d\n%!" !seen (read r)

(* Both threads add one to the reference [count] times, and give way to each
   other inside each modification. The second thread does so inside a task,
   or outside any task. *)
let count = 2_000

let modify_at_once what in_some_task =
  let r = ok (R.new_ref (nat 0) ()) in
  let incr n =
    Thread.yield ();
    nat (int n + 1)
  in
  let update () = attempt what (R.update r (pure incr)) in
  let second =
    Thread.create
      (fun () ->
        for _ = 1 to count do
          match in_some_task with
          | None -> update ()
          | Some in_some_task ->
            let update n =
              update ();
              n
            in
            ignore
              (ok (in_some_task (pure update) (nat 0) ()) : Lean_types.Nat.t)
        done)
      ()
  in
  for _ = 1 to count do
    update ()
  done;
  Thread.join second;
  Printf.printf "%s: %d\n%!" what (read r)

(* The main thread redirects its standard output. The second thread then
   prints a line. *)
let print_beside_a_redirection () =
  let redirected = Atomic.make false in
  let printed = Atomic.make false in
  let second =
    Thread.create
      (fun () ->
        wait_for redirected;
        ok (R.say "the second thread prints" ());
        Atomic.set printed true)
      ()
  in
  let wait n =
    Atomic.set redirected true;
    wait_for printed;
    n
  in
  let text = ok (R.captured (pure wait) ()) in
  Thread.join second;
  Printf.printf "captured: %s%!" text

let () =
  Lean_program.start ();
  put_beside_a_task ();
  read_inside_a_task ();
  print_beside_a_redirection ();
  modify_at_once "no task" None;
  modify_at_once "a task run where it is created" (Some R.in_task_here);
  modify_at_once "a task of the pool" (Some R.in_task)
END
  compile -c Threadrefs.lean
  link -I +threads unix.cmxa threads.cmxa Threadrefs.cmx threadrefs_client.ml \
    -o threadrefs.exe
  runs threadrefs.exe 0 "$(printf '%s\\n' 'put beside a task: 1' \
    'read inside a task: 1, then 1' 'the second thread prints' \
    'captured: 0' 'no task: 4000' 'a task run where it is created: 4000' \
    'a task of the pool: 4000')"
}

# A thread that the code of a task creates is not a worker of the pool. While
# it sleeps, or waits for a promise, the task that created it still counts
# as running, so the end of the program waits for that task: an action that
# OxCaml code passes to [BaseIO.asTask] finishes after the main thread has
# returned. A wait in such a thread used to mark the worker, or the domain of
# a dedicated task, as waiting, and the program ended without the rest of the
# action.
check_thread_inside_a_task() {
  cat > Threadtask.lean <<'END'
def launch (dedicated : Bool) (action : BaseIO Unit) : BaseIO Unit := do
  discard <|
    BaseIO.asTask action (prio := if dedicated then .dedicated else .default)

def newGate : BaseIO (IO.Promise Unit) := IO.Promise.new

def signalGate (gate : IO.Promise Unit) : BaseIO Unit := gate.resolve ()

def waitGate (gate : IO.Promise Unit) : BaseIO Unit := do
  discard <| IO.wait gate.result?
END
  cat > threadtask_client.ml <<'END'
module T = Threadtask

let () =
  Lean_program.start ();
  let gate = T.new_gate () in
  let ready = Atomic.make false in
  let child () =
    Atomic.set ready true;
    if String.equal Sys.argv.(2) "wait"
    then T.wait_gate gate ()
    else Thread.delay 0.1
  in
  let action () =
    let thread = Thread.create child () in
    Thread.delay 0.3;
    T.signal_gate gate ();
    Thread.join thread;
    print_endline "the action has finished"
  in
  T.launch (String.equal Sys.argv.(1) "dedicated") action ();
  while not (Atomic.get ready) do
    Thread.delay 0.001
  done;
  Thread.delay 0.1;
  print_endline "the main thread returns"
END
  compile -c Threadtask.lean
  link -I +threads unix.cmxa threads.cmxa Threadtask.cmx \
    threadtask_client.ml -o threadtask.exe
  local task kind
  for task in pool dedicated; do
    for kind in delay wait; do
      runs threadtask.exe 0 \
        'the main thread returns\nthe action has finished\n' "$task" "$kind"
    done
  done
}

# A string that an OxCaml client passes need not be valid UTF-8. Lean's string
# functions, which are compiled from Lean, then still end: they used not to
# when they searched backwards in a string whose first byte continues a
# character, or stepped forwards over a string that ends inside an encoding.
# What they return for such a string is not specified, except that a byte
# that is not part of an encoding is read as the character A. A valid string
# is read as before.
check_invalid_strings() {
  cat > Anystrings.lean <<'END'
def codes (s : String) : List Nat := s.toList.map (·.toNat)

def backCode (s : String) : Nat := s.back.toNat

def afterTwo (s : String) : Nat := (s.drop 2).back.toNat

def reversed (s : String) : List Nat := s.revChars.toList.map (·.toNat)

def steps (s : String) : Nat := Id.run do
  let mut n := 0
  let mut p := s.startPos
  while h : p ≠ s.endPos do
    n := n + 1
    p := p.next h
  return n

def stepsBack (s : String) : Nat := Id.run do
  let mut n := 0
  let mut p := s.endPos
  while h : p ≠ s.startPos do
    n := n + 1
    p := p.prev h
  return n

def trimmed (s : String) : String := (s.dropEndWhile Char.isWhitespace).toString

def afterPrefix (s t : String) : Nat := (s.dropPrefix t).back.toNat

def pieces (s t : String) : Nat := (s.splitOn t).length
END
  cat > anystrings_client.ml <<'END'
module A = Anystrings

let show n = Lean_types.Nat.to_string n

let shows l = String.concat "," (List.map show l)

let bytes s =
  String.concat "."
    (List.map
       (fun c -> string_of_int (Char.code c))
       (List.of_seq (String.to_seq s)))

let () =
  Lean_program.start ();
  List.iter
    (fun s ->
      Printf.printf "%s: %s; %s; %s\n" (bytes s) (shows (A.codes s))
        (show (A.back_code s)) (shows (A.reversed s));
      Printf.printf "  %s %s; %s; %s %s %s\n%!"
        (show (A.steps s)) (show (A.steps_back s)) (bytes (A.trimmed s))
        (show (A.after_two s))
        (show (A.after_prefix ("\xe2\x82\xac" ^ s) "\xe2\x82"))
        (show (A.pieces ("x" ^ s ^ "y" ^ s) s)))
    [ "\xff\xfe"; "\xf8\x88\x80\x80\x80"; "\x80\x80\x80"; "abc\xe2";
      "a\xf0\x9f"; "\xc0\x80"; "\xed\xa0\x80"; "\xf4\x90\x80\x80";
      "\xe2\x82\xac\xac "; "h\xc3\xa9 \xe2\x82\xac" ]
END
  compile -c Anystrings.lean
  link Anystrings.cmx anystrings_client.ml -o anystrings.exe
  cat > anystrings.expected <<'END'
255.254: 65,65; 65; 65,65
  2 2; 255.254; 65 65 3
248.136.128.128.128: 65,65,65,65,65; 65; 65,65,65,65,65
  5 5; 248.136.128.128.128; 65 65 3
128.128.128: 65,65,65; 65; 65,65,65
  3 3; 128.128.128; 65 65 3
97.98.99.226: 97,98,99,65; 65; 65,99,98,97
  4 4; 97.98.99.226; 65 65 3
97.240.159: 97,65,65; 65; 65,65,97
  3 3; 97.240.159; 65 65 3
192.128: 65,65; 65; 65,65
  2 2; 192.128; 65 65 3
237.160.128: 65,65,65; 65; 65,65,65
  3 3; 237.160.128; 65 65 3
244.144.128.128: 65,65,65,65; 65; 65,65,65,65
  4 4; 244.144.128.128; 65 65 3
226.130.172.172.32: 8364,65,32; 32; 32,65,8364
  3 3; 226.130.172.172; 32 32 3
104.195.169.32.226.130.172: 104,233,32,8364; 8364; 8364,32,233,104
  4 4; 104.195.169.32.226.130.172; 8364 8364 3
END
  runs anystrings.exe 0 "$(escaped < anystrings.expected)"
}

# [ShareCommon.shareCommon] returns its argument. It used to merge the equal
# parts of a value, which it visited as if Lean code had created all of it. An
# OxCaml client can apply a Lean function at an OxCaml type that has mutable
# values, and two equal references, byte sequences or arrays then became one
# object: a write to one changed the other. The function reaches such a value
# through a type variable ([share]), through a function in a field of a value
# whose type has no variable ([poly]), and through a structure that contains a
# type ([Boxed]).
check_shared_mutable_values() {
  cat > Sharedvalues.lean <<'END'
structure Poly where
  f : {α : Type} → α → α

def poly : Poly := ⟨ShareCommon.shareCommon⟩

def Poly.apply {α : Type} (p : Poly) (x : α) : α := p.f x

structure Boxed where
  T : Type
  val : T
  run : T → String

def box {α : Type} (x : α) (f : α → String) : Boxed := ⟨α, x, f⟩

def Boxed.share (b : Boxed) : Boxed := ShareCommon.shareCommon b

def Boxed.show (b : Boxed) : String := b.run b.val

def share {α : Type} (x : α) : α := ShareCommon.shareCommon x
END
  cat > sharedvalues_client.ml <<'END'
module S = Sharedvalues

let show (_, b) = Printf.sprintf "the second is %b" !b

let second (a, b) =
  a := 5;
  show (a, b)

let () =
  Lean_program.start ();
  print_endline (second (S.share () (ref 0, ref false)));
  print_endline (second (S.poly_apply () S.poly (ref 0, ref false)));
  let a = ref 0 in
  let boxed = S.box () (a, ref false) (Lean_value.unchecked_pure show) in
  let boxed = S.boxed_share boxed in
  a := 5;
  print_endline (S.boxed_show boxed);
  let a, b = S.share () (Bytes.of_string "aaaa", Bytes.of_string "aaaa") in
  Bytes.set a 0 'z';
  Printf.printf "%s %s\n" (Bytes.to_string a) (Bytes.to_string b);
  let a, b = S.share () ([| 1; 2 |], [| 1; 2 |]) in
  a.(0) <- 9;
  Printf.printf "%d %d\n" a.(0) b.(0)
END
  compile -c Sharedvalues.lean
  link Sharedvalues.cmx sharedvalues_client.ml -o sharedvalues.exe
  runs sharedvalues.exe 0 "$(printf '%s\\n' 'the second is false' \
    'the second is false' 'the second is false' 'zaaa aaaa' '9 1')"
}

# Lean declarations that would have the same OxCaml name are given different
# names. The declaration that is spelt as the OxCaml name keeps it, and each
# of the others is named after its own Lean name. A name therefore does not
# depend on the order of the declarations. When a new declaration wants a
# name that a client uses, the name is no longer bound, unless the new
# declaration is spelt as that name. Constructors of different types can have
# the same name, as in OxCaml.
check_distinct_names() {
  cat > Clashes.lean <<'END'
def foo_bar : String := "foo_bar"

def fooBar : String := "fooBar"

def Foo.bar : String := "Foo.bar"

def loneName : String := "loneName"

inductive Shape where
  | round
  | square (side : Nat)

inductive Hole where
  | round
  | deep (depth : Nat)

def Shape.describe : Shape → String
  | .round => "round shape"
  | .square _ => "square"

def Hole.describe : Hole → String
  | .round => "round hole"
  | .deep _ => "deep hole"
END
  cat > clashes_client.ml <<'END'
let () =
  Lean_program.start ();
  List.iter print_endline
    [ Clashes.foo_bar;
      Clashes.foo_bar_Lean_fooBar;
      Clashes.foo_bar_Lean_Foo_bar;
      Clashes.lone_name;
      Clashes.shape_describe Clashes.Round;
      Clashes.hole_describe Clashes.Round ]
END
  compile -c Clashes.lean
  link Clashes.cmx clashes_client.ml -o clashes.exe
  runs clashes.exe 0 \
    'foo_bar\nfooBar\nFoo.bar\nloneName\nround shape\nround hole\n'
  echo 'def LoneName : String := "LoneName"' >> Clashes.lean
  compile -c Clashes.lean
  fails_with "Unbound value Clashes.lone_name" \
    "${ocamlopt[@]}" "${flags[@]}" -c clashes_client.ml
}

# The interface of a module whose declarations are named after the keywords
# of OxCaml, and after the types of its initial environment, compiles. The
# compiler gives such a declaration another name (see Lean_interface): a
# keyword is not an identifier, and a type named after a predefined type
# would replace that type in the rest of the interface. The names come from
# the compiler. The keywords are the string literals in the source of the
# lexer that Lexer.is_keyword accepts, and the types are those that Predef
# enumerates. One module has the types and the fields, and another has the
# values and the type variables: a Lean module cannot have a type and a value
# of the same name.
check_reserved_names() {
  local root=$here/../../../.. log
  cat > reserved_names.ml <<'END'
(* The string literals of [source] that are made of the characters of
   lowercase identifiers. *)
let literals source =
  let is_ident_char = function
    | 'a' .. 'z' | '0' .. '9' | '_' | '\'' -> true
    | _ -> false
  in
  let len = String.length source in
  let rec scan i found =
    if i >= len then found
    else if not (Char.equal source.[i] '"') then scan (i + 1) found
    else
      let rec stop j =
        if j < len && is_ident_char source.[j] then stop (j + 1) else j
      in
      let j = stop (i + 1) in
      if j < len && Char.equal source.[j] '"' then
        scan (j + 1) (String.sub source (i + 1) (j - i - 1) :: found)
      else scan (i + 1) found
  in
  scan 0 []

let predefined_types () =
  let add id (_ : Types.type_declaration) names = Ident.name id :: names in
  Predef.build_initial_env add
    (fun _ _ names -> names)
    (fun _ _ names -> names)
    []
  |> Predef.add_simd_stable_extension_types add
  |> Predef.add_simd_beta_extension_types add
  |> Predef.add_simd_alpha_extension_types add
  |> Predef.add_small_number_extension_types add
  |> Predef.add_small_number_beta_extension_types add
  |> Predef.add_or_null add
  |> Predef.add_runtime_metaprogramming_types add

(* A Lean name whose OxCaml identifier is [name]: [name] with its first
   letters in upper case. No declaration of Lean's libraries has such a
   name. *)
let lean name =
  let is_letter = function 'a' .. 'z' -> true | _ -> false in
  let rec letters i =
    if i < String.length name && is_letter name.[i] then letters (i + 1)
    else i
  in
  let n = letters 0 in
  String.uppercase_ascii (String.sub name 0 n)
  ^ String.sub name n (String.length name - n)

let () =
  let source = In_channel.with_open_bin Sys.argv.(1) In_channel.input_all in
  Lexer.init ();
  let keywords =
    List.sort_uniq String.compare
      (List.filter Lexer.is_keyword (literals source))
  in
  if List.length keywords < 60 then (
    Printf.eprintf "%s: found %d keywords, expected at least 60\n"
      Sys.argv.(1) (List.length keywords);
    exit 1);
  match Sys.argv.(2) with
  | "types" ->
      List.iter
        (fun name ->
          Printf.printf "inductive «%s» where | a | b\n" (lean name))
        (List.sort_uniq String.compare (keywords @ predefined_types ()));
      print_string "structure Fields where\n";
      List.iter
        (fun name -> Printf.printf "  «%s» : Nat\n" (lean name))
        keywords;
      print_string "def text : String := \"text\"\n"
  | _ ->
      List.iter
        (fun name ->
          let name = lean name in
          Printf.printf "def «%s» : Nat := 0\n" name;
          Printf.printf "def variable_%s («%s» : Type) (x : «%s») : «%s» := x\n"
            name name name name)
        keywords
END
  new_log generator.log
  "${ocamlopt[@]}" -I +compiler-libs ocamlcommon.cmxa ocamlfrontend.cmxa \
    reserved_names.ml -o reserved_names.exe > "$log" 2>&1
  ./reserved_names.exe "$root/parsing/lexer.mll" types > Reservedtypes.lean
  ./reserved_names.exe "$root/parsing/lexer.mll" values > Reservedvalues.lean
  compile -c Reservedtypes.lean
  compile -c Reservedvalues.lean
  # The module declares a type for the Lean type STRING, which is not the
  # type of [text].
  echo 'let (_ : string) = Reservedtypes.text' > reserved_client.ml
  compile -c reserved_client.ml
}

# The interface of a unit is rendered from the description of a module of
# that unit, and names a type of another unit from the description of the
# module of that type. A file that describes another module, or that has two
# descriptions, is an error that names the file. The exporter writes no such
# file, so the check calls the renderer of the compiler on files written by
# hand.
check_description_modules() {
  local log
  cat > render_description.ml <<'END'
let () =
  let file = Sys.argv.(1) and unit = Sys.argv.(2) in
  let find other =
    let file = Filename.concat (Filename.dirname file) (other ^ ".lean-deps") in
    if Sys.file_exists file then Some file else None
  in
  match Lean_interface.render ~find ~unit file with
  | text -> print_string text
  | exception exn ->
      Location.report_exception Format.err_formatter exn;
      exit 2
END
  new_log renderer.log
  "${ocamlopt[@]}" -I +compiler-libs unix.cmxa ocamlcommon.cmxa \
    ocamlfrontend.cmxa ocamloptcomp.cmxa render_description.ml \
    -o render_description.exe > "$log" 2>&1
  rm -rf descriptions
  mkdir descriptions
  cat > descriptions/Mine.lean-deps <<'END'
Other.Place
(interface "Mine"
(type "Mine.Item" () abstract)
(value "Mine.first" () (declared "Mine" "Mine.Item"))
(value "Mine.second" () (declared "Other.Place" "Other.Item")))
END
  cat > descriptions/Other__Place.lean-deps <<'END'

(interface "Other.Place"
(type "Other.Item" () abstract))
END
  succeeds_with "val mine_second : Other__Place.other_item" \
    ./render_description.exe descriptions/Mine.lean-deps Mine
  fails_with "descriptions/Mine.lean-deps describes the interface of the \
Lean module Mine, and not that of the unit Theirs" \
    ./render_description.exe descriptions/Mine.lean-deps Theirs
  sed 's/"Other.Place"/"Else.Where"/' descriptions/Other__Place.lean-deps \
    > descriptions/moved
  mv descriptions/moved descriptions/Other__Place.lean-deps
  fails_with "descriptions/Other__Place.lean-deps describes the interface \
of the Lean module Else.Where, and not that of the Lean module Other.Place" \
    ./render_description.exe descriptions/Mine.lean-deps Mine
  cat >> descriptions/Mine.lean-deps <<'END'
(interface "Mine"
(type "Mine.Other" () abstract))
END
  fails_with "describes the interface of its unit a second time" \
    ./render_description.exe descriptions/Mine.lean-deps Mine
  # The description of another unit is read whole: an item that the exporter
  # does not write is an error there too, and is not skipped.
  rm -rf descriptions
  mkdir descriptions
  cat > descriptions/Mine.lean-deps <<'END'

(interface "Mine"
(value "Mine.first" () (declared "Other.Place" "Other.Item")))
END
  cat > descriptions/Other__Place.lean-deps <<'END'

(interface "Other.Place"
(type "Other.Item" () abstract)
(typee "Other.item" () abstract))
END
  fails_with "Expected (type ...) or (value ...)" \
    ./render_description.exe descriptions/Mine.lean-deps Mine
  sed 's/^(typee .*/(value "Other.v" () (var 0)))/' \
    descriptions/Other__Place.lean-deps > descriptions/moved
  mv descriptions/moved descriptions/Other__Place.lean-deps
  fails_with "Type variable 0 is not bound" \
    ./render_description.exe descriptions/Mine.lean-deps Mine
  # A section [interface] without a module is a description too: it is an
  # error alone, and a second description beside another one.
  printf '%s\n' '' '(interface)' > descriptions/Empty.lean-deps
  fails_with "Expected (interface MODULE ...)" \
    ./render_description.exe descriptions/Empty.lean-deps Empty
  printf '%s\n' '' '(interface "Twice" (value "good" () bool))' \
    '(interface)' > descriptions/Twice.lean-deps
  fails_with "describes the interface of its unit a second time" \
    ./render_description.exe descriptions/Twice.lean-deps Twice
  printf '%s\n' '' '(interface)' \
    '(interface "Twice" (value "good" () bool))' > descriptions/Twice.lean-deps
  fails_with "describes the interface of its unit a second time" \
    ./render_description.exe descriptions/Twice.lean-deps Twice
  # A name is read only as the exporter writes it: a backslash before a dot
  # or a backslash, the mark of a component made of digits, and the anonymous
  # name. Another use of a backslash would make two texts one name. Two items
  # of one kind with the same name are an error.
  local text
  for text in '(interface "\\Spelt" (value "a" () bool))' \
    '(interface "\\#Spelt" (value "a" () bool))' \
    '(interface "Spelt" (value "o\\wn" () bool))' \
    '(interface "Spelt" (value "own\\" () bool))' \
    '(interface "Spelt" (value "\\#12a" () bool))'; do
    printf '\n%s\n' "$text" > descriptions/Spelt.lean-deps
    fails_with "Expected a Lean name, as the exporter writes it" \
      ./render_description.exe descriptions/Spelt.lean-deps Spelt
  done
  printf '\n%s\n' '(interface "Spelt" (value "a\\.b" () bool)
(value "\\#12" () bool) (value "c\\\\d" () bool) (value "\\@" () bool))' \
    > descriptions/Spelt.lean-deps
  succeeds_with "val a_b : bool" \
    ./render_description.exe descriptions/Spelt.lean-deps Spelt
  for text in '(value "own" () bool) (value "own" () string)' \
    '(type "T" () abstract) (type "T" () abstract)' \
    '(type "T" () (variant public ("T.a") ("T.a")))' \
    '(type "T" () (record public ("a" bool) ("a" string)))'; do
    printf '\n%s\n' "(interface \"Spelt\" $text)" > descriptions/Spelt.lean-deps
    fails_with "has the name of an earlier item of the same kind" \
      ./render_description.exe descriptions/Spelt.lean-deps Spelt
  done
  # The modules [lower] and [Lower] have the same unit. The error for the
  # description of one where the other is named has both Lean names.
  printf '\n%s\n' '(interface "Lower" (type "T" () abstract))' \
    > descriptions/Lower.lean-deps
  printf '\n%s\n' '(interface "Upper" (value "x" () (declared "lower" "T")))' \
    > descriptions/Upper.lean-deps
  fails_with "descriptions/Lower.lean-deps describes the interface of the \
Lean module Lower, and not that of the Lean module lower" \
    ./render_description.exe descriptions/Upper.lean-deps Upper
}

# A program built from a Lean module runs the declaration that Lean calls
# [main], passing the command line and using the exit status if the type of
# [main] has them. This holds even if another declaration would be named
# [main] in OxCaml: OxCaml code refers to that other declaration by a
# different name. A module that does not declare [main] is not a program,
# even if it has a declaration that would be named [main] in OxCaml.
check_entry_point() {
  cat > Entry.lean <<END
def Main : IO Unit := IO.println "not the entry point"

def main : IO Unit := IO.println "the entry point"
END
  compile -c Entry.lean
  link Entry.cmx -o entry.exe
  runs entry.exe 0 'the entry point\n'
  cat > entry_client.ml <<END
let () =
  Lean_program.start ();
  let first = Entry.main_Lean_Main () in
  let second = Entry.main () in
  match first, second with
  | Ok (), Ok () -> ()
  | (Ok () | Error _), (Ok () | Error _) -> exit 1
END
  link Entry.cmx entry_client.ml -o entry_client.exe
  runs entry_client.exe 0 'not the entry point\nthe entry point\n'
  cat > Entryargs.lean <<END
def Main (args : List String) : IO UInt32 := do
  IO.println s!"not the entry point {args}"
  return 3

def main (args : List String) : IO UInt32 := do
  IO.println s!"the entry point {args}"
  return 7
END
  compile -c Entryargs.lean
  link Entryargs.cmx -o entryargs.exe
  runs entryargs.exe 7 'the entry point [a, b]\n' a b
  echo 'def Main : IO Unit := IO.println "not the entry point"' > Entry.lean
  compile -c Entry.lean
  link Entry.cmx -o entry.exe
  # The module has no main, so the program runs no declaration.
  runs entry.exe 0 ''
}

# The driver adds an entry point for the [main] of the last unit of a
# program only. When that unit is compiled from Lean, the driver warns about
# the [main] of an earlier Lean module, which nothing runs. It does not warn
# when the last unit is OxCaml code, which may call that [main] itself.
check_main_not_last() {
  cat > Mainfirst.lean <<END
def main : IO UInt32 := do
  IO.println "main of the first"
  return 5
END
  echo 'def helper (n : Nat) : Nat := n + 1' > Mainless.lean
  compile -c Mainfirst.lean Mainless.lean
  succeeds_with "does not run main of the Lean module of unit Mainfirst" \
    "${ocamlopt[@]}" "${link_flags[@]}" Mainfirst.cmx Mainless.cmx \
    -o mainfirst.exe
  runs mainfirst.exe 0 ''
  link Mainless.cmx Mainfirst.cmx -o mainlast.exe
  if grep -q "does not run main" "$check.$logs.compile.log"; then
    echo "  $check: a warning although the module with main is last; see" \
      "$PWD/$check.$logs.compile.log"
    return 1
  fi
  runs mainlast.exe 5 'main of the first\n'
  echo 'let () = print_endline "OxCaml code"' > mainhost.ml
  link Mainfirst.cmx mainhost.ml -o mainhost.exe
  if grep -q "does not run main" "$check.$logs.compile.log"; then
    echo "  $check: a warning although the last unit is OxCaml code; see" \
      "$PWD/$check.$logs.compile.log"
    return 1
  fi
  runs mainhost.exe 0 'OxCaml code\n'
}

# A Lean type with computed fields is abstract in the interface. Lean stores
# the computed values in the blocks of the type as extra fields, which its
# constructors do not have. OxCaml code that matched on a value would
# therefore read the wrong field, and code that constructed a value would
# allocate a block that is too small. Values of the type can still be passed
# around, including in fields of other types. [Lean.Name] is such a type.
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
  compile -c Computedtype.lean
  cat > computedtype_client.ml <<END
let () =
  Lean_program.start ();
  let h = Computedtype.holder "x" in
  print_endline (Computedtype.text h.Computedtype.node);
  print_endline (Computedtype.node_desc (Computedtype.make "y"))
END
  link Computedtype.cmx computedtype_client.ml \
    -o computedtype.exe
  runs computedtype.exe 0 'x\ncached\n'
  while IFS= read -r use; do
    echo "let _ = $use" > computedtype_ill_typed.ml
    fails_with "Unbound constructor" \
      "${ocamlopt[@]}" "${flags[@]}" -c computedtype_ill_typed.ml
  done <<END
match Computedtype.make "x" with Computedtype.Mark s -> s | _ -> ""
Computedtype.text (Computedtype.Mark "x")
(Init__Prelude.Anonymous : Init__Prelude.lean_name)
END
}

# The interface of a Lean module contains no value for a declaration marked
# unsafe, since its type does not describe what it can do: [unsafeCast] would
# cast anything to anything. A safe declaration implemented by an unsafe one
# does appear, with the type of the safe declaration.
check_unsafe_declarations() {
  local use
  cat > Unsafedecls.lean <<END
unsafe def forge (n : Nat) : NonScalar := unsafeCast n

unsafe def countImpl (s : String) : Nat := s.length

@[implemented_by countImpl] def count (s : String) : Nat := s.length

def word : String := "safe"
END
  compile -c Unsafedecls.lean
  cat > unsafedecls_client.ml <<END
let () =
  Lean_program.start ();
  print_endline Unsafedecls.word;
  print_endline (Lean_types.Nat.to_string (Unsafedecls.count "four"))
END
  link Unsafedecls.cmx unsafedecls_client.ml -o unsafedecls.exe
  runs unsafedecls.exe 0 'safe\n4\n'
  while IFS= read -r use; do
    echo "let _ = $use" > unsafedecls_ill_typed.ml
    fails_with "Unbound value" \
      "${ocamlopt[@]}" "${flags[@]}" -c unsafedecls_ill_typed.ml
  done <<END
Unsafedecls.forge
Unsafedecls.count_impl
Init__Prelude.unsafe_cast
END
}

# The driver writes only into a Lean directory that it created or found
# empty. It does not write into a directory that contains other files, as
# the current directory does when it contains the Lean source. Even in its
# own Lean directory, it does not replace a source file that it did not
# generate. The entry point of a program is generated elsewhere.
check_lean_directory_owner() {
  rm -rf handwritten handwritten.orig
  mkdir handwritten
  echo 'def main : IO Unit := IO.println "compiled"' > handwritten/Hand.lean
  echo 'let () = print_endline "handwritten"' \
    > handwritten/Lean_main_of_Hand.ml
  cp -R handwritten handwritten.orig
  fails_with "has no file MADE-BY-OCAMLOPT" \
    "${in_dir[@]}" handwritten "${ocamlopt[@]}" -O3 -lean "$lean" -lean-dir . \
      Hand.lean -o hand.exe
  if ! diff -r handwritten handwritten.orig > /dev/null; then
    echo "  compiling with -lean-dir . changed the current directory"
    return 1
  fi
  if [ ! -f ../_lean/MADE-BY-OCAMLOPT ]; then
    echo "  the Lean directory ../_lean is not marked as made by ocamlopt"
    return 1
  fi
  echo 'def main : IO Unit := IO.println "compiled"' > Handmain.lean
  # The names of these files differ from those of the module by more than the
  # case of letters, which some file systems ignore.
  echo 'val my_function : unit -> string' > written_by_hand.mli
  cp written_by_hand.mli ../_lean/Handmain.mli
  fails_with "Handmain.mli was not generated by ocamlopt" \
    "${ocamlopt[@]}" "${flags[@]}" -c Handmain.lean
  if ! cmp -s written_by_hand.mli ../_lean/Handmain.mli; then
    echo "  compiling replaced ../_lean/Handmain.mli"
    return 1
  fi
  rm ../_lean/Handmain.mli
  compile -c Handmain.lean
  echo 'let () = print_endline "handwritten"' > written_by_hand.ml
  cp written_by_hand.ml ../_lean/Lean_main_of_Handmain.ml
  link Handmain.cmx -o handmain.exe
  if ! cmp -s written_by_hand.ml ../_lean/Lean_main_of_Handmain.ml; then
    echo "  linking replaced ../_lean/Lean_main_of_Handmain.ml"
    return 1
  fi
  rm ../_lean/Lean_main_of_Handmain.ml
  runs handmain.exe 0 'compiled\n'
}

# The way in which a program runs the [main] of a Lean module is recorded
# together with the digests of the .cmx and object files produced by the
# compilation. Both digests are checked when the files are linked. Under
# -opaque, modules with different [main]s can have the same .cmx, and the
# check stops the files of one being linked as the program of the other. No
# other file is needed to run [main].
check_entry_point_record() {
  echo 'def main : IO Unit := IO.println "first"' > Record.lean
  compile -c -opaque Record.lean
  rm -rf saved
  mkdir saved
  cp Record.cmx Record.cmi Record.o saved/
  echo 'def Main : IO Unit := IO.println "second"' > Record.lean
  compile -c -opaque Record.lean
  fails_with "are not the files produced by that compilation" \
    "${ocamlopt[@]}" "${link_flags[@]}" -I saved saved/Record.cmx -o record.exe
  cp Record.cmx Record.cmi Record.o saved/
  echo 'def main : IO Unit := IO.println "third"' > Record.lean
  compile -c -opaque Record.lean
  fails_with "are not the files produced by that compilation" \
    "${ocamlopt[@]}" "${link_flags[@]}" -I saved saved/Record.cmx -o record.exe
  rm ../_lean/Record.lean-main
  link Record.cmx -o record.exe
  runs record.exe 0 'third\n'
  echo 'cmx 0' > ../_lean/Record.lean-user
  fails_with "Record.lean-user: unexpected contents" \
    "${ocamlopt[@]}" "${link_flags[@]}" Record.cmx -o record.exe
}

# The position preceding a given position in a string is found by moving
# back to the first byte of a character, stopping at the start of the
# string. OxCaml code can pass a string that contains no such byte. Each
# byte of such a string is read as a character of its own.
check_string_scan_bound() {
  cat > scan_bound.ml <<END
let () =
  let three = Lean_nat.nat_of_int 3 in
  let before = Lean_runtime.lean_string_utf8_prev "\\x80\\x80\\x80" three in
  print_endline
    (match Lean_nat.nat_to_int_opt before with
     | Some n -> string_of_int n
     | None -> "big")
END
  compile unix.cmxa lean_runtime.cmxa scan_bound.ml -o scan_bound.exe
  # The position before 3 in a string of three continuation bytes.
  runs scan_bound.exe 0 '2\n'
}

# A hand-written interface of a Lean module, either beside the source or
# where the interface of its unit is written, is rejected before anything is
# written. The interface is generated from the Lean code, and there is not
# yet any check of a hand-written interface against the generated one.
check_handwritten_interface() {
  local mli log
  local command=("${in_dir[@]}" handiface "${ocamlopt[@]}" -O3 -I ../../_lean
    -lean-dir ../../_lean -lean "$lean" -lean-root . -c Handdir/Iface.lean)
  rm -rf handiface
  # The outputs of an earlier run.
  rm -rf ../_lean/Handdir ../_lean/Handdir__*
  mkdir -p handiface/Handdir
  echo 'def word : String := "generated"' > handiface/Handdir/Iface.lean
  for mli in Handdir/Iface.mli Handdir__Iface.mli; do
    echo 'val word : int' > "handiface/$mli"
    cp "handiface/$mli" handiface.mli
    (cd handiface && find . | sort) > handiface.before
    fails_with "$mli for this Lean module" "${command[@]}"
    (cd handiface && find . | sort) > handiface.after
    if ! cmp -s handiface.before handiface.after \
        || ! cmp -s handiface.mli "handiface/$mli" \
        || any_exists ../_lean/Handdir*; then
      echo "  compiling with $mli present wrote a file"
      return 1
    fi
    rm "handiface/$mli"
  done
  new_log compile.log
  if ! "${command[@]}" > "$log" 2>&1; then
    echo "  $check: ${command[*]} failed; see $PWD/$log"
    return 1
  fi
  if ! grep -q '^val word : string$' ../_lean/Handdir__Iface.mli; then
    echo "  the generated interface ../_lean/Handdir__Iface.mli is not used"
    return 1
  fi
}

# Builds the Lean library for the checks of -lean-library. The library is
# built once in each run of the script, in WORK_DIR/driver_checks, under a
# name used only by these checks, because a library left by an earlier run
# may have been built by another compiler. The library is small, so that it
# builds quickly (Init is much larger). The Lean modules of the checks
# therefore start with prelude and import only modules of the library.
# The file checks_lean_library.made, removed when the script starts, records
# that this run has built the library.
make_test_library() {
  if [ -f checks_lean_library.made ] \
      && [ -f checks_lean_library/COMPLETE ]; then
    return 0
  fi
  if [ -d checks_lean_library ]; then
    chmod -R u+w checks_lean_library
  fi
  rm -rf checks_lean_library
  if ! "${ocamlopt[@]}" -lean "$lean" -lean-make-library checks_lean_library \
      -lean-modules Init.Data.Repr > make_library.log 2>&1; then
    echo "  making the library checks_lean_library failed; see" \
      "$PWD/make_library.log"
    return 1
  fi
  : > checks_lean_library.made
}

# -lean-make-library builds a complete library, and writes only into a
# directory that does not exist or is empty.
check_library_make() {
  make_test_library
  if [ ! -f checks_lean_library/lean_lib.cmxa ] \
      || [ ! -f checks_lean_library/Init__Prelude.cmx ]; then
    echo "  the library checks_lean_library is not complete"
    return 1
  fi
  rm -rf notempty
  mkdir notempty
  echo file > notempty/file
  fails_with "notempty exists and is not an empty directory" \
    "${ocamlopt[@]}" -O3 -lean "$lean" -lean-make-library notempty \
      -lean-modules Init.Prelude
  if [ "$(ls notempty)" != file ]; then
    echo "  making a library into notempty wrote there"
    return 1
  fi
}

# Prints the paths of the files below a directory, relative to it.
files_below() {
  (cd "$1" && find . -type f | sed 's|^\./||' | sort)
}

# Runs a command in a directory. The command must succeed.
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
  if ! (cd "$dir" && "${ocamlopt[@]}" "$@") > "$log" 2>&1; then
    echo "  $check: ocamlopt $* in $dir failed; see $PWD/$log"
    return 1
  fi
}

# Prints the names of the eight files written in the directory of P when the
# Lean module A.B is compiled to P, together with the source of the module.
module_files() {
  local unit=$1 path=$2 extension
  for extension in cmi cmx lcnf lean-deps lean-user mli o; do
    echo "$unit.$extension"
  done
  echo "$path.lean"
  echo "$path.olean"
}

compile_and_link_with_library() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local output expected
  compile_in libuse "${lflags[@]}" -lean-root a -c a/Text/Greeting.lean
  compile_in libuse "${lflags[@]}" -I a -c b/Greet.lean
  compile_in libuse "${lflags[@]}" -I b -c main.ml
  compile_in libuse "${lflags[@]}" ${libs[@]+"${libs[@]}"} \
    a/Text__Greeting.cmx b/Greet.cmx main.cmx \
    -o bin/greet.exe
  if [ "$(files_below libuse/a)" \
        != "$(module_files Text__Greeting Text/Greeting | sort)" ] \
      || [ "$(files_below libuse/b)" != "$(module_files Greet Greet | sort)" ] \
      || [ "$(files_below libuse/bin)" != greet.exe ]; then
    echo "  compiling and linking wrote files other than the outputs:" \
      "see $PWD/libuse"
    return 1
  fi
  output=$(libuse/bin/greet.exe)
  expected=$(cd libuse && LEAN_PATH=a:b "$lean" --run Run.lean)
  if [ "$output" != "$expected" ]; then
    echo "  greet.exe prints something different from Lean"
    return 1
  fi
}

# With -lean-library, a module is compiled against the library. The modules
# of the user that it imports are found in the directories given by -I. Its
# outputs, and nothing else, are written beside its output prefix. Linking
# writes only the program. The library is not written to.
check_library_compile_link() {
  make_test_library
  rm -rf libuse
  mkdir -p libuse/a/Text libuse/b libuse/bin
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
  Lean_program.start ();
  print_endline Greet.message
END
  cat > libuse/Run.lean <<END
import Greet
def main : IO Unit := IO.println message
END
  chmod -R a-w checks_lean_library
  trap 'chmod -R u+w checks_lean_library' EXIT
  compile_and_link_with_library
}

# With -lean-library, anything missing or out of date is an error: a module
# of Lean's libraries that is not in the library, an object file different
# from the one compiled, an incomplete library, and a library given as the
# directory of -lean-dir.
check_library_errors() {
  local lflags=(-O3 -lean "$lean" -lean-library checks_lean_library)
  make_test_library
  rm -rf liberr
  mkdir liberr
  cat > liberr/Table.lean <<END
import Std.Data.HashMap
def table : Std.HashMap Nat Nat := ({} : Std.HashMap Nat Nat).insert 1 2
def size : Nat := table.size
END
  fails_with "which is not in the Lean library checks_lean_library" \
    "${ocamlopt[@]}" "${lflags[@]}" -c liberr/Table.lean
  printf 'prelude\nimport Init.Data.Repr\ndef changed : Nat := 1\n' \
    > liberr/Changed.lean
  compile_in . "${lflags[@]}" -c liberr/Changed.lean
  echo >> liberr/Changed.o
  fails_with "are not the files produced by that compilation" \
    "${ocamlopt[@]}" "${lflags[@]}" ${libs[@]+"${libs[@]}"} \
    liberr/Changed.cmx -o liberr/changed.exe
  fails_with "is not a complete Lean library" \
    "${ocamlopt[@]}" -O3 -lean "$lean" -lean-library ../_lean \
    -c liberr/Changed.lean
  fails_with "is a Lean library built by -lean-make-library" \
    "${ocamlopt[@]}" -O3 -lean "$lean" -lean-dir checks_lean_library \
      -c liberr/Changed.lean
  fails_with "-lean-library cannot be given with -lean-dir" \
    "${ocamlopt[@]}" "${lflags[@]}" -lean-dir ../_lean -c liberr/Changed.lean
  # An output inside the library, which is never modified.
  fails_with "would be in the Lean library" \
    "${ocamlopt[@]}" "${lflags[@]}" -o checks_lean_library/Changed.cmx \
      -c liberr/Changed.lean
  # An imported module that Lean compiled but ocamlopt did not, even when
  # its only use is optimised away.
  printf 'prelude\nimport Init.Data.Repr\n@[inline] def k : Nat := 42\n' \
    > liberr/Inline.lean
  printf 'prelude\nimport Inline\ndef cont : Nat := k\n' > liberr/Cont.lean
  "$lean" -o liberr/Inline.olean liberr/Inline.lean
  fails_with "but not by ocamlopt -c" \
    "${ocamlopt[@]}" "${lflags[@]}" -I liberr -c liberr/Cont.lean
  # A library of another version is also detected at link time.
  rm -rf vlib
  cp -R checks_lean_library vlib
  chmod -R u+w vlib
  echo 'lean another version' >> vlib/VERSION
  compile_in . "${lflags[@]}" -c liberr/Changed.lean
  fails_with "was built with a version of Lean" \
    "${ocamlopt[@]}" -O3 -lean "$lean" -lean-library vlib \
    ${libs[@]+"${libs[@]}"} liberr/Changed.cmx \
      -o liberr/changed.exe
}

# With -lean-library, a compilation records the digests of the files that it
# writes for its module, in the .lean-deps file of the unit. A compilation
# that needs the module is rejected unless the files that Lean, the driver
# and OxCaml read for the module are those files. The check covers a .cmx
# file that OxCaml takes from a directory of -I, which it searches before
# the directory of the output; an .olean file that a later compilation
# replaced; and a .lean-deps file without the record. The units of the
# library are not checked, also when the library is given with -I. The link
# compares the compilation that a unit needs of another with the record of
# the unit that it is given. The check also covers a module that Lean
# loaded and that no .lean-deps file names, because Lean inlined all of its
# code that is used. Two units that need two compilations of one module are
# not linked together, also when the unit of that module is not given. A
# module is not compiled against a module that was itself compiled against
# another compilation of a third than the one found.
check_files_of_imports() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local report=(-lean-root src -o obj/models__Report.cmx
    -c src/Models/Report.lean)
  make_test_library
  rm -rf imports
  mkdir -p imports/src/Models imports/obj imports/old imports/installed
  cat > imports/src/Models/Shape.lean <<END
prelude
import Init.Data.Repr
@[noinline] def area (w h : Nat) : Nat := w * h + 1
@[inline] def perimeter (w h : Nat) : Nat := w + h + 1
END
  cat > imports/src/Models/Report.lean <<END
prelude
import Models.Shape
import Init.Data.Repr
def report (n : Nat) : String :=
  Std.Format.pretty (repr [area n 4, perimeter n 4])
END
  # An earlier compilation of Models.Shape, installed as the files of an
  # OxCaml library are.
  compile_in imports "${lflags[@]}" -lean-root src \
    -o old/models__Shape.cmx -c src/Models/Shape.lean
  cp imports/old/models__Shape.cmi imports/old/models__Shape.cmx \
    imports/installed
  sed -i.orig 's/h + 1/h + 2/' imports/src/Models/Shape.lean
  compile_in imports "${lflags[@]}" -lean-root src \
    -o obj/models__Shape.cmx -c src/Models/Shape.lean
  fails_with "for the Lean unit Models__Shape, OxCaml reads installed/" \
    "${in_dir[@]}" imports "${ocamlopt[@]}" "${lflags[@]}" -I installed \
      "${report[@]}"
  compile_in imports "${lflags[@]}" -I ../checks_lean_library \
    "${report[@]}"
  # A compilation under the other name of the unit fails after Lean has
  # replaced the .olean file. The files of the earlier compilation are not
  # used with that .olean file.
  sed -i.orig 's/h + 2/h + 3/' imports/src/Models/Shape.lean
  fails_with "contains both Models__Shape.lean-deps and models__Shape" \
    "${in_dir[@]}" imports "${ocamlopt[@]}" "${lflags[@]}" -lean-root src \
      -o obj/Models__Shape.cmx -c src/Models/Shape.lean
  rm imports/obj/Models__Shape.*
  fails_with "Models__Shape, Lean reads obj/Models/Shape.olean, which is" \
    "${in_dir[@]}" imports "${ocamlopt[@]}" "${lflags[@]}" "${report[@]}"
  compile_in imports "${lflags[@]}" -lean-root src \
    -o obj/models__Shape.cmx -c src/Models/Shape.lean
  compile_in imports "${lflags[@]}" "${report[@]}"
  # The file of the dependencies of a unit without the record of its files.
  sed '/^(digests/,$d' imports/obj/models__Shape.lean-deps \
    > imports/models__Shape.lean-deps
  mv imports/models__Shape.lean-deps imports/obj
  fails_with "does not record the files that the compilation of the unit" \
    "${in_dir[@]}" imports "${ocamlopt[@]}" "${lflags[@]}" "${report[@]}"
  # Under -opaque, two compilations of a module with different code have the
  # same .cmi and .cmx files. The files of the first are kept elsewhere, as
  # those of an installed library are. A module that is compiled against the
  # second, whose code Lean inlines, is not linked with the object file of
  # the first.
  mkdir -p imports/opaque imports/kept
  compile_in imports "${lflags[@]}" -opaque -lean-root src \
    -o opaque/models__Shape.cmx -c src/Models/Shape.lean
  cp imports/opaque/models__Shape.cmi imports/opaque/models__Shape.cmx \
    imports/opaque/models__Shape.o imports/opaque/models__Shape.lean-user \
    imports/kept
  sed -i.orig 's/h + 3/h + 4/' imports/src/Models/Shape.lean
  compile_in imports "${lflags[@]}" -opaque -lean-root src \
    -o opaque/models__Shape.cmx -c src/Models/Shape.lean
  compile_in imports "${lflags[@]}" -I kept -lean-root src \
    -o opaque/models__Report.cmx -c src/Models/Report.lean
  fails_with "another compilation of the Lean module of unit Models__Shape" \
    "${in_dir[@]}" imports "${ocamlopt[@]}" "${lflags[@]}" \
      ${libs[@]+"${libs[@]}"} kept/models__Shape.cmx \
      opaque/models__Report.cmx -o opaque/kept.exe
  compile_in imports "${lflags[@]}" ${libs[@]+"${libs[@]}"} \
    opaque/models__Shape.cmx opaque/models__Report.cmx -o opaque/linked.exe
  # Lean inlines all the code of Fast that Inl uses, so no .lean-deps file
  # names Fast. Inl imports Fast through All. The directory of the output
  # has an earlier compilation of Fast, which Lean reads, and the directory
  # lib the current one, which OxCaml reads.
  mkdir -p imports/inl/src imports/inl/obj imports/inl/lib
  cat > imports/inl/src/Fast.lean <<END
prelude
import Init.Data.Repr
@[inline] def fast (n : Nat) : Nat := n + 1
@[noinline] def slow (n : Nat) : Nat := n + 1
END
  printf 'prelude\nimport Fast\n' > imports/inl/src/All.lean
  printf '%s\n' prelude 'import All' 'import Init.Data.Repr' \
    'def viaInline (n : Nat) : Nat := fast n' > imports/inl/src/Inl.lean
  compile_in imports/inl -nocwd "${lflags[@]/..\//../../}" -o obj/fast.cmx \
    -c src/Fast.lean
  sed -i.orig 's/n + 1/n + 2/' imports/inl/src/Fast.lean
  compile_in imports/inl -nocwd "${lflags[@]/..\//../../}" -o lib/fast.cmx \
    -c src/Fast.lean
  compile_in imports/inl -nocwd "${lflags[@]/..\//../../}" -o lib/all.cmx \
    -c src/All.lean
  fails_with "for the Lean unit Fast, OxCaml reads lib/fast.cmi, which is" \
    "${in_dir[@]}" imports/inl "${ocamlopt[@]}" -nocwd \
      "${lflags[@]/..\//../../}" -I lib -o obj/inl.cmx -c src/Inl.lean
  # The files of the unit of the earlier compilation are removed, and its
  # .olean file is left.
  rm imports/inl/obj/fast.*
  fails_with "for the Lean unit Fast, Lean reads obj/Fast.olean, which is" \
    "${in_dir[@]}" imports/inl "${ocamlopt[@]}" -nocwd \
      "${lflags[@]/..\//../../}" -I lib -o obj/inl.cmx -c src/Inl.lean
  rm imports/inl/obj/Fast.olean
  compile_in imports/inl -nocwd "${lflags[@]/..\//../../}" -I lib \
    -o lib/inl.cmx -c src/Inl.lean
  if sed '/^(/,$d' imports/inl/lib/inl.lean-deps | grep -q Fast \
      || ! grep -q '^needs Fast ' imports/inl/lib/inl.lean-user; then
    echo "  $check: Inl names Fast in $PWD/imports/inl/lib/inl.lean-deps," \
      "or its record does not name the compilation of Fast"
    return 1
  fi
  # Two modules are compiled against two compilations of Fast, all of whose
  # code Lean inlines into each. The link is not given the unit of Fast,
  # which no code refers to.
  mkdir -p imports/two/obj
  printf '%s\n' prelude 'import Init.Data.Repr' \
    '@[inline] def fast (n : Nat) : Nat := n + 1' > imports/two/Fast.lean
  printf '%s\n' prelude 'import Fast' 'import Init.Data.Repr' \
    'def first (n : Nat) : Nat := fast n' > imports/two/First.lean
  printf '%s\n' prelude 'import Fast' 'import Init.Data.Repr' \
    'def second (n : Nat) : Nat := fast n' > imports/two/Second.lean
  compile_in imports/two -nocwd "${lflags[@]/..\//../../}" -o obj/fast.cmx \
    -c Fast.lean
  compile_in imports/two -nocwd "${lflags[@]/..\//../../}" -I obj \
    -o obj/first.cmx -c First.lean
  sed -i.orig 's/n + 1/n + 2/' imports/two/Fast.lean
  compile_in imports/two -nocwd "${lflags[@]/..\//../../}" -o obj/fast.cmx \
    -c Fast.lean
  compile_in imports/two -nocwd "${lflags[@]/..\//../../}" -I obj \
    -o obj/second.cmx -c Second.lean
  fails_with "two compilations of the Lean module of unit Fast" \
    "${in_dir[@]}" imports/two "${ocamlopt[@]}" -nocwd \
      "${lflags[@]/..\//../../}" ${libs[@]+"${libs[@]}"} ./obj/first.cmx \
      ./obj/second.cmx -o two.exe
  compile_in imports/two -nocwd "${lflags[@]/..\//../../}" -I obj \
    -o obj/first.cmx -c First.lean
  compile_in imports/two -nocwd "${lflags[@]/..\//../../}" \
    ${libs[@]+"${libs[@]}"} ./obj/first.cmx ./obj/second.cmx -o two.exe
  # A record whose line of the compilation has the form of an earlier
  # version of the compiler is rejected: its lines need not name every
  # compilation that the unit needs.
  sed -i.orig 's/^compilation [0-9]* /compilation /' \
    imports/two/obj/first.lean-user
  fails_with "It was written by another version of the compiler" \
    "${in_dir[@]}" imports/two "${ocamlopt[@]}" -nocwd \
      "${lflags[@]/..\//../../}" ${libs[@]+"${libs[@]}"} ./obj/first.cmx \
      ./obj/second.cmx -o two.exe
  mv imports/two/obj/first.lean-user.orig imports/two/obj/first.lean-user
  # Mid is compiled against a first compilation of Fast, whose code Lean
  # inlines into Mid. Fast is compiled again. A module that imports both
  # would contain the first code of Fast, inlined through Mid, and call the
  # second.
  mkdir -p imports/stale/obj
  printf '%s\n' prelude 'import Init.Data.Repr' \
    '@[inline] def fast (n : Nat) : Nat := n + 1' \
    '@[noinline] def slow (n : Nat) : Nat := n + 1' > imports/stale/Fast.lean
  printf '%s\n' prelude 'import Fast' 'import Init.Data.Repr' \
    '@[inline] def mid (n : Nat) : Nat := fast n' > imports/stale/Mid.lean
  printf '%s\n' prelude 'import Mid' 'import Fast' 'import Init.Data.Repr' \
    'def use (n : Nat) : Nat := mid n + slow n' > imports/stale/Use.lean
  compile_in imports/stale -nocwd "${lflags[@]/..\//../../}" \
    -o obj/fast.cmx -c Fast.lean
  compile_in imports/stale -nocwd "${lflags[@]/..\//../../}" -I obj \
    -o obj/mid.cmx -c Mid.lean
  sed -i.orig 's/n + 1/n + 2/' imports/stale/Fast.lean
  compile_in imports/stale -nocwd "${lflags[@]/..\//../../}" \
    -o obj/fast.cmx -c Fast.lean
  fails_with "the Lean unit Mid was compiled against another compilation" \
    "${in_dir[@]}" imports/stale "${ocamlopt[@]}" -nocwd \
      "${lflags[@]/..\//../../}" -I obj -o obj/use.cmx -c Use.lean
  compile_in imports/stale -nocwd "${lflags[@]/..\//../../}" -I obj \
    -o obj/mid.cmx -c Mid.lean
  compile_in imports/stale -nocwd "${lflags[@]/..\//../../}" -I obj \
    -o obj/use.cmx -c Use.lean
  # A compilation with the same inputs writes the same .lean-deps file,
  # which names the compilations that it needs and has the digests of its
  # files.
  cp imports/stale/obj/use.lean-deps imports/stale/use.lean-deps.first
  compile_in imports/stale -nocwd "${lflags[@]/..\//../../}" -I obj \
    -o obj/use.cmx -c Use.lean
  if ! cmp -s imports/stale/obj/use.lean-deps \
      imports/stale/use.lean-deps.first; then
    echo "  $check: a second compilation of Use wrote another" \
      "$PWD/imports/stale/obj/use.lean-deps"
    return 1
  fi
  # Two modules whose names differ in the case of their first letter have
  # one unit. A module that loads both through other modules is rejected,
  # as one that imports both is.
  mkdir -p imports/same/a imports/same/b imports/same/z
  printf '%s\n' prelude 'import Init.Data.Repr' \
    '@[inline] def up (n : Nat) := n + 1' > imports/same/Fast.lean
  printf '%s\n' prelude 'import Init.Data.Repr' \
    '@[inline] def down (n : Nat) := n + 2' > imports/same/fast.lean
  printf 'prelude\nimport Fast\n' > imports/same/Up.lean
  printf 'prelude\nimport fast\n' > imports/same/Down.lean
  printf '%s\n' prelude 'import Up' 'import Down' 'import Init.Data.Repr' \
    'def pair (n : Nat) := (up n, down n)' > imports/same/Both.lean
  if [ "$(ls imports/same | grep -c -i '^fast.lean$')" = 2 ]; then
    compile_in imports/same -nocwd "${lflags[@]/..\//../../}" \
      -o a/Fast.cmx -c Fast.lean
    compile_in imports/same -nocwd "${lflags[@]/..\//../../}" \
      -o b/Fast.cmx -c fast.lean
    compile_in imports/same -nocwd "${lflags[@]/..\//../../}" \
      -o a/Up.cmx -c Up.lean
    compile_in imports/same -nocwd "${lflags[@]/..\//../../}" \
      -o b/Down.cmx -c Down.lean
    fails_with "both map to the OxCaml unit Fast" \
      "${in_dir[@]}" imports/same "${ocamlopt[@]}" -nocwd \
        "${lflags[@]/..\//../../}" -I a -I b -o z/Both.cmx -c Both.lean
  else
    skip "the file system does not distinguish Fast.lean from fast.lean"
  fi
}

# The driver cannot prevent a command from writing the files of a module
# while another command runs, and rejects what it observes. The script
# interleave runs Lean for a command and then, after the call of Lean whose
# arguments have the word BARRIER, runs a second compilation of the module
# A. In the first case A is compiled again after Lean has read it for B and
# before the exporter reads it. In the second case, two commands compile A
# to one prefix, and the second runs between the export and the compilation
# of the first. A file of a module that the command does not need is never
# an error.
check_files_changed_during_command() {
  local lflags=(-O3 -lean-library ../checks_lean_library) i
  make_test_library
  rm -rf race
  mkdir -p race/src1 race/src2 race/out
  for i in 1 2; do
    cat > race/src$i/A.lean <<END
prelude
import Init.Data.Repr
@[noinline] def f (n : Nat) : Nat := n + $i
@[inline] def g (n : Nat) : Nat := n + $i
END
  done
  cat > race/B.lean <<END
prelude
import A
import Init.Data.Repr
def report (n : Nat) : String := Std.Format.pretty (repr [f n, g n])
END
  {
    echo '#!/usr/bin/env bash'
    printf 'exec'
    printf ' %q' "${ocamlopt[@]}" "${lflags[@]}" -lean "$lean" \
      -o out/a.cmx -c src2/A.lean
    echo
  } > race/second
  cat > race/interleave <<'END'
#!/usr/bin/env bash
"$REAL_LEAN" "$@" || exit
case " $* " in
  *" $BARRIER "*) bash ./second > second.log 2>&1 ;;
esac
END
  chmod +x race/interleave
  export REAL_LEAN=$lean
  compile_in race "${lflags[@]}" -lean "$lean" -o out/a.cmx -c src1/A.lean
  export BARRIER=B.lean
  fails_with "out/a.lean-deps changed while the command ran" \
    "${in_dir[@]}" race "${ocamlopt[@]}" "${lflags[@]}" -lean ./interleave \
      -I out -c B.lean
  export BARRIER=--only
  fails_with "out/A.olean changed while the command ran" \
    "${in_dir[@]}" race "${ocamlopt[@]}" "${lflags[@]}" -lean ./interleave \
      -o out/a.cmx -c src1/A.lean
  # A file of a module that the command does not need, in a searched
  # directory, is not an error, although it cannot be read. Here it is a
  # directory.
  mkdir -p race/other/B.lean-deps
  compile_in race "${lflags[@]}" -lean "$lean" -I other -o out/a.cmx \
    -c src1/A.lean
}

# Modules can be compiled against a library concurrently, even when each
# creates the same directory for its .olean file.
check_library_parallel() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local name pids=() pid failed=0
  make_test_library
  rm -rf libpar
  mkdir -p libpar/src/Para libpar/out
  for name in One Two Three; do
    printf 'prelude\nimport Init.Data.Repr\ndef name%s : String := "%s"\n' \
      "$name" "$name" > "libpar/src/Para/$name.lean"
  done
  for name in One Two Three; do
    (cd libpar && "${ocamlopt[@]}" "${lflags[@]}" -lean-root src \
      -o "out/Para__$name.cmx" \
      -c "src/Para/$name.lean" > "$name.log" 2>&1) &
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

# Makes the export of the modules of the test library, for the checks of the
# commands that make a library in steps. As the library, it is made once in
# each run of the script.
make_test_export() {
  if [ -f checks_lean_export.made ] && [ -f checks_lean_export/UNITS ]; then
    return 0
  fi
  rm -rf checks_lean_export
  if ! "${ocamlopt[@]}" -lean "$lean" \
      -lean-export-library checks_lean_export \
      -lean-modules Init.Data.Repr > make_export.log 2>&1; then
    echo "  exporting the library checks_lean_export failed; see" \
      "$PWD/make_export.log"
    return 1
  fi
  : > checks_lean_export.made
}

# -lean-export-library writes the files of the exporter for each unit of a
# library, and the list of the units, and compiles nothing. The files are
# those that -lean-make-library writes for the same modules. Each line of
# UNITS names a unit and the units on which it depends directly, which are
# those of its .lean-deps file, and which earlier lines name. The command
# fails as -lean-make-library does. An export is not a library.
check_library_export() {
  local unit expected file
  make_test_export
  make_test_library
  expected=$(
    while read -r unit; do
      printf '%s\n' "$unit.lcnf" "$unit.lean-deps" "$unit.lean-main" \
        "$unit.mli"
    done < checks_lean_export/ORDER
    printf '%s\n' MADE-BY-OCAMLOPT ORDER UNITS VERSION
    (cd checks_lean_library && find LcnfInterface.olean LcnfExport -type f)
  )
  if [ "$(files_below checks_lean_export)" != "$(echo "$expected" | sort)" ]
  then
    echo "  $check: the files of $PWD/checks_lean_export are not the files" \
      "of the exporter for each unit of ORDER, and the lists of units"
    return 1
  fi
  for file in $expected; do
    if ! cmp -s "checks_lean_export/$file" "checks_lean_library/$file"; then
      echo "  $check: $file differs between $PWD/checks_lean_export and" \
        "$PWD/checks_lean_library"
      return 1
    fi
  done
  # Each line is checked against the .lean-deps file of its unit, which
  # lists modules. No name of a module of this library has an underscore.
  if ! awk -v dir=checks_lean_export '
      {
        if ($1 !~ /^[A-Z][A-Za-z0-9_]*:$/) exit 1
        unit = substr($1, 1, length($1) - 1)
        expected = unit ":"
        file = dir "/" unit ".lean-deps"
        while ((getline line < file) > 0) {
          if (line ~ /^\(/) break
          if (line == "") continue
          gsub(/\./, "__", line)
          if (!(line in seen)) exit 1
          expected = expected " " line
        }
        if ($0 != expected) exit 1
        seen[unit] = 1
        units++
      }
      END { if (units == 0) exit 1 }' checks_lean_export/UNITS \
      || [ "$(sed 's/:.*//' checks_lean_export/UNITS | sort)" \
        != "$(sort checks_lean_export/ORDER)" ]; then
    echo "  $check: $PWD/checks_lean_export/UNITS does not list each unit of" \
      "ORDER after the units of its .lean-deps file, which it names"
    return 1
  fi
  rm -rf exportfull exportnone
  mkdir exportfull
  echo file > exportfull/file
  fails_with "exportfull exists and is not an empty directory" \
    "${ocamlopt[@]}" -lean "$lean" -lean-export-library exportfull \
      -lean-modules Init.Prelude
  fails_with "name the modules of the library with -lean-modules" \
    "${ocamlopt[@]}" -lean "$lean" -lean-export-library exportnone
  fails_with "-lean-export-library compiles no file given on the command" \
    "${ocamlopt[@]}" -lean "$lean" -lean-export-library exportnone \
      -lean-modules Init.Prelude exportfull/file.ml
  fails_with "cannot be compiled in classic mode" \
    "${ocamlopt[@]}" -Oclassic -lean "$lean" -lean-export-library exportnone \
      -lean-modules Init.Prelude
  fails_with "-lean-make-library cannot be given with -lean-export-library" \
    "${ocamlopt[@]}" -lean "$lean" -lean-export-library exportnone \
      -lean-make-library exportnone -lean-modules Init.Prelude
  if [ -e exportnone ] || [ "$(ls exportfull)" != file ]; then
    echo "  $check: a rejected -lean-export-library wrote a file"
    return 1
  fi
  printf 'prelude\ndef one : Nat := 1\n' > exportfull/One.lean
  fails_with "is not a complete Lean library" \
    "${ocamlopt[@]}" -lean "$lean" -lean-library checks_lean_export \
      -c exportfull/One.lean
}

# Compiles each unit of the test export with -lean-library-unit, each by a
# process of its own and four at a time, a unit after those on which it
# depends. The units are compiled twice. The first time, the compiled files
# are named after the unit, in steps/obj, where the files of the other units
# are found. The second time, they are named with a lower-case first letter,
# in steps/low. The files of the other units are then found through
# manifests, which list the .cmi and .cmx files of the units on which the
# unit depends directly as visible entries, and those of the units on which
# these depend as hidden entries. This is done once in each run of the
# script.
make_test_units() {
  local level unit lower current=-1 pids=() pid failed=0
  if [ -f checks_lean_units.made ]; then return 0; fi
  make_test_export
  rm -rf steps
  mkdir -p steps/obj steps/low steps/manifests
  # Writes the level of each unit, which is greater than those of the units
  # on which it depends, and the two manifests of each unit.
  awk -v dir=steps/manifests '
    function lower(unit) {
      return tolower(substr(unit, 1, 1)) substr(unit, 2)
    }
    function entries(unit, file,    name) {
      name = lower(unit)
      print "f " name ".cmi steps/low/" name ".cmi" > file
      print "f " name ".cmx steps/low/" name ".cmx" > file
    }
    {
      unit = substr($1, 1, length($1) - 1)
      level[unit] = 0
      split("", direct)
      split("", indirect)
      visible = dir "/" unit ".visible"
      hidden = dir "/" unit ".hidden"
      printf "" > visible
      printf "" > hidden
      for (i = 2; i <= NF; i++) {
        direct[$i] = 1
        entries($i, visible)
        if (level[$i] >= level[unit]) level[unit] = level[$i] + 1
      }
      needed[unit] = ""
      for (i = 2; i <= NF; i++) {
        count = split($i " " needed[$i], units, " ")
        for (j = 1; j <= count; j++) {
          if (units[j] in indirect) continue
          indirect[units[j]] = 1
          needed[unit] = needed[unit] " " units[j]
          if (!(units[j] in direct)) entries(units[j], hidden)
        }
      }
      close(visible)
      close(hidden)
      print level[unit], unit, lower(unit)
    }' checks_lean_export/UNITS | sort -n -s -k 1,1 > steps/levels
  export MANIFEST_FILES_ROOT=.
  while read -r level unit lower; do
    if [ "$level" != "$current" ] || [ "${#pids[@]}" -ge 4 ]; then
      for pid in ${pids[@]+"${pids[@]}"}; do wait "$pid" || failed=1; done
      pids=()
      current=$level
    fi
    ("${ocamlopt[@]}" -c -lean-library-unit -I steps/obj \
        -o "steps/obj/$unit.cmx" "checks_lean_export/$unit.lcnf" \
      && "${ocamlopt[@]}" -c -nocwd -lean-library-unit \
        -I-manifest "steps/manifests/$unit.visible" \
        -H-manifest "steps/manifests/$unit.hidden" \
        -o "steps/low/$lower.cmx" "checks_lean_export/$unit.lcnf"
    ) > "steps/$unit.log" 2>&1 &
    pids+=($!)
  done < steps/levels
  for pid in ${pids[@]+"${pids[@]}"}; do wait "$pid" || failed=1; done
  if [ "$failed" != 0 ]; then
    echo "  compiling the units of checks_lean_export failed; see" \
      "$PWD/steps/*.log"
    return 1
  fi
  : > checks_lean_units.made
}

# -lean-library-unit compiles one unit of an export, and writes its .cmi,
# .cmx and object files and its record at the output prefix. The compiled
# files depend only on the unit and on the units on which it depends: two
# compilations give the same files, whatever the names of the outputs and
# whether the other units are found in a directory or through manifests. A
# unit is not compiled before a unit on which it depends. A file that is not
# a unit of an export, an output that is not named after the unit, an output
# in a complete library, a command that links, a mode that does not apply to
# Lean files and an export made by another compiler are rejected.
check_library_units() {
  local unit lower extension expected
  make_test_units
  expected=$(
    while read -r unit; do
      printf '%s\n' "$unit.cmi" "$unit.cmx" "$unit.lean-unit" "$unit.o"
    done < checks_lean_export/ORDER | sort
  )
  if [ "$(files_below steps/obj)" != "$expected" ]; then
    echo "  $check: the files of $PWD/steps/obj are not the compiled files" \
      "and the record of each unit"
    return 1
  fi
  while read -r _ unit lower; do
    for extension in cmi cmx lean-unit o; do
      if ! cmp -s "steps/obj/$unit.$extension" "steps/low/$lower.$extension"
      then
        echo "  $check: two compilations of $unit give different files:" \
          "$PWD/steps/obj/$unit.$extension and" \
          "$PWD/steps/low/$lower.$extension"
        return 1
      fi
    done
  done < steps/levels
  if [ -n "$(find checks_lean_export -newer checks_lean_export.made)" ]; then
    echo "  $check: compiling the units wrote in $PWD/checks_lean_export"
    return 1
  fi
  rm -rf unitalone unitexport
  mkdir unitalone
  fails_with "the unit depends on the unit Init__Prelude, and Init__Prelude" \
    "${ocamlopt[@]}" -c -lean-library-unit -o unitalone/Init__Core.cmx \
      checks_lean_export/Init__Core.lcnf
  # A manifest that lists a file that does not exist: nothing is written.
  printf 'f %s\n' "Init__Prelude.cmi steps/obj/Init__Prelude.cmi" \
    "Init__Prelude.cmx unitalone/absent.cmx" > unitalone.manifest
  fails_with "the unit depends on the unit Init__Prelude, and Init__Prelude" \
    env MANIFEST_FILES_ROOT=. "${ocamlopt[@]}" -c -nocwd \
      -lean-library-unit -I-manifest unitalone.manifest \
      -o unitalone/Init__Core.cmx checks_lean_export/Init__Core.lcnf
  fails_with "the output of the unit Init__Prelude must be named after it" \
    "${ocamlopt[@]}" -c -lean-library-unit -o unitalone/Prelude.cmx \
      checks_lean_export/Init__Prelude.lcnf
  fails_with "is not a program: give -c" \
    "${ocamlopt[@]}" -lean-library-unit -o unitalone/Init__Prelude.cmx \
      checks_lean_export/Init__Prelude.lcnf
  fails_with "cannot be compiled in classic mode" \
    "${ocamlopt[@]}" -Oclassic -c -lean-library-unit \
      -o unitalone/Init__Prelude.cmx checks_lean_export/Init__Prelude.lcnf
  printf 'prelude\ndef one : Nat := 1\n' > unitalone/One.lean
  fails_with "-lean-library-unit compiles the .lcnf file of a unit" \
    "${ocamlopt[@]}" -c -lean "$lean" -lean-library-unit unitalone/One.lean
  rm unitalone/One.lean
  # A library has the files of an export. The compiled files of a unit
  # are not written into it, with or without -o.
  make_test_library
  cksum checks_lean_library/Init__Prelude.* > unitalone.before
  fails_with "would be in the Lean library checks_lean_library" \
    "${ocamlopt[@]}" -c -lean-library-unit \
      checks_lean_library/Init__Prelude.lcnf
  fails_with "would be in the Lean library checks_lean_library" \
    "${ocamlopt[@]}" -c -lean-library-unit \
      -o checks_lean_library/Init__Prelude.cmx \
      checks_lean_export/Init__Prelude.lcnf
  cksum checks_lean_library/Init__Prelude.* > unitalone.after
  if ! cmp -s unitalone.before unitalone.after; then
    echo "  $check: a rejected -lean-library-unit changed a file of" \
      "$PWD/checks_lean_library"
    return 1
  fi
  cp checks_lean_export/Init__Prelude.lcnf unitalone/Init__Prelude.lcnf
  fails_with "unitalone is not a complete export of a Lean library" \
    "${ocamlopt[@]}" -c -lean-library-unit unitalone/Init__Prelude.lcnf
  cp -R checks_lean_export unitexport
  cp unitexport/Init__Prelude.lcnf unitexport/Other.lcnf
  fails_with "Other is not a unit of the export unitexport" \
    "${ocamlopt[@]}" -c -lean-library-unit -o unitalone/Other.cmx \
      unitexport/Other.lcnf
  # A file of a unit on which the unit depends is missing from the export.
  rm unitexport/Init__Prelude.lean-deps
  fails_with "unitexport/Init__Prelude.lean-deps does not exist" \
    "${ocamlopt[@]}" -c -lean-library-unit -I steps/obj \
      -o unitalone/Init__Core.cmx unitexport/Init__Core.lcnf
  cp checks_lean_export/Init__Prelude.lean-deps unitexport
  sed 's/^compiler .*/compiler another/' checks_lean_export/VERSION \
    > unitexport/VERSION
  fails_with "The export unitexport was made with a version of Lean" \
    "${ocamlopt[@]}" -c -lean-library-unit -o unitalone/Init__Prelude.cmx \
      unitexport/Init__Prelude.lcnf
  if [ "$(ls unitalone)" != Init__Prelude.lcnf ]; then
    echo "  $check: a rejected -lean-library-unit wrote a file in" \
      "$PWD/unitalone"
    return 1
  fi
}

# -lean-make-library with -lean-from-export makes a library from an export
# and the compiled files of its units. It makes the same library whether the
# files are found in a directory or through a manifest, under either name of
# a unit. The library has the files that the library made in one process
# has, with the same units in its archive, in the same order. A program
# compiled against either library prints what Lean prints. The command fails,
# and writes nothing, if a unit is not compiled, if its files are not those
# that its compilation wrote, if it was compiled from another export, if it
# was compiled against other files of a unit than those found, or if the
# export was changed after it was made.
check_library_from_export() {
  local from=(-lean "$lean" -lean-from-export checks_lean_export)
  local unit lower extension library use output expected
  make_test_units
  make_test_library
  rm -rf steps/lib steps/lowlib steps/use fromstale fromother fromexport
  compile_in . -lean-make-library steps/lib "${from[@]}" -I steps/obj
  while read -r _ unit lower; do
    for extension in cmi cmx lean-unit o; do
      echo "f $lower.$extension steps/low/$lower.$extension"
    done
  done < steps/levels > steps/manifests/all
  export MANIFEST_FILES_ROOT=.
  compile_in . -nocwd -lean-make-library steps/lowlib "${from[@]}" \
    -I-manifest steps/manifests/all
  if ! diff -r steps/lib steps/lowlib > steps/libraries.diff; then
    echo "  $check: the library depends on how the units are found; see" \
      "$PWD/steps/libraries.diff"
    return 1
  fi
  if [ "$(files_below steps/lib)" != "$(files_below checks_lean_library)" ] \
      || [ "$(ar t steps/lib/lean_lib.a)" \
        != "$(ar t checks_lean_library/lean_lib.a)" ]; then
    echo "  $check: $PWD/steps/lib does not have the files, or the archive" \
      "does not have the units, of $PWD/checks_lean_library"
    return 1
  fi
  mkdir -p steps/use
  cat > steps/use/Squares.lean <<END
prelude
import Init.Data.Repr
def squares : String :=
  Std.Format.pretty (repr [3 * 3, 40000000000 * 40000000000])
END
  cat > steps/use/main.ml <<END
let () =
  Lean_program.start ();
  print_endline Squares.squares
END
  cat > steps/use/Run.lean <<END
import Squares
def main : IO Unit := IO.println squares
END
  for library in steps/lib checks_lean_library; do
    use=steps/use/$(basename "$library")
    mkdir "$use"
    compile_in . -lean "$lean" -lean-library "$library" \
      -o "$use/Squares.cmx" -c steps/use/Squares.lean
    compile_in . -I "$use" -o "$use/main.cmx" -c steps/use/main.ml
    compile_in . -lean "$lean" -lean-library "$library" \
      ${libs[@]+"${libs[@]}"} "$use/Squares.cmx" "$use/main.cmx" \
      -o "$use/squares.exe"
    output=$("$use/squares.exe")
    expected=$(LEAN_PATH=$use "$lean" --run steps/use/Run.lean)
    if [ "$output" != "$expected" ]; then
      echo "  $check: a program compiled against $library prints" \
        "something different from Lean"
      return 1
    fi
  done
  # A unit that is not compiled, and one whose compilation did not finish.
  cp -R steps/obj fromstale
  rm fromstale/Init__Core.cmx
  fails_with "Init__Core.cmx is in none of the directories" \
    "${ocamlopt[@]}" -lean-make-library fromexport "${from[@]}" -I fromstale
  rm fromstale/Init__Core.lean-unit
  fails_with "The unit Init__Core of the export checks_lean_export is not" \
    "${ocamlopt[@]}" -lean-make-library fromexport "${from[@]}" -I fromstale
  cp steps/obj/Init__Core.cmx fromstale
  : > fromstale/Init__Core.lean-unit
  fails_with "The last compilation of the unit Init__Core did not finish" \
    "${ocamlopt[@]}" -lean-make-library fromexport "${from[@]}" -I fromstale
  # A file that a manifest lists and that does not exist.
  sed 's|steps/low/init__Core.cmx|steps/low/absent.cmx|' \
    steps/manifests/all > steps/manifests/dangling
  fails_with "Init__Core.cmx is in none of the directories" \
    "${ocamlopt[@]}" -nocwd -lean-make-library fromexport "${from[@]}" \
      -I-manifest steps/manifests/dangling
  # Files that are not those of the compilation.
  cp steps/obj/Init__Core.lean-unit fromstale
  echo >> fromstale/Init__Core.o
  fails_with "are not the files that its compilation wrote" \
    "${ocamlopt[@]}" -lean-make-library fromexport "${from[@]}" -I fromstale
  # A unit that was compiled again, with other options, after the units
  # that depend on it.
  rm -rf frommixed
  cp -R steps/obj frommixed
  compile_in . -c -opaque -lean-library-unit \
    -o frommixed/Init__Prelude.cmx checks_lean_export/Init__Prelude.lcnf
  fails_with "was compiled against a version of the unit Init__Prelude" \
    "${ocamlopt[@]}" -lean-make-library fromexport "${from[@]}" -I frommixed
  # A unit compiled from another export.
  cp -R checks_lean_export fromother
  echo >> fromother/Init__Core.lcnf
  fails_with "The unit Init__Core was not compiled from the export fromother" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  # An export that was changed: it lacks a file of a unit, a compiled module
  # of the exporter or the mark of the driver, its list of units lacks a
  # unit or names a unit that the export does not have, or a unit has lost
  # its dependencies.
  cp checks_lean_export/Init__Core.lcnf fromother
  rm fromother/Init__Core.lean-main
  fails_with "fromother/Init__Core.lean-main does not exist" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  cp checks_lean_export/Init__Core.lean-main fromother
  rm fromother/LcnfInterface.olean
  fails_with "fromother/LcnfInterface.olean does not exist" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  cp checks_lean_export/LcnfInterface.olean fromother
  rm fromother/MADE-BY-OCAMLOPT
  fails_with "fromother/MADE-BY-OCAMLOPT does not exist" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  fails_with "fromother/MADE-BY-OCAMLOPT does not exist" \
    "${ocamlopt[@]}" -c -lean-library-unit -o fromstale/Init__Prelude.cmx \
      fromother/Init__Prelude.lcnf
  cp checks_lean_export/MADE-BY-OCAMLOPT fromother
  sed '/^Init__Data__Repr:/d' checks_lean_export/UNITS > fromother/UNITS
  fails_with "fromother/UNITS does not list the units of fromother/ORDER" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  cp checks_lean_export/UNITS fromother
  : > fromother/Init__Coe.lean-deps
  fails_with "fromother/UNITS does not list the units of fromother/ORDER" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  cp checks_lean_export/Init__Coe.lean-deps fromother
  sed '/^Init__Prelude$/d' checks_lean_export/ORDER > fromother/ORDER
  fails_with "depends on the unit Init__Prelude, which fromother/ORDER" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  cp checks_lean_export/ORDER fromother
  # An export that is not complete, or that was made by another compiler.
  rm fromother/UNITS
  fails_with "fromother is not a complete export of a Lean library" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  cp checks_lean_export/UNITS fromother
  echo 'lean another version' >> fromother/VERSION
  fails_with "The export fromother was made with a version of Lean" \
    "${ocamlopt[@]}" -lean-make-library fromexport -lean "$lean" \
      -lean-from-export fromother -I steps/obj
  fails_with "-lean-modules cannot be given with -lean-from-export" \
    "${ocamlopt[@]}" -lean-make-library fromexport "${from[@]}" \
      -lean-modules Init.Prelude -I steps/obj
  fails_with "-lean-from-export only applies with -lean-make-library" \
    "${ocamlopt[@]}" "${from[@]}" -c steps/use/Squares.lean
  fails_with "cannot be compiled in classic mode" \
    "${ocamlopt[@]}" -Oclassic -lean-make-library fromexport "${from[@]}" \
      -I steps/obj
  if [ -e fromexport ]; then
    echo "  $check: a rejected -lean-make-library created its directory"
    return 1
  fi
}

# The files of a unit can be named with a lower-case first letter, as a
# build system that names object files as dune does names them. A module
# compiled with -o models__Shape.cmx has every file of its unit under that
# name. The unit is then found by a module that imports its module, by
# OxCaml code and by the link, and the program prints what Lean prints. The
# .olean file is named after the module, whatever the name of the output.
# A directory that has a file of a unit under both names is rejected.
check_lower_case_units() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local output expected
  make_test_library
  rm -rf lower
  mkdir -p lower/src/Models lower/obj lower/use lower/bin
  cat > lower/src/Models/Shape.lean <<END
prelude
import Init.Data.Repr
def area (w h : Nat) : Nat := w * h + 1
END
  cat > lower/src/Models/Report.lean <<END
prelude
import Models.Shape
import Init.Data.Repr
def report : String :=
  Std.Format.pretty (repr [area 3 4, area 50000000000 6])
END
  cat > lower/use/Summary.lean <<END
prelude
import Models.Report
import Init.Data.Repr
def summary : String := Std.Format.pretty (repr [report, report])
END
  cat > lower/main.ml <<END
let () =
  Lean_program.start ();
  print_endline Summary.summary
END
  cat > lower/Run.lean <<END
import Summary
def main : IO Unit := IO.println summary
END
  compile_in lower "${lflags[@]}" -lean-root src -o obj/models__Shape.cmx \
    -c src/Models/Shape.lean
  compile_in lower "${lflags[@]}" -lean-root src -o obj/models__Report.cmx \
    -c src/Models/Report.lean
  compile_in lower "${lflags[@]}" -I obj -o use/summary.cmx \
    -c use/Summary.lean
  compile_in lower "${lflags[@]}" -I use -c main.ml
  compile_in lower "${lflags[@]}" ${libs[@]+"${libs[@]}"} \
    obj/models__Shape.cmx obj/models__Report.cmx use/summary.cmx main.cmx \
    -o bin/lower.exe
  expected=$(module_files models__Shape Models/Shape
    module_files models__Report Models/Report)
  if [ "$(files_below lower/obj)" \
        != "$(echo "$expected" | grep -v '\.lean$' | sort)" ] \
      || [ "$(files_below lower/use)" \
        != "$(module_files summary Summary | sort)" ]; then
    echo "  $check: the files of the units do not have the names of the" \
      "outputs: see $PWD/lower"
    return 1
  fi
  output=$(lower/bin/lower.exe)
  expected=$(cd lower && LEAN_PATH=obj:use "$lean" --run Run.lean)
  if [ "$output" != "$expected" ]; then
    echo "  $check: lower.exe prints something different from Lean"
    return 1
  fi
  # Only the case of the first letter can differ from the name of the unit.
  fails_with "or -o models__Shape.cmx, or no -o), not Models__shape" \
    "${in_dir[@]}" lower "${ocamlopt[@]}" "${lflags[@]}" -lean-root src \
      -o obj/Models__shape.cmx -c src/Models/Shape.lean
  if [ -e lower/obj/MODELS__SHAPE.DEPS ]; then
    skip "the file system does not distinguish case, so a directory cannot" \
      "have a file of a unit under both names"
  else
    cp lower/obj/models__Shape.lean-deps lower/obj/Models__Shape.lean-deps
    fails_with "obj contains both Models__Shape.lean-deps and models__Shape" \
      "${in_dir[@]}" lower "${ocamlopt[@]}" "${lflags[@]}" -I obj \
        -o use/summary.cmx -c use/Summary.lean
  fi
  # Without -lean-library, the outputs of the unit have the name of -o too.
  # A module that imports the module finds them, and the entry point runs
  # main.
  rm -rf lowercache ../_lean/Lowbase.* ../_lean/Lowmain.*
  mkdir lowercache
  echo 'def word : String := "lower case"' > lowercache/Lowbase.lean
  printf 'import Lowbase\ndef main : IO Unit := IO.println word\n' \
    > lowercache/Lowmain.lean
  compile -c -o lowercache/lowbase.cmx lowercache/Lowbase.lean
  compile -I lowercache -c -o lowercache/lowmain.cmx lowercache/Lowmain.lean
  expected="Lowbase.lean Lowmain.lean lowbase.cmi lowbase.cmx lowbase.o"
  expected="$expected lowmain.cmi lowmain.cmx lowmain.o "
  if [ "$(cd lowercache && LC_ALL=C ls | tr '\n' ' ')" != "$expected" ]; then
    echo "  $check: the outputs in $PWD/lowercache do not have the names" \
      "given with -o"
    return 1
  fi
  link lowercache/lowbase.cmx lowercache/lowmain.cmx -o lowmain.exe
  runs lowmain.exe 0 'lower case\n'
}

# A Lean compilation and a link accept a search path given by manifests
# (-I-manifest, -H-manifest). The modules that a module imports are then
# found through the entries of the manifests only. The files of the module
# Models.Shape are listed under the names Models.Shape.olean and
# models__Shape.EXTENSION, and are kept under other names in a directory
# that no option names. The module is found by a module that imports it,
# through a visible entry, and by a module that needs it without importing
# it, through a hidden entry. The link finds the unit, its object file and
# its record through the manifest, and the program prints what Lean prints.
# A manifest that lists the .olean file of a module without the other files
# of its unit is rejected, as is a .cmx file that OxCaml would take from a
# directory. A directory of -I comes before a hidden entry: a file of a
# listed module that Lean, the driver or OxCaml would take from such a
# directory is rejected, unless it is a copy of the listed file. The links
# to the listed files are created whatever the characters of their names
# and of the names of the files. A listed .olean file that does not exist
# is reported by Lean, and a listed .lcnf file that does not exist by the
# driver. A link that cannot be created is an error that names the link.
# The directory of the links is removed when the command exits, whether or
# not the compilation succeeded. The names that the manifests and -H-file
# give to files are those that the load path reads.
check_manifests() {
  local lflags=(-nocwd -O3 -lean "$lean" -lean-library ../checks_lean_library)
  local file number=0 output expected spaced='a b $x' long
  local summary=(-lean-root src/use -o obj/summary.cmx -c src/use/Summary.lean)
  local name path hidden_files=()
  make_test_library
  rm -rf manifests
  mkdir -p manifests/src/Models manifests/src/use manifests/obj \
    manifests/store manifests/bin manifests/ref/Models
  cat > manifests/src/Models/Shape.lean <<END
prelude
import Init.Data.Repr
def area (w h : Nat) : Nat := w * h + 1
END
  cat > manifests/src/Models/Report.lean <<END
prelude
import Models.Shape
import Init.Data.Repr
def report : String :=
  Std.Format.pretty (repr [area 3 4, area 50000000000 6])
END
  cat > manifests/src/use/Summary.lean <<END
prelude
import Models.Report
import Init.Data.Repr
def summary : String := Std.Format.pretty (repr [report, report])
END
  cat > manifests/main.ml <<END
let () =
  Lean_program.start ();
  print_endline Summary.summary
END
  cat > manifests/Run.lean <<END
import Summary
def main : IO Unit := IO.println summary
END
  # What Lean prints, from modules that Lean alone compiles.
  run_in manifests env LEAN_PATH=ref "$lean" --root=src \
    -o ref/Models/Shape.olean src/Models/Shape.lean
  run_in manifests env LEAN_PATH=ref "$lean" --root=src \
    -o ref/Models/Report.olean src/Models/Report.lean
  run_in manifests env LEAN_PATH=ref "$lean" --root=src/use \
    -o ref/Summary.olean src/use/Summary.lean
  expected=$(cd manifests && LEAN_PATH=ref "$lean" --run Run.lean)
  export MANIFEST_FILES_ROOT=.
  : > manifests/none.manifest
  compile_in manifests "${lflags[@]}" -I-manifest none.manifest \
    -lean-root src -o obj/models__Shape.cmx -c src/Models/Shape.lean
  for file in models__Shape.cmi models__Shape.cmx models__Shape.lean-deps \
      models__Shape.lcnf models__Shape.o models__Shape.lean-user \
      Models/Shape.olean; do
    number=$((number + 1))
    mv "manifests/obj/$file" "manifests/store/$number"
    echo "f ${file//\//.} store/$number" >> manifests/shape.manifest
  done
  compile_in manifests "${lflags[@]}" -I-manifest shape.manifest \
    -lean-root src -o obj/models__Report.cmx -c src/Models/Report.lean
  for file in models__Report.cmi models__Report.cmx models__Report.lean-deps \
      models__Report.lcnf Models/Report.olean; do
    echo "f ${file//\//.} obj/$file" >> manifests/report.manifest
  done
  compile_in manifests "${lflags[@]}" -I-manifest report.manifest \
    -H-manifest shape.manifest -lean-root src/use -o obj/summary.cmx \
    -c src/use/Summary.lean
  printf '%s\n' 'm shape shape.manifest' 'm report report.manifest' \
    'f summary.cmi obj/summary.cmi' 'f summary.cmx obj/summary.cmx' \
    > manifests/all.manifest
  compile_in manifests "${lflags[@]}" -I-manifest all.manifest \
    -o obj/main.cmx -c main.ml
  compile_in manifests "${lflags[@]}" -I-manifest all.manifest \
    ${libs[@]+"${libs[@]}"} models__Shape.cmx ./obj/models__Report.cmx \
    ./obj/summary.cmx ./obj/main.cmx -o bin/manifests.exe
  output=$(manifests/bin/manifests.exe)
  if [ "$output" != "$expected" ]; then
    echo "  $check: manifests.exe prints something different from Lean"
    return 1
  fi
  # A module that no manifest lists is not found, although its files are in
  # the directory of the output.
  fails_with "of module Models.Report does not exist" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" \
      -I-manifest shape.manifest -lean-root src/use -o obj/summary.cmx \
      -c src/use/Summary.lean
  grep -v 'Report\.lean-deps' manifests/report.manifest \
    > manifests/nodeps.manifest
  fails_with "no manifest lists Models__Report.lean-deps" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" \
      -I-manifest nodeps.manifest -H-manifest shape.manifest \
      -lean-root src/use -o obj/summary.cmx -c src/use/Summary.lean
  grep -v 'Report\.cmx' manifests/report.manifest > manifests/nocmx.manifest
  fails_with "which OxCaml finds in a directory (obj/models__Report.cmx)" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" -I obj \
      -I-manifest nocmx.manifest -H-manifest shape.manifest \
      -lean-root src/use -o obj/summary.cmx -c src/use/Summary.lean
  # The directory other has another compilation of Models.Shape, and
  # othercmx only the .cmx file of that compilation, which OxCaml alone
  # reads. The directory copies has copies of the listed files.
  mkdir -p manifests/src2/Models manifests/other manifests/othercmx \
    manifests/copies
  sed 's/w \* h + 1/w * h + 2/' manifests/src/Models/Shape.lean \
    > manifests/src2/Models/Shape.lean
  compile_in manifests "${lflags[@]}" -I-manifest none.manifest \
    -lean-root src2 -o other/models__Shape.cmx -c src2/Models/Shape.lean
  fails_with "for the Lean unit Models__Shape, Lean reads" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" -I other \
      -I-manifest report.manifest -H-manifest shape.manifest "${summary[@]}"
  cp manifests/other/models__Shape.cmx manifests/othercmx
  fails_with \
    "Models__Shape, OxCaml reads othercmx/models__Shape.cmx, which is not" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" -I othercmx \
      -I-manifest report.manifest -H-manifest shape.manifest "${summary[@]}"
  while read -r _ name path; do
    cp "manifests/$path" "manifests/copies/$name"
  done < manifests/shape.manifest
  compile_in manifests "${lflags[@]}" -I copies -I-manifest report.manifest \
    -H-manifest shape.manifest "${summary[@]}"
  # The record of a unit that a manifest names without its extension is
  # looked up through the manifests, as its object file is.
  grep -v 'Shape\.lean-user' manifests/shape.manifest \
    > manifests/nouser.manifest
  fails_with "models__Shape.lean-user is therefore looked up in the same" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" \
      -I-manifest nouser.manifest ${libs[@]+"${libs[@]}"} \
      models__Shape.cmx -o bin/nouser.exe
  # A manifest that includes another twice, and itself, is read once. The
  # files of Models.Shape are given with -H-file. The .olean file of
  # Models.Report is listed by a visible entry and by a hidden entry that
  # names no file, and the visible entry is used. A hidden manifest that
  # does not exist is an error, although no file is looked up in it.
  printf '%s\n' 'm report report.manifest' 'm again report.manifest' \
    'm self twice.manifest' > manifests/twice.manifest
  echo 'f Models.Report.olean store/none' > manifests/shadowed.manifest
  while read -r _ name path; do
    hidden_files+=(-H-file "$name:$path")
  done < manifests/shape.manifest
  compile_in manifests "${lflags[@]}" -I-manifest twice.manifest \
    -H-manifest shadowed.manifest "${hidden_files[@]}" "${summary[@]}"
  fails_with "absent.manifest: No such file" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" \
      -I-manifest report.manifest -H-manifest shape.manifest \
      -H-manifest absent.manifest "${summary[@]}"
  # The files of Models.Shape are in a directory whose name has a space and
  # a dollar sign, and the links are created in a temporary directory whose
  # name has a space.
  mkdir -p "manifests/$spaced" 'manifests/tmp dir'
  cp manifests/store/* "manifests/$spaced"
  sed 's|store/|a\\ b\\ $x/|' manifests/shape.manifest \
    > manifests/spaced.manifest
  export TMPDIR="$PWD/manifests/tmp dir"
  compile_in manifests "${lflags[@]}" -I-manifest report.manifest \
    -H-manifest spaced.manifest "${summary[@]}"
  compile_in manifests "${lflags[@]}" -I-manifest all.manifest \
    ${libs[@]+"${libs[@]}"} models__Shape.cmx ./obj/models__Report.cmx \
    ./obj/summary.cmx ./obj/main.cmx -o bin/spaced.exe
  output=$(manifests/bin/spaced.exe)
  if [ "$output" != "$expected" ]; then
    echo "  $check: spaced.exe prints something different from Lean"
    return 1
  fi
  sed 's|^f Models.Shape.olean .*|f Models.Shape.olean store/none|' \
    manifests/shape.manifest > manifests/dangling.manifest
  fails_with "of module Models.Shape does not exist" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" \
      -I-manifest report.manifest -H-manifest dangling.manifest \
      "${summary[@]}"
  sed 's|^f models__Shape.lcnf .*|f models__Shape.lcnf store/none|' \
    manifests/shape.manifest > manifests/nolcnf.manifest
  fails_with "for its file Models__Shape.lcnf, does not exist" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" \
      -I-manifest report.manifest -H-manifest nolcnf.manifest \
      "${summary[@]}"
  # A name longer than a file system accepts for a file.
  long=$(printf '%0300d' 0)
  echo "f $long.lcnf store/none" > manifests/long.manifest
  fails_with "$long.lcnf cannot be created (" \
    "${in_dir[@]}" manifests "${ocamlopt[@]}" "${lflags[@]}" \
      -I-manifest report.manifest -H-manifest shape.manifest \
      -H-manifest long.manifest "${summary[@]}"
  if [ -n "$(ls -A "$TMPDIR")" ]; then
    echo "  $check: a directory of links is left in $TMPDIR"
    return 1
  fi
}

# The link examines the units of the archives that it is given. A program
# whose Lean code is in an archive is linked with the libraries that Lean
# code needs and with the size of fiber stacks set, as a program that has a
# unit compiled from Lean among its files is. A library that the command
# gives is not added again, whether it is given under its own name or as
# another archive of the same units. A library that the driver adds comes
# after the given libraries on which it depends. An archive of OxCaml units
# does not give the library of Lean's units, although one of its units has
# the name of a module of Lean's libraries. Each program prints what Lean
# prints.
check_lean_units_in_archives() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local name expected
  make_test_library
  rm -rf inarchive
  mkdir -p inarchive/src/Models inarchive/obj
  cat > inarchive/src/Models/Shape.lean <<END
prelude
import Init.Data.Repr
def area (w h : Nat) : Nat := w * h + 1
END
  cat > inarchive/src/Models/Report.lean <<END
prelude
import Models.Shape
import Init.Data.Repr
def report : String :=
  Std.Format.pretty (repr [area 3 4, area 50000000000 6])
END
  cat > inarchive/main.ml <<END
let () =
  Lean_program.start ();
  ignore (Unix.getpid () : int);
  print_endline Models__Report.report
END
  cat > inarchive/Run.lean <<END
import Models.Report
def main : IO Unit := IO.println report
END
  compile_in inarchive "${lflags[@]}" -lean-root src \
    -o obj/models__Shape.cmx -c src/Models/Shape.lean
  compile_in inarchive "${lflags[@]}" -lean-root src \
    -o obj/models__Report.cmx -c src/Models/Report.lean
  compile_in inarchive "${lflags[@]}" -I obj -c main.ml
  compile_in inarchive -a obj/models__Shape.cmx obj/models__Report.cmx \
    -o models.cmxa
  expected=$(cd inarchive && LEAN_PATH=obj "$lean" --run Run.lean)
  # The command gives none of the libraries.
  compile_in inarchive "${lflags[@]}" models.cmxa main.cmx -o none.exe
  # The command gives all of them, and names no Lean library.
  compile_in inarchive -O3 unix.cmxa lean_runtime.cmxa \
    ../checks_lean_library/lean_lib.cmxa models.cmxa main.cmx -o all.exe
  # The command gives some of them.
  compile_in inarchive "${lflags[@]}" unix.cmxa models.cmxa main.cmx \
    -o unix.exe
  compile_in inarchive "${lflags[@]}" unix.cmxa lean_runtime.cmxa \
    models.cmxa main.cmx -o runtime.exe
  # The command gives the units of Lean's libraries in an archive of its own.
  cp checks_lean_library/lean_lib.cmxa inarchive/renamed.cmxa
  cp checks_lean_library/lean_lib.a inarchive/renamed.a
  compile_in inarchive "${lflags[@]}" renamed.cmxa models.cmxa main.cmx \
    -o renamed.exe
  # The command gives an archive with an OxCaml unit named Std.
  echo 'let x = 42' > inarchive/std.ml
  compile_in inarchive -a std.ml -o helpers.cmxa
  compile_in inarchive "${lflags[@]}" helpers.cmxa models.cmxa main.cmx \
    -o std.exe
  for name in none all unix runtime renamed std; do
    if [ "$("inarchive/$name.exe")" != "$expected" ]; then
      echo "  $check: $name.exe prints something different from Lean"
      return 1
    fi
    if ! grep -q -a Xfiber_stack_size "inarchive/$name.exe"; then
      echo "  $check: the link of $name.exe did not set the size of fiber" \
        "stacks"
      return 1
    fi
  done
  compile_in inarchive "${lflags[@]}" -no-lean-task-fibers models.cmxa \
    main.cmx -o nofibers.exe
  if grep -q -a Xfiber_stack_size inarchive/nofibers.exe; then
    echo "  $check: -no-lean-task-fibers did not apply to a program whose" \
      "Lean code is in an archive"
    return 1
  fi
}

# -lean-deps prints the modules imported by each Lean file, as
# ocamldep -modules does, and writes no file. This holds even when none of
# the imported modules has been compiled and there is no Lean directory or
# library.
check_lean_deps() {
  local output expected
  rm -rf deps
  mkdir deps
  printf 'import Std.Data.HashMap\nimport Mine.Helper\ndef x : Nat := 1\n' \
    > deps/Two.lean
  printf 'def y : Nat := 2\n' > deps/None.lean
  printf 'prelude\nimport Init.Core\ndef z : Nat := 3\n' > deps/Prelude.lean
  printf 'module\nimport Init.Core\npublic def w : Nat := 4\n' \
    > deps/Modfile.lean
  printf 'module\npublic import allowed\n' > deps/Allowed.lean
  printf 'prelude\nimport «module»\n' > deps/Quoted.lean
  files_below deps > deps.before
  output=$(cd deps && "${ocamlopt[@]}" -lean "$lean" -lean-deps Two.lean \
    None.lean \
    Prelude.lean Modfile.lean Allowed.lean Quoted.lean 2> ../deps.log) \
    || { echo "  -lean-deps fails; see $PWD/deps.log"; return 1; }
  expected="Two.lean: Init Std.Data.HashMap Mine.Helper
None.lean: Init
Prelude.lean: Init.Core
Modfile.lean: -lean-module Init Init.Core
Allowed.lean: -lean-module Init allowed
Quoted.lean: module"
  if [ "$output" != "$expected" ]; then
    echo "  -lean-deps prints something other than the imports"
    return 1
  fi
  files_below deps > deps.after
  if ! cmp -s deps.before deps.after; then
    echo "  -lean-deps wrote into $PWD/deps"
    return 1
  fi
  printf 'import\n' > deps/Bad.lean
  fails_with "Bad.lean" \
    "${in_dir[@]}" deps "${ocamlopt[@]}" -lean "$lean" -lean-deps None.lean \
    Bad.lean
}

# -lean-deps writes a space in the name of a file as ocamldep does, preceded
# by a backslash.
check_lean_deps_spaces() {
  local output
  rm -rf 'deps space'
  mkdir 'deps space'
  printf 'def x : Nat := 1\n' > 'deps space/My File.lean'
  output=$("${ocamlopt[@]}" -lean "$lean" -lean-deps 'deps space/My File.lean' \
    2> deps_space.log) \
    || { echo "  -lean-deps fails; see $PWD/deps_space.log"; return 1; }
  if [ "$output" != 'deps\ space/My\ File.lean: Init' ]; then
    echo "  -lean-deps prints \"$output\" for deps space/My File.lean"
    return 1
  fi
}

# -lean-version prints the content of lean/VERSION, which names the Lean
# toolchain that the compiler needs, and nothing else. It needs no Lean, no
# input file and no other option. The boot compiler prints the same, if it
# has been built in this tree.
check_lean_version() {
  local root=$here/../../../.. installed compiler
  installed=$(command -v "${ocamlopt[0]}")
  case $installed in
    /*) ;;
    *) installed=$PWD/$installed ;;
  esac
  for compiler in "$installed" "$root/_build/_bootinstall/bin/ocamlopt"; do
    if [ ! -x "$compiler" ]; then continue; fi
    rm -rf leanversion
    mkdir leanversion
    # The search path is the empty directory, so that no Lean is found.
    if ! (cd leanversion && PATH=$PWD "$compiler" -lean-version) \
      > leanversion.out 2> leanversion.err; then
      echo "  $check: $compiler -lean-version fails; see" \
        "$PWD/leanversion.err"
      return 1
    fi
    if ! cmp -s leanversion.out "$root/lean/VERSION" \
      || [ -s leanversion.err ] || any_exists leanversion/*; then
      echo "  $check: $compiler -lean-version does not only print the" \
        "content of lean/VERSION; see $PWD/leanversion.out," \
        "$PWD/leanversion.err and $PWD/leanversion"
      return 1
    fi
  done
}

# The driver rejects a Lean that is not the version that the compiler needs,
# before it runs anything else: an older version, another nightly, or a build
# from another commit. It accepts the Lean in use, and a Lean built from the
# sources of the needed version, which prints the description "pre" and no
# commit. In each case, Lean is a script that prints one line for --version
# and fails with status 3 otherwise.
check_needed_lean() {
  local present numbers line
  local target=x86_64-unknown-linux-gnu
  local other=", $target, commit 0123456789abcdef0123456789abcdef01234567,"
  other="$other Release)"
  local command=("${in_dir[@]}" neededlean "${ocamlopt[@]}" -O3
    -lean "$PWD/neededlean/lean" -c Probe.lean)
  present=$("$lean" --version)
  numbers=$(sed -n 's/^Lean (version \([0-9][0-9.]*\).*/\1/p' <<< "$present")
  rm -rf neededlean
  mkdir neededlean
  printf '%s\n' '#!/bin/sh' \
    'if [ "$1" = --version ]; then cat "$0.version"; else exit 3; fi' \
    > neededlean/lean
  chmod +x neededlean/lean
  echo 'def x : Nat := 1' > neededlean/Probe.lean
  for line in "$present" "Lean (version $numbers-pre, $target, Release)"; do
    echo "$line" > neededlean/lean.version
    rm -rf neededlean/_lean
    # The driver records the version, then runs Lean to compile the exporter.
    fails_with "failed (exit status 3)" "${command[@]}"
    if ! grep -q -x -F -e "lean $line" neededlean/_lean/VERSION; then
      echo "  $check: \"$line\" is not recorded in" \
        "$PWD/neededlean/_lean/VERSION"
      return 1
    fi
  done
  for line in "Lean (version 4.0.0$other" \
    "Lean (version $numbers-nightly-2000-01-01$other" \
    "Lean (version $numbers-pre$other" "Lean (version $numbers-pre"; do
    echo "$line" > neededlean/lean.version
    rm -rf neededlean/_lean
    fails_with "is not the version of Lean that this compiler needs" \
      "${command[@]}"
    fails_with "$line" "${command[@]}"
    fails_with "$("${ocamlopt[@]}" -lean-version), whose name ocamlopt" \
      "${command[@]}"
    if [ -e neededlean/_lean/VERSION ]; then
      echo "  $check: \"$line\" is recorded in" \
        "$PWD/neededlean/_lean/VERSION"
      return 1
    fi
  done
}

# A standard stream that is closed when a program starts is connected to the
# null device, as in Lean. Otherwise a pipe to a child created later would
# reuse its descriptor, and the child would receive that pipe as the stream.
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
  compile -c Closedstreams.lean
  link Closedstreams.cmx -o closed_streams.exe
  new_log closed_streams.out
  run_limited "$timeout" "$log.ending" \
    sh -c 'exec ./closed_streams.exe <&-' > "$log" 2>&1
  ending=$(cat "$log.ending")
  if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != 42 ]; then
    echo "  $check: closed_streams.exe with standard input closed" \
      "$(describe_ending "$timeout" "$ending"), output" \
      "\"$(escaped < "$log")\"; expected exit 0 and 42, the status of a" \
      "child whose standard input is the null device; see $PWD/$log"
    return 1
  fi
}

# A program that starts many children in succession, as Lean programs do,
# does not run out of descriptors. Lean closes the pipes of a child as soon
# as the program drops them, whereas the OxCaml runtime closes them when
# descriptors run out. Under a limit of 64 descriptors, the 28th child used
# to fail.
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
  compile -c Manychildren.lean
  link Manychildren.cmx -o many_children.exe
  new_log many_children.out
  LEAN_NUM_THREADS=1 run_limited "$timeout" "$log.ending" \
    sh -c 'ulimit -n 64 && exec ./many_children.exe' > "$log" 2>&1
  ending=$(cat "$log.ending")
  if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != "done" ]; then
    echo "  $check: many_children.exe under ulimit -n 64" \
      "$(describe_ending "$timeout" "$ending"), output" \
      "\"$(escaped < "$log")\"; expected exit 0 and done; see $PWD/$log"
    return 1
  fi
}

# Handles and pipes dropped by the main thread are closed when a task runs
# out of descriptors while the main thread is sleeping. Previously, a
# collection on the domain of the task could not run the finalisers of
# objects created by the main domain, and the task failed with EMFILE under
# a limit of 64 descriptors. Across drops file handles, and Handover drops
# the pipes of children. In Raceopen, tasks that run out of descriptors
# simultaneously each run a collection and retry. One task used to retry
# while another was still closing the descriptors that both had found, and
# failed.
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
  compile -c Across.lean
  link Across.cmx -o across.exe
  compile -c Handover.lean
  link Handover.cmx -o handover.exe
  compile -c Raceopen.lean
  link Raceopen.cmx -o raceopen.exe
  for case in "across.exe child: 0" "handover.exe done" \
      "raceopen.exe failed: 0"; do
    local exe=${case%% *} wanted=${case#* }
    new_log "$exe.out"
    LEAN_NUM_THREADS=1 run_limited "$timeout" "$log.ending" \
      sh -c 'ulimit -n 64 && exec "./$1"' sh "$exe" > "$log" 2>&1
    ending=$(cat "$log.ending")
    if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != "$wanted" ]; then
      echo "  $check: $exe under ulimit -n 64" \
        "$(describe_ending "$timeout" "$ending"), output" \
        "\"$(escaped < "$log")\"; expected exit 0 and $wanted; see $PWD/$log"
      return 1
    fi
  done
}

# Starting a child first flushes standard output, so that the output of the
# child comes after it. As in Lean, a failed flush does not prevent the
# child from starting. With standard output on /dev/full, the Sys_error
# raised by the flush used to end the program with status 2. On a full
# non-blocking pipe, Sys_blocked_io used to end it. (The program ends with
# forceExit, which does not flush. The fate of output still buffered at exit
# is a separate matter.)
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
  compile -c Fullstdout.lean
  link Fullstdout.cmx -o full_stdout.exe
  for where in device pipe; do
    new_log "full_stdout_$where.out"
    case $where in
      device)
        if ! test -w /dev/full; then
          skip "the case of a device, since /dev/full cannot be written to"
          continue
        fi
        run_limited "$timeout" "$log.ending" \
          sh -c 'exec ./full_stdout.exe > /dev/full' > "$log" 2>&1 ;;
      pipe)
        run_limited "$timeout" "$log.ending" perl -MFcntl=F_SETFL,O_NONBLOCK \
          -e 'pipe(STDIN, STDOUT) or die $!;
            fcntl(STDOUT, F_SETFL, O_NONBLOCK) or die $!;
            while (syswrite(STDOUT, "x" x 4096)) {}
            die $! unless $!{EAGAIN}; exec @ARGV' ./full_stdout.exe \
          2> "$log" ;;
    esac
    ending=$(cat "$log.ending")
    if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != "child: 0" ]; then
      echo "  $check: full_stdout.exe with standard output on a full $where" \
        "$(describe_ending "$timeout" "$ending"), standard error" \
        "\"$(escaped < "$log")\"; expected exit 0 and child: 0; see" \
        "$PWD/$log"
      return 1
    fi
  done
}

# A final line without a newline is returned at the end of the input, from
# a pipe or from a terminal, as in Lean. On a terminal, more input can follow
# the end of the input (Ctrl-D twice). There, getLine used to read again
# after the end of the input, so it waited and joined the text to the next
# line. The terminal is created with Perl's IO::Pty.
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
  compile -c Lastline.lean
  link Lastline.cmx -o last_line.exe
  for where in pipe terminal; do
    new_log "last_line_$where.out"
    case $where in
      pipe)
        run_limited "$timeout" "$log.ending" \
          sh -c 'printf abc | ./last_line.exe' > "$log" 2>&1 ;;
      terminal)
        if ! perl -MIO::Pty -e 1 2> /dev/null; then
          skip "the case of a terminal, since Perl's IO::Pty is not installed"
          continue
        fi
        run_limited "$timeout" "$log.ending" \
          perl on_terminal.pl ./last_line.exe > "$log" 2>&1 ;;
    esac
    ending=$(cat "$log.ending")
    if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != '"abc"' ]; then
      echo "  $check: last_line.exe reading abc and the end from a $where" \
        "$(describe_ending "$timeout" "$ending"), output" \
        "\"$(escaped < "$log")\"; expected exit 0 and \"abc\"; see $PWD/$log"
      return 1
    fi
  done
}

# The cost of polling a child with tryWait while its standard input is open
# does not grow with the number of handles that the program has open. With
# 4,096 open handles, 1,000 polls used to allocate 24.6 million words,
# because each poll traversed the list of open handles and rebuilt it. The
# check bounds the number of words allocated (which Lean's heartbeats count
# here) at 100 per poll.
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
  compile -c Pollscale.lean
  link Pollscale.cmx -o pollscale.exe
  handles=$(ulimit -n)
  case $handles in
    unlimited) handles=4096 ;;
    *) handles=$((handles > 4196 ? 4096 : handles - 100)) ;;
  esac
  new_log pollscale.out
  run_limited "$timeout" "$log.ending" ./pollscale.exe "$handles" \
    > "$log" 2>&1
  ending=$(cat "$log.ending")
  words=$(cat "$log")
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

# The cost of opening a handle does not depend on the number of handles that
# the program keeps open. With 16,000 open, each open used to traverse all of
# them, and the program took 2.1s instead of 0.16s. The time for 16,000
# opens, taking the best of three runs, must be at most 64 times that for
# 1,000. (A constant cost per open would give 16 times.) The check is
# skipped if the limit on descriptors is too low for 16,000.
check_opening_cost() {
  local log ending count best took
  cat > Opens.lean <<END
def main (args : List String) : IO Unit := do
  let count := (args.headD "1000").toNat!
  let start ← IO.monoMsNow
  let mut keep := #[]
  for _ in [0:count] do keep := keep.push (← IO.FS.Handle.mk "/dev/null" .read)
  IO.println ((← IO.monoMsNow) - start)
  for h in keep do h.flush
END
  compile -c Opens.lean
  link Opens.cmx -o opens.exe
  if ! (ulimit -n 16200) 2> /dev/null; then
    skip "the limit on open descriptors cannot be raised to 16200"
    return 0
  fi
  local times=()
  for count in 1000 16000; do
    best=
    for _ in 1 2 3; do
      new_log "opens_$count.out"
      run_limited "$timeout" "$log.ending" \
        sh -c 'ulimit -n 16200 && exec ./opens.exe "$1"' sh "$count" \
        > "$log" 2>&1
      ending=$(cat "$log.ending")
      took=$(cat "$log")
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
    times+=("$best")
  done
  set -- "${times[@]}"
  if [ "$2" -gt $((64 * ($1 > 4 ? $1 : 4))) ]; then
    echo "  $check: opening 16000 handles took ${2}ms, and 1000 ${1}ms;" \
      "expected at most 64 times as long; see $PWD/$log"
    return 1
  fi
}

# Reading from a non-blocking standard input with nothing yet to read fails
# with EAGAIN, as in Lean. The read used to raise Sys_blocked_io, which
# escaped from the program. A read that has obtained some bytes when the
# next read would block returns them, as in Lean. They used to be lost, and
# the read failed. A getLine that has read part of a line fails, as in Lean,
# and leaves the partial line for the next read. It used to return the
# partial line. (In Lean, every later getLine fails too.)
#
# The writer and the program take turns through two FIFOs. The writer
# signals on nonblocking.go when it has written a part, then waits on
# nonblocking.ack until the program has read it.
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
  compile -c Nonblocking.lean
  link Nonblocking.cmx -o nonblocking.exe
  # The number of this error depends on the system.
  eagain=$(perl -MErrno=EAGAIN -e "print EAGAIN")
  eagain="caught: resource exhausted (error code: $eagain, resource \
temporarily unavailable)"
  for mode in empty partial line; do
    case $mode in
      empty) wanted=$eagain ;;
      partial) wanted=$(printf '[49, 50, 51]\n[52, 53, 54, 55, 10]') ;;
      line) wanted=$(printf '%s\n"1234567\\n"' "$eagain") ;;
    esac
    rm -f nonblocking.go nonblocking.ack
    mkfifo nonblocking.go nonblocking.ack
    new_log "nonblocking_$mode.out"
    run_limited "$timeout" "$log.ending" sh -c 'sh nonblocking_writer.sh "$1" |
      perl -MFcntl=F_SETFL,O_NONBLOCK -e "fcntl(STDIN, F_SETFL, O_NONBLOCK)
      or die; exec @ARGV" ./nonblocking.exe "$1"' sh "$mode" \
      > "$log" 2>&1
    ending=$(cat "$log.ending")
    if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != "$wanted" ]; then
      echo "  $check: nonblocking.exe $mode" \
        "$(describe_ending "$timeout" "$ending"), output" \
        "\"$(escaped < "$log")\"; expected exit 0 and" \
        "\"$(printf '%s' "$wanted" | escaped)\"; see $PWD/$log"
      return 1
    fi
  done
}

# A host that starts the runtime with Lean_program.start_in_host keeps its own
# handling of SIGPIPE when Lean code starts a child. SIGPIPE used to be set
# to be ignored each time a child was started.
check_host_sigpipe() {
  cat > Hostchild.lean <<END
def startChild : IO UInt32 := do
  let child ← IO.Process.spawn { cmd := "true" }
  child.wait
END
  cat > host_child.ml <<END
let () =
  Sys.Safe.set_signal Sys.sigpipe Sys.Signal_default;
  Lean_program.start_in_host ();
  (match Hostchild.start_child () with
   | Ok _ -> ()
   | Error _ -> print_endline "the child failed");
  print_endline
    (if Sys.Safe.signal Sys.sigpipe Sys.Signal_default = Sys.Signal_default
     then "default"
     else "changed")
END
  compile -c Hostchild.lean
  link Hostchild.cmx host_child.ml -o host_child.exe
  runs host_child.exe 0 'default\n'
}

# The link of a program whose entry point the driver generates gives every
# domain, from its start, the minor heap that the runtime chooses, unless
# -ocamlrunparam sets the size. A domain would otherwise run a collection to
# enlarge its minor heap as it starts. The link of a program whose entry
# point is OxCaml code does not set the size.
check_minor_heap_at_link() {
  echo 'def main : IO Unit := IO.println "heap"' > Heapmain.lean
  echo 'def heapGreeting : String := "host"' > Heaplib.lean
  cat > heap_host.ml <<END
let () =
  Lean_program.start_in_host ();
  print_endline Heaplib.heap_greeting
END
  link Heapmain.lean -o heapmain.exe
  link -ocamlrunparam s=4M Heapmain.cmx -o heapset.exe
  link Heaplib.lean heap_host.ml -o heaphost.exe
  runs heapmain.exe 0 'heap\n'
  runs heapset.exe 0 'heap\n'
  runs heaphost.exe 0 'host\n'
  if ! grep -q -a 'Xfiber_stack_size=1M,s=8M' heapmain.exe; then
    echo "  $check: the link of a Lean main did not set the minor heap"
    return 1
  fi
  if ! grep -q -a 's=4M,Xfiber_stack_size=1M' heapset.exe \
      || grep -q -a ',s=8M' heapset.exe; then
    echo "  $check: the link changed the minor heap set by -ocamlrunparam"
    return 1
  fi
  if grep -q -a ',s=8M' heaphost.exe; then
    echo "  $check: the link of an OxCaml entry point set the minor heap"
    return 1
  fi
}

# A file of LCNF code that does not match what the exporter writes is
# rejected, with a message that points at the offending form, regardless of
# the options.
malformed_lcnf_case() {
  local text=$1 body=$2 extra=${3:-}
  {
    echo '(lcnf 9 "Badlcnf")'
    echo "(decl \"test\" dep ((0 \"n\" \"tobj\")) \"tobj\" (noloc) default"
    echo " $body)"
    echo '(inductive "T" (ctor "T.a" 0 0 0 0 (scalars))'
    echo ' (ctor "T.b" 1 1 0 1 (scalars (0 "UInt8"))))'
    echo "$extra"
  } > Badlcnf.lcnf
  fails_with "$text" "${ocamlopt[@]}" "${flags[@]}" -c Badlcnf.lcnf
  fails_with "$text" \
    "${ocamlopt[@]}" "${flags[@]}" -lean-stub-missing-externs -c Badlcnf.lcnf
}

check_malformed_lcnf() {
  local ret='(code (ret 0))'
  : > Badlcnf.mli
  compile -c Badlcnf.mli
  malformed_lcnf_case "Expected root or dep, got rot" \
    "$ret" '(decl "other" rot () "tobj" (noloc) default (code (unreach)))'
  malformed_lcnf_case 'Expected a decimal UInt8 in [0, 255], got 300' \
    '(code (let 1 "i" "UInt8" (u8 300) (ret 0)))'
  malformed_lcnf_case "Expected a decimal variable, got 0x1" \
    '(code (ret 0x1))'
  malformed_lcnf_case "Expected a quoted decimal number" \
    '(code (let 1 "i" "tobj" (nat "-42") (ret 1)))'
  malformed_lcnf_case "Literal of type obj bound to variable 1 of type UInt64" \
    '(code (let 1 "i" "UInt64" (nat "1") (ret 0)))'
  malformed_lcnf_case "Literal of type UInt32 bound to variable 1 of type \
UInt8" '(code (let 1 "i" "UInt8" (u32 70000) (ret 0)))'
  malformed_lcnf_case "Application of closure 0 to no arguments" \
    '(code (let 1 "r" "tobj" (ap 0) (ret 1)))'
  malformed_lcnf_case "Unknown escape in a string" \
    '(code (let 1 "s" "tobj" (str "a\q") (ret 1)))'
  malformed_lcnf_case "Variable 0 is bound twice in this declaration" \
    '(code (let 0 "e" "tobj" (erased) (ret 0)))'
  malformed_lcnf_case "Type T is given twice" "$ret" \
    '(inductive "T" (ctor "T.c" 0 0 0 0 (scalars)))'
  malformed_lcnf_case "init-order names nonesuch, which is not declared" \
    "$ret" '(init-order "nonesuch")'
  malformed_lcnf_case "Expected a decimal tag in [0, 243], got 300" \
    '(code (let 1 "v" "tobj" (object 300 0) (ret 1)))'
  malformed_lcnf_case "Constructor T.a has 0 object fields; got 1" \
    '(code (let 1 "v" "tobj" (mk "T.a" 0) (ret 1)))'
  malformed_lcnf_case "T.b has no scalar of type UInt8 at byte 700" \
    '(code (let 1 "v" "obj" (mk "T.b" 0) (sset 1 1 700 0 "UInt8" (ret 1))))'
  malformed_lcnf_case "sset of T.b with base 0; expected 1" \
    '(code (let 1 "v" "obj" (mk "T.b" 0) (sset 1 0 0 0 "UInt8" (ret 1))))'
  malformed_lcnf_case "sproj of T.b with base 77; expected 1" \
    '(code (let 1 "v" "obj" (mk "T.b" 0)
      (let 2 "s" "UInt8" (sproj 77 0 1) (ret 0))))'
  malformed_lcnf_case "Constructor W.mk of type W has scalar fields and 255 \
object fields; at most 254 object fields are supported" "$ret" \
    '(inductive "W" (ctor "W.mk" 0 255 0 1 (scalars (0 "UInt8"))))'
  malformed_lcnf_case "Call to test expects 1 argument, got 2" \
    '(code (let 1 "v" "tobj" (fap "test" 0 0) (ret 1)))'
  malformed_lcnf_case "Partial application of test to 1 argument" \
    '(code (let 1 "v" "tobj" (pap "test" 0) (ret 1)))'
  malformed_lcnf_case "Second alternative for T.a in this match" \
    '(code (cases 0 "T" (alt "T.a" (ret 0)) (alt "T.a" (ret 0))))'
  malformed_lcnf_case "Alternative T.c is a constructor of U, not of T" \
    '(code (cases 0 "T" (alt "T.c" (ret 0))))' \
    '(inductive "U" (ctor "T.c" 0 0 0 0 (scalars)))'
  malformed_lcnf_case "Second default in this match" \
    '(code (cases 0 "T" (default (ret 0)) (default (ret 0))))'
  malformed_lcnf_case "Unknown type Typo: not in the file" \
    '(code (cases 0 "Typo" (alt "T.a" (ret 0))))'
  malformed_lcnf_case "Unknown constructor T.z: no type of the file has it" \
    '(code (let 1 "v" "tobj" (mk "T.z") (ret 1)))'
  malformed_lcnf_case \
    "The initialiser act must take one parameter (the IO world); it has 2" \
    "$ret" '(decl "act" dep ((0 "a" "tobj")(1 "b" "tobj")) "tobj" (noloc)
 default (code (ret 0)))
(decl "x" dep () "tobj" (noloc) default (init "act"))'
}

# A function with more parameters than OxCaml allows is rejected, with a
# message that names the function.
check_too_many_parameters() {
  local i params="" sum="0"
  for i in $(seq 1 130); do
    params="$params (x$i : Nat)"
    sum="$sum + x$i"
  done
  echo "@[noinline] def wide$params : Nat := $sum" > Wideparams.lean
  fails_with "declaration wide has 130 parameters; at most 126 are supported" \
    "${ocamlopt[@]}" "${flags[@]}" -c Wideparams.lean
}

# A constructor with scalar fields and more than 254 other fields is
# rejected, with a message that names the type. An OxCaml block cannot have
# that many fields before its scalar fields. A constructor with 254 other
# fields is compiled. The fields of a constructor that do not fit into one
# object are in an object that Lean names after the constructor, with the
# component spill. A constructor of that name is not taken for it.
check_wide_constructors() {
  local n i
  for n in 254 255; do
    {
      echo "structure Wide$n where"
      for i in $(seq 1 "$n"); do echo "  f$i : Nat"; done
      echo "  flag : Bool"
      echo "@[noinline] def wide$n (n : Nat) (b : Bool) : Wide$n :="
      printf '  { flag := b'
      for i in $(seq 1 "$n"); do printf ', f%d := n + %d' "$i" "$i"; done
      echo ' }'
      echo "def main : IO Unit := do"
      echo "  let w := wide$n 1 true"
      echo "  IO.println s!\"{w.f1} {w.f$n} {w.flag}\""
    } > "Wide$n.lean"
  done
  link Wide254.lean -o wide254.exe
  runs wide254.exe 0 '2 255 true\n'
  fails_with \
    "type Wide255 has scalar fields and more than 254 object fields" \
    "${ocamlopt[@]}" "${flags[@]}" -c Wide255.lean
  {
    echo 'set_option maxRecDepth 4096'
    echo 'set_option maxHeartbeats 2000000'
    echo 'inductive Nest where'
    printf '  | mk ('
    for i in $(seq 1 256); do printf 'n%d ' "$i"; done
    echo ': Nat)'
    echo '  | mk.spill (n : Nat)'
    printf '@[noinline] def build (n : Nat) := Nest.mk'
    for i in $(seq 1 256); do printf ' n'; done
    echo
    echo '@[noinline] def readLast : Nest → Nat'
    printf '  | .mk'
    for i in $(seq 1 255); do printf ' _'; done
    echo ' n => n'
    echo '  | Nest.mk.spill n => n + 1'
    echo 'def main : IO Unit :='
    printf '  IO.println s!"{readLast (build 42)} '
    echo '{readLast (Nest.mk.spill 7)}"'
  } > Spillname.lean
  link Spillname.lean -o spillname.exe
  runs spillname.exe 0 '42 8\n'
}

# With -lean-stub-missing-externs, a call to a primitive that the runtime
# lacks compiles. Warning 223 [lean-unsupported] reports it once for each
# declaration that calls the primitive: here [main] and the boxed version
# that Lean generates for the primitive. -warn-error +223 makes the warning
# an error. When run, the call fails with a message that names the
# function, the place where it is used and the option. The call is a
# constant subterm of [main], which stays in [main], so the message names
# [main] and not a closed term.
#
# In a module of Lean's libraries the call is not reported. The library
# module of the check is one that the user did not compile, as in
# check_missing_primitive.
#
# The option does not change a call to a C function of the program. The
# call is compiled as a call and is not reported, and the program runs as
# it does without the option.
check_stubbed_extern() {
  local log site
  local stub=("${flags[@]}" -lean-stub-missing-externs)
  local unsupported="Lean module Stubbed: unsupported; the program fails if \
it reaches this code: in"
  local reason="noSuchFunction is the primitive lean_no_such_function, which \
the OxCaml Lean runtime does not implement"
  cat > Stubbed.lean <<END
@[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
def main : IO Unit := IO.println (noSuchFunction 3)
END
  new_log compile.log
  if ! "${ocamlopt[@]}" "${stub[@]}" -c Stubbed.lean > "$log" 2>&1; then
    echo "  $check: ocamlopt -lean-stub-missing-externs -c Stubbed.lean" \
      "failed; see $PWD/$log"
    return 1
  fi
  for site in "noSuchFunction._boxed (Stubbed.lean:1)" \
      "main (Stubbed.lean:2)"; do
    if [ "$(grep -c -F -e "Warning 223 [lean-unsupported]: $unsupported \
$site: $reason" "$log")" != 1 ]; then
      echo "  $check: ocamlopt -lean-stub-missing-externs -c Stubbed.lean" \
        "did not print warning 223 once for $site; see $PWD/$log"
      return 1
    fi
  done
  link Stubbed.cmx -o stubbed.exe
  fails_with "lean_no_such_function, used in main (Stubbed.lean:2), is not \
implemented in the OxCaml Lean runtime; it was compiled with \
-lean-stub-missing-externs\")" ./stubbed.exe
  fails_with "Error (warning 223 [lean-unsupported]): $unsupported main \
(Stubbed.lean:2): $reason" \
    "${ocamlopt[@]}" "${stub[@]}" -warn-error +223 -c Stubbed.lean
  cat > Stubbedlibrary.lean <<END
@[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
@[noinline] def callMissing (n : Nat) : Nat := noSuchFunction n
END
  cat > Usesstubbed.lean <<END
import Stubbedlibrary
def main (args : List String) : IO Unit :=
  IO.println (if args.isEmpty then 0 else callMissing 3)
END
  run_in . "$lean" -o ../_lean/Stubbedlibrary.olean Stubbedlibrary.lean
  link -lean-stub-missing-externs -warn-error +223 Usesstubbed.lean \
    -o usesstubbed.exe
  runs usesstubbed.exe 0 '0\n'
  cat > Calledextern.lean <<END
@[extern "lcnf_test_add"] opaque add : UInt64 → UInt64 → UInt64
def main : IO Unit := IO.println (add 20 22)
END
  cat > calledextern_stubs.c <<END
#include <stdint.h>
uint64_t lcnf_test_add(uint64_t x, uint64_t y) { return x + y; }
END
  compile -lean-stub-missing-externs -warn-error +223 -c Calledextern.lean \
    calledextern_stubs.c
  link Calledextern.cmx calledextern_stubs.o -o calledextern.exe
  runs calledextern.exe 0 '42\n'
}

# Without -lean-stub-missing-externs, a call to a function of Lean's runtime
# that the OxCaml runtime lacks is an error in a module of the user. The
# error names the declaration that calls the function, and the function. In
# a module of Lean's libraries the call compiles, and nothing is printed. A
# program that imports the module links, and fails only if it runs the
# call. The library module of the check is one that the user did not
# compile: Lean finds it in the Lean directory. The argument of the call in
# the module of the user is not a constant, as in check_stubbed_extern.
check_missing_primitive() {
  local log
  cat > Missingprimitive.lean <<END
@[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
def main (args : List String) : IO Unit :=
  IO.println (noSuchFunction args.length)
END
  fails_with "in main (Missingprimitive.lean:2): noSuchFunction is the \
primitive lean_no_such_function, which the OxCaml Lean runtime does not \
implement" "${ocamlopt[@]}" "${flags[@]}" -c Missingprimitive.lean
  cat > Missinglibrary.lean <<END
@[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
@[noinline] def callMissing (n : Nat) : Nat := noSuchFunction n
END
  cat > Usesmissing.lean <<END
import Missinglibrary
def main (args : List String) : IO Unit :=
  IO.println (if args.isEmpty then 0 else callMissing 3)
END
  run_in . "$lean" -o ../_lean/Missinglibrary.olean Missinglibrary.lean
  new_log compile.log
  if ! "${ocamlopt[@]}" "${link_flags[@]}" Usesmissing.lean -o usesmissing.exe \
      > "$log" 2>&1 || [ -s "$log" ]; then
    echo "  $check: ocamlopt Usesmissing.lean failed or printed a" \
      "diagnostic; see $PWD/$log"
    return 1
  fi
  runs usesmissing.exe 0 '0\n'
  fails_with "lean_no_such_function, used in callMissing \
(Missinglibrary.lean:2), is not implemented in the OxCaml Lean runtime\")" \
    ./usesmissing.exe call
  # The backtrace of the failure lists the declarations of the program that
  # led to the call.
  fails_with 'Called from Usesmissing.main in file "Usesmissing.lean"' \
    env OCAMLRUNPARAM=b ./usesmissing.exe call
  # A constant is computed when its module is initialised. If its
  # computation runs the call, the program stops before [main], whether or
  # not it uses the constant. The message states when the call was reached.
  cat > Missingconstant.lean <<END
@[extern "lean_no_such_function"] opaque noSuchFunction : Unit → Nat
def missingConstant : Nat := noSuchFunction ()
END
  cat > Usesconstant.lean <<END
import Missingconstant
def main (args : List String) : IO Unit :=
  IO.println (if args.isEmpty then 0 else missingConstant)
END
  run_in . "$lean" -o ../_lean/Missingconstant.olean Missingconstant.lean
  link Usesconstant.lean -o usesconstant.exe
  fails_with "lean_no_such_function, used in missingConstant._closed_0 \
(Missingconstant.lean:2), is not implemented in the OxCaml Lean runtime; the \
call was reached before Lean_program.start, which in a Lean program is while \
its modules are initialised\")" \
    ./usesconstant.exe
  # A function that a module of Lean's own libraries declares is a primitive
  # of Lean's runtime, whatever its name. It is not taken for a C function
  # of the program, which the link would not find.
  cat > Llvmprimitive.lean <<END
import Lean.Compiler.IR.LLVMBindings
@[noinline] def count (ctx : Lean.LLVM.Context) (fn : Lean.LLVM.Value ctx) :
    BaseIO UInt64 := Lean.LLVM.countParams fn
def main : IO Unit := IO.println "hello"
END
  fails_with "in count (Llvmprimitive.lean:2): Lean.LLVM.countParams is the \
primitive llvm_count_params, which the OxCaml Lean runtime does not \
implement" "${ocamlopt[@]}" "${flags[@]}" -c Llvmprimitive.lean
  link -lean-stub-missing-externs -w -223 Llvmprimitive.lean \
    -o llvmprimitive.exe
  runs llvmprimitive.exe 0 'hello\n'
}

# With -lean-stub-missing-externs, code that cannot be compiled is reported
# by warning 223 [lean-unsupported]. The warning is printed by default, and
# -w and -warn-error control it as they control any other warning. A
# primitive that the runtime lacks is also reported where it is used as a
# closure. Lean does not generate such a use, since the closure of a
# primitive is that of its boxed version, so the file is written by hand.
check_unsupported_warning() {
  local log option
  local stub=("${flags[@]}" -lean-stub-missing-externs)
  local unsupported="Lean module Stubwarning: unsupported; the program fails \
if it reaches this code:"
  local message="$unsupported absent, for which Lean provided no code"
  : > Stubwarning.mli
  compile -c Stubwarning.mli
  cat > Stubwarning.lcnf <<END
(lcnf 9 "Stubwarning")
(decl "f" dep ((0 "a" "tobj")) "tobj" (noloc) default
 (code (let 1 "r" "tobj" (fap "absent" 0) (ret 1))))
(missing "absent")
(decl "g" dep ((0 "a" "tobj")) "obj" (noloc) default
 (code (let 1 "r" "obj" (pap "noSuchFunction") (ret 1))))
(decl "noSuchFunction" dep ((0 "a" "tobj")) "tobj" (noloc) default
 (extern "lean_no_such_function"))
END
  new_log compile.log
  if ! "${ocamlopt[@]}" "${stub[@]}" -c Stubwarning.lcnf > "$log" 2>&1 \
      || ! grep -q -F -e "Warning 223 [lean-unsupported]: $message" "$log" \
      || ! grep -q -F -e "Warning 223 [lean-unsupported]: $unsupported in g: \
noSuchFunction is the primitive lean_no_such_function, which the OxCaml Lean \
runtime does not implement" "$log"
  then
    echo "  $check: ocamlopt -lean-stub-missing-externs -c Stubwarning.lcnf" \
      "failed, or did not print the two warnings; see $PWD/$log"
    return 1
  fi
  for option in -223 -lean-unsupported; do
    new_log compile.log
    if ! "${ocamlopt[@]}" "${stub[@]}" -w "$option" -c Stubwarning.lcnf \
        > "$log" 2>&1 || [ -s "$log" ]; then
      echo "  $check: with -w $option, ocamlopt failed or printed a" \
        "diagnostic; see $PWD/$log"
      return 1
    fi
  done
  fails_with "Error (warning 223 [lean-unsupported]): $message" \
    "${ocamlopt[@]}" "${stub[@]}" -warn-error +223 -c Stubwarning.lcnf
}

# Two Lean modules compiled for the same pack can refer to each other, as
# OxCaml units can. The second module must be linked with the first, which
# has an initialiser. The modules are first compiled without -for-pack, so
# that the units of Lean's libraries that they need are not compiled for
# the pack. The first module can also be in a directory of -H.
check_packed_imports() {
  cat > Packedbase.lean <<END
initialize bias : Nat ← pure 7
@[noinline] def helper (n : Nat) : Nat := n * 2 + 1
def constant : Nat := 12345678901234567890
END
  cat > Packeduser.lean <<END
import Packedbase
def total (n : Nat) : Nat := helper n + constant + bias
END
  cat > packedclient.ml <<END
let () =
  print_endline
    Lean_types.Nat.(to_string (Packed.Packeduser.total (of_int 20)))
END
  compile -c Packedbase.lean Packeduser.lean
  compile -for-pack Packed -c Packedbase.lean
  compile -for-pack Packed -c Packeduser.lean
  compile -pack Packedbase.cmx Packeduser.cmx -o Packed.cmx
  compile unix.cmxa lean_runtime.cmxa ../_lean/lean_lib.cmxa Packed.cmx \
    packedclient.ml -o packedclient.exe
  runs packedclient.exe 0 '12345678901234567938\n'
  rm -rf packedhidden
  mkdir packedhidden
  rm Packedbase.cmi Packedbase.cmx Packedbase.o
  compile -for-pack Packed -c -o packedhidden/Packedbase.cmx \
    Packedbase.lean
  compile -for-pack Packed -H packedhidden -c Packeduser.lean
}

# A unit of the Lean directory, or the archive of the directory, that has
# lost one of its files is rebuilt, together with the units that depend on
# that unit. (Two compilations of a unit do not produce the same files, so
# the units compiled against the first ones cannot be linked with the
# second.) The check uses a Lean directory of its own, in which the unit was
# first compiled after another unit by the same command. An error that can
# be detected before anything is written leaves the earlier build of a
# module unchanged.
check_cache_repairs() {
  local rflags=(-O3 -lean "$lean")
  rm -rf repairs
  mkdir repairs
  cat > repairs/Repair.lean <<END
prelude
import Init.Data.Repr
def repaired (n : Nat) : String := (repr n).pretty
END
  cat > repairs/client.ml <<END
let () =
  Lean_program.start ();
  print_endline (Repair.repaired (Lean_types.Nat.of_int 7))
END
  compile_in repairs "${rflags[@]}" -c Repair.lean
  rm repairs/_lean/lean_lib.a repairs/_lean/Init__Core.o
  compile_in repairs "${rflags[@]}" -c Repair.lean
  if [ ! -f repairs/_lean/lean_lib.a ] \
      || [ ! -f repairs/_lean/Init__Core.o ]; then
    echo "  $check: a file removed from the Lean directory is not made again"
    return 1
  fi
  fails_with "must be named after its unit Repair" \
    "${in_dir[@]}" repairs "${ocamlopt[@]}" "${rflags[@]}" -c -o Other.cmx \
    Repair.lean
  compile_in repairs "${rflags[@]}" Repair.cmx client.ml -o repair.exe
  (cd repairs && runs repair.exe 0 '7\n')
}

# The units of Lean's libraries that a command compiles stay compiled when a
# later compilation of the same command fails. The next command would
# otherwise compile all of them again.
check_library_units_kept() {
  rm -rf kept
  mkdir kept
  cat > kept/Kept.lean <<END
prelude
import Init.Data.Repr
def kept (n : Nat) : String := (repr n).pretty
END
  echo 'let () = print_endline (1 + 1)' > kept/bad.ml
  fails_with "This expression has type int" \
    "${in_dir[@]}" kept "${ocamlopt[@]}" -O3 -lean "$lean" Kept.lean bad.ml \
    -o kept.exe
  if [ ! -f kept/_lean/Init__Prelude.cmx ]; then
    echo "  $check: the failure of bad.ml removed the .cmx files of the" \
      "units of Lean's libraries; see $PWD/kept/_lean"
    return 1
  fi
}

# Compiling a Lean module neither replaces nor removes a file that is beside
# its outputs and is not one of them, and leaves no other file there.
check_files_beside_outputs() {
  local files
  rm -rf beside
  mkdir beside
  echo 'def beside : Nat := 1' > beside/Beside.lean
  echo kept > beside/Beside.cmx.tmp
  compile -c beside/Beside.lean
  files=$(LC_ALL=C ls beside | tr '\n' ' ')
  if [ "$(cat beside/Beside.cmx.tmp 2> /dev/null)" != kept ] || [ "$files" != \
      "Beside.cmi Beside.cmx Beside.cmx.tmp Beside.lean Beside.o " ]; then
    echo "  $check: compiling beside/Beside.lean changed Beside.cmx.tmp, or" \
      "left a file that is not an output; see $PWD/beside"
    return 1
  fi
}

# The units of Lean's libraries are not compiled as members of the pack of
# -for-pack, so the option can be given to a command that has to compile
# them. The pack is then linked with these units.
check_for_pack() {
  rm -rf forpack
  mkdir forpack
  cat > forpack/Inpack.lean <<END
prelude
import Init.Data.Repr
def packed (n : Nat) : String := (repr n).pretty
END
  cat > forpack/client.ml <<END
let () =
  Lean_program.start ();
  print_endline (Pack.Inpack.packed (Lean_types.Nat.of_int 42))
END
  compile_in forpack -O3 -lean "$lean" -for-pack Pack -c Inpack.lean
  compile_in forpack -O3 -I _lean -pack Inpack.cmx -o Pack.cmx
  compile_in forpack -O3 -I _lean unix.cmxa lean_runtime.cmxa \
    _lean/lean_lib.cmxa Pack.cmx client.ml -o packed.exe
  (cd forpack && runs packed.exe 0 '42\n')
}

# The record of versions of a Lean directory identifies the compiler, so
# that a directory filled by another build of the compiler is rejected.
check_compiler_in_version_record() {
  rm -rf otherbuild
  mkdir -p otherbuild/_lean
  cp ../_lean/MADE-BY-OCAMLOPT otherbuild/_lean
  sed 's/^compiler .*/compiler 0123456789abcdef0123456789abcdef/' \
    ../_lean/VERSION > otherbuild/_lean/VERSION
  if cmp -s ../_lean/VERSION otherbuild/_lean/VERSION; then
    echo "  $check: ../_lean/VERSION does not record the compiler"
    return 1
  fi
  echo 'def x : Nat := 1' > otherbuild/Probe.lean
  fails_with "_lean/VERSION records" \
    "${in_dir[@]}" otherbuild "${ocamlopt[@]}" -O3 -lean "$lean" -c Probe.lean
}

# The module of a file is given by its path below -lean-root, whether the
# file and the root are given as relative or absolute paths. A file that is
# not below the root is rejected.
check_root_paths() {
  rm -rf rooted
  mkdir -p rooted/Deep
  echo 'def deep : Nat := 7' > rooted/Deep/Absolute.lean
  compile -lean-root rooted -c "$PWD/rooted/Deep/Absolute.lean"
  compile -lean-root "$PWD/rooted" -c rooted/Deep/Absolute.lean
  if [ ! -f rooted/Deep__Absolute.cmx ]; then
    echo "  $check: rooted/Deep/Absolute.lean is not the module Deep.Absolute"
    return 1
  fi
  fails_with "is not below the Lean root directory rooted/Deep" \
    "${ocamlopt[@]}" "${flags[@]}" -lean-root rooted/Deep -c repairs/Repair.lean
}

# Modes of compilation that the driver does not support for a Lean or LCNF
# file are rejected before anything is run or written.
check_unsupported_modes() {
  rm -f ../_lean/Unsupported.*
  echo 'def value : Nat := 123' > Unsupported.lean
  fails_with "Unsupported.lean: -i is not supported for Lean files" \
    "${ocamlopt[@]}" "${flags[@]}" -i -c Unsupported.lean
  fails_with "Unsupported.lean: -stop-after typing is not supported" \
    "${ocamlopt[@]}" "${flags[@]}" -stop-after typing -c Unsupported.lean
  fails_with "Unsupported.lean: Lean files cannot be compiled in classic" \
    "${ocamlopt[@]}" "${flags[@]}" -Oclassic -c Unsupported.lean
  if any_exists ../_lean/Unsupported.*; then
    echo "  $check: a refused compilation wrote into the Lean directory"
    return 1
  fi
  compile -c Unsupported.lean
  cp ../_lean/Unsupported.lcnf .
  fails_with "-stop-after typing is not supported for LCNF files" \
    "${ocamlopt[@]}" "${flags[@]}" -stop-after typing -c Unsupported.lcnf
}

# The options that change how the OxCaml files of a command are read do not
# apply to the interface that is generated for a Lean module, nor to the
# entry point that is generated for its [main]. Warnings about these files
# are not reported. -unboxed-types does not apply either: a type that the
# interface declares with one constructor that has one field is a block. Nor
# does -keywords: a name of the interface is not a keyword there.
#
# The language extensions of a command are those of all its files. A
# generated interface needs layouts for a type with a field that is stored
# unboxed, and small_numbers for float32 and float32_u. A command that
# disables one of the two is rejected before Lean runs, with an error that
# names the extension and what needs it. The interface would otherwise fail
# to compile.
check_options_of_generated_files() {
  local option
  echo 'def main : IO Unit := IO.println "generated"' > Genmain.lean
  compile -w +a -warn-error +a Genmain.lean -o genmain.exe
  runs genmain.exe 0 'generated\n'
  compile -nopervasives -c Genmain.lean
  compile -keywords 5.3+main -c Genmain.lean
  printf '%s\n' 'inductive Genswitch where | off | on (lit : Bool)' \
    'def genTwice (x : Float32) : Float32 := x + x' > Genext.lean
  compile -c Genext.lean
  rm Genext.cmi Genext.cmx Genext.o
  fails_with "can have a type with a field that is stored unboxed, for \
which OxCaml requires the language extension layouts" \
    "${ocamlopt[@]}" "${flags[@]}" -no-extension layouts -c Genext.lean
  fails_with "can have the types float32 and float32_u, for which OxCaml \
requires the language extension small_numbers" \
    "${ocamlopt[@]}" "${flags[@]}" -no-extension small_numbers -c Genext.lean
  for option in no_extensions upstream_compatible; do
    fails_with "for which OxCaml requires the language extension" \
      "${ocamlopt[@]}" "${flags[@]}" -extension-universe "$option" \
      -c Genext.lean
  done
  if [ -e Genext.cmi ] || [ -e Genext.cmx ]; then
    echo "  $check: a rejected command compiled Genext.lean"
    return 1
  fi
  for option in stable beta alpha; do
    compile -extension-universe "$option" -c Genext.lean
  done
  echo 'def genGreet (s : String) : String := s!"hi {s}"' > Genlib.lean
  echo 'type string = int' > genshadow.ml
  cat > genclient.ml <<END
let () =
  Lean_program.start ();
  print_endline (Genlib.gen_greet "ml")
END
  compile -c genshadow.ml
  compile -open Genshadow -pp 'sed s/val/value/' Genlib.lean genclient.ml \
    -o genclient.exe
  runs genclient.exe 0 'hi ml\n'
  printf '%s\n' 'inductive Gentree where' \
    '  | node (children : List Gentree)' \
    'def genLeaf : Gentree := .node []' > Gentree.lean
  cat > gentreeclient.ml <<END
let size (Gentree.Node children) = List.length children

let () =
  Lean_program.start ();
  Printf.printf "%d\n" (size Gentree.gen_leaf)
END
  compile -unboxed-types -c Gentree.lean
  link Gentree.cmx gentreeclient.ml -o gentree.exe
  runs gentree.exe 0 '0\n'
}

# Common mistakes are reported before Lean is run, or with a message that
# explains what to do. These are a Lean executable that does not exist, a
# Lean directory whose name cannot be passed to Lean, and a link that does
# not find the Lean directory. Spaces in the list of -lean-modules are
# accepted.
check_common_mistakes() {
  echo 'def main : IO Unit := IO.println "hello"' > Mistake.lean
  fails_with "the Lean executable no-such-lean was not found" \
    "${ocamlopt[@]}" -O3 -I ../_lean -lean-dir ../_lean -lean no-such-lean \
      -c Mistake.lean
  fails_with "the Lean executable no-such-lean was not found" \
    "${ocamlopt[@]}" -lean no-such-lean -lean-deps Mistake.lean
  rm -rf 'co:lon' elsewhere spaced_library
  mkdir 'co:lon' elsewhere
  fails_with "The Lean directory co:lon/_lean has a colon in its name" \
    "${ocamlopt[@]}" -O3 -lean "$lean" -lean-dir co:lon/_lean -c Mistake.lean
  compile -c Mistake.lean
  fails_with "give -lean-dir or -lean-library to the link as well" \
    "${in_dir[@]}" elsewhere "${ocamlopt[@]}" -O3 ../Mistake.cmx -o mistake.exe
  new_log make_library.log
  if ! "${ocamlopt[@]}" -lean "$lean" -lean-make-library spaced_library \
      -lean-modules "Init.Prelude, Init.Coe" > "$log" 2>&1; then
    echo "  $check: -lean-modules \"Init.Prelude, Init.Coe\" failed; see" \
      "$PWD/$log"
    return 1
  fi
}

# An option that does not apply to the command is rejected before anything
# is written. -lean-task-fibers is accepted by the link of a program whose
# Lean code is in an archive, as by any link.
check_options_that_do_not_apply() {
  echo 'def lateGreet (s : String) : String := s!"hi {s}"' > Late.lean
  rm -f Late.cmi Late.cmx Late.o ../_lean/Late.*
  fails_with "only apply when a program is linked" \
    "${ocamlopt[@]}" "${flags[@]}" -c -no-lean-task-fibers Late.lean
  fails_with "-as-parameter, -parameter and -as-argument-for are not" \
    "${ocamlopt[@]}" "${flags[@]}" -c -as-parameter Late.lean
  fails_with "-as-parameter, -parameter and -as-argument-for are not" \
    "${ocamlopt[@]}" "${flags[@]}" -c -parameter Nowhere Late.lean
  if any_exists Late.cmx ../_lean/Late.*; then
    echo "  $check: a rejected compilation wrote files"
    return 1
  fi
  rm -rf latelibrary
  fails_with "Lean files cannot be compiled in classic mode" \
    "${ocamlopt[@]}" -Oclassic -lean "$lean" -lean-make-library latelibrary \
      -lean-modules Init.Prelude
  if [ -e latelibrary ]; then
    echo "  $check: a rejected -lean-make-library created its directory"
    return 1
  fi
  cat > lateclient.ml <<END
let () =
  Lean_program.start ();
  print_endline (Late.late_greet "archive")
END
  compile -a Late.lean -o late.cmxa
  compile -lean-task-fibers unix.cmxa lean_runtime.cmxa \
    ../_lean/lean_lib.cmxa late.cmxa lateclient.ml -o late.exe
  if ! grep -q -a Xfiber_stack_size late.exe; then
    echo "  $check: -lean-task-fibers did not set the size of fiber stacks"
    return 1
  fi
  runs late.exe 0 'hi archive\n'
}

# A backend flag given on the command line applies to a Lean file whatever
# OCAMLPARAM sets, as do the defaults of these flags for Lean files.
check_backend_flags_of_command_line() {
  cat > Flagloop.lean <<'END'
@[noinline] def flagLoop (n a : Nat) : Nat :=
  match n with
  | 0 => a
  | n + 1 => flagLoop n (a + a)
END
  compile -c Flagloop.lean
  cp ../_lean/Flagloop.lcnf .
  compile -S -c Flagloop.lcnf
  mv Flagloop.s flagloop.default.s
  compile -S -no-align-loops -c Flagloop.lcnf
  mv Flagloop.s flagloop.given.s
  if cmp -s flagloop.default.s flagloop.given.s; then
    skip "-no-align-loops does not change the code of Flagloop.lcnf"
    return 0
  fi
  OCAMLPARAM=_,align-loops=1 compile -S -no-align-loops -c Flagloop.lcnf
  if ! cmp -s Flagloop.s flagloop.given.s; then
    echo "  $check: OCAMLPARAM replaced -no-align-loops for Flagloop.lcnf;" \
      "compare $PWD/Flagloop.s and $PWD/flagloop.given.s"
    return 1
  fi
  OCAMLPARAM=_,align-loops=0 compile -S -c Flagloop.lcnf
  if ! cmp -s Flagloop.s flagloop.default.s; then
    echo "  $check: OCAMLPARAM replaced the default of -align-loops for" \
      "Flagloop.lcnf; compare $PWD/Flagloop.s and $PWD/flagloop.default.s"
    return 1
  fi
}

# An LCNF file compiled without the directory of the Lean runtime in the
# search path is an error, and the message explains how to add the
# directory.
check_lcnf_without_runtime() {
  echo 'def value : Nat := 1' > Noruntime.lean
  compile -c Noruntime.lean
  cp ../_lean/Noruntime.lcnf .
  fails_with "Cannot find the Lean runtime" \
    "${ocamlopt[0]}" -O3 -c Noruntime.lcnf
}

# When linking, a unit compiled from Lean is looked up in the load path, as
# the linker does. The libraries that Lean code needs are placed before the
# OxCaml code that precedes the first such unit, so that this code can use
# them too.
check_link_lookup() {
  rm -rf lookup
  mkdir lookup
  echo 'def main : IO Unit := IO.println "looked up"' > lookup/Lookup.lean
  compile -c lookup/Lookup.lean
  echo 'let () = ignore (Lean_types.Nat.of_int 1)' > early.ml
  link -I lookup early.ml Lookup.cmx -o lookup.exe
  runs lookup.exe 0 'looked up\n'
  # Likewise when the current directory is not searched.
  link -nocwd -I lookup Lookup.cmx -o lookup_nocwd.exe
  runs lookup_nocwd.exe 0 'looked up\n'
  # The entry point is compiled against the interface beside the unit, not
  # against one of the same name in the current directory.
  rm -rf lookup_cwd
  mkdir lookup_cwd
  echo 'val unrelated : int' > lookup_cwd/Lookup.mli
  compile_in lookup_cwd -c Lookup.mli
  compile_in lookup_cwd -O3 -I ../../_lean -lean-dir ../../_lean -lean "$lean" \
    ${libs[@]+"${libs[@]}"} ../lookup/Lookup.cmx -o lookup_entry.exe
  (cd lookup_cwd && runs lookup_entry.exe 0 'looked up\n')
  # Likewise, an interface in a directory given by OCAMLPARAM is not used.
  (cd lookup_cwd && OCAMLPARAM=I=.,_ "${ocamlopt[@]}" -O3 -I ../../_lean \
    -lean-dir ../../_lean -lean "$lean" ${libs[@]+"${libs[@]}"} \
    ../lookup/Lookup.cmx \
    -o lookup_param.exe) > lookup_param.log 2>&1 || {
    echo "  $check: linking with OCAMLPARAM=I=. failed; see" \
      "$PWD/lookup_param.log"
    return 1
  }
  (cd lookup_cwd && runs lookup_param.exe 0 'looked up\n')
}

# The two initialisers that a single use of a macro declares with
# [initialize] run in the order in which the macro declares them, as in Lean
# (which prints first, second, main).
check_macro_initialisers() {
  cat > Bothinits.lean <<'END'
macro "makeBoth" : command => `(
    initialize IO.println "first"
    initialize IO.println "second")
makeBoth
def main : IO Unit := IO.println "main"
END
  compile -c Bothinits.lean
  link Bothinits.cmx -o bothinits.exe
  runs bothinits.exe 0 'first\nsecond\nmain\n'
}

# Lean runs the initialisers of a module in the order in which it compiled
# their declarations, which it does not store. It stores the order in which
# the initialisers of each attribute, [init] and [builtin_init], were given
# it. A module with initialisers of both attributes is rejected, since
# nothing orders two of them with certainty: a macro can make Lean compile
# its arguments in another order than that of the source (Lean prints 42
# for the first program). A module is also rejected if the positions of two
# initialisers of one attribute contradict the stored order, or if Lean
# declared two initialisers as one group of declarations that refer to each
# other, which it compiles together.
check_initialiser_order() {
  cat > Reverse.lean <<'END'
macro "later " a:command " after " b:command : command =>
  `($b:command $a:command)
initialize counter : IO.Ref Nat ← IO.mkRef 0
later builtin_initialize counter.modify (fun n => n * 2)
  after initialize counter.set 21
def main : IO Unit := do IO.println (← counter.get)
END
  fails_with "Lean does not record the order in which it compiled two such \
initialisers" "${ocamlopt[@]}" "${flags[@]}" -c Reverse.lean
  cat > Twokinds.lean <<'END'
initialize IO.println "regular"
builtin_initialize IO.println "builtin"
def main : IO Unit := IO.println "main"
END
  fails_with "the initialisers initFn (at line 2, column 0) and initFn (at \
line 1, column 0): the first has the attribute [builtin_init]" \
    "${ocamlopt[@]}" "${flags[@]}" -c Twokinds.lean
  cat > Lateinit.lean <<'END'
def first : IO Unit := IO.println "first"
def second : IO Unit := IO.println "second"
attribute [init] second
attribute [init] first
def main : IO Unit := IO.println "main"
END
  fails_with "the initialisers second (at line 2, column 0) and first (at \
line 1, column 0): Lean gave the first its attribute before the second" \
    "${ocamlopt[@]}" "${flags[@]}" -c Lateinit.lean
  cat > Mutualinit.lean <<'END'
mutual
@[init] def first : IO Unit := do IO.println "first"; second
@[init] def second : IO Unit := IO.println "second"
end
def main : IO Unit := IO.println "main"
END
  fails_with "for the declarations of a mutual block" \
    "${ocamlopt[@]}" "${flags[@]}" -c Mutualinit.lean
  # Lean compiles the two declarations together, and runs second, then
  # first.
  cat > Groupinit.lean <<'END'
initialize log : IO.Ref (Array String) ← IO.mkRef #[]
mutual
@[init] partial def first : IO Unit := do
  log.modify (·.push "first")
  if (← log.get).size > 100 then second
@[init] partial def second : IO Unit := do
  log.modify (·.push "second")
  if (← log.get).size > 100 then first
end
def main : IO Unit := do IO.println (← log.get)
END
  fails_with "the initialisers first (at line 3, column 0) and second (at \
line 6, column 0): Lean declared the two as one group" \
    "${ocamlopt[@]}" "${flags[@]}" -c Groupinit.lean
}

# Lean calls the external function of a declaration that an [attribute]
# command marks [extern] after the declaration (Lean prints -3.250000 for
# the first two programs). It stored the declaration as it was before: with
# its code, with another external function, or with its initialiser. That is
# not what it runs, so the declaration is rejected.
check_attributes_added_later() {
  cat > Lateextern.lean <<'END'
@[noinline] opaque transform (x : Float) : Float := x
attribute [extern "lean_float_negate"] transform
def main : IO Unit := IO.println (transform 3.25)
END
  fails_with "declaration transform: the attribute [extern] was added after" \
    "${ocamlopt[@]}" "${flags[@]}" -c Lateextern.lean
  cat > Twoexterns.lean <<'END'
@[extern "fabs"] opaque transform (x : Float) : Float
attribute [extern "lean_float_negate"] transform
def main : IO Unit := IO.println (transform 3.25)
END
  fails_with "declaration transform: the attribute [extern] was added after \
the declaration, which was external already" \
    "${ocamlopt[@]}" "${flags[@]}" -c Twoexterns.lean
  cat > Initextern.lean <<'END'
initialize start : Float ← pure 3.25
attribute [extern "lean_float_negate"] start
def main : IO Unit := IO.println "main"
END
  fails_with "declaration start: the declaration has the attribute \
[extern] and an initialiser" "${ocamlopt[@]}" "${flags[@]}" -c Initextern.lean
  # Lean stored the signature of the declaration before the attribute, and
  # prints 5.
  cat > Latetagged.lean <<'END'
@[extern "lean_nat_add"] opaque sum : Nat → Nat → Nat
attribute [tagged_return] sum
def main : IO Unit := IO.println (sum 2 3)
END
  fails_with "the attribute [tagged_return] was added after the \
declaration of sum" "${ocamlopt[@]}" "${flags[@]}" -c Latetagged.lean
}

# Lean runs the initialiser of a constant that also has an external
# function, and calls the external function at each use: it prints mk runs,
# then 7. The result of the initialiser is not what a use reads, so the
# declaration is rejected.
check_external_initialiser() {
  cat > Externinit.lean <<'END'
def mk : IO Nat := do IO.println "mk runs"; pure 42
@[extern c inline "lean_box(7)", init mk] opaque x : Nat
def main : IO Unit := IO.println x
END
  fails_with "declaration x: the declaration has the attribute [extern] and \
an initialiser" "${ocamlopt[@]}" "${flags[@]}" -c Externinit.lean
  cat > Externlate.lean <<'END'
def mk : IO Nat := do IO.println "mk runs"; pure 42
@[extern c inline "lean_box(7)"] opaque x : Nat
attribute [init mk] x
def main : IO Unit := IO.println x
END
  fails_with "declaration x: the declaration has the attribute [extern] and \
an initialiser" "${ocamlopt[@]}" "${flags[@]}" -c Externlate.lean
}

# Under the internal option compiler.postponeCompile, Lean gives a
# declaration its attributes and compiles it later, here when it compiles
# main, which refers to it. It runs the initialisers in the order in which
# it compiled them, and prints #[second, first] for the first program. It
# stores which declarations it postponed, and not when it compiled them, so
# a module with several initialisers is rejected if one of them was
# postponed. An only initialiser has no order: Lean prints first, then main,
# for the second program.
check_postponed_initialiser() {
  cat > Postponed.lean <<'END'
module
public import Init
initialize history : IO.Ref (Array String) ← IO.mkRef #[]
set_option compiler.postponeCompile true in
@[noinline, init] def first : IO Unit := history.modify (·.push "first")
@[noinline, init] def second : IO Unit := history.modify (·.push "second")
public def main (args : List String) : IO Unit := do
  if args.length > 1 then first
  IO.println (← history.get)
END
  fails_with "the initialiser first (at line 5, column 0) and the other \
initialisers of the module: Lean postponed the compilation" \
    "${ocamlopt[@]}" "${flags[@]}" -c Postponed.lean
  cat > Postponedone.lean <<'END'
module
public import Init
set_option compiler.postponeCompile true in
@[noinline, init] def first : IO Unit := IO.println "first"
public def main (args : List String) : IO Unit := do
  if args.length > 1 then first
  IO.println "main"
END
  compile -c Postponedone.lean
  link Postponedone.cmx -o postponedone.exe
  runs postponedone.exe 0 'first\nmain\n'
}

# A module imported with [meta import] is needed only to compile the
# importing module. A program built from the importing module does not
# contain the imported one and does not run its initialisers, as in Lean
# (which prints hello). (This is not yet so when a [meta def] of the
# importing module refers to the imported one, since the unit then needs
# it.)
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
  compile -c Metadep.lean
  compile -c Metamain.lean
  if grep -qx Metadep ../_lean/Metamain.lean-deps; then
    echo "  $check: Metamain.lean-deps lists Metadep, which it only" \
      "meta-imports"
    return 1
  fi
  link Metamain.cmx -o metamain.exe
  runs metamain.exe 0 'hello\n'
}

# [runtimeExports] in LcnfExport/ExportModule.lean lists exactly those
# functions of [Lean_runtime] whose name is one under which a declaration of
# Lean's libraries is exported ([@[export name]]). For these functions, the
# runtime is called instead of the Lean declaration.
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
    > exportnames.out
  sort -u exportnames.out > exported.names
  echo 'include Lean_runtime' > runtime_interface.ml
  "${ocamlopt[@]}" -i runtime_interface.ml > runtime_interface.txt
  grep -oE '^(val|external) lean_[a-z0-9_]*' runtime_interface.txt \
    | awk '{ print $2 }' | sort -u > runtime.names
  comm -12 exported.names runtime.names > expected.names
  sed -n '/^def runtimeExports/,/]$/p' \
    "$root/lean/tools/LcnfExport/ExportModule.lean" \
    | grep -o '"lean_[a-z0-9_]*"' | tr -d '"' | sort > listed.names
  if ! diff expected.names listed.names > runtime_exports.diff; then
    echo "  $check: runtimeExports in LcnfExport/ExportModule.lean is not" \
      "the set of exported names that Lean_runtime defines; see" \
      "$PWD/runtime_exports.diff"
    return 1
  fi
}

# Every function that a module of Init, Std, Lean or Lake declares with
# [@[extern "name"]] is exported as a function of Lean's own libraries,
# (extern "name" lean), which the compiler takes for a primitive of Lean's
# runtime whatever its name. A function exported as (extern "name") is taken
# for a C function of the program unless its name is that of a primitive.
#
# The Lean program applies the exporter's own functions. It prints the form
# that the exporter writes for each such function that its module exports,
# and the name of each module of the four libraries that the exporter does
# not recognise as one of Lean's own. The second part covers the functions
# that a module does not export, such as the one that Lake declares.
# Finding fewer than 500 functions (there are about 1,100) is reported too,
# so that a change in Lean's attributes does not make the check vacuous.
check_externs_of_lean_libraries() {
  local count
  echo 'def main : IO Unit := pure ()' > Externsfirst.lean
  # The exporter's modules are compiled into the Lean directory.
  compile -c Externsfirst.lean
  cat > Externforms.lean <<'END'
import LcnfExport.ToSexp
import Lean
open Lean
def main : IO Unit := do
  initSearchPath (← findSysroot)
  let roots := #[`Init, `Std, `Lean, `Lake].map fun m => { module := m }
  let env ← importModules roots {}
  for idx in [0:env.header.moduleNames.size] do
    let module := env.header.moduleNames[idx]!
    let lean ← LcnfExport.inLeanLibrary module
    if !lean then IO.println s!"not one of Lean's own modules: {module}"
    for (declaration, data) in externAttr.ext.getModuleEntries env idx do
      if (getExternEntryFor data `c) matches some (.standard ..) then
        let form := (LcnfExport.externName data lean).render
        IO.println s!"{form.trimAscii} {module} {declaration}"
END
  PATH="$(dirname "$lean"):$PATH" LEAN_PATH=../_lean \
    "$lean" --run Externforms.lean > externforms.out
  count=$(wc -l < externforms.out)
  if [ "$count" -lt 500 ]; then
    echo "  $check: found only $count functions declared with @[extern] in" \
      "Init, Std, Lean and Lake; see $PWD/externforms.out"
    return 1
  fi
  if grep -v -E '^\(extern "[^"]*" lean\) ' externforms.out \
      > externforms.problems; then
    echo "  $check: $(wc -l < externforms.problems) modules or functions of" \
      "Init, Std, Lean and Lake are not exported as those of Lean's own" \
      "libraries; see $PWD/externforms.problems"
    return 1
  fi
}

# The sources of the runtime are installed with the licence to which their
# headers refer.
check_installed_licence() {
  local dir
  dir=$("${ocamlopt[0]}" -where)/lean_runtime
  if [ ! -f "$dir/LICENSE" ]; then
    echo "  $check: $dir has no file LICENSE, to which the sources of the" \
      "runtime installed there refer"
    return 1
  fi
}

# A module whose unit cannot be an OxCaml unit is rejected, with a message
# that names the module and the unit and explains what to do.
check_unit_names() {
  echo 'def x : Nat := 1' > Lean_probe.lean
  fails_with "unit Lean_probe, a name reserved for OxCaml's libraries" \
    "${ocamlopt[@]}" "${flags[@]}" -c Lean_probe.lean
  echo 'def x : Nat := 1' > _probe.lean
  fails_with "module _probe maps to the OxCaml unit _probe; expected" \
    "${ocamlopt[@]}" "${flags[@]}" -c _probe.lean
  # A file whose path is not the name of a module is rejected before Lean is
  # run, with a message that names the component at fault.
  echo 'def x : Nat := 1' > hello-world.lean
  fails_with 'which "hello-world" does not' \
    "${ocamlopt[@]}" "${flags[@]}" -c hello-world.lean
  echo 'def x : Nat := 1' > Probe.Test.lean
  fails_with 'which "Probe.Test" does not' \
    "${ocamlopt[@]}" "${flags[@]}" -c Probe.Test.lean
  # The files of a module named after a root of Lean's own libraries would
  # hide those libraries from Lean in the Lean directory. Such a module is
  # rejected before anything is written there.
  echo 'def x : Nat := 1' > Std.lean
  # Std.lean would hide Lean's library Std from the checks that follow.
  trap 'rm -f Std.lean ../_lean/Std.olean ../_lean/Std.lean-user' EXIT
  fails_with "also start with Std" "${ocamlopt[@]}" "${flags[@]}" -c Std.lean
  if [ -e ../_lean/Std.olean ]; then
    echo "  $check: the files of the module Std are in the Lean directory"
    return 1
  fi
}

# A component of the name of a module is a string, even one made only of
# digits. A module is rejected if a component of its name is not an
# identifier, or would allow another module to have the same unit. The
# message names the module and the unit, and explains what to do. Two
# modules whose names differ only in the case of their first letter have
# the same unit. The second to be compiled is rejected, with a message that
# names both.
check_module_names() {
  rm -rf named
  mkdir -p named/Year named/Left__Right
  echo 'def Year.number : Nat := 2022' > named/Year/2022.lean
  printf '%s\n' 'import Year.«2022»' \
    'def Year.text : String := s!"year {Year.number}"' > named/Year/Text.lean
  printf '%s\n' 'import Year.Text' \
    'def main : IO Unit := IO.println Year.text' > named/Year/Print.lean
  link -lean-root named named/Year/2022.lean named/Year/Text.lean \
    named/Year/Print.lean -o year.exe
  runs year.exe 0 'year 2022\n'
  echo 'def x : Nat := 1' > named/Left__Right/Inner.lean
  echo 'def x : Nat := 1' > named/Trailing_.lean
  echo 'def x : Nat := 1' > named/Odd-name.lean
  rm -f ../_lean/Left__Right__Inner.lean-user ../_lean/Trailing_.lean-user
  fails_with "module Left__Right.Inner maps to the OxCaml unit \
Left__Right__Inner, which could also be the unit of another module" \
    "${ocamlopt[@]}" "${flags[@]}" -lean-root named \
    -c named/Left__Right/Inner.lean
  fails_with "expected no component that starts or ends with an underscore" \
    "${ocamlopt[@]}" "${flags[@]}" -lean-root named -c named/Trailing_.lean
  # Such a unit could be that of a module of Lean's libraries, which a
  # record in the Lean directory would turn into a module of the user.
  if [ -e ../_lean/Left__Right__Inner.lean-user ] \
      || [ -e ../_lean/Trailing_.lean-user ]; then
    echo "  $check: a rejected module has a record in the Lean directory"
    return 1
  fi
  fails_with "module Odd-name maps to the OxCaml unit Odd-name; expected" \
    "${ocamlopt[@]}" "${flags[@]}" -lean-root named -c named/Odd-name.lean
  echo '@[noinline] def x (n : Nat) : Nat := n + 1' > Twin.lean
  compile -c Twin.lean
  # On a file system that ignores the case of letters, these are one file.
  local one_file=
  if [ -e twin.lean ]; then one_file=1; fi
  echo 'def x : Nat := 2' > twin.lean
  fails_with "the Lean modules twin and Twin both map to the OxCaml unit \
Twin, and ../_lean/Twin.mli is the interface generated for Twin" \
    "${ocamlopt[@]}" "${flags[@]}" -c twin.lean
  if [ -n "$one_file" ]; then
    skip "the import of a module after the rejection of one whose name" \
      "differs only in case, since the file system ignores case"
    return
  fi
  # The rejected module leaves the record of the first one as it was, so
  # the first one can still be imported.
  printf '%s\n' 'import Twin' 'def twice (n : Nat) : Nat := x (x n)' \
    > Twinuser.lean
  compile -c Twinuser.lean
}

# A program can declare a name that a module of Lean's library declares, if
# it does not import that module. The exporter loads no more of Lean's
# library than the program imports.
check_names_of_lean_modules() {
  cat > Ownjson.lean <<'END'
inductive Lean.Json where
  | null
  | num (n : Nat)

def Lean.Json.show : Lean.Json → String
  | .null => "null"
  | .num n => toString n

def main : IO Unit := IO.println (Lean.Json.num 3).show
END
  link Ownjson.lean -o ownjson.exe
  runs ownjson.exe 0 '3\n'
}

# Compiling a module does not run its initialisers, as with Lean's own
# compiler. The program runs them.
check_export_runs_nothing() {
  rm -f note.txt
  printf '%s\n' 'initialize IO.FS.writeFile "note.txt" "initialised"' \
    'def main : IO Unit := IO.println "start"' > Initprobe.lean
  compile -c Initprobe.lean
  if [ -e note.txt ]; then
    echo "  $check: compiling Initprobe.lean ran its initialiser"
    return 1
  fi
  link Initprobe.cmx -o initprobe.exe
  runs initprobe.exe 0 'start\n'
  if [ "$(cat note.txt)" != initialised ]; then
    echo "  $check: initprobe.exe did not run its initialiser"
    return 1
  fi
}

# For a file under [module] (Lean's module system), Lean writes four more
# files beside the .olean file, which are needed by any module that imports
# it. These files are kept in the cache. With -lean-library, they are
# outputs declared by -lean-module.
check_module_files() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local extension
  printf '%s\n' module prelude 'public import Init.Data.Repr' \
    'public def square (n : Nat) : Nat := n * n + 1' > Modone.lean
  printf '%s\n' module prelude 'public import Modone' \
    'public import Init.Data.Repr' \
    'public def message : String := Std.Format.pretty (repr [square 3])' \
    > Modtwo.lean
  echo 'let () = Lean_program.start (); print_endline Modtwo.message' \
    > modmain.ml
  compile -c Modone.lean Modtwo.lean
  link Modone.cmx Modtwo.cmx modmain.ml -o modcache.exe
  runs modcache.exe 0 '[10]\n'
  make_test_library
  rm -rf libmod
  mkdir -p libmod/a libmod/b
  cp Modone.lean libmod/a/
  cp Modtwo.lean libmod/b/
  cp modmain.ml libmod/
  fails_with "Give -lean-module" \
    "${in_dir[@]}" libmod "${ocamlopt[@]}" "${lflags[@]}" -c a/Modone.lean
  compile_in libmod "${lflags[@]}" -lean-module -c a/Modone.lean
  compile_in libmod "${lflags[@]}" -lean-module -I a -c b/Modtwo.lean
  compile_in libmod "${lflags[@]}" -I b -c modmain.ml
  compile_in libmod "${lflags[@]}" ${libs[@]+"${libs[@]}"} a/Modone.cmx \
    b/Modtwo.cmx modmain.cmx \
    -o ../modlib.exe
  if [ "$(files_below libmod/b)" != "$( { module_files Modtwo Modtwo
      for extension in olean.server olean.private ir ir.sig; do
        echo "Modtwo.$extension"
      done; } | sort)" ]; then
    echo "  $check: compiling a module under module wrote files other than" \
      "its outputs: see $PWD/libmod/b"
    return 1
  fi
  runs modlib.exe 0 '[10]\n'
  printf '%s\n' prelude 'import Init.Data.Repr' 'def plain : Nat := 1' \
    > libmod/Plain.lean
  fails_with "the file does not start with module" \
    "${in_dir[@]}" libmod "${ocamlopt[@]}" "${lflags[@]}" \
    -lean-module -c Plain.lean
}

# An interface whose first line merely resembles that of a generated
# interface is treated as hand-written, and rejected.
check_lookalike_interface() {
  echo 'def myValue : Bool := true' > Lookalike.lean
  printf '%s\n' \
    '(* The Lean module Lookalike is maintained by our project. *)' \
    'val my_value : bool' > Lookalike.mli
  cp Lookalike.mli lookalike.expected
  fails_with "Lookalike.mli for this Lean module" \
    "${ocamlopt[@]}" "${flags[@]}" -c Lookalike.lean
  if ! cmp -s Lookalike.mli lookalike.expected; then
    echo "  $check: Lookalike.mli was changed"
    return 1
  fi
  rm Lookalike.mli
}

# A unit compiled from Lean whose record is missing is not linked as if it
# were an OxCaml unit (without its libraries and its main). A unit is
# recognised as compiled from Lean only by its .cmx file, which imports
# Lean_from_lcnf. Files with the names of those of a Lean module do not make
# an OxCaml unit into a Lean one.
check_missing_record() {
  local lflags=(-O3 -lean "$lean" -lean-library checks_lean_library)
  echo 'def main : IO Unit := IO.println "recorded"' > Missrec.lean
  compile -c Missrec.lean
  rm ../_lean/Missrec.lean-user ../_lean/Missrec.lcnf \
    ../_lean/Missrec.lean-deps
  fails_with "Missrec.lean-user, the record of how it was compiled, is" \
    "${ocamlopt[@]}" "${link_flags[@]}" Missrec.cmx -o missrec.exe
  echo 'let () = print_endline "plain"' > Plainrec.ml
  : > ../_lean/Plainrec.lean-user
  : > ../_lean/Plainrec.lean-deps
  : > ../_lean/Plainrec.olean
  link Plainrec.ml -o plainrec.exe
  rm ../_lean/Plainrec.lean-user ../_lean/Plainrec.lean-deps \
    ../_lean/Plainrec.olean
  runs plainrec.exe 0 'plain\n'
  make_test_library
  rm -rf libmiss
  mkdir -p libmiss/only
  printf 'prelude\nimport Init.Data.Repr\ndef missing : Nat := 1\n' \
    > libmiss/Libmiss.lean
  compile_in . "${lflags[@]}" -c libmiss/Libmiss.lean
  cp libmiss/Libmiss.cmx libmiss/Libmiss.o libmiss/only
  fails_with "Libmiss.lean-user, the record of how it was compiled, is" \
    "${ocamlopt[@]}" "${lflags[@]}" ${libs[@]+"${libs[@]}"} \
    libmiss/only/Libmiss.cmx -o libmiss.exe
  echo 'let () = print_endline "plain"' > libmiss/Plainlib.ml
  : > libmiss/Plainlib.lean-user
  : > libmiss/Plainlib.lean-deps
  compile_in libmiss -O3 -lean "$lean" -lean-library ../checks_lean_library \
    ${libs[@]+"${libs[@]}"} Plainlib.ml -o plainlib.exe
  (cd libmiss && runs plainlib.exe 0 'plain\n')
}

# A module compiled in two directories of the search path is not imported,
# since Lean and OxCaml might each choose a different one of the two.
check_library_duplicates() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local dir
  make_test_library
  rm -rf libdup
  mkdir -p libdup/dupi libdup/dupo
  for dir in dupi dupo; do
    printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' \
      > "libdup/$dir/Dupa.lean"
    compile_in libdup "${lflags[@]}" -c "$dir/Dupa.lean"
  done
  printf 'prelude\nimport Dupa\ndef two : Nat := one + 1\n' \
    > libdup/dupo/Dupb.lean
  fails_with "which is compiled in both dupo and dupi" \
    "${in_dir[@]}" libdup "${ocamlopt[@]}" "${lflags[@]}" -I dupi \
    -c dupo/Dupb.lean
  # A directory given by OCAMLPARAM is searched as one given by -I is.
  fails_with "which is compiled in both dupo and dupi" \
    "${in_dir[@]}" libdup env OCAMLPARAM=I=dupi,_ \
      "${ocamlopt[@]}" "${lflags[@]}" -c dupo/Dupb.lean
}

# With -lean-library but without -lean-module, a file with the name of one
# that Lean writes for a file under [module] is not an output of the
# command. It is neither removed nor replaced, even when the compilation
# fails.
check_undeclared_companions() {
  local lflags=(-O3 -lean "$lean" -lean-library checks_lean_library)
  make_test_library
  rm -rf libcomp
  mkdir libcomp
  echo original > libcomp/Comp.ir
  printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := "x"\n' \
    > libcomp/Comp.lean
  fails_with "libcomp/Comp.ir already exists" \
    "${ocamlopt[@]}" "${lflags[@]}" -c libcomp/Comp.lean
  printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := 1\n' \
    > libcomp/Comp.lean
  fails_with "libcomp/Comp.ir already exists" \
    "${ocamlopt[@]}" "${lflags[@]}" -c libcomp/Comp.lean
  if [ "$(cat libcomp/Comp.ir)" != original ]; then
    echo "  $check: libcomp/Comp.ir, not an output, was changed"
    return 1
  fi
  rm libcomp/Comp.ir
  compile_in . "${lflags[@]}" -c libcomp/Comp.lean
}

# The directories added to the search path by the compilation of one file of
# a command are not searched for the next file. A directory named twice is
# searched once. The check for modules compiled twice also covers the
# current directory, which OxCaml searches too.
check_search_scope() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local dir
  make_test_library
  rm -rf libscope
  mkdir -p libscope/other libscope/sub
  printf 'prelude\nimport Init.Data.Repr\ndef a : Nat := 1\n' \
    > libscope/Scopea.lean
  printf 'prelude\nimport Init.Data.Repr\ndef n : Nat := 2\n' \
    > libscope/other/Scopen.lean
  compile_in libscope "${lflags[@]}" -c Scopea.lean other/Scopen.lean
  compile_in libscope "${lflags[@]}" -I ../checks_lean_library \
    -c Scopea.lean other/Scopen.lean
  for dir in . sub; do
    printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' \
      > "libscope/$dir/Scopec.lean"
    compile_in libscope "${lflags[@]}" -c "$dir/Scopec.lean"
  done
  printf 'prelude\nimport Scopec\ndef two : Nat := one + 1\n' \
    > libscope/sub/Scoped.lean
  fails_with "which is compiled in both sub and ." \
    "${in_dir[@]}" libscope "${ocamlopt[@]}" "${lflags[@]}" -c sub/Scoped.lean
}

# With -lean-library, no file written by a command may be in the library.
# This includes the .olean file of the module, which is written below the
# directory of the output.
check_outputs_outside_library() {
  local lflags=(-O3 -lean "$lean" -lean-library checks_lean_library)
  make_test_library
  rm -rf libout
  mkdir -p libout/checks_lean_library
  printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' \
    > libout/checks_lean_library/Inlib.lean
  files_below checks_lean_library > libout.before
  fails_with "checks_lean_library/Inlib.olean would be in the Lean library" \
    "${ocamlopt[@]}" "${lflags[@]}" -lean-root libout \
    -o Checks_lean_library__Inlib.cmx \
    -c libout/checks_lean_library/Inlib.lean
  # The same holds through a symbolic link to the library.
  mkdir -p libout/input/Srcpkg
  ln -s ../checks_lean_library libout/Srcpkg
  printf 'prelude\nimport Init.Data.Repr\ndef y : Nat := 1\n' \
    > libout/input/Srcpkg/Inlink.lean
  fails_with "Srcpkg/Inlink.olean would be in the Lean library" \
    "${in_dir[@]}" libout "${ocamlopt[@]}" -O3 -lean "$lean" \
      -lean-library ../checks_lean_library -lean-root input \
      -o Srcpkg__Inlink.cmx -c input/Srcpkg/Inlink.lean
  # The same holds for an output that is a symbolic link to a file of the
  # library.
  cp checks_lean_library/Init__Data__Repr.lean-deps libout.lean-deps
  ln -s ../checks_lean_library/Init__Data__Repr.lean-deps libout/Leaf.lean-deps
  printf 'prelude\nimport Init.Data.Repr\ndef z : Nat := 1\n' \
    > libout/Leaf.lean
  fails_with "Leaf.lean-deps would be in the Lean library" \
    "${ocamlopt[@]}" "${lflags[@]}" -c libout/Leaf.lean
  # An output that is a hard link to a file of the library is replaced
  # instead of being written through. With -S, the assembly file is also an
  # output. An output path that contains .. is rejected, because a link
  # before the .. could lead into the library.
  ln checks_lean_library/Init__Data__Repr.lean-deps libout/Hard.lean-deps
  printf 'prelude\nimport Init.Data.Repr\ndef h : Nat := 1\n' \
    > libout/Hard.lean
  compile_in . "${lflags[@]}" -c libout/Hard.lean
  ln -s ../checks_lean_library/Init__Data__Repr.lean-deps libout/Asm.s
  cp libout/Hard.lean libout/Asm.lean
  fails_with "Asm.s would be in the Lean library" \
    "${ocamlopt[@]}" "${lflags[@]}" -S -c libout/Asm.lean
  fails_with "has a .. component" \
    "${ocamlopt[@]}" "${lflags[@]}" -o libout/../Hard.cmx -c libout/Hard.lean
  fails_with "checks_lean_library/prog would be in the Lean library" \
    "${ocamlopt[@]}" "${lflags[@]}" ${libs[@]+"${libs[@]}"} libout/Hard.cmx \
    -o checks_lean_library/prog
  # The same holds for a link that does not read the library: its Lean code
  # is in an archive, and it is given the archive of the library.
  compile_in . -a libout/Hard.cmx -o libout/hard.cmxa
  fails_with "checks_lean_library/prog would be in the Lean library" \
    "${ocamlopt[@]}" "${lflags[@]}" unix.cmxa lean_runtime.cmxa \
    checks_lean_library/lean_lib.cmxa libout/hard.cmxa \
    -o checks_lean_library/prog
  # The same holds through a link followed by .., which is resolved
  # physically.
  mkdir -p checks_lean_library/sub
  ln -s ../checks_lean_library/sub libout/via
  fails_with "would be in the Lean library" \
    "${ocamlopt[@]}" "${lflags[@]}" ${libs[@]+"${libs[@]}"} libout/Hard.cmx \
    -o libout/via/../prog
  rmdir checks_lean_library/sub
  # The .cmti file is an output only with -bin-annot. The .cmt file is
  # never one: the command does not write it, and leaves it untouched.
  echo kept > libout/Hard.cmt
  compile_in . "${lflags[@]}" -c libout/Hard.lean
  compile_in . "${lflags[@]}" -bin-annot -c libout/Hard.lean
  if [ "$(cat libout/Hard.cmt)" != kept ] || [ ! -f libout/Hard.cmti ]; then
    echo "  $check: libout/Hard.cmt, not an output, was changed, or" \
      "-bin-annot did not write libout/Hard.cmti"
    return 1
  fi
  if ! cmp -s libout.lean-deps \
      checks_lean_library/Init__Data__Repr.lean-deps; then
    echo "  $check: the command changed a file of checks_lean_library"
    return 1
  fi
  files_below checks_lean_library > libout.after
  if ! cmp -s libout.before libout.after; then
    echo "  $check: the command wrote into checks_lean_library"
    return 1
  fi
}

# If a unit was compiled against a version of another unit different from
# the one given to the link, the link is rejected with a message that names
# both files.
check_unit_versions() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  make_test_library
  rm -rf libver
  mkdir libver
  printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 1\n' \
    > libver/Vera.lean
  echo 'let x = Vera.one' > libver/client.ml
  compile_in libver "${lflags[@]}" -c Vera.lean
  compile_in libver "${lflags[@]}" -c client.ml
  printf 'prelude\nimport Init.Data.Repr\ndef one : Nat := 5\n' \
    > libver/Vera.lean
  compile_in libver "${lflags[@]}" -c Vera.lean
  fails_with \
    "client.cmx was compiled against a version of unit Vera different" \
    "${in_dir[@]}" libver "${ocamlopt[@]}" "${lflags[@]}" \
    ${libs[@]+"${libs[@]}"} Vera.cmx client.cmx -o v.exe
}

# A Lean module is compiled against the .cmx files of the user's modules
# that it needs, so that its unit records their versions. It is an error if
# OxCaml does not find the .cmx file of such a module, or finds a file other
# than the one last compiled. The units of the Lean files compiled earlier
# by the same command are found without -I. A unit compiled in this way is
# not linked with another version of a unit that it needs.
check_needed_units() {
  rm -rf needed
  mkdir needed
  cat > needed/Neededsub.lean <<END
structure Pair where
  x : Nat
  y : Nat
@[noinline] def mkPair (n : Nat) : Pair := { x := n, y := n + 1 }
END
  cat > Needsub.lean <<END
import Neededsub
def main (args : List String) : IO Unit := do
  let p := mkPair args.length
  IO.println s!"{p.x} {p.y}"
END
  compile -c needed/Neededsub.lean
  fails_with "Neededsub.cmx is in none of the directories" \
    "${ocamlopt[@]}" "${flags[@]}" -c Needsub.lean
  compile -I needed -c Needsub.lean
  compile needed/Neededsub.lean Needsub.lean -o needsub.exe
  runs needsub.exe 0 '2 3\n' a b
  cp needed/Neededsub.cmx Neededsub.first.cmx
  cat > needed/Neededsub.lean <<END
structure Pair where
  w : String
  x : Nat
  y : Nat
@[noinline] def mkPair (n : Nat) : Pair := { w := "w", x := n, y := n + 1 }
END
  compile -c needed/Neededsub.lean
  fails_with \
    "Needsub.cmx was compiled against another compilation of the Lean module" \
    "${ocamlopt[@]}" "${link_flags[@]}" needed/Neededsub.cmx Needsub.cmx \
    -o stale.exe
  # The current directory is searched before the directories of -I.
  cp Neededsub.first.cmx Neededsub.cmx
  fails_with "is not the file produced by the last compilation" \
    "${ocamlopt[@]}" "${flags[@]}" -I needed -c Needsub.lean
  rm Neededsub.cmx
}

# A compilation whose elaboration fails leaves the record of the unit empty,
# so that the files of the previous compilation are not linked as if they
# had been compiled from the new source.
check_failed_elaboration() {
  echo 'def main : IO Unit := IO.println "first"' > Flip.lean
  compile -c Flip.lean
  echo 'def main : IO Unit := IO.println (1 +)' > Flip.lean
  fails_with "Flip.lean" "${ocamlopt[@]}" "${flags[@]}" -c Flip.lean
  fails_with "started to compile the Lean module of unit Flip" \
    "${ocamlopt[@]}" "${link_flags[@]}" Flip.cmx -o flip.exe
}

# A constructor index is rejected where the rerun of Lean's mono passes gives
# it no type (see lean/tools/LcnfExport/Rerun.lean). The cases are an index
# at a type that is not an inductive type, the primitive used as a function
# without its value, an index at a type of the runtime or at a structure
# that Lean represents as its field, a declaration compiled under a compiler
# option that changes its code, an index of a value that the program cast
# from another inductive type, and code that Lean compiled once for the
# indices of two types where the rerun cannot replace it: the rerun makes a
# call that Lean's code has removed, so that it cannot be shown to make the
# same computations, Lean moved the merged index into a closed term, or the
# rerun keeps a parameter that Lean's code has removed. Mergedindices.lean
# has the merged code that the exporter does compile.
# The check of casts rejects the cast of Indexcast.lean first. With the
# option that accepts the cast, the constructor index is still rejected.
check_untyped_ctoridx() {
  cat > Indexvariable.lean <<'END'
unsafe def tagOf {α : Type} (x : α) : Nat := getObjTagNat x
END
  fails_with "declaration tagOf._redArg: cannot compile a constructor index" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexvariable.lean
  if ! grep -q -F "at a type that is not an inductive type" \
      "$check.$logs.failure.log"; then
    echo "  $check: the message does not give the cause; see" \
      "$PWD/$check.$logs.failure.log"
    return 1
  fi
  cat > Indexfunction.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
@[noinline, nospecialize] def apply (f : Mixed → Nat) (x : Mixed) := f x
@[noinline] unsafe def idx (x : Mixed) : Nat := apply getObjTagNat x
END
  # The closed term that Lean moved out of idx is lowered before idx, and
  # the check of the lowered code rejects it (usesTagAsFunction in
  # lean/tools/LcnfExport/ToSexp.lean). Without that check the message
  # would name idx, which the rerun rejects.
  fails_with "declaration idx._closed_0: cannot compile a constructor \
index: the code uses getObjTagNat as a function" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexfunction.lean
  cat > Indexoption.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
def twice (n : Nat) : Nat := n + n
set_option compiler.small 0 in
@[noinline] def idx (x : Mixed) : Nat := twice x.ctorIdx
END
  fails_with "does not give the code that Lean stored for idx" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexoption.lean
  cat > Indexruntime.lean <<'END'
unsafe def tagOf (n : Nat) : Nat := getObjTagNat n
END
  fails_with "cannot compile a constructor index of a value of type Nat" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexruntime.lean
  cat > Indexwrapper.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
unsafe def idx (x : ST.Out Unit Mixed) : Nat := getObjTagNat x
END
  fails_with "which Lean represents as the only field of the structure" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexwrapper.lean
  cat > Indexlate.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
@[noinline] def size (_α : Type) (n : Nat) : Nat := n * 2
def idx (m : Mixed) (n : Nat) : Nat :=
  size Nat n + size String n + m.ctorIdx
attribute [never_extract] size
END
  fails_with "does not give the code that Lean stored for idx" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexlate.lean
  cat > Indexcast.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
inductive Flag where | off | on
unsafe def asFlagImpl (m : Mixed) : Flag := unsafeCast m
@[implemented_by asFlagImpl] def asFlag (_ : Mixed) : Flag := .off
@[noinline] def idx (m : Mixed) : Nat := (asFlag m).ctorIdx
END
  fails_with "asFlag changes the type of a value from Mixed to Flag" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexcast.lean
  fails_with "of a value of type Mixed as that of a value of type Flag" \
    "${ocamlopt[@]}" "${flags[@]}" -lean-allow-unsafe-casts -c Indexcast.lean
  cat > Indexcall.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
inductive Flag where | off | on
inductive Tag where | mixed | flag
def Tag.type : Tag → Type
  | .mixed => Mixed
  | .flag => Flag
@[noinline] def look (t : Tag) : Tag :=
  dbg_trace "looked up"
  t
structure Dyn where
  tag : Tag
  val : (look tag).type
@[noinline] def idx (d : Dyn) : Nat :=
  Tag.casesOn (motive := fun t => t.type → Nat) (look d.tag)
    (fun a => Mixed.ctorIdx a) (fun a => Flag.ctorIdx a) d.val
END
  fails_with "cannot be shown to make the same computations as Lean's \
code for idx" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexcall.lean
  cat > Indexrewritten.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
inductive Flag where | off | on
inductive Tag where | mixed | flag
def Tag.type : Tag → Type
  | .mixed => Mixed
  | .flag => Flag
structure Dyn where
  tag : Tag
  val : tag.type
structure Box where
  tag : Tag
  h : tag = .mixed
  x : Mixed
def idx (b : Box) : Nat :=
  match (⟨b.tag, b.h ▸ b.x⟩ : Dyn) with
  | ⟨.mixed, v⟩ => Mixed.ctorIdx v
  | ⟨.flag, v⟩ => Flag.ctorIdx v
END
  fails_with "idx takes the constructor index of a value of type Mixed as \
that of a value of type Flag" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexrewritten.lean
  cat > Indexclosed.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
inductive Flag where | off | on
inductive Tag where | mixed | flag
def Tag.type : Tag → Type
  | .mixed => Mixed
  | .flag => Flag
structure Dyn where
  tag : Tag
  val : tag.type
instance : Inhabited Dyn := ⟨⟨.mixed, .none⟩⟩
@[noinline] partial def entry (n : Nat) : Dyn :=
  if n > 100 then entry (n - 100)
  else if n % 2 == 0 then ⟨.mixed, .one n⟩ else ⟨.flag, .on⟩
@[noinline] def value (d : Dyn) : d.tag.type := d.val
def idx (k : Nat) : Nat :=
  k + (match h : (entry 3).tag with
       | .mixed => Mixed.ctorIdx (h ▸ value (entry 3) : Tag.type .mixed)
       | .flag => Flag.ctorIdx (h ▸ value (entry 3) : Tag.type .flag))
END
  fails_with "between two computations that take the constructor index of \
two different types" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexclosed.lean
  cat > Indexvariant.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
inductive Flag where | off | on
def Kind : Bool → Type
  | true => Mixed
  | false => Flag
def idx (b : Bool) (x : Kind b) : Nat :=
  match b, x with
  | true, m => Mixed.ctorIdx m
  | false, f => Flag.ctorIdx f
END
  fails_with "declaration idx: cannot compile a constructor index" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexvariant.lean
  if ! grep -q -F "takes the constructor indices of two types at one call" \
      "$check.$logs.failure.log"; then
    echo "  $check: the message does not give the cause; see" \
      "$PWD/$check.$logs.failure.log"
    return 1
  fi
}

# When a constructor index is rejected in a function of Lean's library that
# Lean specialised for a declaration of the program, the message gives the
# position of that declaration, which the user can change.
check_untyped_ctoridx_position() {
  cat > Indexplace.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some

unsafe def tags {α : Type} (xs : List α) : List Nat :=
  xs.map fun x => getObjTagNat x
END
  fails_with "Indexplace.lean:3:0: module Indexplace, declaration \
List.mapTR.loop._at_.tags.spec_0._redArg: cannot compile a constructor index" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexplace.lean
}

# Every constructor index of Lean's libraries gets its type from the rerun of
# Lean's mono passes. This is the check to look at first when the pinned
# Lean changes: a pass that has changed gives declarations that the rerun no
# longer reproduces, and the exporter prints each of them with the cause.
check_index_types_of_libraries() {
  local export
  echo 'def indexProbe : Nat := 1' > Indexprobe.lean
  # This compiles the modules of the exporter into the Lean directory.
  compile -c Indexprobe.lean
  export=$("${ocamlopt[@]}" -where)/lean_export
  succeeds_with "declarations rejected: 0" \
    env LEAN_PATH=../_lean "$lean" --run "$export/LcnfExport.lean" \
    --check-index-types Init Std Lean
}

# The check of index types accepts what the export accepts. Lean moves the
# index out of main into a closed term, which the export leaves in main and
# does not lower.
check_index_types_of_main() {
  local export
  cat > Indexofmain.lean <<'END'
inductive Mixed where | none | one (n : Nat) | some
@[noinline] def ofNat (n : Nat) : Mixed := if n == 0 then .none else .one n
def main : IO Unit := IO.println (ofNat 7).ctorIdx
END
  compile -c Indexofmain.lean
  link Indexofmain.cmx -o indexofmain.exe
  runs indexofmain.exe 0 "1\n"
  export=$("${ocamlopt[@]}" -where)/lean_export
  succeeds_with "declarations rejected: 0" \
    env LEAN_PATH=../_lean "$lean" --run "$export/LcnfExport.lean" \
    --check-index-types Indexofmain
}

# The rerun gives the same types whatever the kind of the module: a module of
# Lean's module system, with a private declaration; a module that imports it
# with import all; a file outside the module system that imports both, with
# a function that Lean inlines into its importer; and that importer.
check_index_types_in_modules() {
  cat > Indexmod.lean <<'END'
module
public inductive Mixed where | none | one (n : Nat) | some
public def Mixed.index (m : Mixed) : Nat := m.ctorIdx
def hidden (x : Nat × Mixed) : Nat := x.2.ctorIdx + 10
public def viaHidden (m : Mixed) : Nat := hidden (0, m)
END
  cat > Indexmodall.lean <<'END'
module
import all Indexmod
public import Indexmod
public def both (m : Mixed) : Nat :=
  m.index + 100 * hidden (1, m) + 10000 * m.ctorIdx
END
  cat > Indexuser.lean <<'END'
import Indexmodall
@[inline] def firstIndex (x : Option Mixed) : Nat := (x.getD .some).ctorIdx
def userIndex (m : Mixed) : Nat := m.ctorIdx + viaHidden m
END
  cat > Indexmain.lean <<'END'
import Indexuser
@[noinline] def all (m : Mixed) : List Nat :=
  [m.index, viaHidden m, both m, firstIndex (some m), firstIndex none,
   userIndex m]
def main : IO Unit :=
  IO.println ([Mixed.none, .one 1, .some].map all)
END
  compile -c Indexmod.lean Indexmodall.lean Indexuser.lean
  link Indexmod.cmx Indexmodall.cmx Indexuser.cmx Indexmain.lean \
    -o indexmods.exe
  runs indexmods.exe 0 "[[0, 10, 1000, 0, 2, 10], [1, 11, 11101, 1, 2, 12], \
[2, 12, 21202, 2, 2, 14]]\n"
}

# The exporter reruns some declarations under fresh names, and removes the
# prefix from the names of the result (see "Fresh names" in
# lean/tools/LcnfExport/Rerun.lean). A declaration of the program whose name
# starts as a fresh name keeps its name. The module is one of Lean's
# module system, whose declarations are rerun under their own names: the
# test module Indexnames has the same for a file outside the module system.
check_index_names_in_module() {
  cat > Indexprefix.lean <<'END'
module
public section
inductive T | a | b (n : Nat) | c
namespace rerun
@[noinline] def score (x : T) : Nat := x.ctorIdx + 1
end rerun
def main : IO Unit := IO.println (rerun.score .c)
END
  compile -c Indexprefix.lean
  link Indexprefix.cmx -o indexprefix.exe
  runs indexprefix.exe 0 "3\n"
}

# A match whose only alternative is a default is exported as the code of
# that alternative. No program is known in which Lean's compiler leaves
# such a match, so the check gives one to the function of the exporter that
# writes code.
check_default_only_match() {
  echo 'def defaultProbe : Nat := 1' > Defaultprobe.lean
  # This compiles the modules of the exporter into the Lean directory.
  compile -c Defaultprobe.lean
  cat > Defaultonly.lean <<'END'
import LcnfExport.ToSexp
open Lean Compiler LCNF LcnfExport

def main : IO UInt32 := do
  let x : FVarId := { name := `x }
  let c : Code .impure :=
    .cases ⟨`Bool, .const `obj [], x, #[.default (.return x)]⟩
  let env ← mkEmptyEnvironment
  let act : CoreM Sexp := (code c).run' {}
  let (s, _) ← act.toIO { fileName := "", fileMap := default } { env }
  if s.render.trimAscii.toString == "(ret 0)" then
    IO.println "exported as its default"
    return 0
  IO.println s!"exported as {s.render}"
  return 1
END
  succeeds_with "exported as its default" \
    env LEAN_PATH=../_lean "$lean" --run Defaultonly.lean
}

# The lowering creates declarations under names that Lean derives from the
# name of a declaration: its boxed version and its boxed constants. The
# export fails where another declaration has such a name, since the code
# refers to these declarations by name. The first program declares a
# constant under the name of a boxed constant of another declaration. In
# the second, a module declares g._boxed, another declares g, which has a
# boxed version, and a third imports both and applies g partially.
#
# Lean's compiler also creates declarations under derived names: boxed
# versions, lifted functions, functions without the arguments that are not
# used. A module can declare a constant under the name of such a declaration
# of another module. Lean compiles the program if the constant is exported
# under another C name. The exporter refers to a declaration by its name, so
# the export of a module that imports both fails: where an external function
# is that constant (the third and fourth programs), and where the code
# refers to the name (the fifth).
#
# The sixth program is the second with a function of 17 parameters, which
# has a boxed version for that reason alone: a closure of a function of more
# than 16 parameters calls the boxed version, which takes the arguments in
# an array.
check_names_of_created_declarations() {
  cat > Createdconst.lean <<'END'
@[noinline] def get (p : Nat × UInt32) : Nat := p.1 + p.2.toNat
@[noinline] def foo (n : Nat) : Nat := get (n, 777)
def foo._boxed_const_1 : Nat := 99
END
  fails_with "creates a declaration named foo._boxed_const_1" \
    "${ocamlopt[@]}" "${flags[@]}" -c Createdconst.lean
  cat > Createda.lean <<'END'
@[noinline] def g._boxed (n m : Nat) : Nat := n + m + 1000
END
  cat > Createdb.lean <<'END'
@[noinline] def g (x : UInt8) (n : Nat) : Nat := x.toNat + n
END
  cat > Createdc.lean <<'END'
import Createda
import Createdb
@[noinline] def app (f : Nat → Nat) : Nat := f 1
def both : Nat := app (g 2) + g._boxed 1 2
END
  compile -c Createda.lean Createdb.lean
  fails_with "the name of a declaration and of the boxed version of g" \
    "${ocamlopt[@]}" "${flags[@]}" -c Createdc.lean
  cat > Createdd.lean <<'END'
@[noinline, export created_boxed]
def pick._boxed (v j : Nat) : Nat := 1000 + v + j
END
  cat > Createde.lean <<'END'
@[noinline] def pick (v j : Nat) : Nat := v + j
END
  cat > Createdf.lean <<'END'
import Createdd
import Createde
@[extern "created_boxed"] opaque wrapper (v j : Nat) : Nat
def main : IO Unit := do
  IO.println (wrapper 1 2)
  IO.println (pick 11 12)
END
  compile -c Createdd.lean Createde.lean
  fails_with "the module Createde has another declaration named pick._boxed" \
    "${ocamlopt[@]}" "${flags[@]}" -c Createdf.lean
  cat > Createdg.lean <<'END'
@[noinline, export created_lifted]
def sum._lam_0 (v j : Nat) : Nat := 1000 + v + j
END
  cat > Createdh.lean <<'END'
@[noinline] def run (k : Nat → Nat) : Nat := k 1 + k 2
@[noinline] def sum (c : Nat × Nat) : Nat :=
  let v := c.2
  run (fun j => v + j)
END
  cat > Createdi.lean <<'END'
import Createdg
import Createdh
@[extern "created_lifted"] opaque wrapper (v j : Nat) : Nat
def main : IO Unit := do
  IO.println (wrapper 1 2)
  IO.println (sum (0, 10))
END
  compile -c Createdg.lean Createdh.lean
  fails_with "the module Createdh has another declaration named sum._lam_0" \
    "${ocamlopt[@]}" "${flags[@]}" -c Createdi.lean
  cat > Createdj.lean <<'END'
@[noinline, export created_reduced]
def keep._redArg (n : Nat) : Nat := 1000 + n
END
  cat > Createdk.lean <<'END'
@[noinline] def keep (_α : Type) (n : Nat) : Nat := n + 1
END
  cat > Createdl.lean <<'END'
import Createdj
import Createdk
def main (args : List String) : IO Unit :=
  IO.println (keep Nat args.length)
END
  compile -c Createdj.lean Createdk.lean
  fails_with "the name keep._redArg has two declarations" \
    "${ocamlopt[@]}" "${flags[@]}" -c Createdl.lean
  cat > Createdm.lean <<'END'
@[noinline, export created_wide]
def wide._boxed (n : Nat) : Nat := n + 1000
@[noinline] def other (n : Nat) : Nat := wide._boxed n
END
  cat > Createdn.lean <<'END'
@[noinline] def wide (a b c d e f g h i j k l m n o p q : Nat) : List Nat :=
  [a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q]
END
  cat > Createdo.lean <<'END'
import Createdm
import Createdn
@[noinline] def app (f : Nat → List Nat) : List Nat := f 17
def main : IO Unit := do
  IO.println (other 7)
  IO.println (app (wide 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
END
  compile -c Createdm.lean Createdn.lean
  fails_with "the name of a declaration and of the boxed version of wide" \
    "${ocamlopt[@]}" "${flags[@]}" -c Createdo.lean
}

# A declaration is exported from the rerun of Lean's mono passes only if the
# code of the rerun is the stored code with more matches (refines in
# lean/tools/LcnfExport/Rerun.lean). The check gives that comparison three
# pairs of declarations, since no program is known for which Lean produces
# the first two. In the first, the two alternatives of an added match use
# the parameters of a join point in two different orders. In the second, a
# join point of the rerun is entered with an argument that the stored code
# does not have. Neither is a refinement. The third is the second with the
# same argument at every jump, and is one.
check_refinement_at_join_points() {
  echo 'def refineProbe : Nat := 1' > Refineprobe.lean
  # This compiles the modules of the exporter into the Lean directory.
  compile -c Refineprobe.lean
  cat > Refines.lean <<'END'
import LcnfExport.Rerun
open Lean Compiler LCNF LcnfExport.Rerun

def v (n : Name) : FVarId := ⟨n⟩
def boolean := mkConst ``Bool
def nat := mkConst ``Nat
def opt := mkApp (mkConst ``Option) nat
def p (n : Name) (t : Expr := nat) : Param .pure := ⟨v n, n, t, false⟩
def arr (a b : Expr) : Expr := .forallE .anonymous a b .default
def ifTest (k l : Code .pure) : Code .pure :=
  .cases ⟨``Bool, nat, v `test,
    #[.alt ``Bool.false #[] k, .alt ``Bool.true #[] l]⟩
def sub (z a c : Name) : Code .pure :=
  .let ⟨v z, z, nat, .const ``Nat.sub [] #[.fvar (v a), .fvar (v c)]⟩
    (.return (v z))
def decl (name : Name) (type : Expr) (params : Array (Param .pure))
    (c : Code .pure) : Decl .pure :=
  { name, levelParams := [], type, params, inlineAttr? := none,
    value := .code c }

def swapped (rerun : Bool) : Decl .pure :=
  let body : Code .pure :=
    if rerun then ifTest (sub `a `left `right) (sub `b `right `left)
    else sub `c `left `right
  let jump : Code .pure :=
    if rerun then .jmp (v `j) #[.fvar (v `x), .fvar (v `y)]
    else .jmp (v `j) #[.fvar (v `y), .fvar (v `x)]
  let j : FunDecl .pure :=
    ⟨v `j, `j, #[p `left, p `right], arr nat (arr nat nat), body⟩
  decl `swapped (arr boolean (arr nat (arr nat nat)))
    #[p `test boolean, p `x, p `y] (.jp j jump)

def entered (other : Name) (rerun : Bool) : Decl .pure :=
  let jump (n : Name) : Code .pure := .jmp (v `j) #[.fvar (v n)]
  let stored := ifTest (sub `a `x `k) (sub `b `x `k)
  let j : FunDecl .pure := ⟨v `j, `j, #[p `n], arr nat nat, sub `c `n `k⟩
  let added : Code .pure := .jp j <| .cases ⟨``Option, nat, v `o, #[
    .alt ``Option.none #[] (ifTest (jump `x) (jump `x)),
    .alt ``Option.some #[p `field] (ifTest (jump `x) (jump other))]⟩
  decl `entered (arr boolean (arr nat (arr nat (arr opt nat))))
    #[p `test boolean, p `x, p `k, p `o opt] (if rerun then added else stored)

def main : IO UInt32 := do
  let refined (f : Bool → Decl .pure) : Bool :=
    (refines {} {} (f true) (f false) #[]).toBool
  let results := [refined swapped, refined (entered `field),
    refined (entered `x)]
  IO.println s!"refinements: {results}"
  return if results == [false, false, true] then 0 else 1
END
  succeeds_with "refinements: [false, false, true]" \
    env LEAN_PATH=../_lean "$lean" --run Refines.lean
}

# The comparison that allows a declaration to be exported from the rerun
# (refines) compares the code of a join point of the rerun at each jump to
# it. Where each match of a chain depends on the result of the match before
# it, the work doubles with each match. A chain of four matches is compared,
# and the program prints what Lean's prints. The comparison of a chain of
# sixteen is abandoned, and the declaration is rejected.
check_abandoned_comparison() {
  local size i
  for size in 4 16; do
    {
      cat <<'END'
inductive P where | a | b (n : Nat) | c
inductive Q where | a (n : Nat) | b | c
inductive Tag where | p | q
def Tag.type : Tag → Type
  | .p => P
  | .q => Q
structure Dyn where
  tag : Tag
  val : tag.type
@[noinline] def toDyn (i : Nat) : Dyn :=
  if i == 1 then ⟨.p, .c⟩ else ⟨.q, .b⟩
@[noinline] def chain (b : Bool) (x y : Dyn) (n : Nat) : Nat :=
  let go (z : Dyn) : Nat :=
    let n1 := match z with
      | ⟨.p, v⟩ => P.ctorIdx v
      | ⟨.q, v⟩ => Q.ctorIdx v
END
      for ((i = 2; i <= size; i++)); do
        echo "    let n$i := match toDyn n$((i - 1)) with"
        echo "      | ⟨.p, v⟩ => P.ctorIdx v"
        echo "      | ⟨.q, v⟩ => Q.ctorIdx v"
      done
      echo "    n$size + n"
      echo "  if b then go x else go y"
      echo "def main : IO Unit :="
      echo "  IO.println (chain false ⟨.p, .c⟩ ⟨.q, .b⟩ 3)"
    } > "Indexchain$size.lean"
  done
  compile -c Indexchain4.lean
  link Indexchain4.cmx -o indexchain4.exe
  runs indexchain4.exe 0 "5\n"
  fails_with "was abandoned after" \
    "${ocamlopt[@]}" "${flags[@]}" -c Indexchain16.lean
}

# The constructor index of a value of a type without constructors is exported
# as a match without alternatives (see ctorIndex in
# lean/tools/LcnfExport/ToSexp.lean). No value has the type, and the code
# compiled for the match fails. The program does not run that code.
check_index_of_empty_type() {
  cat > Emptyindex.lean <<'END'
inductive Nothing where

unsafe def emptyIndex (x : Nothing) : Nat := getObjTagNat x + 1

def main (args : List String) : IO Unit := IO.println args.length
END
  compile -c Emptyindex.lean
  link Emptyindex.cmx -o emptyindex.exe
  runs emptyindex.exe 0 "0\n"
}

# Handles sent through promises that have been resolved and dropped are
# closed when descriptors run out. The promises that have not yet been
# dropped do not keep the values of the others alive. Under a limit of 64
# descriptors, the program used to fail with EMFILE.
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
  compile -c Handlebatch.lean
  link Handlebatch.cmx -o handle_batch.exe
  new_log handle_batch.out
  LEAN_NUM_THREADS=1 run_limited "$timeout" "$log.ending" \
    sh -c 'ulimit -n 64 && exec ./handle_batch.exe' > "$log" 2>&1
  ending=$(cat "$log.ending")
  if [ "$ending" != "exit 0" ] || [ "$(cat "$log")" != "done" ]; then
    echo "  $check: handle_batch.exe under ulimit -n 64" \
      "$(describe_ending "$timeout" "$ending"), output" \
      "\"$(escaped < "$log")\"; expected exit 0 and done; see $PWD/$log"
    return 1
  fi
}

# Runs the commands of the quick start of the user guide, exactly as given
# there, both with the Lean directory and with a library. They build a Lean
# program, and Lean code called from OxCaml, both with a single command and
# with -c.
check_quick_start() {
  local bare=${ocamlopt[0]} dir
  rm -rf quick
  mkdir -p quick/cache quick/library
  # The cache of the other checks is copied, so that the modules of Lean's
  # libraries are not compiled again. The commands are those of the guide.
  if [ -d ../_lean ]; then cp -R ../_lean quick/cache/_lean; fi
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
  # The library of the checks contains Init.Data.Repr but not the whole of
  # Init, which provides string interpolation.
  { printf 'prelude\nimport Init.Data.Repr\n'
    sed 's/s!"hello, {name}"/Std.Format.pretty (repr name)/' \
      quick/cache/Hi.lean; } \
    > quick/library/Hi.lean
  for dir in cache library; do
    cat > "quick/$dir/main.ml" <<'END'
let () =
  Lean_program.start ();
  print_endline (Hi.greet "OxCaml");
  let n = Hi.fib (Lean_types.Nat.of_int 30) in
  print_endline (Lean_types.Nat.to_string n)
END
  done
  make_test_library
  (
    PATH="$(dirname "$lean"):$PATH"
    export PATH
    lib=../../checks_lean_library
    run_in quick/cache "$bare" -O3 Hello.lean -o hello
    (cd quick/cache && runs hello 0 'hello, [world]\n' world)
    run_in quick/cache "$bare" -O3 Hi.lean main.ml -o hi
    (cd quick/cache && runs hi 0 'hello, OxCaml\n832040\n')
    rm quick/cache/Hi.cm* quick/cache/Hi.o quick/cache/main.cm* \
      quick/cache/main.o quick/cache/hi
    run_in quick/cache "$bare" -c Hi.lean
    run_in quick/cache "$bare" -c -I +lean_runtime -I _lean main.ml
    run_in quick/cache "$bare" Hi.cmx main.cmx -o hi
    (cd quick/cache && runs hi 0 'hello, OxCaml\n832040\n')
    # The archive of the Lean directory is found without the current
    # directory in the search path.
    run_in quick/cache "$bare" -nocwd ./Hi.cmx ./main.cmx -o hi_nocwd
    (cd quick/cache && runs hi_nocwd 0 'hello, OxCaml\n832040\n')
    run_in quick/library "$bare" -O3 -lean-library "$lib" Hi.lean main.ml \
      -o hi
    (cd quick/library && runs hi 0 '"OxCaml"\n832040\n')
    rm quick/library/Hi.cm* quick/library/Hi.o quick/library/main.cm* \
      quick/library/main.o quick/library/hi
    run_in quick/library "$bare" -O3 -c -lean-library "$lib" Hi.lean
    run_in quick/library "$bare" -c -I +lean_runtime -I "$lib" main.ml
    run_in quick/library "$bare" -lean-library "$lib" Hi.cmx main.cmx \
      -o hi
    (cd quick/library && runs hi 0 '"OxCaml"\n832040\n')
  )
}

# Units that import Lean_from_lcnf but were not compiled from Lean are linked
# like other units. The check covers a pack of a unit compiled from Lean,
# which the user guide states is treated like other units (with the
# libraries given explicitly), and a unit of a project that has its own
# Lean_from_lcnf.
check_lookalike_units() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  local objinfo
  make_test_library
  rm -rf lookalike
  mkdir -p lookalike/project
  echo 'let value = 23' > lookalike/project/Lean_from_lcnf.ml
  echo 'let () = print_int Lean_from_lcnf.value' > lookalike/project/Client.ml
  compile_in lookalike/project -O3 Lean_from_lcnf.ml Client.ml -o ordinary
  (cd lookalike/project && runs ordinary 0 '23')
  compile_in lookalike/project -O3 -opaque Lean_from_lcnf.ml Client.ml \
    -o opaque
  (cd lookalike/project && runs opaque 0 '23')
  mkdir -p lookalike/lower
  echo 'let value = 23' > lookalike/lower/lean_from_lcnf.ml
  echo 'let () = print_int Lean_from_lcnf.value' > lookalike/lower/client.ml
  compile_in lookalike/lower -O3 lean_from_lcnf.ml client.ml -o lower
  (cd lookalike/lower && runs lower 0 '23')
  printf 'prelude\nimport Init.Data.Repr\ndef hello : Nat := 42\n' \
    > lookalike/N.lean
  echo 'let () = print_endline (Lean_types.Nat.to_string P.N.hello)' \
    > lookalike/client.ml
  compile_in lookalike "${lflags[@]}" -for-pack P -c N.lean
  compile_in lookalike "${lflags[@]}" -I ../checks_lean_library -pack N.cmx \
    -o P.cmx
  compile_in lookalike "${lflags[@]}" -I ../checks_lean_library unix.cmxa \
    lean_runtime.cmxa ../checks_lean_library/lean_lib.cmxa P.cmx client.ml \
    -o packed
  (cd lookalike && runs packed 0 '42\n')
  # The sign of a unit compiled from Lean is in the .cmx file of the unit
  # and in that of the pack, and in no file of an OxCaml unit. ocamlobjinfo
  # prints it as an imported interface without a digest.
  objinfo=$(dirname "$(command -v "${ocamlopt[0]}")")/ocamlobjinfo
  "$objinfo" lookalike/N.cmx lookalike/P.cmx > lookalike/lean.info
  "$objinfo" lookalike/client.cmx lookalike/project/Client.cmx \
    lookalike/project/Lean_from_lcnf.cmx > lookalike/oxcaml.info
  if [ "$(grep -c '[[:space:]]compiled_from_lean$' lookalike/lean.info)" \
        != 2 ] || grep -q compiled_from_lean lookalike/oxcaml.info; then
    echo "  $check: N.cmx and P.cmx do not both have the sign of a unit" \
      "compiled from Lean, or an OxCaml unit has it; see" \
      "$PWD/lookalike/lean.info and $PWD/lookalike/oxcaml.info"
    return 1
  fi
  # A unit compiled from Lean is recognised as such, including under
  # -opaque and when a module with the name of the marker comes first in the
  # search path.
  printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' \
    > lookalike/Opq.lean
  compile_in lookalike "${lflags[@]}" -opaque -c Opq.lean
  rm lookalike/Opq.lean-user
  # A Lean file is not compiled against a project's Lean_from_lcnf, which
  # would make its unit appear to be an OxCaml unit.
  fails_with "Lean_from_lcnf is a module of the Lean runtime" \
    "${in_dir[@]}" lookalike "${ocamlopt[0]}" -I project -I +unix \
      -I +lean_runtime "${lflags[@]}" -c Opq.lean
  compile_in lookalike "${lflags[@]}" -opaque -c Opq.lean
  rm lookalike/Opq.lean-user
  # The unit is known by its sign, whatever archive of the runtime the link
  # finds. Here the archive is without the interfaces of the runtime.
  mkdir -p lookalike/bundle
  cp "$("${ocamlopt[0]}" -where)/lean_runtime/lean_runtime.cmxa" \
    lookalike/bundle
  fails_with "Opq.lean-user, the record of how it was compiled, is missing" \
    "${in_dir[@]}" lookalike "${ocamlopt[0]}" -I bundle -I +unix \
      -I +lean_runtime "${lflags[@]}" ${libs[@]+"${libs[@]}"} Opq.cmx \
      -o reloc.exe
  fails_with "Opq.lean-user, the record of how it was compiled, is missing" \
    "${in_dir[@]}" lookalike "${ocamlopt[@]}" "${lflags[@]}" -I project \
    ${libs[@]+"${libs[@]}"} Opq.cmx \
      -o opq.exe
}

# A unit that the driver compiled from Lean is known by the sign in its .cmx
# file, whatever the link is given and whatever runtime it finds. Its record
# is required, and it is linked with the runtime that it was compiled with.
# A runtime that the command gives under another name is that runtime,
# although a searched directory has another archive with the name of the
# runtime's. Without the given runtime, the driver would add that archive,
# and the link fails: the archive is not a Lean runtime, or is an archive of
# a project that has a module named Lean_from_lcnf. The link also fails if
# the compiler's installation has no Lean runtime, also for a unit whose
# record is missing as well. A unit compiled from Lean is never linked as an
# OxCaml unit, without its main.
check_runtime_of_link() {
  local where search entry
  where=$("${ocamlopt[0]}" -where)
  rm -rf rtlink
  mkdir -p rtlink/unused
  echo 'def main : IO Unit := IO.println "started"' > Rtlink.lean
  compile -c Rtlink.lean
  cp "$where/lean_runtime/lean_runtime.cmxa" rtlink/renamed.cmxa
  cp "$where/lean_runtime/lean_runtime.a" rtlink/renamed.a
  run_in rtlink/unused "${ocamlopt[0]}" -a -o lean_runtime.cmxa
  search=(-I rtlink/unused -I +unix -I +lean_runtime "${flags[@]}")
  run_in . "${ocamlopt[0]}" "${search[@]}" unix.cmxa rtlink/renamed.cmxa \
    ../_lean/lean_lib.cmxa Rtlink.cmx -o rtlink.exe
  runs rtlink.exe 0 'started\n'
  fails_with "Lean runtime than rtlink/unused/lean_runtime.cmxa, which" \
    "${ocamlopt[0]}" "${search[@]}" unix.cmxa ../_lean/lean_lib.cmxa \
      Rtlink.cmx -o rtlink.exe
  mkdir -p rtlink/shadow rtlink/lib
  echo 'let x = 99' > rtlink/shadow/lean_from_lcnf.ml
  run_in rtlink/shadow "${ocamlopt[0]}" -c lean_from_lcnf.ml
  run_in rtlink/shadow "${ocamlopt[0]}" -a lean_from_lcnf.cmx \
    -o lean_runtime.cmxa
  fails_with "Lean runtime than rtlink/shadow/lean_runtime.cmxa, which" \
    "${ocamlopt[0]}" -I rtlink/shadow -I +unix -I +lean_runtime \
      "${flags[@]}" Rtlink.cmx -o rtlink.exe
  for entry in "$where"/*; do
    if [ "$(basename "$entry")" != lean_runtime ]; then
      ln -s "$entry" rtlink/lib/
    fi
  done
  fails_with "the link has no Lean runtime" \
    env OCAMLLIB="$PWD/rtlink/lib" "${ocamlopt[@]}" "${flags[@]}" \
      Rtlink.cmx -o rtlink.exe
  # The files of the unit without its record, which is in the Lean
  # directory, linked where there is no Lean runtime either.
  mkdir -p rtlink/moved
  cp Rtlink.cmx Rtlink.cmi Rtlink.o rtlink/moved
  fails_with "Rtlink.lean-user, the record of how it was compiled, is" \
    "${in_dir[@]}" rtlink/moved env OCAMLLIB="$PWD/rtlink/lib" \
      "${ocamlopt[@]}" -lean "$lean" Rtlink.cmx -o moved.exe
  # The same with the runtime given under another name. The record is
  # required.
  fails_with "Rtlink.lean-user, the record of how it was compiled, is" \
    "${in_dir[@]}" rtlink/moved env OCAMLLIB="$PWD/rtlink/lib" \
      "${ocamlopt[@]}" -lean "$lean" unix.cmxa ../renamed.cmxa Rtlink.cmx \
      -o moved.exe
  # The same with a part of the runtime given: the file of its unit
  # Lean_from_lcnf, or an archive of that unit.
  mkdir -p rtlink/part
  cp "$where/lean_runtime/lean_from_lcnf.cmx" rtlink/part
  (cd rtlink/part \
    && ar x "$where/lean_runtime/lean_runtime.a" lean_from_lcnf.o)
  run_in rtlink/part "${ocamlopt[0]}" -a lean_from_lcnf.cmx -o part.cmxa
  for entry in ../part/lean_from_lcnf.cmx ../part/part.cmxa; do
    fails_with "Rtlink.lean-user, the record of how it was compiled, is" \
      "${in_dir[@]}" rtlink/moved env OCAMLLIB="$PWD/rtlink/lib" \
        "${ocamlopt[@]}" -lean "$lean" "$entry" Rtlink.cmx -o moved.exe
  done
}

# A link without any unit compiled from Lean does not depend on the Lean
# runtime. It succeeds when the installed runtime lacks its interfaces. It
# looks up its files as the linker alone does: a library that is found by
# the automatic inclusion of its directory gives one alert, and a hidden
# manifest that no file is looked up in is not read, also when an archive
# has a unit of a project named Lean_from_lcnf. A client of such a unit is
# an OxCaml unit, also when the archive has a unit named Lean_runtime. A
# hidden manifest that the lookup of an archive reaches and that cannot be
# read is an error, as it is for the linker. No record is looked for, also
# for a unit that imports a module named Lean_from_lcnf. Such a module of a
# project can be an interface without an implementation.
check_ordinary_link() {
  local where entry
  where=$("${ocamlopt[0]}" -where)
  rm -rf ordinary
  mkdir -p ordinary/lib/lean_runtime
  for entry in "$where"/*; do
    if [ "$(basename "$entry")" != lean_runtime ]; then
      ln -s "$entry" ordinary/lib/
    fi
  done
  cp "$where/lean_runtime/lean_runtime.cmxa" ordinary/lib/lean_runtime
  echo 'let v = 41' > ordinary/first.ml
  echo 'let () = print_int (First.v + 1)' > ordinary/second.ml
  run_in ordinary env OCAMLLIB="$PWD/ordinary/lib" "${ocamlopt[0]}" \
    -c first.ml second.ml
  run_in ordinary env OCAMLLIB="$PWD/ordinary/lib" "${ocamlopt[0]}" \
    first.cmx second.cmx -o plain.exe
  (cd ordinary && runs plain.exe 0 '42')
  new_log alerts.log
  if ! (cd ordinary && "${ocamlopt[0]}" unix.cmxa first.cmx second.cmx \
      -o alert.exe) > "$log" 2>&1 \
      || [ "$(grep -c ocaml_deprecated_auto_include "$log")" != 1 ]; then
    echo "  $check: the link with unix.cmxa failed, or did not give one" \
      "alert; see $PWD/$log"
    return 1
  fi
  echo 'let x = 42' > ordinary/lean_from_lcnf.ml
  echo 'let () = print_int Lean_from_lcnf.x' > ordinary/other.ml
  export MANIFEST_FILES_ROOT=.
  run_in ordinary "${ocamlopt[0]}" -c lean_from_lcnf.ml other.ml
  run_in ordinary "${ocamlopt[0]}" -a lean_from_lcnf.cmx other.cmx \
    -o project.cmxa
  run_in ordinary "${ocamlopt[0]}" -H-manifest absent project.cmxa \
    first.cmx second.cmx -o hidden.exe
  (cd ordinary && runs hidden.exe 0 '42')
  # No record is looked for beside an OxCaml unit. Here the name of the
  # record is that of a directory, and a lookup of the record of a unit that
  # a manifest lists would reach a hidden manifest that does not exist.
  mkdir -p ordinary/second.lean-user ordinary/other.lean-user ordinary/store
  cp ordinary/first.cmx ordinary/store/1
  cp ordinary/first.o ordinary/store/2
  printf '%s\n' 'f first.cmx store/1' 'f first.o store/2' \
    > ordinary/units.manifest
  run_in ordinary "${ocamlopt[0]}" -nocwd -I-manifest units.manifest \
    -H-manifest absent.manifest first.cmx ./second.cmx -o records.exe
  (cd ordinary && runs records.exe 0 '42')
  # A hidden manifest that cannot be read is reported when the lookup of an
  # archive reaches it, whether or not another manifest lists the archive.
  echo 'f inlib.cmxa first.cmxa' > ordinary/lib.manifest
  run_in ordinary "${ocamlopt[0]}" -a first.cmx -o first.cmxa
  fails_with "absent.manifest: No such file or directory" \
    "${in_dir[@]}" ordinary "${ocamlopt[0]}" -H-manifest absent.manifest \
      -H-manifest lib.manifest inlib.cmxa second.cmx -o listed.exe
  fails_with "absent.manifest: No such file or directory" \
    "${in_dir[@]}" ordinary "${ocamlopt[0]}" -H-manifest absent.manifest \
      nothere.cmxa second.cmx -o nothere.exe
  # An archive of a project with units named as those of the Lean runtime.
  echo 'let unused = 0' > ordinary/lean_runtime.ml
  echo 'let start () = ()' > ordinary/lean_program.ml
  run_in ordinary "${ocamlopt[0]}" -c lean_runtime.ml lean_program.ml
  run_in ordinary "${ocamlopt[0]}" -a lean_from_lcnf.cmx lean_runtime.cmx \
    lean_program.cmx -o named.cmxa
  run_in ordinary "${ocamlopt[0]}" ./named.cmxa other.cmx -o named.exe
  (cd ordinary && runs named.exe 0 '42')
  # An interface named Lean_from_lcnf without an implementation, with its
  # client given as a file and in an archive.
  mkdir -p ordinary/typeonly
  echo 'type t = int' > ordinary/typeonly/lean_from_lcnf.mli
  echo 'let answer : Lean_from_lcnf.t = 42' > ordinary/typeonly/answer.ml
  echo 'let () = print_int Answer.answer' > ordinary/typeonly/main.ml
  run_in ordinary/typeonly "${ocamlopt[0]}" -c lean_from_lcnf.mli answer.ml \
    main.ml
  run_in ordinary/typeonly "${ocamlopt[0]}" answer.cmx main.cmx -o files.exe
  (cd ordinary/typeonly && runs files.exe 0 '42')
  run_in ordinary/typeonly "${ocamlopt[0]}" -a answer.cmx -o project.cmxa
  run_in ordinary/typeonly "${ocamlopt[0]}" project.cmxa main.cmx \
    -o archive.exe
  (cd ordinary/typeonly && runs archive.exe 0 '42')
}

# With the Lean directory too, the record of a unit identifies its
# compilation and the compilations that the unit needs. A unit depends on
# what Lean reads of the modules that its module imports, such as the
# positions of the fields of a structure, and the .cmi and .cmx files of the
# imported unit need not change when that changes. Here two fields of a
# structure change places, under -opaque. The link rejects the importer
# until it is compiled again, and so does the compilation of a module that
# imports both. A file of a needed unit in the Lean directory that is not
# the file that the compilation of the unit wrote is an error: here the
# .lean-deps file of an earlier compilation, from which the driver would
# render the type of the importer's value under another name.
check_compilations_in_lean_directory() {
  cat > Fielddetails.lean <<END
prelude
import Init.Prelude
structure Detail where
  given : String
  family : String
  valid : True
@[noinline] def detail (x y : String) : Detail := ⟨x, y, True.intro⟩
END
  cat > Fieldview.lean <<END
prelude
import Fielddetails
def getGiven (d : Detail) : String := d.given
def showGiven (x y : String) : String := (detail x y).given
END
  cat > field_client.ml <<END
let () =
  Lean_program.start ();
  print_endline (Fieldview.get_given (Fielddetails.detail "Ada" "Lovelace"));
  print_endline (Fieldview.show_given "Ada" "Lovelace")
END
  compile -c -opaque Fielddetails.lean
  compile -c -opaque Fieldview.lean
  link -opaque Fielddetails.cmx Fieldview.cmx field_client.ml -o fields.exe
  runs fields.exe 0 'Ada\nAda\n'
  cp Fielddetails.cmx Fielddetails.first.cmx
  cat > Fielddetails.lean <<END
prelude
import Init.Prelude
structure Detail where
  family : String
  given : String
  valid : True
@[noinline] def detail (x y : String) : Detail := ⟨y, x, True.intro⟩
END
  compile -c -opaque Fielddetails.lean
  if ! cmp -s Fielddetails.first.cmx Fielddetails.cmx; then
    echo "  $check: the two compilations of Fielddetails do not have the" \
      "same .cmx file, so OxCaml's own check could reject the link"
    return 1
  fi
  fails_with "another compilation of the Lean module of unit Fielddetails" \
    "${ocamlopt[@]}" "${link_flags[@]}" -opaque Fielddetails.cmx \
      Fieldview.cmx field_client.cmx -o fields.exe
  printf '%s\n' prelude 'import Fieldview' 'import Fielddetails' \
    'def both (x y : String) : String := showGiven x y' > Fieldboth.lean
  fails_with "the Lean unit Fieldview was compiled against another" \
    "${ocamlopt[@]}" "${flags[@]}" -opaque -c Fieldboth.lean
  compile -c -opaque Fieldview.lean
  compile -c -opaque Fieldboth.lean
  link -opaque Fielddetails.cmx Fieldview.cmx field_client.ml -o fields.exe
  runs fields.exe 0 'Ada\nAda\n'
  printf '%s\n' prelude 'import Init.Prelude' 'structure Person where' \
    '  given : String' '  family : String' > Fieldcards.lean
  compile -c Fieldcards.lean
  cp ../_lean/Fieldcards.lean-deps Fieldcards.first.lean-deps
  printf '%s\n' 'structure person where' '  family : String' \
    '  given : String' >> Fieldcards.lean
  compile -c Fieldcards.lean
  cp ../_lean/Fieldcards.lean-deps Fieldcards.second.lean-deps
  printf '%s\n' prelude 'import Fieldcards' \
    'def sample : Person := ⟨"Ada", "Lovelace"⟩' > Fielduse.lean
  cp Fieldcards.first.lean-deps ../_lean/Fieldcards.lean-deps
  fails_with "Fieldcards.lean-deps, a file of the Lean unit Fieldcards, is" \
    "${ocamlopt[@]}" "${flags[@]}" -c Fielduse.lean
  cp Fieldcards.second.lean-deps ../_lean/Fieldcards.lean-deps
  compile -c Fielduse.lean
  echo 'let () = print_endline Fielduse.sample.given' > field_use_client.ml
  link Fieldcards.cmx Fielduse.cmx field_use_client.ml -o fielduse.exe
  runs fielduse.exe 0 'Ada\n'
}

# At the end of the program, the dropped promises are found before the
# queued tasks are run on the main domain, where they may block. Here the
# blocking task is a second reader of standard input, and the writing
# program waits until the callback of a dropped promise reports that the
# program is ready. This used to hang.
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
  compile -c Queueread.lean
  link Queueread.cmx -o queue_read.exe
  new_log queue_read.out
  rm -f queue_read.in queue_read.lines
  mkfifo queue_read.in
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
    wait $!' > "$log" 2>&1
  ending=$(cat "$log.ending")
  sort queue_read.lines >> "$log"
  if [ "$ending" != "exit 0" ] \
       || [ "$(cat "$log")" != "$(printf 'ready\nreceived one\nreceived two')" ]
  then
    echo "  $check: queue_read.exe $(describe_ending "$timeout" "$ending")," \
      "output \"$(escaped < "$log")\"; expected exit 0 and ready, then each" \
      "line received; see $PWD/$log"
    return 1
  fi
}

# A directory whose name cannot appear in LEAN_PATH is rejected for Lean
# code. A manifest is accepted by a compilation (see check_manifests), and
# rejected by the command that makes a library, before anything is written.
# An object compiled by the command is linked directly instead of being
# looked up in the search path, where another object of the same name could
# come first.
check_search_path_limits() {
  local lflags=(-O3 -lean "$lean" -lean-library ../checks_lean_library)
  make_test_library
  rm -rf limits
  mkdir -p 'limits/col:on' limits/pkg/pkg
  printf 'prelude\nimport Init.Data.Repr\ndef x : Nat := 1\n' \
    > limits/Lim.lean
  : > limits/manifest
  run_in limits env MANIFEST_FILES_ROOT=. \
    "${ocamlopt[@]}" "${lflags[@]}" -I-manifest manifest -c Lim.lean
  fails_with "cannot be given when a Lean library is made" \
    "${in_dir[@]}" limits env MANIFEST_FILES_ROOT=. \
      "${ocamlopt[@]}" -lean "$lean" -H-manifest manifest \
      -lean-make-library made -lean-modules Init.Prelude
  if [ -e limits/made ]; then
    echo "  $check: a rejected -lean-make-library created its directory"
    return 1
  fi
  fails_with "has a colon in its name" \
    "${in_dir[@]}" limits "${ocamlopt[@]}" "${lflags[@]}" -I col:on -c Lim.lean
  printf 'prelude\nimport Init.Data.Repr\ndef which : Nat := 1\n' \
    > limits/pkg/Nest.lean
  printf 'prelude\nimport Init.Data.Repr\ndef which : Nat := 2\n' \
    > limits/pkg/pkg/Nest.lean
  compile_in limits "${lflags[@]}" -c pkg/pkg/Nest.lean
  echo 'let () = print_endline (Lean_types.Nat.to_string Nest.which)' \
    > limits/usenest.ml
  compile_in limits "${lflags[@]}" -c pkg/Nest.lean
  compile_in limits "${lflags[@]}" -I pkg -c usenest.ml
  compile_in limits "${lflags[@]}" -nocwd pkg/Nest.lean ./usenest.cmx -o nest
  (cd limits && runs nest 0 '1\n')
}

# The exporter decides conservatively whether the representation of a type
# depends on a parameter that is a value. A type is not declared where the
# parameter occurs in a part of the type of a field that OxCaml cannot
# express, also where that part is erased at run time or does not determine
# what is stored. This is the case for a record with a field that is a
# predicate on a type selected by the parameter, and for an extensional map,
# whose field is a quotient by a relation that names the instances. It is
# also the case where the instances are arguments of a declared type inside
# an application of a family of types. The values of these types are
# [Lean_value.t], which OxCaml code passes back to Lean functions.
check_erased_value_parameters() {
  local use
  cat > Erasedparams.lean <<'END'
import Std.Data.HashMap
import Std.Data.ExtHashMap

structure Schema (b : Bool) where
  pred : (if b then Nat else String) → Prop
  idx : Nat
  name : String

def schema : Schema true := ⟨fun _ => True, 7, "key"⟩

def Schema.label (s : Schema true) : String := s.name

def counts : Std.ExtHashMap String Nat :=
  (∅ : Std.ExtHashMap String Nat).insert "a" 5

def names : Std.ExtHashMap String String :=
  (∅ : Std.ExtHashMap String String).insert "a" "b"

def describe (m : Std.ExtHashMap String String) (k : String) : String :=
  "value: " ++ (m.get? k).getD "none"

structure Cache (α : Type) [BEq α] [Hashable α] (m : Type → Type) where
  table : m (Std.HashMap α Nat)
  hits : Nat

def cache : Cache String Option := ⟨none, 3⟩

structure Held (b : Bool) (m : Type → Type) where
  item : m (if b then Nat else String)
  count : Nat

def held : Held true Option := ⟨some (1 : Nat), 1⟩
END
  cat > erasedparams_client.ml <<'END'
module E = Erasedparams

let () =
  Lean_program.start ();
  print_endline (E.schema_label (Lean_value.unchecked E.schema));
  print_endline (E.describe (Lean_value.unchecked E.names) "a")
END
  compile -c Erasedparams.lean
  link Erasedparams.cmx erasedparams_client.ml \
    -o erasedparams.exe
  runs erasedparams.exe 0 'key\nvalue: b\n'
  for use in schema cache held; do
    if grep -q -E "^(type|and) ([^=]* )?$use( |\$)" ../_lean/Erasedparams.mli
    then
      echo "  $check: ../_lean/Erasedparams.mli declares the type $use"
      return 1
    fi
  done
  for use in schema counts names cache held; do
    if ! grep -q -x "val $use : Lean_value.t" ../_lean/Erasedparams.mli; then
      echo "  $check: in ../_lean/Erasedparams.mli, the type of $use is not" \
        "Lean_value.t"
      return 1
    fi
  done
}

# A field that Lean stores unboxed has the type of its storage, also where
# its Lean type is a structure that Lean represents by a number. Such a
# structure can have a proof about the number, or a private constructor.
# OxCaml code could store a number that is not a value of the structure, so
# a type that has such a field is private: OxCaml code reads its values and
# matches on them, and only Lean code builds them. A type parameter that
# occurs only in the Lean type of such a field is lost, so the type is then
# abstract.
# A structure that OxCaml code may build from its field in any case, such
# as a signed integer of 64 bits or a structure of a float without a proof,
# does not make the type private: every number that OxCaml code can store
# in the field is a value that it can build.
check_unboxed_fields_of_structures() {
  local kind use
  cat > Unboxedfields.lean <<'END'
structure Amount where
  cents : UInt64
  positive : cents > 0

structure Payment where
  payee : String
  amount : Amount

def Payment.isPositive (p : Payment) : Bool := p.amount.cents > 0

def payment : Payment := ⟨"store", ⟨5, by decide⟩⟩

structure Idx where
  i : USize
  h : i.toNat < 4

def Idx.ofNat (n : Nat) : Idx :=
  if h : (USize.ofNat (n % 4)).toNat < 4 then ⟨USize.ofNat (n % 4), h⟩
  else ⟨0, by decide⟩

structure Slot where
  idx : Idx
  name : String

def table : Array String := #["a", "b", "c", "d"]

def Slot.get (s : Slot) : String :=
  s.name ++ "=" ++
    table[s.idx.i.toNat]'(by have := s.idx.h; simp [table]; omega)

def slot : Slot := ⟨Idx.ofNat 2, "two"⟩

structure Token where
  private mk ::
  id : UInt64

def Token.issue (n : Nat) : Token := ⟨2 * n.toUInt64⟩

structure Prob where
  private mk ::
  p : Float

def Prob.ofFloat (x : Float) : Prob :=
  ⟨if x < 0.0 then 0.0 else if x > 1.0 then 1.0 else x⟩

inductive Event where
  | none
  | signed (by_ : Token) (what : String)
  | likely (p : Prob) (what : String)

def Event.show : Event → String
  | .none => "none"
  | .signed t what => s!"{what}: signed by token {t.id}"
  | .likely p what => s!"{what}: probability {p.p}"

def event : Event := .signed (Token.issue 21) "deploy"

def likely : Event := .likely (Prob.ofFloat 0.25) "rain"

structure Stamp (α : Type) where
  private mk ::
  time : UInt64

structure Stamped (α : Type) where
  item : α
  stamp : Stamp α

def stamped : Stamped String := ⟨"item", ⟨3⟩⟩

def Stamped.time {α : Type} (s : Stamped α) : UInt64 := s.stamp.time

structure Meters where
  v : Float

structure Distance where
  meters : Meters

structure Entry where
  amount : Int64
  memo : String

structure Leg where
  dist : Distance
  name : String

def Entry.total (es : List Entry) : Int :=
  es.foldl (fun a e => a + e.amount.toInt) 0

def Leg.length (l : Leg) : Float := l.dist.meters.v
END
  cat > unboxedfields_values.ml <<'END'
module U = Unboxedfields

external box_int64 : int64_u -> int64 = "%box_int64"

external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

external box_float : float# -> float = "%box_float"
END
  cat unboxedfields_values.ml - > unboxedfields_client.ml <<'END'

let () =
  Lean_program.start ();
  let p = U.payment in
  Printf.printf "%s %Ld %b\n" p.payee (box_int64 p.amount)
    (U.payment_is_positive p);
  Printf.printf "%s %nd\n" (U.slot_get U.slot) (box_nativeint U.slot.idx);
  (match U.event with
   | U.Signed (what, token) -> Printf.printf "%s %Ld\n" what (box_int64 token)
   | U.Likely _ | U.None -> ());
  (match U.likely with
   | U.Likely (what, p) -> Printf.printf "%s %g\n" what (box_float p)
   | U.Signed _ | U.None -> ());
  print_endline (U.event_show U.event);
  Printf.printf "%Ld\n" (U.stamped_time () U.stamped);
  let entry amount memo : U.entry = { memo; amount } in
  print_endline
    (Lean_types.Int.to_string
       (U.entry_total [entry (-#5L) "a"; entry #7L "b"]));
  Printf.printf "%g\n" (U.leg_length { U.name = "leg"; dist = #2.5 })
END
  compile -c Unboxedfields.lean
  link Unboxedfields.cmx unboxedfields_client.ml -o unboxedfields.exe
  runs unboxedfields.exe 0 'store 5 true\ntwo=c 2\ndeploy 42\nrain 0.25\n'\
'deploy: signed by token 42\n3\n2\n2.5\n'
  while IFS='|' read -r kind use; do
    { cat unboxedfields_values.ml; echo "let _ = $use"; } \
      > unboxedfields_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c unboxedfields_ill_typed.ml
  done <<'END'
private|{ U.payee = "store"; amount = #0L }
private|{ U.name = "forged"; idx = #100_000_000n }
private|{ U.slot with name = "renamed" }
private|U.Signed ("deploy", #1L)
private|U.Likely ("rain", #7.0)
field|U.stamped.item
END
  for use in amount idx token prob "'a stamp" "'a stamped"; do
    if ! grep -q -x -E "(type|and) $use" ../_lean/Unboxedfields.mli; then
      echo "  $check: in ../_lean/Unboxedfields.mli, the type $use is not" \
        "abstract"
      return 1
    fi
  done
}

# A type argument that is a sort or a family of types has no OxCaml type:
# [unit] in its place would be the argument for every sort and family, and
# for [Unit]. An application that has such an argument is therefore
# [Lean_value.t]. OxCaml code that passes a value of an abstract type
# applied to [Unit] where Lean code expects it applied to [Prop] is then ill
# typed, as is a list of [()] where Lean code expects a list of
# propositions. Where OxCaml code supplies a value of such an application,
# the type is [Lean_value.unchecked], as for any value that has no OxCaml
# type.
check_erased_type_arguments() {
  local kind use
  cat > Erasedargs.lean <<'END'
structure Cover (α : Type) where
  cases : List α
  complete : ∀ i : α, i ∈ cases

def singleton : Cover Unit := ⟨[()], by simp⟩

def both : Cover Prop := ⟨[True, False], by
  intro i
  by_cases h : i <;> simp [h]⟩

def enough (c : Cover Prop) : Bool := 2 ≤ c.cases.length

def Cover.size {α : Type} (c : Cover α) : Nat := c.cases.length

def kinds : List Prop := [True, False]

def countKinds (l : List Prop) : Nat := l.length

def units : List Unit := [(), ()]

def countUnits (l : List Unit) : Nat := l.length

def families : Array (Type → Type) := #[Option, List]

def tagged (n : Nat) : Type × String := (Nat, toString n)
END
  cat > erasedargs_values.ml <<'END'
module E = Erasedargs

let show = Lean_types.Nat.to_string
END
  cat erasedargs_values.ml - > erasedargs_client.ml <<'END'

let () =
  Lean_program.start ();
  Printf.printf "%b\n" (E.enough (Lean_value.unchecked E.both));
  print_endline (show (E.cover_size () E.singleton));
  print_endline (show (E.count_kinds (Lean_value.unchecked E.kinds)));
  print_endline (show (E.count_units (() :: E.units)))
END
  compile -c Erasedargs.lean
  link Erasedargs.cmx erasedargs_client.ml -o erasedargs.exe
  runs erasedargs.exe 0 'true\n1\n2\n3\n'
  while IFS='|' read -r kind use; do
    { cat erasedargs_values.ml; echo "let _ = $use"; } \
      > erasedargs_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c erasedargs_ill_typed.ml
  done <<'END'
type|E.enough E.singleton
type|E.enough E.both
type|E.count_kinds E.units
type|E.count_kinds [(); ()]
type|E.count_units E.kinds
type|(E.families : unit Lean_types.Array.t)
type|(E.tagged (Lean_types.Nat.of_int 1) : unit * string)
END
  for use in both kinds families; do
    if ! grep -q -x "val $use : Lean_value.t" ../_lean/Erasedargs.mli; then
      echo "  $check: in ../_lean/Erasedargs.mli, the type of $use is not" \
        "Lean_value.t"
      return 1
    fi
  done
  if ! grep -q -x "val enough : Lean_value.unchecked -> bool" \
      ../_lean/Erasedargs.mli; then
    echo "  $check: in ../_lean/Erasedargs.mli, enough does not take a" \
      "Lean_value.unchecked"
    return 1
  fi
}

# Lean represents a structure that has one field at run time by that field.
# Its OxCaml type is a record or a variant with the attribute [@@unboxed],
# which has that representation and is a type of its own: OxCaml code
# builds and reads it, and it is not the type of the field. An abstract type
# applied to one such structure is therefore not the same type applied to
# another, nor applied to the type of the field. This holds for a field
# that is a number, a structure of the same kind or a type parameter, and
# for a type of another module. A field that is an integer of at most 32
# bits has the checked type of that integer. Where Lean stores such a
# structure unboxed in a field of another type, that type is private and
# the field contains the stored number. A structure that has a parameter
# that is not a type is [Lean_value.t].
# Where the type of the field contains the type of a pure function or
# [Lean_value.t], as for a class with one method, the structure is the type
# of the field in the type of a value. OxCaml code then names a conversion
# to supply it, its declaration is private, and an abstract type applied to
# it is [Lean_value.t]. The type of a value names the private declaration
# where the field is an action for the arguments given. OxCaml code then
# obtains the value from a Lean function.
# The same holds for such a structure inside the field of another one: a
# structure of a structure of a function is a function, and a structure of
# a list of structures of a function is a list of functions.
# The translation of such structures nested in each other takes a time
# that is proportional to the depth.
check_structures_with_one_field() {
  local kind use
  cat > Onefield.lean <<'END'
structure Department where
  name : String
  deriving Inhabited

structure Office where
  name : String
  deriving Inhabited

structure Key (α : Type) where
  private mk ::
  index : Nat

def departments : Array Department := #[⟨"Shipping"⟩, ⟨"Accounts"⟩]

def offices : Array Office := #[⟨"London"⟩]

def accounts : Key Department := ⟨1⟩

def london : Key Office := ⟨0⟩

def departmentName (key : Key Department) : String :=
  departments[key.index]!.name

def officeName (key : Key Office) : String := offices[key.index]!.name

def Department.shout (d : Department) : String := d.name ++ "!"

structure Meters where
  val : Float

def Meters.double (m : Meters) : Meters := ⟨m.val * 2⟩

structure Run where
  dist : Meters

def Run.next (r : Run) : Run := ⟨⟨r.dist.val + 1⟩⟩

structure Stamp where
  time : UInt64

def Stamp.next (s : Stamp) : Stamp := ⟨s.time + 1⟩

structure Box (α : Type) where
  item : α

def Box.get {α : Type} (b : Box α) : α := b.item

def boxed : Box Float := ⟨2.5⟩

def boxKey : Key (Box String) := ⟨1⟩

def Box.sum (b : Box Float) (c : Box (Box Nat)) : Float :=
  b.item + c.item.item.toFloat

inductive Wrap where
  | mk (s : String)

def wrap : Wrap := .mk "wrapped"

def Wrap.length : Wrap → Nat
  | .mk s => s.length

class Describe (α : Type) where
  describe : α → String

def describeAll {α : Type} [Describe α] (l : List α) : String :=
  ", ".intercalate (l.map Describe.describe)

def describeNat : Describe Nat := ⟨fun n => s!"#{n}"⟩

structure Callback (α : Type) where
  run : Nat → α

def mkCallback (f : Nat → BaseIO Nat) : Callback (BaseIO Nat) := ⟨f⟩

def Callback.call (c : Callback (BaseIO Nat)) : BaseIO Nat := c.run 41

def describeKey : Key (Describe Nat) := ⟨0⟩

def applyBox (b : Box (Nat → Nat)) (n : Nat) : Nat := b.item n

def boxedFin : Box (Fin 3) := ⟨2⟩

def Box.fin (b : Box (Fin 3)) : Nat := b.item

def finKey : Key (Box (Fin 3)) := ⟨0⟩

structure Level where
  n : UInt8

def Level.up (l : Level) : Level := ⟨l.n + 1⟩

structure Temp where
  deg : Int8

def Temp.colder (t : Temp) : Temp := ⟨t.deg - 1⟩

structure Reading where
  temp : Temp
  level : Level
  name : String

def reading : Reading := ⟨⟨-2⟩, ⟨9⟩, "reading"⟩

structure Single (wide : Bool) where
  payload : if wide then Nat else String

def single : Single true := ⟨(3 : Nat)⟩

def Single.text (s : Single false) : String := s.payload

def signed (x : Int64) : Int64 := x - 3

def Nested : Type :=
  Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box (Box
  (Box (Box (Box (Box (Box (Box (Box (Box (Box Nat)))))))))))))))))))))))

def nested (x : Nested) : Nested := x

structure Adapters (α : Type) where
  handlers : List (Box α)

abbrev Render := String → String

def adapters : Adapters Render := ⟨[⟨fun s => s ++ "!"⟩]⟩

def render (a : Adapters Render) : List String :=
  a.handlers.map (fun b => b.item "hello")

structure Wrap2 (α : Type) where
  box : Box α

def wrapFn : Wrap2 (Nat → Nat) := ⟨⟨Nat.succ⟩⟩

def applyWrap (w : Wrap2 (Nat → Nat)) (n : Nat) : Nat := w.box.item n
END
  cat > Onefielduser.lean <<'END'
import Onefield

def home : Department := ⟨"Home"⟩

def homeKey : Key Department := accounts

def keyOfBox : Key (Box String) := boxKey
END
  cat > onefield_values.ml <<'END'
module O = Onefield

let nat = Lean_types.Nat.of_int

let sales : O.department = { name = "Sales" }

let length = { O.val_ = 1.5 }

let boxed_nat = { O.item = { O.item = nat 2 } }

let show = Lean_types.Nat.to_string

let succ n = nat (Lean_types.Nat.to_int n + 1)

external tag : int# -> int = "%tag_int"
END
  cat onefield_values.ml - > onefield_client.ml <<'END'

let () =
  Lean_program.start ();
  print_endline (O.office_name O.london);
  print_endline (O.department_name O.accounts);
  print_endline (O.department_name Onefielduser.home_key);
  print_endline (O.department_shout sales);
  print_endline (O.department_shout Onefielduser.home);
  Printf.printf "%g\n" (O.meters_double length).O.val_;
  Printf.printf "%g\n" (O.run_next { O.dist = length }).O.dist.O.val_;
  Printf.printf "%Ld\n" (O.stamp_next { O.time = 7L }).O.time;
  print_endline (O.box_get () { O.item = "boxed" });
  Printf.printf "%g\n" (O.box_get () O.boxed);
  Printf.printf "%g\n" (O.box_sum { O.item = 0.5 } boxed_nat);
  (match O.wrap with O.Mk s -> print_endline s);
  print_endline (Lean_types.Nat.to_string (O.wrap_length (O.Mk "four")));
  print_endline
    (O.describe_all () (Lean_value.unchecked_pure string_of_int) [1; 2]);
  print_endline (O.describe_nat (nat 7));
  print_endline
    (show (O.callback_call (O.mk_callback (fun n () -> succ n)) ()));
  print_endline (show (O.apply_box (Lean_value.unchecked_pure succ) (nat 5)));
  print_endline (show (O.box_fin (Lean_value.unchecked O.boxed_fin)));
  Printf.printf "%d\n"
    (Lean_types.Uint8.to_int
       (O.level_up { O.n = Lean_types.Uint8.of_int 255 }).O.n);
  Printf.printf "%d\n"
    (Lean_types.Int8.to_int
       (O.temp_colder { O.deg = Lean_types.Int8.of_int (-1) }).O.deg);
  Printf.printf "%s %d %d\n" O.reading.name (tag O.reading.temp)
    (tag O.reading.level);
  Printf.printf "%Ld\n"
    (O.signed { Init__Data__SInt__Basic.to_uint64 = 5L })
      .Init__Data__SInt__Basic.to_uint64;
  List.iter (fun f -> print_endline (f "hello")) O.adapters;
  print_endline
    (String.concat ","
       (O.render (List.map Lean_value.unchecked_pure O.adapters)));
  print_endline (show (O.wrap_fn (nat 41)));
  print_endline
    (show (O.apply_wrap (Lean_value.unchecked_pure O.wrap_fn) (nat 41)))
END
  compile -c Onefield.lean Onefielduser.lean
  link Onefield.cmx Onefielduser.cmx onefield_client.ml -o onefield.exe
  runs onefield.exe 0 'London\nAccounts\nAccounts\nSales!\nHome!\n3\n2.5\n8\n'\
'boxed\n2.5\n2.5\nwrapped\n4\n1, 2\n#7\n42\n6\n2\n0\n-2\nreading 254 9\n2\n'\
'hello!\nhello!\n42\n42\n'
  while IFS='|' read -r kind use; do
    { cat onefield_values.ml; echo "let _ = $use"; } > onefield_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c onefield_ill_typed.ml
  done <<'END'
type|O.office_name O.accounts
type|O.department_name O.london
type|(O.accounts : string O.key)
type|O.office_name Onefielduser.home_key
type|(Onefielduser.key_of_box : string O.key)
type|O.department_shout "Sales"
type|O.department_shout ({ O.name = "Sales" } : O.office)
type|O.meters_double 1.5
type|O.run_next length
type|O.stamp_next 7L
type|O.box_get () "boxed"
type|O.wrap_length "four"
type|O.describe_all () string_of_int [1; 2]
private|{ O.describe = string_of_int }
private|O.callback_call { O.run = (fun n () -> succ n) } ()
type|(O.describe_key : (Lean_types.Nat.t -> string) O.key)
type|O.apply_box succ (nat 5)
type|O.apply_box (O.box_get () { O.item = { O.item = succ } }) (nat 5)
type|O.box_fin O.boxed_fin
type|O.level_up { O.n = 3 }
type|O.temp_colder { O.deg = Lean_types.Uint8.of_int 3 }
private|{ O.reading with name = "other" }
type|O.signed 5L
type|O.render O.adapters
type|O.apply_wrap O.wrap_fn (nat 41)
type|(O.single : Lean_types.Nat.t)
type|O.single_text "text"
END
  for use in describe_key boxed_fin fin_key; do
    if ! grep -q -x "val $use : Lean_value.t" ../_lean/Onefield.mli; then
      echo "  $check: in ../_lean/Onefield.mli, the type of $use is not" \
        "Lean_value.t"
      return 1
    fi
  done
  while IFS= read -r use; do
    if ! grep -q -x -F -e "$use" ../_lean/Onefield.mli; then
      echo "  $check: ../_lean/Onefield.mli does not have the line: $use"
      return 1
    fi
  done <<'END'
val adapters : (string -> string) list
val wrap_fn : Lean_types.Nat.t -> Lean_types.Nat.t
END
}

# A Lean type is the same OxCaml type in a field and in a value. A declared
# type applied to the type of a pure function is [Lean_value.t] in both.
# OxCaml code could otherwise read such a field and, through a Lean function
# that is polymorphic in the argument of the declared type, give its value
# a function that is not pure. The type that has the field is private, and
# it is abstract where the application mentions one of its type parameters.
check_field_types() {
  local kind use
  cat > Fieldtypes.lean <<'END'
structure Slot (α : Type) where
  private mk ::
  item : α

structure Table where
  slot : Slot (Nat → Nat)
  title : String

def table : Table := ⟨⟨Nat.succ⟩, "counter"⟩

def current : Slot (Nat → Nat) := table.slot

def evaluate (s : Slot (Nat → Nat)) : Nat := s.item 41

def Slot.put {α : Type} (s : Slot α) (x : α) : Slot α := { s with item := x }

inductive Entry where
  | empty
  | full (slot : Slot (Nat → Nat)) (title : String)

def entry : Entry := .full table.slot "entry"

structure Hooks (α : Type) where
  slot : Slot (α → Nat)
  item : α

structure Plain where
  slot : Slot Nat
  title : String
END
  cat > fieldtypes_values.ml <<'END'
module F = Fieldtypes

let show = Lean_types.Nat.to_string

let other n = n
END
  cat fieldtypes_values.ml - > fieldtypes_client.ml <<'END'

let () =
  Lean_program.start ();
  print_endline F.table.title;
  print_endline (show (F.evaluate (Lean_value.unchecked F.current)));
  print_endline (show (F.evaluate (Lean_value.unchecked F.table.slot)));
  match F.entry with
  | F.Full (slot, title) ->
    print_endline title;
    print_endline (show (F.evaluate (Lean_value.unchecked slot)))
  | F.Empty -> ()
END
  compile -c Fieldtypes.lean
  link Fieldtypes.cmx fieldtypes_client.ml -o fieldtypes.exe
  runs fieldtypes.exe 0 'counter\n42\n42\nentry\n42\n'
  while IFS='|' read -r kind use; do
    { cat fieldtypes_values.ml; echo "let _ = $use"; } \
      > fieldtypes_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c fieldtypes_ill_typed.ml
  done <<'END'
type|F.slot_put () F.table.slot other
type|F.evaluate F.table.slot
private|{ F.table with title = "other" }
private|F.Full (F.table.slot, "other")
END
  if ! grep -q -x "  slot : Lean_value.t;" ../_lean/Fieldtypes.mli; then
    echo "  $check: in ../_lean/Fieldtypes.mli, the field slot of table is" \
      "not a Lean_value.t"
    return 1
  fi
  if ! grep -q -x -E "(type|and) 'a hooks" ../_lean/Fieldtypes.mli; then
    echo "  $check: in ../_lean/Fieldtypes.mli, the type hooks is not" \
      "abstract"
    return 1
  fi
  if ! grep -q -x "  slot : Lean_types.Nat.t slot;" ../_lean/Fieldtypes.mli
  then
    echo "  $check: in ../_lean/Fieldtypes.mli, the field slot of plain is" \
      "not a slot of a natural number"
    return 1
  fi
}

# An error that Lean raises while the exporter examines the parameters of a
# type names the module and the type. Lean raises such an error, which
# carries no position, when a reduction exceeds one of its limits.
check_reduction_limit_in_type_parameters() {
  cat > Reductionlimit.lean <<'END'
set_option maxRecDepth 100000

def count : Nat → Nat → Nat
  | 0, acc => acc + 1
  | n + 1, acc => count n (count n acc)

def Payload (n : Nat) : Type := if count n 0 = 0 then Nat else String

structure Message (key : Payload 12) where
  value : Nat
  label : String
END
  fails_with "module Reductionlimit, declaration Message: maximum recursion" \
    "${ocamlopt[@]}" "${flags[@]}" -c Reductionlimit.lean
}

# The interface generated for a module can name a type of a module that the
# source does not import, since Lean infers the types of declarations. A
# build system passes the directory of the unit of that module with -H. The
# interface is compiled with that unit in scope, with and without -for-pack.
check_hidden_types_in_interfaces() {
  cat > Hiddenpoint.lean <<END
structure Point where
  x : Nat
  y : Nat
END
  cat > Hiddenmiddle.lean <<END
import Hiddenpoint
def point : Point := ⟨12, 13⟩
def coord (p : Point) : Nat := p.y
END
  cat > Hiddenuser.lean <<END
import Hiddenmiddle
def data := point
def result : Nat := coord data
END
  echo 'let () = print_endline (Lean_types.Nat.to_string Hiddenuser.result)' \
    > hiddenclient.ml
  rm -rf hiddentypes hiddenpacked
  mkdir hiddentypes hiddenpacked
  compile -c -o hiddentypes/Hiddenpoint.cmx Hiddenpoint.lean
  compile -I hiddentypes -c Hiddenmiddle.lean
  compile -H hiddentypes -c Hiddenuser.lean
  compile -H hiddentypes -c hiddenclient.ml
  link hiddentypes/Hiddenpoint.cmx Hiddenmiddle.cmx Hiddenuser.cmx \
    hiddenclient.cmx -o hiddenclient.exe
  runs hiddenclient.exe 0 '13\n'
  compile -for-pack Hiddenpack -c -o hiddenpacked/Hiddenpoint.cmx \
    Hiddenpoint.lean
  compile -for-pack Hiddenpack -I hiddenpacked -c Hiddenmiddle.lean
  compile -for-pack Hiddenpack -H hiddenpacked -c Hiddenuser.lean
}

# A declaration that casts a value between two types that OxCaml does not
# represent in the same way is rejected, with a message that names the
# declaration and the option that accepts the cast. The first two programs
# cast a Shape to a Paint, and an array of the one to an array of the other,
# and take the constructor index. The other forms are the ways in which Lean
# changes the type of a value without a check:
# - unsafeCast, also without its argument;
# - a cast by a proof of equality that is an axiom, sorry or lcProof;
# - a definition that only applies such a cast to its parameter;
# - a declaration that a cast implements.
# Lean itself rejects a cast between two unboxed scalars, so the
# floating-point number is in an option. A parameter of a structure that is
# a value can select the type of a field, so Entry true and Entry false
# differ. A reference and a promise contain a pointer of an opaque type, and
# are compared by the type of their contents.
#
# An application of unsafeCast is also rejected if one of the two types is
# a type variable or is computed from a value, so that their representations
# cannot be compared. An index of an inductive type that is a value is
# compared as a whole, so two different indices cannot be compared either.
# Neither can two applications of a type that is a field of an opaque
# record, to different arguments.
# A cast by a proof between two types that cannot be compared is rejected
# if both types are closed.
# Lean generates such a cast in the implementation of
# casesOn for a type with computed fields, which is accepted. A declaration
# that the program writes in the same form is rejected.
#
# A cast whose types Lean cannot reduce within its limit on the depth of
# recursion is rejected with a message that names the declaration and the
# two types.
#
# A cast is accepted if the two types have the same representation, as a
# quotient and the type that it divides have, or if one of them is opaque.
# The program then prints what the program that Lean builds prints.
check_unsafe_casts() {
  local form module=0 names expected link
  local different="does not represent these two types"
  local unknown="OxCaml cannot check that it represents these two types"
  cat > castprelude <<'END'
inductive Shape where
  | dot | circle (r : Nat) | square | rect (w h : Nat)
  deriving Inhabited, TypeName
inductive Paint where | red | green | blue
  deriving Inhabited, TypeName
def shapes (n : Nat) : Array Shape :=
  #[.dot, .circle n, .square, .rect n (n + 1)]
def Pick : Bool → Type
  | true => Shape
  | false => Paint
structure Entry (mode : Bool) where
  item : Pick mode
  count : Nat
inductive HList : List Type → Type 1 where
  | nil : HList []
  | cons {α : Type} {αs : List Type} : α → HList αs → HList (α :: αs)
structure Store where
  Cell : Type → Type
  put : {α : Type} → α → Cell α
  get : {α : Type} → Cell α → α
opaque store : Store := { Cell := id, put := id, get := id }
axiom sameLists : HList [Shape] = HList [Paint]
axiom paintIsShape : Paint = Shape
@[implemented_by unsafeCast]
unsafe opaque reinterpret.{u, v} {α : Sort u} {β : Sort v} (a : α) : β
abbrev Key := Quot (@Eq Shape)
axiom keyIsPaint : Key = Paint
def coerce {α β : Type} (h : α = β) (a : α) : β := h ▸ a
def Selected (left : Bool) (α β : Type) : Type := if left then α else β
inductive Pair (left : Bool) : Type → Type 1 where
  | mk {α β : Type} (x : α) (y : β) : Pair left (Selected left α β)
def Content : Nat → Type
  | 2 => Shape
  | _ => Paint
inductive Packet : Type → Type 1 where
  | mk {n : Nat} (key : Fin n) (value : Content n) : Packet (Fin n)
axiom Grid : Type → Type
axiom transport.{u} {α β : Sort u} (h : α = β) (x : α) : β
@[csimp] axiom transport_eq : @transport = @cast
def coerceTo {α β : Type} (h : α = β) : α → β := cast h
def recast := @cast
def linkedImpl : Store := { Cell := id, put := id, get := id }
instance : Nonempty Store := ⟨linkedImpl⟩
@[implemented_by linkedImpl] opaque linked : Store
opaque packed : (T : Type) × T := ⟨Shape, .square⟩
abbrev SameLists : Prop := HList [Shape] = HList [Paint]
unsafe def forged : SameLists := forged
END
  cat castprelude - > Castvalue.lean <<'END'
unsafe def paintImpl (s : Shape) : Paint := unsafeCast s
@[implemented_by paintImpl] def paint (_s : Shape) : Paint := .red
def main (args : List String) : IO Unit :=
  IO.println ((shapes args.length).map fun s => (paint s).ctorIdx)
END
  fails_with "paintImpl: unsafeCast changes the type of a value from Shape" \
    "${ocamlopt[@]}" "${flags[@]}" -c Castvalue.lean
  if ! grep -q -F -e "-lean-allow-unsafe-casts" "$check.$logs.failure.log"
  then
    echo "  $check: the message does not name the option; see" \
      "$PWD/$check.$logs.failure.log"
    return 1
  fi
  cat castprelude - > Castarray.lean <<'END'
unsafe def indicesImpl (xs : Array Shape) : Array Nat :=
  (unsafeCast xs : Array Paint).map (·.ctorIdx)
@[implemented_by indicesImpl] def indices (xs : Array Shape) : Array Nat :=
  xs.map (·.ctorIdx)
def main (args : List String) : IO Unit :=
  IO.println (indices (shapes args.length))
END
  fails_with "from Array Shape to Array Paint. OxCaml $different" \
    "${ocamlopt[@]}" "${flags[@]}" -c Castarray.lean
  while IFS= read -r form; do
    module=$((module + 1))
    { cat castprelude; echo "${form//; /$'\n'}"; } > "Castform$module.lean"
    fails_with "declaration g: " \
      "${ocamlopt[@]}" "${flags[@]}" -c "Castform$module.lean"
    if ! grep -q -F -e "$different" "$check.$logs.failure.log"; then
      echo "  $check: \"$form\" was not rejected as a cast; see" \
        "$PWD/$check.$logs.failure.log"
      return 1
    fi
  done <<'END'
unsafe def g (x : Option Float) : Option UInt64 := unsafeCast x
unsafe def g (n : Nat) : UInt8 := unsafeCast n
unsafe def g : Shape → Paint := unsafeCast
unsafe def g (s : Shape) : Paint := cast lcProof s
axiom same : Shape = Paint; def g (s : Shape) : Paint := cast same s
axiom same : Shape = Paint; def g (s : Shape) : Paint := same ▸ s
def g (s : Shape) : Paint := Eq.mp sorry s
def g (p : Paint) : Shape := Eq.mpr sorry p
unsafe def g (x : Entry true) : Entry false := unsafeCast x
unsafe def g (x : IO.Ref Shape) : IO.Ref Paint := unsafeCast x
unsafe def g (x : IO.Promise Shape) : IO.Promise Paint := unsafeCast x
def g (s : Shape) : Paint := Eq.ndrec_symm (motive := id) s paintIsShape
def g (s : Shape) : Paint := coerce sorry s
def g (x : Key) : Paint := cast keyIsPaint x
unsafe def g (s : Shape) : Paint := reinterpret s
def g (s : Shape) : Paint := transport paintIsShape.symm s
def g (s : Shape) : Paint := coerceTo sorry s
def g (s : Shape) : Paint := recast sorry s
END
  while IFS= read -r form; do
    module=$((module + 1))
    { cat castprelude; echo "${form//; /$'\n'}"; } > "Castform$module.lean"
    fails_with "declaration g: " \
      "${ocamlopt[@]}" "${flags[@]}" -c "Castform$module.lean"
    if ! grep -q -F -e "$unknown" "$check.$logs.failure.log"; then
      echo "  $check: \"$form\" was not rejected for a type that is not" \
        "known; see $PWD/$check.$logs.failure.log"
      return 1
    fi
  done <<'END'
unsafe def g {α β : Type} (a : α) : β := unsafeCast a
unsafe def g {α : Type} (xs : Array α) : Array Nat := unsafeCast xs
unsafe def g (x : Pick b) : Pick c := unsafeCast x
unsafe def g (x : Entry b) : Entry c := unsafeCast x
unsafe def g {α β : Type} (a : α) : β := reinterpret a
unsafe def g (f : (b : Bool) → Pick b) : (b : Bool) → Pick !b := unsafeCast f
unsafe def g (x : HList [Shape]) : HList [Paint] := unsafeCast x
def g (x : HList [Shape]) : HList [Paint] := cast sameLists x
unsafe def g (x : store.Cell Shape) : store.Cell Paint := unsafeCast x
def g {α β : Type} (a : α) : β := cast sorry a
unsafe def g (x : Pair true Paint) : Pair false Paint := unsafeCast x
unsafe def g (x : Packet (Fin 2)) : Packet (Fin 3) := unsafeCast x
unsafe def g (f : Type → Type) (x : f (Fin 0)) : f (Fin 1) := unsafeCast x
unsafe def g (x : Grid (Fin 5)) : Grid Nat := unsafeCast x
unsafe def g (x : store.Cell Shape) : Paint := unsafeCast x
unsafe def g (x : linked.Cell Shape) : Paint := unsafeCast x
unsafe def g (x : packed.1) : Paint := unsafeCast x
def g (x : HList [Shape]) : HList [Paint] := have h := sameLists; cast h x
def g (x : HList [Shape]) : HList [Paint] := have h : SameLists := sorry; h ▸ x
def g (x : HList [Shape]) : HList [Paint] := (fun h => cast h x) sameLists
unsafe def g (x : HList [Shape]) : HList [Paint] := cast forged x
END
  cat castprelude - > Castlet.lean <<'END'
structure Wrap (f : Type → Type) where
  item : f Nat
  count : Nat
def ConstShape (_ : Type) : Type := Shape
def ConstPaint (_ : Type) : Type := Paint
axiom sameWraps : Wrap ConstShape = Wrap ConstPaint
def g (x : Wrap ConstShape) : Wrap ConstPaint :=
  let F : Type → Type := ConstPaint
  (cast (sameWraps : Wrap ConstShape = Wrap F) x : Wrap F)
END
  fails_with "g: cast changes the type of a value from Wrap ConstShape to" \
    "${ocamlopt[@]}" "${flags[@]}" -c Castlet.lean
  {
    cat castprelude
    echo 'def c0 {α β : Type} (h : α = β) (a : α) : β := cast h a'
    for link in 1 2 3 4 5 6 7 8 9; do
      echo "def c$link {α β : Type} (h : α = β) (a : α) : β :=" \
        "c$((link - 1)) h a"
    done
    echo 'def g (s : Shape) : Paint := c9 sorry s'
  } > Castchain.lean
  fails_with "g: c9 changes the type of a value from Shape to Paint" \
    "${ocamlopt[@]}" "${flags[@]}" -c Castchain.lean
  cat castprelude - > Castforged.lean <<'END'
inductive Shape._impl where
  | dot | circle (size r : Nat) | square | rect (size w h : Nat)
unsafe def Shape.casesOn._override.{u} {motive : Shape → Sort u} (t : Shape)
    (dot : motive .dot) (circle : (r : Nat) → motive (.circle r))
    (square : motive .square) (rect : (w h : Nat) → motive (.rect w h)) :
    motive t :=
  unsafeCast dot
attribute [implemented_by Shape.casesOn._override] Shape.casesOn
END
  fails_with "$unknown" \
    "${ocamlopt[@]}" "${flags[@]}" -c Castforged.lean
  cat > Castlimit.lean <<'END'
set_option maxRecDepth 100000

def count : Nat → Nat → Nat
  | 0, acc => acc + 1
  | n + 1, acc => count n (count n acc)

def Payload (n : Nat) : Type := if count n 0 = 0 then Nat else String

unsafe def g (x : Payload 12) : Nat := unsafeCast x
END
  fails_with "g: the check of casts cannot compare the types Payload 12 and" \
    "${ocamlopt[@]}" "${flags[@]}" -c Castlimit.lean
  compile -c -lean-allow-unsafe-casts Castvalue.lean
  cat castprelude - > Castsafe.lean <<'END'
def Shape.name : Shape → String
  | .dot => "dot" | .circle r => s!"circle {r}" | .square => "square"
  | .rect w h => s!"rect {w} {h}"

/- A value stored at an opaque type and read at its own type, as the state
of an environment extension is. -/
opaque StatePointed : NonemptyType
def State : Type := StatePointed.type
instance : Nonempty State := StatePointed.property
unsafe def State.ofShapesImpl (s : Array Shape) : State := unsafeCast s
@[implemented_by State.ofShapesImpl]
opaque State.ofShapes : Array Shape → State
unsafe def State.shapesImpl (s : State) : Array Shape := unsafeCast s
@[implemented_by State.shapesImpl] opaque State.shapes : State → Array Shape

/- Two types with the same representation: a structure with one field and
that field, and two types that differ in a value. -/
structure Wrapped where
  shape : Shape
unsafe def unwrapImpl (ws : Array Wrapped) : Array Shape := unsafeCast ws
@[implemented_by unwrapImpl] def unwrap (ws : Array Wrapped) : Array Shape :=
  ws.map (·.shape)
axiom sameSize (n m : Nat) : n = m
def resize (m : Nat) (v : Vector Shape n) : Vector Shape m := sameSize n m ▸ v

/- A structure with one field that is a dependent function, and that
function. -/
structure Reader where
  read : (b : Bool) → Pick b
unsafe def readsImpl (xs : Array Reader) : Array ((b : Bool) → Pick b) :=
  unsafeCast xs

/- A function that computes one type for two arguments, with a proof. -/
def sameResult (F : Type → Type) (h : F Nat = F String) (x : F Nat) :
    F String :=
  cast h x

/- A quotient is the value that it contains. -/
unsafe def keyShapeImpl (key : Key) : Shape := unsafeCast key
@[implemented_by keyShapeImpl] def keyShape (key : Key) : Shape :=
  Quot.lift id (fun _ _ h => h) key

/- A type with a computed field, which Lean implements by another type and
by casts between the two. -/
inductive Tree where
  | leaf
  | node (left : Tree) (label : Nat) (right : Tree)
  with
    @[computed_field] size : Tree → Nat
      | .leaf => 0
      | .node l _ r => l.size + r.size + 1
def Tree.ofList : List Nat → Tree
  | [] => .leaf
  | n :: ns => .node .leaf n (ofList ns)
def Tree.sum : Tree → Nat
  | .leaf => 0
  | .node l n r => l.sum + n + r.sum

/- A cast by a proof that depends on no axiom, between two types that the
check cannot compare: the proof shows that the two are one type. -/
inductive Vec (α : Type) : Nat → Type where
  | nil : Vec α 0
  | cons : α → Vec α n → Vec α (n + 1)
def Vec.replicate (n : Nat) (x : α) : Vec α n :=
  match n with
  | 0 => .nil
  | n + 1 => .cons x (replicate n x)
def Vec.sum : Vec Nat n → Nat
  | .nil => 0
  | .cons x xs => x + xs.sum
def Vec.swap (v : Vec α (n + m)) : Vec α (m + n) := Nat.add_comm n m ▸ v
def HList.first : HList (Nat :: αs) → Nat
  | .cons n _ => n
def normalise (xs : HList ([Nat] ++ [String])) : HList [Nat, String] :=
  cast (by rfl) xs
@[noinline] partial def settle (n : Nat) : Bool :=
  if n > 100 then settle (n - 100) else n % 2 == 0
def chosen : (b : Bool) → Pick b
  | true => Shape.square
  | false => Paint.blue
def Paint.name : Paint → String
  | .red => "red" | .green => "green" | .blue => "blue"
def settled : String :=
  match h : settle 3 with
  | true => Shape.name (h ▸ chosen (settle 3) : Pick true)
  | false => Paint.name (h ▸ chosen (settle 3) : Pick false)

/- The function `noConfusion` that Lean generates for a type rewrites along
a proof that names the type. The type gives no proof, although its
declaration depends on an axiom. -/
axiom Step : Nat → Nat
inductive Reach : Nat → Type where
  | start : Reach 0
  | next : Reach n → Reach (Step n)

/- Two types of arrays whose elements have the same representation. -/
unsafe def boundedImpl (xs : Array (Shape × Fin 5)) : Array (Shape × Nat) :=
  unsafeCast xs

/- A structure with one field and a type parameter that the field does not
mention is that field. -/
structure Metres where
structure Feet where
structure Length (unit : Type) where
  size : Float
unsafe def Length.toFloatImpl (x : Length Metres) : Float := unsafeCast x
@[implemented_by Length.toFloatImpl]
def Length.toFloat (x : Length Metres) : Float := x.size
unsafe def Length.inFeetImpl (x : Length Metres) : Length Feet := unsafeCast x
@[implemented_by Length.inFeetImpl]
def Length.inFeet (x : Length Metres) : Length Feet := ⟨x.size⟩

/- A proof that a `have` names, and a hypothesis of a function that does
more than cast. -/
def Vec.renamed (v : Vec α (n + m)) : Vec α (m + n) :=
  have h : n + m = m + n := Nat.add_comm n m
  h ▸ v
def HList.counted (h : αs = βs) (xs : HList αs) : HList βs × Nat :=
  (h ▸ xs, 2)

/- A relation that is a test or a proposition. A type of functions whose
result is not known can be a type that Lean erases. -/
abbrev RelTable (executable : Bool) :=
  Σ n : Nat, Fin n → Fin n → if executable then Bool else Prop
def RelTable.asLogical {b : Bool} (h : b = false) (t : RelTable b) :
    RelTable false :=
  h ▸ t
def ltTable : RelTable false := RelTable.asLogical rfl ⟨10, fun i j => i < j⟩

/- A family of types that is not written as a function is compared by its
results. -/
abbrev Bounded := Σ n : Nat, Fin n
abbrev Unbounded := Σ _n : Nat, Nat
unsafe def forgetImpl (xs : Array Bounded) : Array Unbounded := unsafeCast xs
@[implemented_by forgetImpl]
def forget (xs : Array Bounded) : Array Unbounded :=
  xs.map fun x => ⟨x.fst, x.snd.val⟩

/- A map that stores its results in the array of its arguments, through
`NonScalar`. -/
@[specialize] unsafe def mapInPlaceAux {α β : Type} (f : α → β) (i : Nat)
    (xs : Array NonScalar) : Array NonScalar :=
  if i < xs.size then
    let x : NonScalar := xs[i]!
    let xs := xs.setIfInBounds i default
    mapInPlaceAux f (i + 1)
      (xs.setIfInBounds i (unsafeCast (f (unsafeCast x))))
  else xs
unsafe def mapInPlaceImpl {α β : Type} (f : α → β) (xs : Array α) : Array β :=
  unsafeCast (mapInPlaceAux f 0 (unsafeCast xs))
@[implemented_by mapInPlaceImpl]
def mapInPlace {α β : Type} (f : α → β) (xs : Array α) : Array β := xs.map f

def main (args : List String) : IO Unit := do
  let xs := shapes (args.length + 3)
  IO.println ((State.ofShapes xs).shapes.map (·.name))
  IO.println ((unwrap (xs.map Wrapped.mk)).map (·.ctorIdx))
  IO.println ((resize 4 xs.toVector).toArray.map (·.name))
  let dynamic := Dynamic.mk xs[1]!
  IO.println ((dynamic.get? Shape).map (·.name))
  IO.println ((dynamic.get? Paint).isSome)
  IO.println (mapInPlace Shape.name xs)
  IO.println (mapInPlace String.length (mapInPlace Shape.name xs))
  IO.println (keyShape (Quot.mk _ xs[3]!)).name
  IO.println (sameResult (fun _ => Nat) rfl 123)
  let t := Tree.ofList [1, 2, args.length + 3]
  IO.println s!"{t.size} {t.sum} {t.ctorIdx} {Tree.leaf.ctorIdx}"
  let v : Vec Nat (2 + 3) := Vec.replicate 5 7
  IO.println (v.swap : Vec Nat (3 + 2)).sum
  IO.println (normalise (.cons 17 (.cons "a" .nil))).first
  IO.println settled
  IO.println (Length.toFloat ⟨2.5⟩)
  IO.println (Length.inFeet ⟨1.5⟩).size
  IO.println (v.renamed : Vec Nat (3 + 2)).sum
  IO.println (HList.counted rfl (HList.cons 5 .nil)).1.first
  IO.println ltTable.fst
  IO.println ((forget #[⟨4, 3⟩, ⟨8, 2⟩]).map fun x => (x.fst, x.snd))
END
  compile -c Castsafe.lean
  link Castsafe.cmx -o castsafe.exe
  names='#[dot, circle 3, square, rect 3 4]\n'
  expected="$names#[0, 1, 2, 3]\n$names(some (circle 3))\nfalse\n"
  expected="$expected$names#[3, 8, 6, 8]\nrect 3 4\n123\n3 6 1 0\n"
  expected="${expected}35\n17\nblue\n2.500000\n1.500000\n"
  runs castsafe.exe 0 "${expected}35\n5\n10\n#[(4, 3), (8, 2)]\n"
}

# The module of Lean's libraries that implements big numbers for Lean's own
# runtime is not compiled, because it reads a big number as Lean represents
# it. A declaration that refers to a declaration of that module is rejected.
# A function of the program that is declared with the C name of a function
# of that module is a primitive that the runtime lacks. It is rejected, or
# with -lean-stub-missing-externs it stops the program when it is called.
check_big_numbers_of_lean() {
  local stderr refers="declaration decimal: the declaration refers to"
  refers="$refers Lean.Runtime.natToDecimal"
  cat > Castbig.lean <<'END'
unsafe def decimal (n : Nat) : String := Lean.Runtime.natToDecimal n
END
  fails_with "$refers. OxCaml does not compile the module" \
    "${ocamlopt[@]}" "${flags[@]}" -c Castbig.lean
  fails_with "$refers" \
    "${ocamlopt[@]}" "${flags[@]}" -lean-allow-unsafe-casts -c Castbig.lean
  cat > Castextern.lean <<'END'
@[extern "lean_nat_big_add"] opaque bigAdd (a b : @& Nat) : Nat
def main (args : List String) : IO Unit := do
  let n := if args.isEmpty then 5 else 2 ^ 70
  IO.println "start"
  IO.println (bigAdd n n)
END
  fails_with "is the primitive lean_nat_big_add, which the OxCaml Lean" \
    "${ocamlopt[@]}" "${flags[@]}" -c Castextern.lean
  compile -c -lean-stub-missing-externs Castextern.lean
  link Castextern.cmx -o castextern.exe
  runs castextern.exe 2 'start\n'
  stderr=$check.$logs.castextern.exe.out.stderr
  if ! grep -q -F "lean_nat_big_add, used in main" "$stderr"; then
    echo "  $check: castextern.exe did not stop at the call of" \
      "lean_nat_big_add with a small number; see $PWD/$stderr"
    return 1
  fi
  runs castextern.exe 2 'start\n' big
  stderr=$check.$logs.castextern.exe.out.stderr
  if ! grep -q -F "lean_nat_big_add, used in main" "$stderr"; then
    echo "  $check: castextern.exe did not stop at the call of" \
      "lean_nat_big_add with a big number; see $PWD/$stderr"
    return 1
  fi
}

# The OxCaml type of a Lean type does not depend on the order in which the
# structures that it names are examined. [HA] and [HZ] only differ in their
# names. The first is examined after the structure of its field and the
# second before it, and each had the type that its order gave: a value of
# one was a [Lean_value.t] and the same value of the other a function. A
# second module examines them in the other order, and its interface gave
# the parameter of [useHz2] another type than the first gives [hz].
check_examination_order() {
  cat > Order.lean <<'END'
structure AWriter (σ α : Type) where
  write : ST.Ref σ α → α → ST σ Unit

structure ZWriter (σ α : Type) where
  write : ST.Ref σ α → α → ST σ Unit

structure HA (α : Type) where
  w : AWriter IO.RealWorld α

structure HZ (α : Type) where
  w : ZWriter IO.RealWorld α

def ha : HA (Nat → Nat) := ⟨⟨fun r f => r.set f⟩⟩

def hz : HZ (Nat → Nat) := ⟨⟨fun r f => r.set f⟩⟩

def useHa (h : HA (Nat → Nat)) : BaseIO Nat := do
  let r ← IO.mkRef (· + 1)
  h.w.write r (· + 2)
  return (← r.get) 40

def useHz (h : HZ (Nat → Nat)) : BaseIO Nat := do
  let r ← IO.mkRef (· + 1)
  h.w.write r (· + 2)
  return (← r.get) 40
END
  cat > Orderuser.lean <<'END'
import Order

def first (w : ZWriter IO.RealWorld Nat) : BaseIO Nat := do
  let r ← IO.mkRef 0
  w.write r 5
  r.get

def useHa2 (h : HA (Nat → Nat)) : BaseIO Nat := useHa h

def useHz2 (h : HZ (Nat → Nat)) : BaseIO Nat := useHz h
END
  cat > order_client.ml <<'END'
let same (_ : 'a) (_ : 'a) = ()

let () = same Order.ha Order.hz

let () = same Order.use_ha Order.use_hz

let () = same Order.use_ha Orderuser.use_ha2

let () = same Order.use_hz Orderuser.use_hz2

END
  compile -c Order.lean
  compile -c Orderuser.lean
  compile -c order_client.ml
}

# A function that takes the token of the state of [IO] is an action only
# where it returns the result of an action for that state, as [BaseIO Nat]
# does. Lean code treats any other function of the token as a pure function:
# it can use a proof about the result of one call for the result of another.
# The interface gave such a function the type of an action. OxCaml code then
# supplied a counter for the field of [Clock], and Lean code read outside an
# array. The function is now a pure function: a structure with such a field
# is private, and OxCaml code names the conversion to supply one, also to
# pass back the one that Lean code supplied.
check_functions_of_the_token() {
  local kind use line
  cat > Rawclock.lean <<'END'
structure Clock where
  now : ST.Internal.Void IO.RealWorld → Nat

@[noinline] def pick (c : Clock) (w : ST.Internal.Void IO.RealWorld)
    (xs : Array String) (h : c.now w < xs.size) : String :=
  xs[c.now w]

def lookup (c : Clock) (xs : Array String) : BaseIO String := fun w =>
  if h : c.now w < xs.size then ⟨pick c w xs h, w⟩ else ⟨"none", w⟩

def lookupWith (now : ST.Internal.Void IO.RealWorld → Nat)
    (xs : Array String) : BaseIO String :=
  lookup ⟨now⟩ xs

def names : Array String := #["a", "b", "c", "d"]

def zero : Clock := ⟨fun _ => 0⟩

def other (w : ST.Internal.Void IO.RealWorld) : ST.Out Unit Nat :=
  ⟨zero.now w, ST.Internal.Void.mk ()⟩

def runOther (act : ST.Internal.Void IO.RealWorld → ST.Out Unit Nat) :
    BaseIO Nat := fun w => ⟨(act w).val, w⟩

def next (n : Nat) : BaseIO Nat := pure (n + 1)
END
  cat > rawclock_values.ml <<'END'
module R = Rawclock

let nat = Lean_types.Nat.of_int

let calls = ref 0

let now () =
  incr calls;
  nat (if !calls <= 1 then 0 else 1_000_000)
END
  cat rawclock_values.ml - > rawclock_client.ml <<'END'

let pure = Lean_value.unchecked_pure

let show n = print_endline (Lean_types.Nat.to_string n)

let () =
  Lean_program.start ();
  print_endline (R.lookup (pure R.zero) R.names ());
  print_endline (R.lookup_with (pure (fun () -> nat 2)) R.names ());
  show (R.zero ());
  show (R.run_other (pure R.other) ());
  show (R.next (nat 1) ())
END
  compile -c Rawclock.lean
  link Rawclock.cmx rawclock_client.ml -o rawclock.exe
  runs rawclock.exe 0 'a\nc\n0\n0\n2\n'
  while IFS='|' read -r kind use; do
    { cat rawclock_values.ml; echo "let _ = $use"; } > rawclock_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c rawclock_ill_typed.ml
  done <<'END'
private|ignore ({ R.now } : R.clock)
type|R.lookup now R.names ()
type|R.lookup R.zero R.names ()
type|R.lookup_with now R.names ()
type|R.run_other now ()
END
  while IFS= read -r line; do
    if ! grep -q -x -F -e "$line" ../_lean/Rawclock.mli; then
      echo "  $check: ../_lean/Rawclock.mli does not have the line: $line"
      return 1
    fi
  done <<'END'
type clock = private {
val next : Lean_types.Nat.t -> unit -> Lean_types.Nat.t
END
}

# OxCaml code runs an action of [IO], [BaseIO] or [EIO] with [()] for the
# token of the state of [IO]. It has no token of another state of [ST]: pure
# Lean code runs an action for such a state with a token of its own, and
# relies on nothing else running it. The interface gave the token of every
# state the type [unit] in a function that Lean code supplies. OxCaml code
# then wrote a reference of the state [Unit] from an action of [IO], between
# two reads of it by pure Lean code, which read outside an array. The token
# of a state other than that of [IO] is now a [Lean_value.t], also where the
# state is a type variable. OxCaml code uses a reference of [IO] through
# Lean functions that are written for the state of [IO]. A structure whose
# field takes such a token is abstract, and is one OxCaml type for a
# function that is written for the state of [IO] and for one that is
# polymorphic in the state.
check_tokens_of_other_states() {
  local kind use line
  cat > Statetable.lean <<'END'
def runUnit {α : Type} (act : ST Unit α) : α :=
  (act (ST.Internal.Void.mk ())).val

def fresh (n : Nat) : ST.Ref Unit Nat := runUnit (ST.mkRef n)

def peek (r : ST.Ref Unit Nat) : Nat := runUnit r.get

@[noinline] def pick (r : ST.Ref Unit Nat) (xs : Array String)
    (h : peek r < xs.size) : String :=
  xs[peek r]

def lookup (r : ST.Ref Unit Nat) (xs : Array String) (tick : BaseIO Unit) :
    BaseIO String := do
  if h : peek r < xs.size then
    tick
    return pick r xs h
  else return "none"

def names : Array String := #["a", "b", "c", "d"]

def bump {σ : Type} (r : ST.Ref σ Nat) : ST σ Unit := r.modify (· + 1)

def three : ST Unit Nat := pure 3

def newRef : BaseIO (IO.Ref Nat) := IO.mkRef 0

def ioBump (r : IO.Ref Nat) : BaseIO Unit := bump r

def ioGet (r : IO.Ref Nat) : BaseIO Nat := r.get

structure Writer (σ : Type) where
  write : ST.Ref σ Nat → Nat → ST σ Unit

def writer : Writer IO.RealWorld := ⟨fun r n => r.set (n + 1)⟩

def polyWriter {σ : Type} : Writer σ := ⟨fun r n => r.set n⟩

def useWriter (w : Writer IO.RealWorld) : BaseIO Nat := do
  let r ← IO.mkRef 0
  w.write r 42
  r.get

def ioWrite (w : Writer IO.RealWorld) (r : IO.Ref Nat) : BaseIO Unit :=
  w.write r 7
END
  cat > statetable_values.ml <<'END'
module T = Statetable

let nat = Lean_types.Nat.of_int

let cell = T.fresh (nat 1)
END
  cat statetable_values.ml - > statetable_client.ml <<'END'

let show n = print_endline (Lean_types.Nat.to_string n)

let () =
  Lean_program.start ();
  print_endline (T.lookup cell T.names (fun () -> ()) ());
  let r = T.new_ref () in
  T.io_bump r ();
  show (T.io_get r ());
  show (T.use_writer T.writer ());
  show (T.use_writer (T.poly_writer ()) ());
  T.io_write (T.poly_writer ()) r ();
  show (T.io_get r ())
END
  compile -c Statetable.lean
  link Statetable.cmx statetable_client.ml -o statetable.exe
  runs statetable.exe 0 'b\n1\n43\n42\n7\n'
  while IFS='|' read -r kind use; do
    { cat statetable_values.ml; echo "let _ = $use"; } \
      > statetable_ill_typed.ml
    fails_with "$(error_text "$kind")" \
      "${ocamlopt[@]}" "${flags[@]}" -c statetable_ill_typed.ml
  done <<'END'
type|Init__System__ST.st_prim_ref_set () () cell (nat 9) ()
type|T.bump () cell ()
type|T.bump () (T.new_ref ()) ()
type|T.three ()
field|T.use_writer { T.write = (fun _ _ () -> ()) } ()
END
  while IFS= read -r line; do
    if ! grep -q -x -F -e "$line" ../_lean/Statetable.mli; then
      echo "  $check: ../_lean/Statetable.mli does not have the line: $line"
      return 1
    fi
  done <<'END'
type 's writer
val three : Lean_value.unchecked -> Lean_types.Nat.t
val writer : Lean_types.Real_world.t writer
val poly_writer : unit -> 's writer
val use_writer : Lean_types.Real_world.t writer -> unit -> Lean_types.Nat.t
END
}

# The checks, in the order in which they run. Some use files that an earlier
# check has left.
checks=(
  stale_interface several_inputs archive_order imported_initialisers
  scalar_type_names array_element_types entry_point computed_field_types
  unsafe_declarations lean_directory_owner entry_point_record
  string_scan_bound handwritten_interface library_make library_compile_link
  library_errors library_parallel lower_case_units manifests
  library_export library_units library_from_export
  lean_units_in_archives lean_deps lean_version
  files_of_imports files_changed_during_command
  needed_lean
  closed_standard_streams
  malformed_lcnf too_many_parameters stubbed_extern missing_primitive
  unsupported_warning packed_imports descriptors_of_dropped_children
  descriptors_across_domains spawn_after_failed_flush polling_cost
  last_line_without_newline opening_cost nonblocking_standard_input
  host_sigpipe cache_repairs root_paths unsupported_modes link_lookup
  macro_initialisers initialiser_order attributes_added_later meta_imports
  runtime_exports unit_names
  externs_of_lean_libraries
  external_initialiser postponed_initialiser
  export_runs_nothing module_files lookalike_interface missing_record
  library_duplicates undeclared_companions search_scope
  outputs_outside_library unit_versions failed_elaboration untyped_ctoridx
  handles_sent_through_promises quick_start lookalike_units search_path_limits
  lean_deps_spaces wide_constructors module_names names_of_lean_modules
  untyped_ctoridx_position index_types_of_libraries index_types_in_modules
  index_of_empty_type index_names_in_module index_types_of_main
  default_only_match names_of_created_declarations
  refinement_at_join_points abandoned_comparison
  type_variables distinct_names
  reserved_names description_modules
  primitives_of_earlier_files main_not_last value_parameters
  types_with_invariants proof_parameters small_unboxed_fields
  unchecked_values small_integers pure_functions
  library_units_kept files_beside_outputs for_pack quoted_module_in_archive
  compiler_in_version_record options_of_generated_files common_mistakes
  options_that_do_not_apply backend_flags_of_command_line lcnf_without_runtime
  installed_licence needed_units runtime_of_link ordinary_link
  compilations_in_lean_directory
  queued_reader_at_the_end
  unboxed_fields_of_structures erased_type_arguments
  structures_with_one_field field_types
  reduction_limit_in_type_parameters
  erased_value_parameters hidden_types_in_interfaces minor_heap_at_link
  unsafe_casts big_numbers_of_lean
  exception_in_modify threads_of_one_domain thread_inside_a_task
  invalid_strings
  shared_mutable_values
  examination_order
  functions_of_the_token
  tokens_of_other_states
)

# Runs the check NAME and reports how it ended. A failure sets [failed] to 1.
# run_check must not be called as a condition, where set -e would have no
# effect in the subshell either.
run_check() {
  local check=$1 status reason reasons=
  rm -f "$check.skipped"
  set +e
  (set -e; "check_$check")
  status=$?
  set -e
  if [ "$status" != 0 ]; then
    echo "FAIL $check"
    failed=1
    return 0
  fi
  if [ -f "$check.skipped" ]; then
    while IFS= read -r reason; do
      reasons=${reasons:+$reasons; }$reason
    done < "$check.skipped"
    echo "SKIP $check: $reasons"
  else
    echo "PASS $check"
  fi
}

# Every function check_NAME is in [checks], once.
if [ "$(declare -F | sed -n 's/^declare -f check_//p' | sort)" \
     != "$(printf '%s\n' "${checks[@]}" | sort)" ]; then
  echo "$0: the list of checks is not the set of functions check_*" >&2
  exit 2
fi

rm -f checks_lean_library.made
rm -f checks_lean_export.made checks_lean_units.made
failed=0
for check in "${checks[@]}"; do
  run_check "$check"
done
exit $failed
