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
  library_export library_units library_from_export
  lean_version
  files_of_imports files_changed_during_command
  needed_lean
  externs_of_lean_libraries
  postponed_initialiser
  abandoned_comparison
  description_modules
  runtime_of_link
  compilations_in_lean_directory
  unsafe_casts big_numbers_of_lean
  threads_of_one_domain thread_inside_a_task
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
