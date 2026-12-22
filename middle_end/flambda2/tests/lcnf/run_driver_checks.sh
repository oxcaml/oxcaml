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
  postponed_initialiser
  abandoned_comparison
  description_modules
  compilations_in_lean_directory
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
