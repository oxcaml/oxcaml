(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(* Checks of the Lean runtime for which Lean itself cannot serve as an oracle.
   They cover results that Lean's own runtime gets wrong, laws as opposed to
   particular values, and behaviour that only an OxCaml program can observe or
   provoke (the collector, raw representations). The program runs every check
   and prints PASS or FAIL with the name of each. It exits with status 0 if
   every check passes, and 1 otherwise.

   To run it, with an installed compiler:

   {v
ocamlopt -I +unix -I +lean_runtime unix.cmxa lean_runtime.cmxa \
  runtime_checks.ml -o checks && ./checks
   v} *)

(* The functions of the runtime, together with the primitives that these checks
   need to construct their arguments and read their results. *)
module R = struct
  include Lean_runtime

  external tag : int# -> int = "%tag_int"

  external untag : int -> int# = "%untag_int"

  external box_int64 : int64_u -> int64 = "%box_int64"

  external unbox_int64 : int64 -> int64_u = "%unbox_int64"

  external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

  external unbox_nativeint : nativeint -> nativeint_u = "%unbox_nativeint"

  external box_float : float# -> float = "%box_float"

  external unbox_float : float -> float# = "%unbox_float"

  (* The argument of [nat_of_int] must not be negative. *)
  let nat_of_int = Lean_nat.nat_of_int

  let int_of_int = Lean_nat.int_of_int
end
module E = Lean_expr

exception Failed of string

(* Whether this process runs the checks. Otherwise it is a child run by a check,
   which reports a failure by its exit status. *)
let running_checks = ref false

(* Ends the running check with a failure, or the child with status 1. *)
let fail fmt =
  Printf.ksprintf
    (fun message ->
      if !running_checks
      then raise (Failed message)
      else (
        prerr_endline ("runtime_checks: " ^ message);
        exit 1))
    fmt

let check condition fmt =
  Printf.ksprintf (fun message -> if not condition then fail "%s" message) fmt

let nat = R.nat_of_int

(* An OxCaml value as a Lean value. *)
let to_value x = Lean_value.unsafe_from_obj (Obj.repr x)

let two_to n = R.lean_nat_pow (nat 2) (nat n)

let to_bool b = R.tag b <> 0

(* [Float.scaleB]: IEEE scaling, for exponents of any size. *)

let huge_exponents =
  List.concat_map
    (fun n ->
      let n = R.lean_nat_to_int n in
      [n; R.lean_int_neg n])
    [nat (1 lsl 31); nat ((1 lsl 31) + 1); two_to 40; two_to 62; two_to 70]

let special_floats =
  [ 0.;
    -0.;
    1.5;
    -2.;
    Float.nan;
    Float.infinity;
    Float.neg_infinity;
    Float.min_float;
    Float.max_float;
    4.9e-324;
    -4.9e-324 ]

(* The expected result of scaling by an exponent beyond the range of all finite
   numbers. *)
let scaled_far x ~up =
  if Float.is_nan x || (Float.is_integer x && x = 0.) || Float.abs x = infinity
  then x
  else if up
  then Float.copy_sign Float.infinity x
  else Float.copy_sign 0. x

let same_float a b =
  (Float.is_nan a && Float.is_nan b)
  || Int64.equal (Int64.bits_of_float a) (Int64.bits_of_float b)

let scaleb x i = R.box_float (R.lean_float_scaleb (R.unbox_float x) i)

let float32_bits (x : float) =
  R.tag (R.lean_float32_to_bits (R.lean_float_to_float32 (R.unbox_float x)))

let scaleb32 x i =
  let x = R.lean_float_to_float32 (R.unbox_float x) in
  R.tag (R.lean_float32_to_bits (R.lean_float32_scaleb x i))

let check_scaleb () =
  List.iter
    (fun x ->
      List.iter
        (fun i ->
          let up = not (to_bool (R.lean_int_dec_lt i (R.int_of_int 0))) in
          let expected = scaled_far x ~up in
          let exponent = Lean_nat.int_to_decimal i in
          check
            (same_float (scaleb x i) expected)
            "scaleB %h %s = %h, expected %h" x exponent (scaleb x i) expected;
          let expected32 =
            float32_bits
              (scaled_far
                 (Int32.float_of_bits (Int32.of_int (float32_bits x)))
                 ~up)
          in
          check
            (scaleb32 x i = expected32)
            "Float32 scaleB %h %s = %#x, expected %#x" x exponent (scaleb32 x i)
            expected32)
        huge_exponents)
    special_floats;
  (* Within range, scaling a number with few digits is an exact product. *)
  for n = -1000 to 1000 do
    let expected = 1.5 *. Float.pow 2. (Float.of_int n) in
    check (same_float (scaleb 1.5 (R.int_of_int n)) expected) "scaleB 1.5 %d" n
  done;
  for n = -120 to 120 do
    let expected = float32_bits (-1.5 *. Float.pow 2. (Float.of_int n)) in
    check (scaleb32 (-1.5) (R.int_of_int n) = expected) "Float32 scaleB %d" n
  done;
  (* Rounding happens once, to the nearest subnormal number, ties to even. *)
  check (same_float (scaleb 5. (R.int_of_int (-1076))) 4.9e-324) "subnormal";
  check
    (same_float (scaleb 3. (R.int_of_int (-1075))) (Int64.float_of_bits 2L))
    "tie to even, upwards";
  check (same_float (scaleb 1. (R.int_of_int (-1075))) 0.) "tie to even";
  check (same_float (scaleb (-1.) (R.int_of_int (-1075))) (-0.)) "negative tie"

(* An internal panic of the runtime, on the main domain or in a task, ends the
   program as in Lean. The runtime prints [INTERNAL PANIC: ] and the message on
   standard error. It then aborts if the environment variable
   [LEAN_ABORT_ON_PANIC] is set, and otherwise exits with status 1. Since
   nothing can catch such a panic, each one occurs in a new run of this
   program. The arguments of that run are [panic], the name of the panic in
   [panicking] and the place, or those described for [check_sizes]. *)

(* The places where the panic occurs: on the main domain, on the main domain
   while a never-ending task runs, in a task of the pool, or in a dedicated
   task. A program that continues prints a message to that effect on standard
   output. *)
let places = ["main"; "main, beside a task"; "task"; "dedicated"]

let in_place place f =
  match place with
  | "main" -> f ()
  | "main, beside a task" ->
    Lean_task.init ();
    let running = Atomic.make false in
    let rec forever () =
      Atomic.set running true;
      Unix.sleepf 0.01;
      forever ()
    in
    ignore (Lean_task.spawn forever ~priority:9 : unit Lean_task.t);
    (* Wait until the domain of the task has started. Starting a domain stops
       the world, which a stack about to overflow might not survive. *)
    while not (Atomic.get running) do
      Unix.sleepf 0.001
    done;
    f ()
  | "task" | "dedicated" ->
    Lean_task.init ();
    let priority = if String.equal place "task" then 0 else 9 in
    let task = Lean_task.spawn f ~priority in
    (* Not [Lean_task.get], which could run the task in this domain. *)
    while not (Lean_task.finished task) do
      Unix.sleepf 0.001
    done;
    print_endline "the program goes on"
  | _ -> fail "no place %s" place

(* Starts this program again with [args], with [LEAN_BACKTRACE] set to [0] and
   with [LEAN_ABORT_ON_PANIC] set only if [~abort] is true. The standard error
   of the new process goes to a new temporary file, which is only open for
   reading if [~unwritable] is true, so that writes to it fail. *)
let start_again ?(runparam = "") ?(env = []) ?(unwritable = false) ~abort args =
  let extra_env = env in
  let file = Filename.temp_file "runtime_checks" ".stderr" in
  let mode : Unix.open_flag = if unwritable then O_RDONLY else O_WRONLY in
  let stderr = Unix.openfile file [mode] 0 in
  let set var entry = String.starts_with ~prefix:(var ^ "=") entry in
  let env =
    List.filter
      (fun entry ->
        not
          (set "LEAN_ABORT_ON_PANIC" entry
          || set "LEAN_BACKTRACE" entry
          || set "OCAMLRUNPARAM" entry))
      (Array.to_list (Unix.environment ()))
  in
  let env = ("LEAN_BACKTRACE=0" :: extra_env) @ env in
  let env = if abort then "LEAN_ABORT_ON_PANIC=1" :: env else env in
  let env =
    match Sys.getenv_opt "OCAMLRUNPARAM", runparam with
    | None, "" -> env
    | Some params, "" | None, params -> ("OCAMLRUNPARAM=" ^ params) :: env
    | Some params, more -> ("OCAMLRUNPARAM=" ^ params ^ "," ^ more) :: env
  in
  let pid =
    Unix.create_process_env Sys.executable_name
      (Array.of_list (Sys.executable_name :: args))
      (Array.of_list env) Unix.stdin Unix.stdout stderr
  in
  Unix.close stderr;
  pid, file

let read_and_remove file =
  let text = In_channel.with_open_bin file In_channel.input_all in
  Sys.remove file;
  text

(* Runs this program again and returns how it ended, or [None] if it does not
   end within a minute, in which case it is killed. *)
let run_again_for_a_while ?runparam ?env ?(abort = false) args =
  let pid, file = start_again ?runparam ?env ~abort args in
  let rec wait tries =
    match Unix.waitpid [WNOHANG] pid with
    | 0, _ when tries = 0 ->
      Unix.kill pid Sys.sigkill;
      ignore (Unix.waitpid [] pid : int * Unix.process_status);
      None
    | 0, _ ->
      Unix.sleepf 0.01;
      wait (tries - 1)
    | _, status -> Some status
  in
  let status = wait 6000 in
  status, read_and_remove file

let run_again ?(abort = false) args =
  let pid, file = start_again ~abort args in
  let _, status = Unix.waitpid [] pid in
  status, read_and_remove file

let describe_status : Unix.process_status -> string = function
  | WEXITED n -> Printf.sprintf "exits with status %d" n
  | WSIGNALED n -> Printf.sprintf "is killed by signal %d" n
  | WSTOPPED n -> Printf.sprintf "is stopped by signal %d" n

let check_panics ?(places = places) what args message =
  let wanted = "INTERNAL PANIC: " ^ message ^ "\n" in
  List.iter
    (fun place ->
      match run_again_for_a_while (args @ [place]) with
      | Some status, text ->
        check
          (status = WEXITED 1 && String.equal text wanted)
          "%s in %s %s and prints %S on standard error, not status 1 and %S"
          what place (describe_status status) text wanted
      | None, text ->
        fail "%s in %s does not end the program (%S)" what place text)
    places

(* A bound variable whose index cannot be stored in the cached data of an
   expression stops the program, as under Lean, whether the index is given
   directly or results from lifting a variable. Lean lifts by any amount below
   2^63, and leaves the expression unchanged for a larger one. *)
let var = E.mk_bvar (nat 0)

let lift ?(start = 0) by = E.lean_expr_lift_loose_bvars var (nat start) by

let largest_bvar = (1 lsl 20) - 2

let bound_variable_panics : (string * (unit -> unit)) list =
  let expr f () = ignore (f () : E.expr) in
  [ ( "the bound variable 2^20 - 1",
      expr (fun () -> E.mk_bvar (nat (largest_bvar + 1))) );
    "the bound variable 2^62 - 1", expr (fun () -> E.mk_bvar (nat max_int));
    "the bound variable 2^62", expr (fun () -> E.mk_bvar (two_to 62));
    "lifting by 2^20 - 1", expr (fun () -> lift (nat (largest_bvar + 1)));
    "lifting by 2^62 - 1", expr (fun () -> lift (nat max_int));
    "lifting by 2^62", expr (fun () -> lift (two_to 62));
    ( "lifting by 2^63 - 1",
      expr (fun () -> lift (R.lean_nat_sub (two_to 63) (nat 1))) ) ]

let panicking =
  ("2^(2^32)", fun () -> ignore (two_to (1 lsl 32) : R.nat))
  :: ("Out_of_memory", fun () -> raise Out_of_memory)
  :: bound_variable_panics

let check_bound_variables () =
  ignore (E.mk_bvar (nat largest_bvar) : E.expr);
  ignore (lift (nat largest_bvar) : E.expr);
  List.iter
    (fun (what, _) ->
      check_panics what ["panic"; what] "too many bound variables")
    bound_variable_panics;
  check (lift (two_to 63) == var) "lifting by 2^63";
  check (lift ~start:1 (two_to 62) == var) "lifting no variable by 2^62"

(* The panics of [Nat] are internal panics, which abort when
   [LEAN_ABORT_ON_PANIC] is set, to any value. *)
let check_internal_panics () =
  check_panics "2^(2^32)" ["panic"; "2^(2^32)"] "Nat.pow exponent is too big";
  (* As in Lean, a task that runs out of memory ends the program. *)
  check_panics ~places:["task"; "dedicated"] "Out_of_memory"
    ["panic"; "Out_of_memory"] "out of memory";
  List.iter
    (fun place ->
      let status, text = run_again ~abort:true ["panic"; "2^(2^32)"; place] in
      check
        (status = WSIGNALED Sys.sigabrt
        && String.equal text "INTERNAL PANIC: Nat.pow exponent is too big\n")
        "2^(2^32) in %s under LEAN_ABORT_ON_PANIC %s and prints %S" place
        (describe_status status) text)
    ["main"; "dedicated"]

(* Exceptions that escape from a program set up by Lean_program.start,
   as the entry point of a Lean program is. Lean aborts a program whose stack
   overflows, and ends one that runs out of memory with an internal panic.
   Each exception is raised in a new run of this program, with the arguments
   [uncaught] and the name of the exception. *)
let rec deep n = if n = 0 then 0 else 1 + deep (n - 1)

let uncaught : (string * (unit -> unit)) list =
  [ "Out_of_memory", (fun () -> raise Out_of_memory);
    ( "Stack_overflow",
      fun () -> ignore (deep (Sys.opaque_identity max_int) : int) ) ]

let check_uncaught () =
  check_panics ~places:["main"] "An uncaught Out_of_memory"
    ["uncaught"; "Out_of_memory"] "out of memory";
  let aborts ~abort what wanted =
    let status, text = run_again ~abort ["uncaught"; what] in
    check
      (status = WSIGNALED Sys.sigabrt && String.equal text wanted)
      "An uncaught %s %s and prints %S, not SIGABRT and %S" what
      (describe_status status) text wanted
  in
  aborts ~abort:true "Out_of_memory" "INTERNAL PANIC: out of memory\n";
  aborts ~abort:false "Stack_overflow" "\nStack overflow detected. Aborting.\n"

(* [Promise.result!] of a promise dropped without being resolved. As in Lean,
   the panic is printed on the standard error of the process. The program then
   aborts under [LEAN_ABORT_ON_PANIC], and otherwise blocks indefinitely. The
   child, run with the argument [dropped], waits for such a result. *)
let wait_for_dropped () =
  Lean_task.init ();
  let result =
    let promise : Lean_value.t Lean_task.promise = Lean_task.new_promise () in
    Lean_task.map R.lean_option_get_or_block
      (Lean_task.promise_result promise)
      ~priority:0 ~sync:true
  in
  Gc.full_major ();
  ignore (Lean_task.get result : Lean_value.t);
  print_endline "the program goes on"

let check_dropped () =
  let wanted =
    "PANIC: Promise.result!: promise has been dropped without ever being \
     resolved\n"
  in
  (match run_again_for_a_while ~abort:true ["dropped"] with
  | Some status, text ->
    check
      (status = WSIGNALED Sys.sigabrt && String.equal text wanted)
      "Waiting for a dropped promise under LEAN_ABORT_ON_PANIC %s and prints \
       %S, not SIGABRT and %S"
      (describe_status status) text wanted
  | None, text ->
    fail
      "Waiting for a dropped promise under LEAN_ABORT_ON_PANIC does not end \
       the program (%S)"
      text);
  let pid, file = start_again ~abort:false ["dropped"] in
  let rec running tries =
    match Unix.waitpid [WNOHANG] pid with
    | 0, _ ->
      let text = In_channel.with_open_bin file In_channel.input_all in
      if String.equal text wanted || tries = 0
      then Ok text
      else (
        Unix.sleepf 0.01;
        running (tries - 1))
    | _, status -> Error status
  in
  (* After printing the panic, the child must still be waiting a little later,
     since a child that printed it and then continued would terminate. *)
  let rec stays tries =
    match Unix.waitpid [WNOHANG] pid with
    | 0, _ when tries = 0 -> Ok ()
    | 0, _ ->
      Unix.sleepf 0.01;
      stays (tries - 1)
    | _, status -> Error status
  in
  let outcome =
    match running 1000 with Ok _ -> stays 20 | Error status -> Error status
  in
  (match outcome with
  | Ok _ ->
    Unix.kill pid Sys.sigkill;
    ignore (Unix.waitpid [] pid : int * Unix.process_status)
  | Error _ -> ());
  let text = read_and_remove file in
  match outcome with
  | Ok _ ->
    check (String.equal text wanted)
      "Waiting for a dropped promise prints %S, not %S" text wanted
  | Error status ->
    fail "Waiting for a dropped promise %s and prints %S, not blocks"
      (describe_status status) text

(* The parameters with which the tasks of the pool run in fibers. The default
   sizes do not give this on every system: on macOS, the stack of a fiber is
   smaller than that of a domain. *)
let in_fibers = "Xmain_stack_size=1M,Xfiber_stack_size=1M"

(* A stack overflow in a task ends the program as in Lean: the runtime prints
   [Stack overflow detected. Aborting.] and aborts. The task runs either in a
   fiber or, with [Xmain_stack_size] above [Xfiber_stack_size], on the stack of
   its domain. The child is run with the arguments [overflow] and the place. *)
let check_task_overflow () =
  let wanted = "\nStack overflow detected. Aborting.\n" in
  List.iter
    (fun (stacks, runparam) ->
      List.iter
        (fun place ->
          match run_again_for_a_while ~runparam ["overflow"; place] with
          | Some status, text ->
            check
              (status = WSIGNALED Sys.sigabrt && String.equal text wanted)
              "A stack overflow in %s, %s, %s and prints %S, not SIGABRT and \
               %S"
              place stacks (describe_status status) text wanted
          | None, text ->
            fail "A stack overflow in %s, %s, does not end the program (%S)"
              place stacks text)
        ["task"; "dedicated"])
    [ "in a fiber", in_fibers;
      "on the stack of a domain", "Xmain_stack_size=2M,Xfiber_stack_size=1M" ]

(* A number of elements that no array can hold ends the program as Lean ends it
   when memory runs out. The number is not mistaken for a smaller one, and no
   block is allocated whose size the number does not fit in. Each array is
   created in a new run of this program, with the arguments [size], the name
   of the array, [e] and [d] for the number [2^e - d], and the place. Lean
   computes the size in bytes of an array of [n] words after a header of three
   words. From [n = 2^61 - 3], it panics with an integer overflow instead of
   running out of memory, up to the largest number that it accepts as a size:
   a scalar, below 2^63, or, for [Array.replicate], any number below 2^64. *)
let sized : (string * int option * (R.nat -> unit)) list =
  [ ( "an empty array",
      Some 63,
      fun n ->
        ignore (R.lean_mk_empty_array_with_capacity n : unit R.lean_array) );
    ( "an empty byte array",
      None,
      fun n -> ignore (R.lean_mk_empty_byte_array n : R.byte_array) );
    ( "an empty float array",
      Some 63,
      fun n -> ignore (R.lean_mk_empty_float_array n : R.float_array) );
    ( "an array",
      Some 64,
      fun n -> ignore (R.lean_mk_array n () : unit R.lean_array) );
    ( "a byte array",
      None,
      fun n -> ignore (R.lean_byte_array_replicate n (R.untag 1) : R.byte_array)
    );
    ( "a string",
      None,
      fun n -> ignore (R.lean_string_pushn "a" (R.untag 98) n : string) ) ]

let two_to_minus e d = R.lean_nat_sub (two_to e) (nat d)

let check_sizes () =
  List.iter
    (fun (what, words_below, make) ->
      make (nat 3);
      List.iter
        (fun (e, d) ->
          let n = two_to_minus e d in
          let overflows =
            match words_below with
            | None -> false
            | Some bits ->
              to_bool (R.lean_nat_dec_le (two_to_minus 61 3) n)
              && to_bool (R.lean_nat_dec_lt n (two_to bits))
          in
          check_panics
            (Printf.sprintf "%s of 2^%d - %d elements" what e d)
            ["size"; what; Int.to_string e; Int.to_string d]
            (if overflows
             then "integer overflow in runtime computation"
             else "out of memory"))
        [58, 0; 61, 4; 61, 3; 62, 0; 63, 1; 63, 0; 64, 1; 64, 0; 70, 0])
    sized

(* Orders on expressions: [lt] and [quickLt] are strict total orders whose
   equivalence is [==] on expressions. *)

let name s = E.mk_str E.anonymous s

let mdata entries = E.mk_mdata entries (E.mk_bvar (nat 0))

let no_info = E.No_info

let synthetic_info =
  E.Synthetic { pos = nat 1; end_pos = nat 2; canonical = R.untag 0 }

let atom s = E.Atom (no_info, s)

let ident ?(resolved = []) str start stop n =
  E.Ident
    (no_info, { E.str; start = nat start; stop = nat stop }, name n, resolved)

let node kind args =
  E.Node (no_info, name kind, Lean_array.of_list (List.map to_value args))

(* Values grouped into classes of equal values. The classes are in no
   particular order. *)
let value_classes : E.data_value list list =
  [ [E.Of_int (R.int_of_int 1); E.Of_int (R.int_of_int 1)];
    [E.Of_int (R.int_of_int 2)];
    [E.Of_int (R.int_of_int (-3))];
    [E.Of_int (R.lean_nat_to_int (two_to 80))];
    [E.Of_int (R.lean_int_neg (R.lean_nat_to_int (two_to 80)))];
    [E.Of_nat (nat 1)];
    [E.Of_string "a"];
    [E.Of_syntax E.Missing];
    [E.Of_syntax (atom "a"); E.Of_syntax (E.Atom (synthetic_info, "a"))];
    [E.Of_syntax (atom "b")];
    [E.Of_syntax (atom "")];
    [ E.Of_syntax (ident "xab" 1 3 "n");
      E.Of_syntax (ident "ab" 0 2 "n");
      (* An end that is not a character boundary is the end of the string. *)
      E.Of_syntax (ident "zzab" 2 77 "n") ];
    [E.Of_syntax (ident "ab" 0 2 "m")];
    [E.Of_syntax (ident "ab" 0 1 "n")];
    [E.Of_syntax (ident "ab" 0 2 "n" ~resolved:[E.Namespace (name "n")])];
    [E.Of_syntax (ident "ab" 0 2 "n" ~resolved:[E.Decl (name "n", [])])];
    [E.Of_syntax (ident "ab" 0 2 "n" ~resolved:[E.Decl (name "n", ["f"])])];
    [E.Of_syntax (node "k" [])];
    [E.Of_syntax (node "k" [atom "a"]); E.Of_syntax (node "k" [atom "a"])];
    [E.Of_syntax (node "k" [atom "b"])];
    [E.Of_syntax (node "k" [atom "a"; E.Missing])];
    [E.Of_syntax (node "l" [atom "a"])] ]

let exprs_of values =
  List.concat_map
    (fun value ->
      [ mdata [name "key", value];
        (* A later entry must still be compared when the first ones tie. *)
        mdata [name "key", value; name "z", E.Of_nat (nat 0)];
        mdata [name "first", E.Of_nat (nat 0); name "key", value] ])
    values

let check_order () =
  let classes = List.mapi (fun i values -> i, exprs_of values) value_classes in
  let all =
    List.concat_map
      (fun (i, exprs) -> List.mapi (fun j e -> (i, j mod 3), e) exprs)
      classes
  in
  let orders =
    [ ("lt", fun a b -> to_bool (E.lean_expr_lt a b));
      ("quickLt", fun a b -> to_bool (E.lean_expr_quick_lt a b)) ]
  in
  List.iter
    (fun (order, lt) ->
      List.iter
        (fun (ka, a) ->
          List.iter
            (fun (kb, b) ->
              let equal = to_bool (E.lean_expr_eqv a b) in
              check
                (equal = (ka = kb))
                "eqv on metadata classes %d.%d %d.%d" (fst ka) (snd ka) (fst kb)
                (snd kb);
              let related = Bool.to_int (lt a b) + Bool.to_int (lt b a) in
              check
                (related = if equal then 0 else 1)
                "%s is not total or not strict on metadata classes %d.%d %d.%d"
                order (fst ka) (snd ka) (fst kb) (snd kb);
              List.iter
                (fun (_, c) ->
                  if lt a b && lt b c
                  then check (lt a c) "%s is not transitive" order)
                all)
            all)
        all)
    orders

(* Budgeted equality: the cost of syntax, and budgets beyond [max_int]. *)

let budgeted a b budget =
  R.tag (E.lean_expr_eqv_budgeted a b (R.unbox_nativeint budget))

let check_budgets () =
  let lbool_true = 1 and undefined = 2 in
  let long () = E.Of_syntax (atom (String.make 256 'x')) in
  let a = mdata [name "key", long ()] and b = mdata [name "key", long ()] in
  check (budgeted a b 16n = undefined) "256 bytes of syntax fit a budget of 16";
  (* One for the expression, one for the entry, and for each side one for the
     value, two for the atom and 257 for its string. *)
  check (budgeted a b 521n = undefined) "syntax is undercharged";
  check (budgeted a b 522n = lbool_true) "syntax is overcharged";
  check (budgeted a a 0n = lbool_true) "the same expression costs something";
  List.iter
    (fun budget ->
      check
        (budgeted a b budget = lbool_true)
        "a budget of %nu is treated as a small one" budget)
    [Nativeint.min_int; -1n; Nativeint.of_int max_int; Nativeint.max_int]

(* Identities: constant for the lifetime of an object, wherever the collector
   moves it, and distinct for distinct objects. *)

let address (x : Obj.t) = Nativeint.to_int (R.box_nativeint (R.lean_ptr_addr x))

(* Fills the major heap and keeps a little of it, so that a compaction has
   something to move. *)
let[@inline never] sparse count =
  let all = Array.init (count * 100) (fun i -> Obj.repr (ref i)) in
  Gc.full_major ();
  Array.init count (fun i -> all.(i * 100))

let check_addresses when_ objects addresses =
  let seen = Hashtbl.create 64 in
  Array.iteri
    (fun i x ->
      check (address x = addresses.(i)) "an identity changed %s" when_;
      check (address x land 1 = 0) "an object has the identity of a scalar";
      check
        (not (Hashtbl.mem seen addresses.(i)))
        "two objects have the same identity %s" when_;
      Hashtbl.replace seen addresses.(i) ())
    objects

let check_identity () =
  check (address (Obj.repr 5) = 11) "the identity of a scalar";
  let old = sparse 3000 in
  let young = Array.init 1000 (fun i -> Obj.repr (ref (-i))) in
  let objects = Array.append old young in
  (* Half of the objects, including all the young ones, are identified before
     the minor collection moves the young objects. The other half are
     identified after it. *)
  let early = Array.sub objects 2000 2000 in
  let early_addresses = Array.map address early in
  Gc.minor ();
  check_addresses "in a minor collection" early early_addresses;
  let addresses = Array.map address objects in
  let compactions () = (Gc.quick_stat ()).compactions in
  let before = compactions () in
  Gc.compact ();
  check (compactions () > before) "Gc.compact did not compact";
  check_addresses "in a compaction" objects addresses;
  (* A compaction triggered by the collector itself, which requires a heap of
     several chunks. *)
  let old = sparse 30_000 in
  let addresses = Array.map address old in
  let control = Gc.get () in
  Gc.set { control with max_overhead = 1 };
  let before = compactions () in
  for _ = 1 to 5 do
    Gc.major ()
  done;
  Gc.set control;
  check (compactions () > before) "the collector did not compact by itself";
  check_addresses "in an automatic compaction" old addresses;
  (* Identities requested while the collector is running. *)
  let objects = Array.init 20_000 (fun i -> Obj.repr (ref i)) in
  let addresses = Array.map address objects in
  for round = 1 to 3 do
    if round = 2 then Gc.compact ();
    Array.iteri
      (fun i x ->
        ignore (Sys.opaque_identity (Array.make 30 i));
        check (address x = addresses.(i)) "an identity changed at last")
      objects
  done;
  check_addresses "in the end" objects addresses

(* Identities requested repeatedly, which a domain finds in its own table. An
   object that dies leaves its address to a later object, whose identity must
   be a new one. A second domain must obtain the same identities for the same
   objects. *)
let check_repeated_identities () =
  let latest = ref 0 in
  let check_new objects =
    let addresses = Array.map address objects in
    Array.iter
      (fun a -> check (a > !latest) "an identity was used again")
      addresses;
    latest := Array.fold_left max !latest addresses;
    addresses
  in
  (* Objects that die in the minor heap, where the next objects are allocated
     at the same addresses. *)
  for _ = 1 to 20 do
    let young = Array.init 3000 (fun i -> Obj.repr (ref i)) in
    let addresses = check_new young in
    check_addresses "when requested again" young addresses;
    Gc.minor ()
  done;
  (* Objects that die in the major heap. *)
  for _ = 1 to 5 do
    let old = sparse 3000 in
    let addresses = check_new old in
    Gc.minor ();
    check_addresses "when requested again" old addresses;
    Gc.full_major ()
  done;
  let objects = Array.init 5000 (fun i -> Obj.repr (ref i)) in
  let addresses = check_new objects in
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  let elsewhere =
    Domain.join
      (spawn (fun () ->
           let first = Array.map address objects in
           Gc.minor ();
           first, Array.map address objects))
  in
  check
    (fst elsewhere = addresses && snd elsewhere = addresses)
    "an identity differs in another domain";
  check_addresses "after another domain requested it" objects addresses

(* [Runtime.releaseFreeMemory] compacts the heap, which moves the objects in
   it. *)
let check_release () =
  let old = sparse 3000 in
  let addresses = Array.map address old in
  let before = (Gc.quick_stat ()).compactions in
  R.lean_runtime_release_free_memory ();
  check
    ((Gc.quick_stat ()).compactions > before)
    "releasing free memory did not compact";
  check_addresses "when free memory was released" old addresses

(* Raw substrings: positions that are not character boundaries, beyond the end,
   inverted or too big for a word. The expected results are those of Lean's
   definitions in [Init/Data/String/Substring.lean]. *)

let sub s start stop : R.substring = Obj.obj (Obj.repr (s, start, stop))

let position (n : R.nat) = R.lean_nat_big_to_decimal n

let show ss =
  let s, start, stop = (Obj.obj (Obj.repr ss) : string * R.nat * R.nat) in
  Printf.sprintf "%S[%s,%s]" s (position start) (position stop)

let expect what actual expected =
  check
    (String.equal actual expected)
    "%s = %s, expected %s" what actual expected

let check_substrings () =
  let e_a = "\xc3\xa9a" in
  let big = R.lean_nat_add (two_to 64) (nat 3) in
  let inside = sub e_a (nat 1) (nat 3) in
  expect "prev inside a character"
    (position (R.lean_substring_prev inside (nat 1)))
    "0";
  expect "prev at 0" (position (R.lean_substring_prev inside (nat 0))) "0";
  expect "prev of a big position"
    (position (R.lean_substring_prev inside big))
    "18446744073709551618";
  expect "prev beyond the end"
    (position (R.lean_substring_prev (sub "a" (nat 3) (two_to 63)) (nat 5)))
    "4";
  expect "prev from a big start"
    (position (R.lean_substring_prev (sub "a" big big) (nat 2)))
    "1";
  check
    (to_bool (R.lean_substring_beq inside (sub "" (nat 0) (nat 0))))
    "a substring that starts inside a character is not equal to the empty one";
  check
    (to_bool
       (R.lean_substring_beq
          (sub e_a (nat 0) (nat 1))
          (sub e_a (nat 0) (nat 3))))
    "an end inside a character is not treated as the end of the string";
  check
    (to_bool
       (R.lean_substring_beq (sub e_a big (nat 0)) (sub "x" (nat 1) (nat 0))))
    "inverted substrings are not equal";
  check
    (not
       (to_bool
          (R.lean_substring_beq
             (sub e_a (nat 0) (nat 2))
             (sub e_a (nat 2) (nat 3)))))
    "different substrings are equal";
  check
    (to_bool
       (R.lean_substring_beq
          (sub "xa" (nat 1) (nat 2))
          (sub e_a (nat 2) (nat 3))))
    "equal substrings of different strings are not equal";
  check
    (not
       (to_bool
          (R.lean_substring_isempty (sub "" big (R.lean_nat_add big (nat 1))))))
    "a substring between big positions is empty";
  check
    (to_bool (R.lean_substring_isempty (sub "abc" (nat 2) (nat 1))))
    "an inverted substring is not empty";
  expect "tostring from a big start"
    (R.lean_substring_tostring (sub "abc" big (R.lean_nat_add big (nat 1))))
    "";
  expect "tostring to a big end"
    (R.lean_substring_tostring (sub "abc" (nat 1) big))
    "bc";
  check
    (R.tag (R.lean_substring_get (sub "abc" (nat 1) (nat 3)) big) = 65)
    "get at a big position";
  expect "drop within the string"
    (show (R.lean_substring_drop (sub e_a (nat 0) (nat 3)) (nat 1)))
    (show (sub e_a (nat 2) (nat 3)));
  expect "drop stops at the end"
    (show (R.lean_substring_drop (sub e_a (nat 0) (nat 3)) big))
    (show (sub e_a (nat 3) (nat 3)));
  expect "drop only stops at the end itself"
    (show (R.lean_substring_drop (sub e_a (nat 0) (nat 1)) (nat 2)))
    (show (sub e_a (nat 3) (nat 1)));
  expect "drop of an inverted substring"
    (show (R.lean_substring_drop (sub "a" (nat 3) (nat 0)) (nat 300)))
    (show (sub "a" (nat 303) (nat 0)));
  expect "drop from a big start"
    (show (R.lean_substring_drop (sub "a" big (two_to 70)) (nat 2)))
    (show (sub "a" (R.lean_nat_add big (nat 2)) (two_to 70)));
  expect "drop up to a big end"
    (show
       (R.lean_substring_drop
          (sub "a" big (R.lean_nat_add big (nat 2)))
          (nat 7)))
    (show (sub "a" (R.lean_nat_add big (nat 2)) (R.lean_nat_add big (nat 2))));
  expect "extract between big positions"
    (show
       (R.lean_substring_extract
          (sub "a" (nat 0) (nat 1))
          big
          (R.lean_nat_add big (nat 1))))
    (show (sub "a" (nat 1) (nat 1)));
  expect "extract of nothing"
    (show (R.lean_substring_extract (sub "a" (nat 0) (nat 1)) big big))
    (show (sub "" (nat 0) (nat 0)));
  expect "extract from a big start"
    (show (R.lean_substring_extract (sub "a" big (two_to 70)) (nat 1) (nat 2)))
    (show (sub "a" (R.lean_nat_add big (nat 1)) (R.lean_nat_add big (nat 2))));
  let is_a c = c = 65 in
  expect "takewhile beyond the end, where every character is the default one"
    (show (R.lean_substring_takewhile (sub "a" (nat 3) (two_to 63)) is_a))
    (show (sub "a" (nat 3) (two_to 63)));
  expect "takewhile of nothing beyond the end"
    (show
       (R.lean_substring_takewhile
          (sub "a" (nat 3) (two_to 63))
          (fun c -> not (is_a c))))
    (show (sub "a" (nat 3) (nat 3)));
  expect "takewhile from a big start"
    (show (R.lean_substring_takewhile (sub "a" big (nat 0)) is_a))
    (show (sub "a" big big));
  check
    (to_bool
       (R.lean_substring_all (sub e_a (nat 0) (nat 3)) (fun c -> c <> 65)))
    "all"

(* Strings that are not valid UTF-8, which an OxCaml client can pass as a
   [String]. Lean's string functions that are compiled from Lean rely on what
   the primitives report about a string, and do not terminate when the
   primitives disagree: a search backwards for the start of a character never
   stopped in a string whose first byte continues a character, and a walk
   forwards stepped over the end of a string that ends inside an encoding. The
   primitives therefore read any bytes as a valid string of the same length, in
   which each byte that is not part of an encoding is the character [A]. The
   check reads that string with [lean_string_get_byte_fast], and requires the
   other primitives to agree with it at every position. *)
let invalid_strings =
  [ "\xff\xfe"; "abc\xe2"; "a\xf0\x9f"; "\xf8\x88\x80\x80\x80"; "\xc0\x80";
    "\xed\xa0\x80"; "\xf4\x90\x80\x80"; "\x80\x80\x80"; "\xe2"; "\xe2\x82";
    "\xf0\x9f\x98"; "x\xc3"; "\xe0\x80\x80"; "\xf0\x80\x80\x80"; "\xc1\xbf";
    "\xed\xbf\xbf"; "\xf5\x80\x80\x80"; "\xf7\xbf\xbf\xbf";
    "\xfc\x80\x80\x80\x80\x80"; "\xfe"; "\xff"; "a\x80b"; "\xc3\xa9\x80";
    "\xe2\x82\xac\xac"; "\xf0\x9f\x98\x80\x80\x80\x80\x80"; "\xc3\xc3\xa9";
    "\xe2\xc3\xa9"; "ab\xc3 "; " \x80 "; "\xbf\xbf\xbf\xbf\xbf\xbf\xbf\xbf\xbf";
    "\xc3\x28"; "\xe2\x28\xa1"; "\xe2\x82\x28"; "\xf0\x28\x8c\xbc";
    "\xf0\x90\x28\xbc"; "\xf0\x28\x8c\x28" ]

let valid_strings =
  [ "";
    "a";
    "h\xc3\xa9llo, \xe4\xb8\x96\xe7\x95\x8c \xf0\x9f\x98\x80";
    "\xc2\x80\xdf\xbf";
    "\xe0\xa0\x80\xed\x9f\xbf\xee\x80\x80\xef\xbf\xbf";
    "\xf0\x90\x80\x80\xf4\x8f\xbf\xbf" ]

let check_string_reading s =
  let size = String.length s in
  let int_of n = Lean_nat.small_nat_to_int n in
  let byte i = R.tag (R.lean_string_get_byte_fast s (nat i)) in
  let valid s i = to_bool (R.lean_string_is_valid_pos s (nat i)) in
  let next i = int_of (R.lean_string_utf8_next s (nat i)) in
  let prev i = int_of (R.lean_string_utf8_prev s (nat i)) in
  let get i = R.tag (R.lean_string_utf8_get s (nat i)) in
  let read = String.init size (fun i -> Char.chr (byte i)) in
  check (String.is_valid_utf_8 read) "%S is read as %S, which is not valid" s
    read;
  check
    ((not (String.is_valid_utf_8 s)) || String.equal read s)
    "%S, which is valid, is read as %S" s read;
  for i = 0 to size do
    (* In a valid string, a character starts at every byte that does not
       continue one. *)
    let starts = i = size || byte i land 0xc0 <> 0x80 in
    check
      (Bool.equal (valid s i) starts)
      "%S: position %d is valid: %b, but %S is read" s i (valid s i) read
  done;
  for i = 0 to size - 1 do
    let after = next i in
    if valid s i
    then begin
      let decoded = String.get_utf_8_uchar read i in
      let length = Uchar.utf_decode_length decoded in
      check
        (get i = Uchar.to_int (Uchar.utf_decode_uchar decoded))
        "%S: the character at %d is %d, but %S is read" s i (get i) read;
      check
        (R.lean_string_utf8_get_opt s (nat i) = Some (get i))
        "%S: get? at %d" s i;
      check (after = i + length) "%S: next %d = %d, but %S is read" s i after
        read;
      check (prev after = i) "%S: prev %d = %d, expected %d" s after
        (prev after) i;
      let replaced = R.lean_string_utf8_set s (nat i) (R.untag 0x5a) in
      check
        (String.equal replaced
           (String.sub s 0 i ^ "Z" ^ String.sub s after (size - after)))
        "%S: set at %d = %S" s i replaced
    end
    else begin
      check (after = i + 1) "%S: next %d = %d inside a character" s i after;
      check (get i = Char.code 'A') "%S: get at %d inside a character" s i;
      check
        (R.lean_string_utf8_get_opt s (nat i) = None)
        "%S: get? at %d inside a character" s i;
      check
        (String.equal (R.lean_string_utf8_set s (nat i) (R.untag 0x5a)) s)
        "%S: set at %d inside a character" s i
    end
  done;
  for i = 1 to size do
    let before = prev i in
    check
      (before >= 0 && before < i && valid s before && next before >= i)
      "%S: prev %d = %d" s i before
  done;
  for start = 0 to size + 1 do
    for stop = 0 to size + 1 do
      let extracted = R.lean_string_utf8_extract s (nat start) (nat stop) in
      let expected =
        if start >= stop || start >= size || not (valid s start)
        then ""
        else
          let stop = if stop > size || not (valid s stop) then size else stop in
          String.sub s start (stop - start)
      in
      check
        (String.equal extracted expected)
        "%S: extract %d %d = %S, expected %S" s start stop extracted expected
    done
  done;
  (* The functions that walk a string go from one character to the next. *)
  let characters =
    List.length (List.filter (valid s) (List.init size Fun.id))
  in
  check
    (R.lean_string_foldl (fun count (_ : int) -> count + 1) 0 s = characters)
    "%S: foldl does not visit %d characters" s characters;
  check
    (int_of (R.lean_string_offsetofpos s (nat size)) = characters)
    "%S: the end is not character %d" s characters;
  check
    (String.equal (R.lean_string_drop s (nat characters)) ""
    && String.equal (R.lean_string_dropright s (nat characters)) "")
    "%S: dropping %d characters leaves something" s characters;
  (* Two ranges that are found equal, one of which starts and ends at a
     character boundary, both do. *)
  List.iter
    (fun other ->
      let other_size = String.length other in
      for from = 0 to size do
        for other_from = 0 to other_size do
          for length = 1 to Int.min (size - from) (other_size - other_from) do
            let equal =
              to_bool
                (R.lean_string_memcmp s other (nat from) (nat other_from)
                   (nat length))
            in
            check
              ((not equal)
              || (not (valid s from && valid s (from + length)))
              || (valid other other_from && valid other (other_from + length))
              )
              "%S from %d and %S from %d: %d bytes are equal, and are not \
               characters in both"
              s from other other_from length
          done
        done
      done;
      check
        ((not (to_bool (R.lean_string_isprefixof s other))) || valid other size)
        "%S is a prefix of %S, which has no character boundary at %d" s other
        size)
    [ s ^ "\xa9";
      s ^ "\x80\x80";
      "\xe2" ^ s;
      "\xf0\x9f" ^ s ^ "\x80";
      "\xc3\xa9" ^ s ]

let check_invalid_strings () =
  List.iter check_string_reading invalid_strings;
  List.iter check_string_reading valid_strings;
  List.iter
    (fun a -> List.iter (fun b -> check_string_reading (a ^ b)) invalid_strings)
    (invalid_strings @ valid_strings);
  (* Bytes chosen among those that start, continue and cannot occur in an
     encoding. *)
  let bytes =
    "a\x80\x8f\x90\x9f\xa0\xbf\xc0\xc2\xdf\xe0\xe1\xed\xef\xf0\xf1\xf4\xf5\xff"
  in
  let state = Random.State.make [| 20 |] in
  for _ = 1 to 5_000 do
    check_string_reading
      (String.init
         (Random.State.int state 9)
         (fun _ -> bytes.[Random.State.int state (String.length bytes)]))
  done

(* Deep copies share nothing with the original and preserve its sharing. Values
   that cannot be copied are rejected as in Lean. *)

let copy (x : 'a) : ('a, string) result =
  match R.lean_runtime_deep_copy x with
  | Ok copy -> Ok copy
  | Error (Lean_io.User_error message) -> Error message
  | Error _ -> Error "another error"

let copy_exn what x =
  match copy x with
  | Ok copy -> copy
  | Error message -> fail "%s is not copied: %s" what message

let refused what x message =
  match copy x with
  | Ok _ -> fail "%s is copied" what
  | Error actual -> expect what actual message

let fresh what a b =
  check (a = b) "the copy of %s differs" what;
  check (Obj.repr a != Obj.repr b) "the copy of %s is the original" what

type record =
  { text : string;
    number : int64_u;
    list : string list
  }

let check_copy () =
  check (copy_exn "a scalar" 5 = 5) "the copy of a scalar";
  let s = String.concat "" ["a"; "b"; "c"] in
  fresh "a string" s (copy_exn "a string" s);
  fresh "the empty string" "" (copy_exn "the empty string" "");
  fresh "a boxed number" 77L (copy_exn "a boxed number" 77L);
  fresh "a float" 2.5 (copy_exn "a float" 2.5);
  let big = two_to 100 in
  let big' = copy_exn "a big number" big in
  check (big != big' && to_bool (R.lean_nat_dec_eq big big')) "a big number";
  let pair = Sys.opaque_identity (s, s) in
  let first, second = copy_exn "a pair" pair in
  check (first != s && String.equal first s) "the copy of a field is not fresh";
  check (first == second) "sharing is not preserved";
  let record = { text = s; number = R.unbox_int64 5L; list = [s; "x"] } in
  let record' = copy_exn "a mixed block" record in
  check
    (record' != record
    && String.equal record'.text s
    && record'.text != s
    && Int64.equal (R.box_int64 record'.number) 5L
    && List.hd record'.list == record'.text)
    "a mixed block";
  let long = List.init 500_000 (fun i -> i, s) in
  let long' = copy_exn "a long list" long in
  check (long = long') "a long list";
  check
    (snd (List.hd long') == snd (List.nth long' 499_999))
    "sharing in a list";
  let array = R.lean_array_mk [s; s; "y"] in
  let array' = copy_exn "an array" array in
  check (array != array') "the copy of an array is the original";
  (match R.lean_array_to_list array' with
  | [a; b; "y"] when a == b && a != s && String.equal a s -> ()
  | _ -> fail "an array");
  (* An update of the original must not be visible in the copy, and vice
     versa. *)
  let updated = R.lean_array_push array "z" in
  check
    (List.length (R.lean_array_to_list array') = 3)
    "the copy of an array changed";
  check (List.length (R.lean_array_to_list updated) = 4) "an array";
  let bytes = R.lean_string_to_utf8 "bytes" in
  let bytes' = copy_exn "a byte array" bytes in
  check
    (bytes != bytes' && to_bool (R.lean_sarray_dec_eq bytes bytes'))
    "a byte array";
  let floats = R.lean_float_array_mk (R.lean_array_mk [1.5; 2.5]) in
  let floats' = copy_exn "a float array" floats in
  check
    (floats != floats'
    && R.lean_array_to_list (R.lean_float_array_data floats') = [1.5; 2.5])
    "a float array";
  (* Closures: the environment is copied, the code is shared. *)
  let captured = Sys.opaque_identity (String.concat "" ["en"; "v"]) in
  let rec f x = if x = 0 then captured else g (x - 1)
  and g x = if x = 0 then captured ^ "!" else f (x - 1) in
  let f = Sys.opaque_identity f and g = Sys.opaque_identity g in
  let f', g' = copy_exn "closures" (f, g) in
  check (f' != f && g' != g) "the copy of a closure is the original";
  check (String.equal (f' 3) "env!" && String.equal (g' 3) "env") "a closure";
  check (f' 0 != captured && f' 0 == f' 2) "the environment of a closure";
  let partial = Sys.opaque_identity (fun a b -> a ^ b) captured in
  let partial' = copy_exn "a partial application" partial in
  check (String.equal (partial' "?") "env?") "a partial application";
  (* Thunks and tasks, once they have their values. *)
  let thunk = R.lean_mk_thunk (fun () -> s ^ "!") in
  refused "a thunk that is not evaluated" thunk
    "only evaluated Thunks can be copied";
  let value = R.lean_thunk_get_own thunk in
  let thunk', value' = copy_exn "a thunk" (thunk, value) in
  check (thunk' != thunk) "the copy of a thunk is the original";
  check (R.lean_thunk_get_own thunk' == value' && value' != value) "a thunk";
  let task = R.lean_task_pure s in
  let task', s' = copy_exn "a task" (task, s) in
  check (task' != task && R.lean_task_get task' == s' && s' != s) "a task";
  let promise = R.lean_io_promise_new () in
  refused "a promise that is not resolved" promise
    "only resolved Promises can be copied";
  refused "a task that has not finished"
    (Lean_task.promise_result promise)
    "only finished Tasks can be copied";
  refused "a nested task that has not finished"
    (s, [Lean_task.promise_result promise])
    "only finished Tasks can be copied";
  R.lean_io_promise_resolve s promise;
  let promise', result' =
    copy_exn "a promise" (promise, Lean_task.promise_result promise)
  in
  check
    (promise' != promise && Lean_task.promise_result promise' == result')
    "a promise";
  (match R.lean_task_get result' with
  | Some copied when copied != s && String.equal copied s -> ()
  | Some _ | None -> fail "the value of a promise");
  (* References and external objects. *)
  refused "a reference" (R.lean_st_mk_ref (to_value s)) "Refs cannot be copied";
  refused "a nested reference"
    (s, [R.lean_st_mk_ref (to_value s)])
    "Refs cannot be copied";
  let captured_ref = R.lean_st_mk_ref (to_value s) in
  refused "a reference in a closure"
    (fun () -> R.lean_st_ref_get captured_ref)
    "Refs cannot be copied";
  refused "a channel" (s, stdout) "external objects cannot be copied";
  (* A copy survives the collector, and so does the original. *)
  Gc.compact ();
  check (long = long') "a long list, after a collection";
  check (String.equal (f' 3) "env!") "a closure, after a collection"

(* Sharing of common subterms: the result is equal to the value, equal
   subterms of the result are a single block, and objects that Lean does not
   traverse are returned unchanged. The function that shares is checked here.
   [ShareCommon.shareCommon] does not call it, and returns its argument, since
   the value may contain mutable values of an OxCaml client. *)

let share (x : 'a) : 'a =
  Obj.obj (Lean_value.to_obj (Lean_share_common.share_common (to_value x)))

let unshared s = Sys.opaque_identity (String.concat "" [s; ""])

let check_share () =
  let references = ref 0, ref 0 in
  let kept = R.lean_sharecommon_quick references in
  check
    (kept == references && fst kept != snd kept)
    "ShareCommon.shareCommon does not return its argument";
  check (share 5 = 5) "sharing a scalar";
  let s = unshared "abc" in
  check (share s == s) "a string alone is not kept";
  let a, b = share (unshared "abc", unshared "abc") in
  check (a == b && String.equal a "abc") "equal strings are not shared";
  let a, b = share (unshared "abc", unshared "abd") in
  check (a != b && String.equal b "abd") "different strings are shared";
  let boxed n = Sys.opaque_identity (Int64.add n 0L) in
  let a, b, c = share (boxed 77L, boxed 77L, boxed 78L) in
  check (a == b && a != c && Int64.equal c 78L) "boxed numbers";
  let a, b = share (boxed 0L, boxed Int64.min_int) in
  check (a != b && Int64.equal b Int64.min_int) "the top bit of a number";
  let narrow n = Sys.opaque_identity (Int32.add n 0l) in
  let a, b, c = share (narrow 7l, narrow 7l, narrow (-7l)) in
  check (a == b && a != c && Int32.equal c (-7l)) "boxed 32-bit numbers";
  let float x = Sys.opaque_identity (x +. 0.) in
  (* The compiler may box a float again where it is used as a float. *)
  let floats =
    Obj.repr (share (float 2.5, float 2.5, float 0., -.float 0.))
  in
  let field = Obj.field floats in
  check
    (field 0 == field 1
    && field 2 != field 3
    && same_float (Obj.obj (field 3)) (-0.))
    "floats";
  (* A 64-bit number and a float with the same bits are not shared. *)
  let pair = Obj.repr (share (boxed (Int64.bits_of_float 2.5), float 2.5)) in
  check (Obj.field pair 0 != Obj.field pair 1) "a number shared with a float";
  let a, b, c = share (two_to 100, two_to 100, two_to 101) in
  check (a == b && a != c) "big numbers";
  check (to_bool (R.lean_nat_dec_eq c (two_to 101))) "a big number changed";
  let record n = { text = unshared "t"; number = n; list = [unshared "t"] } in
  let five = R.unbox_int64 5L and six = R.unbox_int64 6L in
  let a, b, c = share (record five, record five, record six) in
  check (a == b && a != c) "mixed blocks";
  check
    (a.text == List.hd a.list
    && a.text == c.text
    && Int64.equal (R.box_int64 c.number) 6L)
    "the fields of mixed blocks";
  (* Constructors with the same fields and different tags. *)
  let a, b = share (Either.Left (unshared "e"), Either.Right (unshared "e")) in
  check
    (Obj.repr a != Obj.repr b
    && Either.fold ~left:Fun.id ~right:Fun.id a
       == Either.fold ~left:Fun.id ~right:Fun.id b)
    "constructors";
  (* Long lists, which a traversal by recursion would not survive. *)
  let long () = List.init 500_000 (fun i -> i land 3, unshared "long") in
  let pair = long (), long () in
  let a, b = share pair in
  check (a == b && a = fst pair) "long lists";
  check (snd (List.hd a) == snd (List.nth a 499_999)) "sharing in a list";
  check (List.nth a 3 == List.nth a 7) "equal elements of a list";
  (* A value that has already been shared is returned unchanged, also when it
     occurs many times in a larger value. *)
  check (share a == a) "a shared value is not kept";
  let dag = List.init 40 (fun _ -> a) in
  check (List.hd (fst (share (dag, dag))) == a) "a value used many times";
  (* Arrays. *)
  let array () = R.lean_array_mk [unshared "x"; unshared "x"; unshared "y"] in
  let a, b, c = share (array (), array (), R.lean_array_mk [unshared "x"]) in
  check (a == b && a != c) "arrays";
  (match R.lean_array_to_list a, R.lean_array_to_list c with
  | [x; x'; "y"], [x''] when x == x' && x == x'' -> ()
  | _ -> fail "the elements of arrays");
  let pushed = R.lean_array_push a "z" in
  check
    (List.length (R.lean_array_to_list b) = 3
    && List.length (R.lean_array_to_list pushed) = 4)
    "updating a shared array";
  (* An array and one made from it by an update. *)
  let old = R.lean_array_mk [unshared "o"; unshared "p"] in
  let updated = R.lean_array_push old (unshared "o") in
  let old', updated' = share (old, updated) in
  (match R.lean_array_to_list old', R.lean_array_to_list updated' with
  | [o; "p"], [o'; "p"; o''] when o == o' && o == o'' -> ()
  | _ -> fail "an array that was updated");
  let empty () = R.lean_array_mk [] in
  let a, b = share (empty (), empty ()) in
  check (a == b && R.lean_array_to_list a = []) "empty arrays";
  let bytes s = R.lean_string_to_utf8 (unshared s) in
  let a, b, c, d = share (bytes "by", bytes "by", bytes "bz", unshared "by") in
  check (a == b && a != c && Obj.repr a != Obj.repr d) "byte arrays";
  check (to_bool (R.lean_sarray_dec_eq c (bytes "bz"))) "a byte array";
  let longer = R.lean_byte_array_push (bytes "b") (R.untag (Char.code 'y')) in
  let a, b = share (longer, bytes "by") in
  check (a == b) "a byte array made by a push and one made at once";
  let floats l = R.lean_float_array_mk (R.lean_array_mk l) in
  let a, b, c = share (floats [1.5; 0.], floats [1.5; 0.], floats [1.5; -0.]) in
  check (a == b && a != c) "float arrays";
  (* Float arrays that differ only in the signs of their elements are
     distinguished directly, without comparing each array with every other.
     The check uses 512 arrays of 64 elements, each present twice. *)
  let signs n =
    Lean_sarray.Float_array.of_buffer
      (Float.Array.init 64 (fun i ->
           if (n lsr (i mod 9)) land 1 = 1 then -1. else 1.))
  in
  let rows () = List.init 512 signs in
  let both = rows (), rows () in
  let allocated = Gc.allocated_bytes () in
  let a, b = share both in
  let allocated = Gc.allocated_bytes () -. allocated in
  check
    (List.for_all2 ( == ) a b
    && List.for_all2
         (fun row n ->
           Lean_sarray.Float_array.to_buffer row
           = Lean_sarray.Float_array.to_buffer (signs n))
         a
         (List.init 512 Fun.id))
    "float arrays that differ in signs";
  check (allocated < 2e7)
    "sharing float arrays that differ in signs allocates %.0f MB"
    (allocated /. 1e6);
  (* Objects returned unchanged: closures, thunks, tasks, references and
     external objects. *)
  let captured = unshared "env" in
  let f = Sys.opaque_identity (fun () -> captured, unshared "env") in
  let g = Sys.opaque_identity (fun () -> captured, unshared "env") in
  let f', g', s' = share (f, g, unshared "env") in
  check (f' == f && g' == g && s' != captured) "closures";
  let thunk () = R.lean_thunk_pure (unshared "th") in
  let pair = thunk (), thunk () in
  let a, b = share pair in
  check (a == fst pair && b == snd pair) "thunks";
  let task () = R.lean_task_pure (unshared "ta") in
  let pair = task (), task () in
  let a, b = share pair in
  check (a == fst pair && b == snd pair) "tasks";
  let reference () = R.lean_st_mk_ref (to_value (unshared "r", unshared "r")) in
  let pair = reference (), reference () in
  let a, b = share pair in
  check (a == fst pair && b == snd pair) "references";
  let x, y = Obj.obj (Lean_value.to_obj (R.lean_st_ref_get a)) in
  check (x != y && String.equal x y) "the value of a reference was shared";
  let promise = R.lean_io_promise_new () in
  (* Without [Sys.opaque_identity], the compiler would use the promise itself
     as the block [Some task], which has the same representation. *)
  let task = Sys.opaque_identity (Lean_task.promise_result promise) in
  let a, b, c = share (promise, Some task, Some task) in
  check (a == promise && Obj.repr a != Obj.repr b) "a promise";
  (match b, c with
  | Some b, Some c when b == task && c == task -> ()
  | _ -> fail "values that look like promises");
  R.lean_io_promise_resolve (unshared "kept") promise;
  (* An object of the runtime without a mark is returned unchanged. *)
  let handle = Sys.opaque_identity (Some stdout, None, true) in
  let handle' = Sys.opaque_identity (Some stderr, None, true) in
  let a, b = share (handle, handle') in
  check (a == handle && b == handle') "external objects";
  let _, _, wrapped = share (unshared "w", unshared "w", (handle, [stderr])) in
  check (fst wrapped == handle) "a nested external object";
  (* The result survives the collector. *)
  let pair = long (), long () in
  let a, b = share pair in
  Gc.compact ();
  check (a == b && a = fst pair) "long lists, after a collection"

(* Identities and copies while the collector compacts as often as it can: at
   the end of every major collection, and hence at any allocation. The tables
   that look up objects by address must keep up, and must remain correct when
   a compaction interrupts them. The collector compacts on its own only when
   the heap has several chunks, which a program cannot arrange, so an alarm
   requests the compactions. *)

type chain =
  | End
  | Link of int * string * chain

let[@inline never] chain length =
  let labels =
    Array.init 100 (fun i -> Sys.opaque_identity (string_of_int i))
  in
  let rec build acc i =
    if i = length
    then acc
    else build (Link (i, labels.(i mod 100), acc)) (i + 1)
  in
  build End 0

let rec check_chain_copy source copy labels remaining =
  match source, copy with
  | End, End -> check (remaining = 0) "a copied list is short"
  | Link (i, label, source), Link (j, copied, copy) ->
    check (i = j && String.equal label copied) "a copied list differs";
    check (label != copied) "a copied list shares a string with the original";
    (match labels.(i mod 100) with
    | None -> labels.(i mod 100) <- Some copied
    | Some first -> check (first == copied) "a copied list lost its sharing");
    check_chain_copy source copy labels (remaining - 1)
  | End, Link _ | Link _, End -> fail "a copied list has another length"

let identities_while_compacting ~count ~rounds =
  let objects = Array.init count (fun i -> Obj.repr (ref i)) in
  let addresses = Array.map address objects in
  for _ = 1 to rounds do
    Array.iteri
      (fun i x ->
        ignore (Sys.opaque_identity (Array.make 8 i));
        check
          (address x = addresses.(i))
          "an identity changed under compaction")
      objects
  done;
  check_addresses "under compaction" objects addresses

let check_frequent_compaction () =
  let control = Gc.get () in
  let compactions () = (Gc.quick_stat ()).compactions in
  let before = compactions () in
  Gc.set
    { control with
      minor_heap_size = 4096;
      space_overhead = 1;
      max_overhead = 0
    };
  let alarm = Gc.create_alarm Gc.compact in
  identities_while_compacting ~count:50_000 ~rounds:5;
  let source = chain 50_000 in
  check_chain_copy source
    (copy_exn "a long list" source)
    (Array.make 100 None) 50_000;
  Lean_identity.For_testing.without_index (fun () ->
      identities_while_compacting ~count:1000 ~rounds:3;
      let source = chain 1000 in
      check_chain_copy source
        (copy_exn "a list" source)
        (Array.make 100 None) 1000);
  Gc.delete_alarm alarm;
  Gc.set control;
  check (compactions () - before >= 50) "the collector compacted too little"

(* Arrays under pressure from the collector. An array is a tree of blocks (see
   [lean_vector.ml]): leaves of [width] elements under inner nodes of up to 32
   children, with the last elements in a tail. 48 versions of an array are kept
   and updated, with a small minor heap and collections of every kind in
   between. After about one update in four, a version chosen at random is
   compared with its expected contents. All the versions are compared at the
   end. The sizes are those at which an array gains or loses a leaf, an inner
   node or a level, and the updates keep each array near its initial size. *)

type 'a versioned =
  { make : int array -> 'a;
    size : 'a -> int;
    get : 'a -> int -> int;
    (* All the elements, read by means other than [get]. *)
    elements : ('a -> int array) array;
    (* The number of elements in a full leaf, and in a given leaf. *)
    width : int;
    leaf_length : Obj.t -> int;
    (* Each function applies a random update to the given version and returns
       the new version. It applies the same update to the copy of the elements,
       which alone determines the expected contents of the version: nothing
       read from an array goes into a copy. *)
    updates : (Random.State.t -> 'a -> int array -> 'a * int array) array
  }

let collect state =
  match Random.State.int state 4096 with
  | 0 -> Gc.compact ()
  | n when n < 8 -> Gc.full_major ()
  | n when n < 64 -> ignore (Gc.major_slice 0 : int)
  | n when n < 512 -> Gc.minor ()
  | _ -> ()

(* Checks that every block of an array has exactly the fields that it needs.
   The array is a record of its mark, its size, the depth of its tree (in bits
   of the index of a leaf), the root of the tree and the tail. *)
let check_shape name ~width ~leaf_length (a : Obj.t) =
  let size : int = Obj.obj (Obj.field a 1) in
  let shift : int = Obj.obj (Obj.field a 2) in
  let root = Obj.field a 3 in
  let in_tree = if size <= width then 0 else (size - 1) / width * width in
  check
    (Obj.size a = 5 && leaf_length (Obj.field a 4) = size - in_tree)
    "%s: a tail of %d elements in an array of %d" name
    (leaf_length (Obj.field a 4))
    size;
  (* [node] contains [leaves] leaves, and every child except the last contains
     as many as it can. *)
  let rec check_node node shift ~leaves =
    let each = 1 lsl shift in
    let children = Obj.size node in
    check
      (Obj.tag node = 0 && children = (leaves + each - 1) / each)
      "%s: a node of %d children for %d leaves" name children leaves;
    for i = 0 to children - 1 do
      let child = Obj.field node i in
      if shift = 0
      then
        check (leaf_length child = width) "%s: a leaf that is not full" name
      else check_node child (shift - 5) ~leaves:(min each (leaves - (i * each)))
    done
  in
  check_node root shift ~leaves:(in_tree / width);
  check
    (shift = 0 || Obj.size root >= 2)
    "%s: a root of %d children above other nodes" name (Obj.size root)

let check_versions name (v : _ versioned) ~seed ~size ~steps =
  let state = Random.State.make [| seed; size |] in
  let count = 48 in
  let first = Array.init size (fun i -> i mod 250) in
  let versions = Array.make count (v.make first, first) in
  let newest = ref 0 in
  let verify ~step i =
    let a, expected = versions.(i) in
    check
      (v.size a = Array.length expected)
      "%s (seed %d, size %d), version %d after step %d: size %d; expected %d"
      name seed size i step (v.size a) (Array.length expected);
    check_shape name ~width:v.width ~leaf_length:v.leaf_length (Obj.repr a);
    Array.iteri
      (fun j x ->
        check
          (v.get a j = x)
          "%s (seed %d, size %d), version %d after step %d: element %d is %d; \
           expected %d"
          name seed size i step j (v.get a j) x)
      expected;
    let how = Random.State.int state (Array.length v.elements) in
    check
      (v.elements.(how) a = expected)
      "%s (seed %d, size %d), version %d after step %d: its elements, read in \
       way %d"
      name seed size i step how
  in
  for step = 1 to steps do
    (* Usually the most recent version. *)
    let from =
      if Random.State.int state 5 = 0
      then Random.State.int state count
      else !newest
    in
    let a, expected = versions.(from) in
    (* The updates rely on the size of the copy. *)
    check
      (v.size a = Array.length expected)
      "%s (seed %d, size %d), version %d to update at step %d: size %d; \
       expected %d"
      name seed size from step (v.size a) (Array.length expected);
    let update = v.updates.(Random.State.int state (Array.length v.updates)) in
    let next = update state a expected in
    let into = Random.State.int state count in
    versions.(into) <- next;
    newest := into;
    collect state;
    if Random.State.int state 4 = 0
    then verify ~step (Random.State.int state count)
  done;
  for i = 0 to count - 1 do
    verify ~step:steps i
  done

(* The initial sizes, for leaves of [width] elements, and the number of updates
   for each: an empty array and a small one; a full tail, and one element more;
   a tree of 32 leaves, which is one inner node, and one element more; and a
   tree of 1024 leaves, which is a full level, and one element more. *)
let sizes ~width =
  [ 0, 2_000;
    6, 6_000;
    width, 6_000;
    width + 1, 3_000;
    33 * width, 3_000;
    (33 * width) + 1, 3_000;
    1025 * width, 250;
    (1025 * width) + 1, 250 ]

(* The value stored for a number in an array of values: the number itself, a
   block allocated for it, a boxed float, or a block that has long been in the
   major heap. *)
let old_blocks = Array.init 64 (fun i -> to_value (ref i))

let element state n =
  match Random.State.int state 4 with
  | 0 -> to_value n
  | 1 -> to_value (Some n)
  | 2 -> to_value (float_of_int n)
  | _ -> if n < 64 then old_blocks.(n) else to_value (ref n)

let number (x : Obj.t) : int =
  if Obj.is_int x
  then Obj.obj x
  else if Obj.tag x = Obj.double_tag
  then int_of_float (Obj.obj x)
  else Obj.obj (Obj.field x 0)

let element_number x = number (Lean_value.to_obj x)

(* The contents of the arrays: any values, or small numbers only. *)
type elements =
  | Any
  | Small

let value_arrays elements : Lean_array.t versioned =
  let element state n =
    match elements with Any -> element state n | Small -> to_value n
  in
  let fresh state = Random.State.int state 1000 in
  let index state expected = Random.State.int state (Array.length expected) in
  let set state a expected =
    if Array.length expected = 0
    then a, expected
    else
      let i = index state expected and n = fresh state in
      let expected = Array.copy expected in
      expected.(i) <- n;
      Lean_array.set a i (element state n), expected
  in
  let push state a expected =
    let n = fresh state in
    Lean_array.push a (element state n), Array.append expected [| n |]
  in
  let pop _ a expected =
    if Array.length expected = 0
    then a, expected
    else Lean_array.pop a, Array.sub expected 0 (Array.length expected - 1)
  in
  (* Across a leaf or two, one element at a time. *)
  let grow state a expected =
    let added = Array.init (Random.State.int state 70) (fun _ -> fresh state) in
    ( Array.fold_left (fun a n -> Lean_array.push a (element state n)) a added,
      Array.append expected added )
  in
  let shrink state a expected =
    let size = Array.length expected in
    let count = min size (Random.State.int state 70) in
    let a = ref a in
    for _ = 1 to count do
      a := Lean_array.pop !a
    done;
    !a, Array.sub expected 0 (size - count)
  in
  (* Elements anywhere, or in one leaf. *)
  let swap state a expected =
    if Array.length expected = 0
    then a, expected
    else
      let i = index state expected in
      let j =
        if Random.State.bool state
        then index state expected
        else min (Array.length expected - 1) (i + Random.State.int state 32)
      in
      let at_i = expected.(i) in
      let expected = Array.copy expected in
      expected.(i) <- expected.(j);
      expected.(j) <- at_i;
      Lean_array.swap a i j, expected
  in
  (* [Array.modify] as Lean implements it: an element is read, then updated
     twice. *)
  let modify state a expected =
    if Array.length expected = 0
    then a, expected
    else
      let i = index state expected in
      check
        (element_number (Lean_array.get a i) = expected.(i))
        "arrays: the element that is modified";
      let n = expected.(i) + 1 in
      let expected = Array.copy expected in
      expected.(i) <- n;
      let a = Lean_array.set a i (to_value ()) in
      Lean_array.set a i (element state n), expected
  in
  (* An array created in a single operation, with the same elements or with
     different ones. *)
  let rebuild state a expected =
    let size = Array.length expected in
    match Random.State.int state 4 with
    | 0 ->
      let x = element state 7 in
      Lean_array.make size x, Array.make size 7
    | 1 -> Lean_array.init size (fun i -> element state expected.(i)), expected
    | 2 -> Lean_array.of_list (Lean_array.to_list a), expected
    | _ -> Lean_array.copy a, expected
  in
  let of_leaves a =
    let numbers = ref [] in
    Lean_array.iter_leaves a (fun leaf ->
        for i = 0 to Obj.size leaf - 1 do
          numbers := number (Obj.field leaf i) :: !numbers
        done);
    Array.of_list (List.rev !numbers)
  in
  { make =
      (fun numbers ->
        Lean_array.of_list (Array.to_list (Array.map to_value numbers)));
    size = Lean_array.size;
    get = (fun a i -> element_number (Lean_array.get a i));
    elements =
      [| (fun a ->
           Array.of_list (List.map element_number (Lean_array.to_list a)));
         of_leaves
      |];
    width = 32;
    leaf_length = Obj.size;
    updates =
      [| set; set; modify; push; pop; grow; shrink; swap; swap; rebuild |]
  }

module Scalar_arrays
    (A : Lean_sarray.S)
    (E : sig
      val width : int

      val length : A.buffer -> int

      val make : int -> (int -> int) -> A.buffer

      val get : A.buffer -> int -> int

      val number : A.element -> int

      val element : int -> A.element
    end) =
struct
  let fresh state = Random.State.int state 250

  let buffer numbers = E.make (Array.length numbers) (fun i -> numbers.(i))

  let numbers buffer = Array.init (E.length buffer) (E.get buffer)

  let set state a expected =
    if Array.length expected = 0
    then a, expected
    else
      let i = Random.State.int state (Array.length expected)
      and n = fresh state in
      let expected = Array.copy expected in
      expected.(i) <- n;
      A.set a i (E.element n), expected

  let push state a expected =
    let n = fresh state in
    A.push a (E.element n), Array.append expected [| n |]

  (* Writes elements from a random position, which may be the end: a few,
     enough to end in another leaf, or enough to cover whole leaves. *)
  let write state a expected =
    let size = Array.length expected in
    let pos = Random.State.int state (size + 1) in
    let len =
      match Random.State.int state 3 with
      | 0 -> Random.State.int state 6
      | 1 -> Random.State.int state (E.width + 2)
      | _ -> Random.State.int state (3 * E.width)
    in
    let written = Array.init len (fun _ -> fresh state) in
    let expected =
      Array.init
        (max size (pos + len))
        (fun i ->
          if i >= pos && i < pos + len then written.(i - pos) else expected.(i))
    in
    let source = buffer written in
    let a = A.write a ~pos source in
    check (numbers source = written) "scalar arrays: write writes its buffer";
    a, expected

  (* Reads a range, and leaves the array unchanged. *)
  let sub state a expected =
    let size = Array.length expected in
    let pos = Random.State.int state (size + 1) in
    let len = Random.State.int state (min (size - pos) (3 * E.width) + 1) in
    check
      (numbers (A.sub a ~pos ~len) = Array.sub expected pos len)
      "scalar arrays: the %d elements from %d of %d" len pos size;
    a, expected

  (* Compares the array with others: one with the same elements, a prefix of
     it, and one that differs at one index. The result is the order of the
     elements at the first index where the arrays differ, or 0 if there is no
     such index. *)
  let compare state a expected =
    let size = Array.length expected in
    let order a b =
      A.compare_leaves a b (fun x y ~len ->
          let rec from i =
            if i = len
            then 0
            else
              let c = Int.compare (E.get x i) (E.get y i) in
              if c <> 0 then c else from (i + 1)
          in
          from 0)
    in
    let same = A.of_buffer (A.to_buffer a) in
    let first = A.truncate a (Random.State.int state (size + 1)) in
    check
      (order a same = 0 && order a first = 0 && order first a = 0)
      "scalar arrays: an array of %d elements differs from itself" size;
    if size > 0
    then (
      let i = Random.State.int state size in
      let n = (expected.(i) + 1 + Random.State.int state 249) mod 250 in
      let other = A.set a i (E.element n) in
      check
        (order a other = Int.compare expected.(i) n
        && order other a = Int.compare n expected.(i))
        "scalar arrays: two arrays of %d elements that differ at %d" size i);
    a, expected

  (* An array without its last elements, so that the arrays do not only
     grow. *)
  let truncate state a expected =
    let size = Array.length expected in
    let len = size - min size (Random.State.int state (5 * E.width)) in
    A.truncate a len, Array.sub expected 0 len

  (* A prefix of any length, whose tree may have fewer levels. The update
     returns the original array. *)
  let prefix state a expected =
    let size = Array.length expected in
    let len = Random.State.int state (size + 1) in
    let first = A.truncate a len in
    check_shape "scalar arrays" ~width:E.width
      ~leaf_length:(fun leaf -> E.length (Obj.obj leaf))
      (Obj.repr first);
    check
      (numbers (A.to_buffer first) = Array.sub expected 0 len)
      "scalar arrays: the first %d elements of %d" len size;
    a, expected

  (* An array created in a single operation, with the same elements or with
     different ones. *)
  let rebuild state a expected =
    let size = Array.length expected in
    match Random.State.int state 4 with
    | 0 -> A.make size (E.element 7), Array.make size 7
    | 1 -> A.init size (fun i -> E.element expected.(i)), expected
    | 2 -> A.of_buffer (A.to_buffer a), expected
    | _ -> A.write (A.empty ()) ~pos:0 (buffer expected), expected

  let of_leaves a =
    let leaves = ref [] in
    A.iter_leaves a (fun leaf -> leaves := numbers leaf :: !leaves);
    Array.concat (List.rev !leaves)

  let versioned : A.t versioned =
    { make = (fun numbers -> A.of_buffer (buffer numbers));
      size = Lean_sarray.size;
      get = (fun a i -> E.number (A.get a i));
      elements = [| (fun a -> numbers (A.to_buffer a)); of_leaves |];
      width = E.width;
      leaf_length = (fun leaf -> E.length (Obj.obj leaf));
      updates =
        [| set;
           set;
           set;
           push;
           push;
           write;
           write;
           sub;
           compare;
           truncate;
           prefix;
           rebuild
        |]
    }
end

module Byte_arrays =
  Scalar_arrays
    (Lean_sarray.Byte_array)
    (struct
      let width = 256

      let length = Bytes.length

      let make n f = Bytes.init n (fun i -> Char.chr (f i))

      let get buffer i = Char.code (Bytes.get buffer i)

      let number = Char.code

      let element = Char.chr
    end)

(* The floats that represent the numbers from 240 upwards, which only their
   bits distinguish from other floats: negative zero, NaNs with several
   payloads and signs, the infinities and the ends of the range. *)
let special_floats_bits =
  [| Int64.bits_of_float (-0.);
     0x7FF8_0000_0000_0000L;
     0x7FF8_0000_0000_0001L;
     0xFFF8_0000_0000_0000L;
     0x7FF0_0000_0000_0001L;
     Int64.bits_of_float infinity;
     Int64.bits_of_float neg_infinity;
     1L;
     Int64.bits_of_float max_float;
     Int64.bits_of_float (-.epsilon_float)
  |]

let float_of_number n =
  if n < 240
  then float_of_int n
  else Int64.float_of_bits special_floats_bits.(n - 240)

let number_of_float x =
  let bits = Int64.bits_of_float x in
  let rec find i =
    if i = Array.length special_floats_bits
    then int_of_float x
    else if Int64.equal bits special_floats_bits.(i)
    then 240 + i
    else find (i + 1)
  in
  find 0

module Float_arrays =
  Scalar_arrays
    (Lean_sarray.Float_array)
    (struct
      let width = 32

      let length = Float.Array.length

      let make n f = Float.Array.init n (fun i -> float_of_number (f i))

      let get buffer i = number_of_float (Float.Array.get buffer i)

      let number = number_of_float

      let element = float_of_number
    end)

(* The seed can be given on the command line, so that this check can be run
   many times with different seeds. *)
let check_array_versions () =
  let seed =
    if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 0
  in
  let control = Gc.get () in
  Gc.set { control with minor_heap_size = 4096; space_overhead = 20 };
  List.iter
    (fun (size, steps) ->
      check_versions "arrays" (value_arrays Any) ~seed ~size ~steps;
      check_versions "arrays of scalars" (value_arrays Small) ~seed ~size
        ~steps;
      check_versions "float arrays" Float_arrays.versioned ~seed ~size ~steps)
    (sizes ~width:32);
  List.iter
    (fun (size, steps) ->
      check_versions "byte arrays" Byte_arrays.versioned ~seed ~size ~steps)
    (sizes ~width:256);
  Gc.set control

(* Only the elements of an array are reachable from it. An element replaced by
   [set] or removed by [pop] is collected once the array that contained it is
   dropped. The same applies to an element pushed onto an array to create
   another array that is then dropped, even while the shorter array is kept.
   In Lean such an element is released immediately, which a program can
   observe: a dropped promise resolves to [none]. *)

let weak_of elements =
  let weak = Weak.create (List.length elements) in
  List.iteri (fun i x -> Weak.set weak i (Some x)) elements;
  weak

(* Creates an array of [size] blocks, replaces the block at [index] and pops
   the last block. Returns the resulting array, together with a weak array of
   those two blocks and the first. The intermediate arrays are dropped. *)
let[@inline never] replaced_and_popped ~size ~index =
  let a = Lean_array.init size (fun i -> to_value (ref i)) in
  let weak =
    weak_of
      [Lean_array.get a index; Lean_array.get a (size - 1); Lean_array.get a 0]
  in
  let a = Lean_array.set a index (to_value 0) in
  Lean_array.pop a, weak

(* Returns an array of [size] blocks, together with a weak array of two
   blocks: one pushed onto the array to create another array, which is
   dropped, and the last block of the array. *)
let[@inline never] pushed_and_dropped ~size =
  let a = Lean_array.init size (fun i -> to_value (ref i)) in
  let pushed = to_value (ref size) in
  let longer = Lean_array.push a pushed in
  check (Lean_array.get longer size == pushed) "arrays: what was pushed";
  a, weak_of [pushed; Lean_array.get a (size - 1)]

let check_released () =
  List.iter
    (fun (size, index) ->
      let what = Printf.sprintf "of %d elements" size in
      let a, weak = replaced_and_popped ~size ~index in
      Gc.full_major ();
      check (not (Weak.check weak 0))
        "an array %s keeps the element that set replaced at %d" what index;
      check (not (Weak.check weak 1))
        "an array %s keeps the element that pop removed" what;
      check (Weak.check weak 2) "an array %s loses its first element" what;
      check
        (Lean_array.size (Sys.opaque_identity a) = size - 1)
        "an array %s after set and pop" what;
      let a, weak = pushed_and_dropped ~size in
      Gc.full_major ();
      check (not (Weak.check weak 0))
        "an array %s keeps what was pushed onto it" what;
      check (Weak.check weak 1) "an array %s loses its last element" what;
      check
        (Lean_array.size (Sys.opaque_identity a) = size)
        "an array %s after a push onto it" what)
    [3, 1; 32, 30; 33, 1; 70, 5; 70, 68; 1100, 500; 40_000, 7]

(* OxCaml's [=], [compare] and [Hashtbl.hash] on an array depend only on its
   elements, so a client may apply them to a value that contains an array.
   In particular the results are the same for an array that a task has
   received, or that has been passed to [Runtime.markPersistent], and for a new
   array with the same elements. *)
let compare_arrays_after_a_task () =
  Lean_task.init ();
  let same what (make : unit -> Obj.t) =
    let a = make () in
    let task = Lean_task.spawn (fun () -> a) ~priority:0 in
    let received = R.lean_runtime_mark_persistent (Lean_task.get task) in
    let fresh = make () in
    check
      (received == a && a = fresh
      && compare a fresh = 0
      && Hashtbl.hash a = Hashtbl.hash fresh)
      "%s that a task has received differs from one with the same elements" what
  in
  same "an array" (fun () ->
      Obj.repr (Lean_array.of_list (List.init 100 to_value)));
  same "a byte array" (fun () ->
      Obj.repr (Lean_sarray.Byte_array.of_buffer (Bytes.make 300 'x')));
  same "a float array" (fun () ->
      Obj.repr (Lean_sarray.Float_array.of_buffer (Float.Array.make 100 1.5)));
  exit 0

let check_array_equality () =
  match run_again_for_a_while ["array-equality"] with
  | Some (WEXITED 0), _ -> ()
  | Some status, text ->
    fail "arrays compared after a task: the program %s (%S)"
      (describe_status status) text
  | None, _ -> fail "arrays compared after a task: the program does not end"

(* No object is reported as referenced from one place only. *)
let check_exclusive () =
  check (to_bool (R.lean_is_exclusive_obj 5)) "a scalar is not exclusive";
  check
    (not (to_bool (R.lean_is_exclusive_obj (Sys.opaque_identity (ref 5)))))
    "an object is exclusive"

(* The number of heartbeats is a [UInt64], as in Lean, regardless of the value
   to which it is set. The value read is the value set plus the amount
   allocated since, modulo 2^64. It is therefore never negative, which would
   make it index an array below its start. *)
let check_heartbeats () =
  let slack = nat 1_000_000 in
  let le a b = to_bool (R.lean_nat_dec_le a b) in
  let read_after count =
    R.lean_io_set_heartbeats count;
    ignore (Sys.opaque_identity (Array.make 100 0) : int array);
    R.lean_io_get_num_heartbeats ()
  in
  let check_from count ~expected what =
    let read = read_after count in
    check
      (le expected read && le read (R.lean_nat_add expected slack))
      "heartbeats %s: %s" what
      (R.lean_nat_big_to_decimal read)
  in
  let two_to_64 = two_to 64 in
  check_from (nat 0) ~expected:(nat 0) "from zero";
  check_from (nat max_int) ~expected:(nat max_int) "from the largest scalar";
  check_from (two_to 62) ~expected:(two_to 62) "from 2^62";
  check_from (two_to 63) ~expected:(two_to 63) "from 2^63";
  check_from
    (R.lean_nat_add two_to_64 (nat 5))
    ~expected:(nat 5) "modulo 2^64";
  check_from (two_to 200) ~expected:(nat 0) "of a multiple of 2^64";
  (* The count wraps. The amount allocated is at least the size of the
     array. *)
  let wrapped = read_after (R.lean_nat_sub two_to_64 (nat 1)) in
  check
    (le (nat 100) wrapped && le wrapped slack)
    "heartbeats that wrap at 2^64: %s"
    (R.lean_nat_big_to_decimal wrapped)

(* When several domains write to standard output, or to standard error,
   simultaneously, each write is output whole, as with C's [fwrite]. A byte
   array is stored in leaves of 256 bytes, which must not be interleaved with
   the output of another domain. A write longer than the space left in the
   buffer of the channel (65536 bytes) must not let another write in when the
   buffer is flushed part-way through.

   The program is run again with the arguments [writes], the stream, the
   length of a line and the number of lines that each domain writes. In that
   run, four domains each write lines made of a single repeated letter, two
   domains as byte arrays and two as strings. Each domain obtains the stream
   itself, so the mechanism that keeps writes whole must be shared by the
   channel, not merely by one stream object. *)
let write_lines stream ~length ~count =
  let write letter () =
    let stream : Lean_io.stream =
      match stream with
      | "stdout" -> Lean_io.lean_get_stdout ()
      | _ -> Lean_io.lean_get_stderr ()
    in
    let line = String.make length letter ^ "\n" in
    let bytes = Lean_sarray.Byte_array.of_buffer (Bytes.of_string line) in
    for _ = 1 to count do
      let written =
        if letter < 'c' then stream.write bytes () else stream.put_str line ()
      in
      match written with
      | Ok () -> ()
      | Error _ -> fail "a standard stream cannot be written"
    done
  in
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  List.iter Domain.join
    (List.map (fun letter -> spawn (write letter)) ['a'; 'b'; 'c'; 'd'])

(* Short lines, many of which fit in the buffer, and lines longer than the
   buffer. Each case is run once with the usual minor heap, and several times
   with a small one, which interrupts the domains far more often. *)
let check_writes () =
  let check_run ~stream ~length ~count ~runparam =
    let what =
      Printf.sprintf "of %d bytes to %s%s" length stream
        (if String.equal runparam ""
         then ""
         else " with OCAMLRUNPARAM=" ^ runparam)
    in
    let file = Filename.temp_file "runtime_checks" ("." ^ stream) in
    let args = ["writes"; stream; string_of_int length; string_of_int count] in
    let command =
      if String.equal stream "stdout"
      then Filename.quote_command Sys.executable_name ~stdout:file args
      else Filename.quote_command Sys.executable_name ~stderr:file args
    in
    let command =
      if String.equal runparam ""
      then command
      else Printf.sprintf "OCAMLRUNPARAM=%s %s" runparam command
    in
    let status = Sys.command command in
    let lines = String.split_on_char '\n' (read_and_remove file) in
    check (status = 0) "writes %s by several domains fail" what;
    (* The text ends with a newline. *)
    check
      (List.length lines = (4 * count) + 1)
      "%d lines for %d writes %s" (List.length lines - 1) (4 * count) what;
    List.iteri
      (fun n line ->
        check
          (String.equal line ""
          || String.length line = length
             && String.for_all (Char.equal line.[0]) line)
          "line %d of the writes %s by several domains is not one write" n what)
      lines
  in
  List.iter
    (fun stream ->
      List.iter
        (fun (runparam, runs) ->
          for _ = 1 to runs do
            check_run ~stream ~length:1000 ~count:500 ~runparam;
            check_run ~stream ~length:1_048_579 ~count:6 ~runparam
          done)
        ["", 1; "s=4k", 5])
    ["stdout"; "stderr"]

(* When several domains read lines from standard input simultaneously, each
   obtains whole lines. Each domain has its own stream for standard input, and
   all of them read the same channel. The program is run again with the
   argument [stdin] and a file of lines as its standard input, which four
   domains read to the end. *)
let input_line n = Printf.sprintf "line %d of the input\n" n

let input_lines = List.init 20_000 input_line

let read_stdin () =
  let read () =
    let stream = Lean_io.lean_get_stdin () in
    let rec lines read =
      match stream.get_line () with
      | Ok "" -> read
      | Ok line -> lines (line :: read)
      | Error _ -> fail "standard input cannot be read"
    in
    lines []
  in
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  let domains = List.init 4 (fun _ -> spawn read) in
  let read = List.concat_map Domain.join domains in
  check
    (List.equal String.equal
       (List.sort String.compare read)
       (List.sort String.compare input_lines))
    "domains that read standard input together do not each get whole lines"

let check_stdin () =
  let file = Filename.temp_file "runtime_checks" ".stdin" in
  Out_channel.with_open_bin file (fun out ->
      List.iter (fun line -> Out_channel.output_string out line) input_lines);
  let command =
    Filename.quote_command Sys.executable_name ~stdin:file ["stdin"]
  in
  let status = Sys.command command in
  Sys.remove file;
  check (status = 0) "the lines of standard input, read by several domains"

(* The size of the minor heap after [Lean_program.start]: 8M words,
   unless the program has chosen a size, which is kept. [start_in_host] leaves
   the size unchanged. The child, run with the arguments [minor-heap], the
   function and the way in which the size is chosen, prints the size before
   and after the call. *)
let minor_heap_words () = (Gc.get ()).minor_heap_size

let minor_heap_after_start start chosen_by =
  if String.equal chosen_by "Gc.set"
  then Gc.set { (Gc.get ()) with minor_heap_size = 65536 };
  let before = minor_heap_words () in
  (if String.equal start "start"
   then Lean_program.start ()
   else Lean_program.start_in_host ());
  Printf.printf "%d %d" before (minor_heap_words ())

let check_minor_heap () =
  let run start chosen_by =
    let set entry =
      String.starts_with ~prefix:"OCAMLRUNPARAM=" entry
      || String.starts_with ~prefix:"CAMLRUNPARAM=" entry
    in
    let env =
      List.filter (fun entry -> not (set entry))
        (Array.to_list (Unix.environment ()))
    in
    let env =
      if String.equal chosen_by "OCAMLRUNPARAM"
      then "OCAMLRUNPARAM=s=64k" :: env
      else env
    in
    let ((out, _, _) as child) =
      Unix.open_process_args_full Sys.executable_name
        [| Sys.executable_name; "minor-heap"; start; chosen_by |]
        (Array.of_list env)
    in
    let text = In_channel.input_all out in
    let status = Unix.close_process_full child in
    check (status = WEXITED 0) "the child that calls %s %s" start
      (describe_status status);
    Scanf.sscanf text "%d %d" (fun before after -> before, after)
  in
  let expect start chosen_by wanted =
    let before, after = run start chosen_by in
    let wanted = Option.value wanted ~default:before in
    check (after = wanted)
      "the minor heap has %d words after %s, the size chosen by %s, not %d"
      after start chosen_by wanted
  in
  expect "start" "nothing" (Some (8 * 1024 * 1024));
  expect "start" "Gc.set" (Some 65536);
  expect "start" "OCAMLRUNPARAM" (Some 65536);
  expect "start_in_host" "nothing" None

(* The errors raised by the conversions of [Lean_types] name the function and
   the value, and state what was expected. *)
let check_conversion_errors () =
  let raises what f expected =
    match f () with
    | (_ : int) -> fail "%s raises nothing" what
    | exception (Invalid_argument message | Failure message) ->
      check
        (String.equal message expected)
        "%s raises %S, not %S" what message expected
  in
  let two_to_64 = "18446744073709551616" in
  let parse of_string s = Option.get (of_string s) in
  raises "Nat.of_int (-1)"
    (fun () -> ignore (Lean_types.Nat.of_int (-1) : Lean_types.Nat.t); 0)
    "Lean_types.Nat.of_int: expected a nonnegative integer, got -1";
  raises "Nat.to_int (2^64)"
    (fun () -> Lean_types.Nat.to_int (parse Lean_types.Nat.of_string two_to_64))
    (Printf.sprintf "Lean_types.Nat.to_int: %s outside 0..%d" two_to_64
       max_int);
  raises "Int.to_int (-2^64)"
    (fun () ->
      Lean_types.Int.to_int (parse Lean_types.Int.of_string ("-" ^ two_to_64)))
    (Printf.sprintf "Lean_types.Int.to_int: -%s outside %d..%d" two_to_64
       min_int max_int)

(* The number of heartbeats is per domain, as in Lean it is per thread.
   Another domain that sets its own number and allocates does not affect the
   number of this domain. *)
let check_heartbeats_per_domain () =
  let start = two_to 62 in
  R.lean_io_set_heartbeats start;
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  Domain.join
    (spawn (fun () ->
         R.lean_io_set_heartbeats (nat 5);
         ignore (Sys.opaque_identity (Array.make 1000 0) : int array)));
  let read = R.lean_io_get_num_heartbeats () in
  check
    (to_bool (R.lean_nat_dec_le start read)
    && to_bool (R.lean_nat_dec_le read (R.lean_nat_add start (nat 1_000_000))))
    "heartbeats of a domain after another has set its own: %s"
    (R.lean_nat_big_to_decimal read)

(* A task given any priority by a client runs, and the program then ends.
   A task with a priority below those of Lean used to be counted as queued
   without being in any queue, and the program waited for it indefinitely at
   exit. *)
let spawn_with_priority priority =
  Lean_task.init ();
  let task = Lean_task.spawn (fun () -> 42) ~priority in
  exit (if Lean_task.get task = 42 then 0 else 3)

let check_priorities () =
  List.iter
    (fun priority ->
      match run_again_for_a_while ["priority"; string_of_int priority] with
      | Some (WEXITED 0), _ -> ()
      | Some status, text ->
        fail "a task of priority %d: the program %s (%S)" priority
          (describe_status status) text
      | None, _ ->
        fail "a task of priority %d: the program does not end" priority)
    [-2; -1; 0; 8; 9; 100]

(* A failure to create a domain, for a reason other than the exhaustion of
   domains, is reported once on standard error. The failure of a hook installed
   by the host is an example. The tasks still run. *)
let spawn_after_failing_hook () =
  Domain.before_first_spawn (fun () -> failwith "hook failed");
  Lean_task.init ();
  let tasks =
    List.init 3 (fun i -> Lean_task.spawn (fun () -> i) ~priority:0)
  in
  exit (if List.map Lean_task.get tasks = [0; 1; 2] then 0 else 3)

let check_failing_spawn_hook () =
  let wanted =
    "Lean runtime: could not create a domain for tasks: hook failed\n"
  in
  match run_again_for_a_while ["failing-hook"] with
  | Some (WEXITED 0), text when String.equal text wanted -> ()
  | Some status, text ->
    fail "tasks after a failing spawn hook: the program %s and prints %S, not \
          status 0 and %S"
      (describe_status status) text wanted
  | None, _ -> fail "tasks after a failing spawn hook: the program does not end"

(* The two ways in which the tasks of the pool run: in fibers, or on the stacks
   of the workers when [Xmain_stack_size] is above [Xfiber_stack_size]. *)
let task_stacks =
  [ "in fibers", in_fibers;
    "on the stacks of the workers", "Xmain_stack_size=2M,Xfiber_stack_size=1M"
  ]

(* Runs this program again with [args] once for each element of [task_stacks],
   and checks that it exits with status 0. [what] describes the child. *)
let check_with_task_stacks ?(runparam = "") ?env what args =
  List.iter
    (fun (stacks, stack_sizes) ->
      let runparam =
        String.concat ","
          (List.filter
             (fun s -> not (String.equal s ""))
             [runparam; stack_sizes])
      in
      match run_again_for_a_while ~runparam ?env args with
      | Some (WEXITED 0), _ -> ()
      | Some status, text ->
        fail "%s, with tasks %s: the program %s (%S)" what stacks
          (describe_status status) text
      | None, _ ->
        fail "%s, with tasks %s: the program does not end" what stacks)
    task_stacks

(* [LEAN_NUM_THREADS] is read as Lean reads it, with C's [atoi] and a conversion
   to an unsigned 32-bit number. The child, run with the argument [threads],
   starts the task manager and creates a task. It exits with status 10 if the
   task ran where it was created, as it does when there is no pool, and with
   status 11 otherwise. *)
let report_pool () =
  Lean_task.init ();
  let task = Lean_task.spawn (fun () -> Unix.sleepf 0.05) ~priority:0 in
  exit (if Lean_task.finished task then 10 else 11)

let check_num_threads () =
  List.iter
    (fun (value, pool) ->
      let wanted = if pool then 11 else 10 in
      match
        run_again_for_a_while ~env:["LEAN_NUM_THREADS=" ^ value] ["threads"]
      with
      | Some (WEXITED status), _ when status = wanted -> ()
      | Some status, text ->
        fail "LEAN_NUM_THREADS=%S: the program %s (%S), not with status %d"
          value (describe_status status) text wanted
      | None, _ -> fail "LEAN_NUM_THREADS=%S: the program does not end" value)
    [ "", false;
      "abc", false;
      "0x10", false;
      "0b11", false;
      "-0", false;
      "4294967296", false;
      "-99999999999999999999", false;
      "-1", true;
      " 4", true;
      "\t+2", true;
      "1_0", true;
      "3abc", true;
      "99999999999999999999", true ]

(* A worker with nothing to run resolves a dropped promise and runs the callback
   on it. The callback starts a task and polls until the task has finished.
   Another worker runs the task, even when [LEAN_NUM_THREADS] is 1, since in
   Lean the callback runs in the thread that drops the promise and occupies no
   worker. The task used to be left to the worker that ran the callback. The
   child is run with the argument [polling-callback]. *)
let[@inline never] drop_with_polling_callback out =
  let promise : int Lean_task.promise = Lean_task.new_promise () in
  ignore
    (Lean_task.map
       (fun (_ : int option) ->
         let task = Lean_task.spawn (fun () -> 20) ~priority:0 in
         while not (Lean_task.finished task) do
           Unix.sleepf 0.001
         done;
         Lean_task.resolve out (Lean_task.get task + 1))
       (Lean_task.promise_result promise)
       ~priority:0 ~sync:true
      : unit Lean_task.t)

let poll_in_callback () =
  Lean_task.init ();
  let out : int Lean_task.promise = Lean_task.new_promise () in
  let waiting =
    Lean_task.spawn
      (fun () -> Lean_task.get (Lean_task.promise_result out))
      ~priority:0
  in
  (* Until the task waits and its worker has nothing to run. *)
  Unix.sleepf 0.1;
  drop_with_polling_callback out;
  (* Not [Lean_task.get], which could run the callback in this domain. *)
  while not (Lean_task.finished waiting) do
    Unix.sleepf 0.001
  done;
  exit (if Lean_task.get waiting = Some 21 then 0 else 3)

let check_polling_callback () =
  check_with_task_stacks "a callback on a dropped promise that polls for a task"
    ~env:["LEAN_NUM_THREADS=1"] ["polling-callback"]

(* A worker that resolves a dropped promise leaves the tasks that are already
   queued to another worker. The child, run with the argument
   [queued-before-callback], has one worker. While that worker runs a task, the
   child queues a second task and drops a promise. The first task then runs a
   collection, which finds the promise, and ends. The worker resolves the
   promise and runs the callback on it, which polls until the second task has
   finished. The child exits with status 3 if the callback has not returned
   after ten seconds. The second task used to be left to the worker that ran
   the callback. *)
let[@inline never] drop_with_callback_polling_for task returned =
  let promise : int Lean_task.promise = Lean_task.new_promise () in
  ignore
    (Lean_task.map
       (fun (_ : int option) ->
         while not (Lean_task.finished task) do
           Unix.sleepf 0.001
         done;
         Atomic.set returned true)
       (Lean_task.promise_result promise)
       ~priority:0 ~sync:true
      : unit Lean_task.t)

let poll_for_queued_task () =
  Lean_task.init ();
  let running = Atomic.make false in
  let first =
    Lean_task.spawn
      (fun () ->
        Atomic.set running true;
        Unix.sleepf 0.2;
        Lean_task.collect ())
      ~priority:0
  in
  while not (Atomic.get running) do
    Unix.sleepf 0.001
  done;
  let second = Lean_task.spawn (fun () -> ()) ~priority:0 in
  let returned = Atomic.make false in
  drop_with_callback_polling_for second returned;
  (* Not [Lean_task.get], which could run the callback in this domain. *)
  let start = Unix.gettimeofday () in
  while not (Atomic.get returned) do
    if Unix.gettimeofday () -. start > 10. then Unix._exit 3;
    Unix.sleepf 0.001
  done;
  Lean_task.get first;
  exit 0

let check_queued_before_callback () =
  check_with_task_stacks
    "a callback on a dropped promise that polls for a queued task"
    ~env:["LEAN_NUM_THREADS=1"] ["queued-before-callback"]

(* A wait that holds something gets a worker for the dropped promises, even
   while more workers run tasks than may do so at once. The child, run with the
   argument [resumed-worker], has one worker, and its tasks run on the stacks of
   the workers. A first task waits. A second task runs on a second worker in
   its place, and lets the first continue. Both then run until they are told to
   stop. The main domain waits for the result of a dropped promise while it
   counts as holding a reference. No worker used to be created for the
   promise, since two workers were already running tasks. *)
let[@inline never] dropped_result () : int option Lean_task.t =
  Lean_task.promise_result (Lean_task.new_promise ())

let wait_beside_resumed_worker () =
  Lean_task.init ();
  let stop = Atomic.make false in
  let run_until_stopped () =
    while not (Atomic.get stop) do
      Unix.sleepf 0.001
    done
  in
  let waiting = Atomic.make false in
  let resumed = Atomic.make false in
  let gate : unit Lean_task.promise = Lean_task.new_promise () in
  let first =
    Lean_task.spawn
      (fun () ->
        Atomic.set waiting true;
        ignore (Lean_task.get (Lean_task.promise_result gate) : unit option);
        Atomic.set resumed true;
        run_until_stopped ())
      ~priority:0
  in
  while not (Atomic.get waiting) do
    Unix.sleepf 0.001
  done;
  let second =
    Lean_task.spawn
      (fun () ->
        Lean_task.resolve gate ();
        run_until_stopped ())
      ~priority:0
  in
  while not (Atomic.get resumed) do
    Unix.sleepf 0.001
  done;
  Lean_task.hold ();
  let value = Lean_task.get (dropped_result ()) in
  Lean_task.release ();
  Atomic.set stop true;
  Lean_task.get first;
  Lean_task.get second;
  exit (if Option.is_none value then 0 else 3)

let check_resumed_worker () =
  let what = "a wait for a dropped promise beside a worker that has resumed" in
  let runparam = List.assoc "on the stacks of the workers" task_stacks in
  match
    run_again_for_a_while ~runparam ~env:["LEAN_NUM_THREADS=1"]
      ["resumed-worker"]
  with
  | Some (WEXITED 0), _ -> ()
  | Some status, text ->
    fail "%s: the program %s (%S)" what (describe_status status) text
  | None, _ -> fail "%s: the program does not end" what

(* A reference that has been taken stays taken until a [put], whichever code
   calls the [put] and whatever becomes of the code that called [take]. Lean
   code compiles [IO.Ref.modify] to a [take] and a [put], with the call of the
   function in between. The child, run with the argument [taken-reference],
   exits with the number of the first case that goes wrong.

   1. A task takes a reference and returns. Lean code that calls the unsafe
      [ST.Ref.take] may leave the [put] to other code. A second task that
      reads the reference waits until a third task has put a value.
   2. The function passed to a [modify] raises an OxCaml exception, which the
      main domain catches. Lean code does not catch it, so the [put] is never
      reached, and a task that reads the reference waits. The main domain
      then puts a value, which the task reads.
   3. The main domain takes the reference and leaves the [put] to a task with
      a domain of its own, which puts 100 after a twentieth of a second. A
      third task adds one. The main domain then ends, and the program waits
      for its tasks. The third task finds 101, and ends the process with
      status 0. The end of the program must not release the reference. *)
exception Raised_in_modify

let modify_ref reference (f : int -> int) =
  let value : int = Obj.obj (Lean_value.to_obj (Lean_ref.take reference)) in
  Lean_ref.put reference (to_value (f value))

let contains reference (n : int) = Lean_ref.get reference == to_value n

let keep_reference_taken () =
  Lean_task.init ();
  let reference = Lean_ref.make (to_value 1) in
  let still_waiting task =
    Unix.sleepf 0.05;
    not (Lean_task.finished task)
  in
  let take () = ignore (Lean_ref.take reference : Lean_value.t) in
  let read_2 () =
    Lean_task.spawn (fun () -> contains reference 2) ~priority:0
  in
  Lean_task.get (Lean_task.spawn take ~priority:0);
  let reader = read_2 () in
  if not (still_waiting reader) then exit 1;
  let put () = Lean_ref.put reference (to_value 2) in
  Lean_task.get (Lean_task.spawn put ~priority:0);
  if not (Lean_task.get reader) then exit 1;
  (match modify_ref reference (fun _ -> raise Raised_in_modify) with
  | () -> exit 2
  | exception Raised_in_modify -> ());
  let reader = read_2 () in
  if not (still_waiting reader) then exit 2;
  put ();
  if not (Lean_task.get reader) then exit 2;
  take ();
  let _putting : unit Lean_task.t =
    Lean_task.spawn
      (fun () ->
        Unix.sleepf 0.05;
        Lean_ref.put reference (to_value 100))
      ~priority:9
  in
  let _adding : unit Lean_task.t =
    Lean_task.spawn
      (fun () ->
        modify_ref reference succ;
        Unix._exit (if contains reference 101 then 0 else 3))
      ~priority:0
  in
  exit 3

let check_taken_reference () =
  check_with_task_stacks "a reference that stays taken" ["taken-reference"]

(* Lean code that a function registered with [at_exit] runs holds the
   reference that it takes. The child, run with the argument [exit-modify],
   modifies a reference in the main domain. A function registered with
   [at_exit] then modifies it twenty times, slowly, while another domain
   modifies it a hundred times. The child exits with status 1 if a
   modification is lost. *)
let modify_at_exit () =
  Lean_task.init ();
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  let reference = Lean_ref.make (to_value 0) in
  modify_ref reference succ;
  let start = Atomic.make false in
  let finished = Atomic.make false in
  let wait_for flag =
    while not (Atomic.get flag) do
      Unix.sleepf 0.001
    done
  in
  let _other : unit Domain.t =
    spawn (fun () ->
        wait_for start;
        for _ = 1 to 100 do
          modify_ref reference succ
        done;
        Atomic.set finished true)
  in
  at_exit (fun () ->
      Atomic.set start true;
      for _ = 1 to 20 do
        modify_ref reference (fun value ->
            Unix.sleepf 0.001;
            value + 1)
      done;
      wait_for finished;
      if not (contains reference 121) then Unix._exit 1)

let check_exit_modify () =
  check_with_task_stacks "a modify by a function registered with at_exit"
    ["exit-modify"]

(* A reference that is being modified is not available to other code until
   the [put], whatever else uses the reference in the meantime. The child, run
   with the argument [shared-reference], exits with the number of the first
   case that goes wrong.

   1. While the function passed to [modify] runs, another domain modifies the
      reference. That domain waits, and neither modification is lost.
   2. As 1, where the function performs an effect. The handler, which is
      outside the [modify], starts the other domain and then continues the
      function.
   3. The main domain, a task and another domain each modify two references,
      one inside the modification of the other.
   4. Four domains and four tasks modify one reference. *)
type _ Effect.t += Pause : unit Effect.t

let share_reference () =
  Lean_task.init ();
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  let reference = Lean_ref.make (to_value 0) in
  let added = Atomic.make false in
  let add_100_in_domain () =
    Atomic.set added false;
    spawn (fun () ->
        modify_ref reference (fun value -> value + 100);
        Atomic.set added true)
  in
  let still_waiting () =
    Unix.sleepf 0.02;
    not (Atomic.get added)
  in
  let other = ref None in
  let waited = ref false in
  modify_ref reference (fun value ->
      other := Some (add_100_in_domain ());
      waited := still_waiting ();
      value + 1);
  Option.iter Domain.join !other;
  if not (!waited && contains reference 101) then exit 1;
  let perform = (Effect.perform [@alert "-unsafe_effects"]) in
  Effect.Deep.try_with
    (fun () ->
      modify_ref reference (fun value ->
          perform Pause;
          value + 1))
    ()
    { effc =
        (fun (type a) (eff : a Effect.t) ->
          match eff with
          | Pause ->
            Some
              (fun (continuation : (a, unit) Effect.Deep.continuation) ->
                let other = add_100_in_domain () in
                waited := still_waiting ();
                Effect.Deep.continue continuation ();
                Domain.join other)
          | _ -> None)
    };
  if not (!waited && contains reference 202) then exit 2;
  let second = Lean_ref.make (to_value 0) in
  let rec modify_both times =
    if times > 0
    then (
      modify_ref reference (fun value ->
          modify_ref second succ;
          value + 1);
      modify_both (times - 1))
  in
  let times = 20_000 in
  let task = Lean_task.spawn (fun () -> modify_both times) ~priority:0 in
  let domain = spawn (fun () -> modify_both times) in
  modify_both times;
  Lean_task.get task;
  Domain.join domain;
  if not (contains reference (202 + (3 * times)) && contains second (3 * times))
  then exit 3;
  let rec increment times =
    if times > 0
    then (
      modify_ref second succ;
      increment (times - 1))
  in
  let tasks =
    List.init 4 (fun _ ->
        Lean_task.spawn (fun () -> increment times) ~priority:0)
  in
  let domains = List.init 4 (fun _ -> spawn (fun () -> increment times)) in
  List.iter Lean_task.get tasks;
  List.iter Domain.join domains;
  if not (contains second (11 * times)) then exit 4;
  exit 0

let check_shared_reference () =
  check_with_task_stacks "a reference modified by several domains and tasks"
    ["shared-reference"]

(* A reference stays taken while the task that is modifying it waits between
   the [take] and the [put], and continues in another domain. The child, run
   with the argument [moved-modify], starts a task that takes a reference and
   then waits for a promise. Its fiber is suspended, and a second task occupies
   the worker that ran it. Another domain then modifies the reference, and
   waits. Once the promise is resolved, the first task continues in another
   worker and puts its value, and the other domain completes its own
   modification. The child repeats this until the first task has changed
   domain, for at most twenty times. It exits with status 1 if a modification
   is lost or the other domain does not wait, and with status 2 if the task
   never changes domain. *)
let modify_across_domains reference =
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  let gate : unit Lean_task.promise = Lean_task.new_promise () in
  let taken = Atomic.make false in
  let moving =
    Lean_task.spawn
      (fun () ->
        let before = (Domain.self () :> int) in
        modify_ref reference (fun value ->
            Atomic.set taken true;
            ignore
              (Lean_task.get (Lean_task.promise_result gate) : unit option);
            value + 10);
        (Domain.self () :> int) <> before)
      ~priority:0
  in
  let wait_for flag =
    while not (Atomic.get flag) do
      Unix.sleepf 0.001
    done
  in
  wait_for taken;
  let occupying = Atomic.make false in
  let stop = Atomic.make false in
  let occupier =
    Lean_task.spawn
      (fun () ->
        Atomic.set occupying true;
        wait_for stop)
      ~priority:0
  in
  wait_for occupying;
  let added = Atomic.make false in
  let other =
    spawn (fun () ->
        modify_ref reference succ;
        Atomic.set added true)
  in
  Unix.sleepf 0.02;
  let waited = not (Atomic.get added) in
  Lean_task.resolve gate ();
  let moved = Lean_task.get moving in
  Atomic.set stop true;
  Lean_task.get occupier;
  Domain.join other;
  waited, moved

let move_modify () =
  Lean_task.init ();
  let reference = Lean_ref.make (to_value 0) in
  let rec attempt tries =
    let waited, moved = modify_across_domains reference in
    if not (waited && contains reference (11 * tries))
    then exit 1
    else if moved
    then exit 0
    else if tries = 20
    then exit 2
    else attempt (tries + 1)
  in
  attempt 1

let check_moved_modify () =
  let what = "a modify that continues in another domain" in
  match run_again_for_a_while ~runparam:in_fibers ["moved-modify"] with
  | Some (WEXITED 0), _ -> ()
  | Some status, text ->
    fail "%s: the program %s (%S)" what (describe_status status) text
  | None, _ -> fail "%s: the program does not end" what

(* Dedicated tasks cannot take every domain. The child, run with the argument
   [dedicated-flood], may have four domains ([d=4]) and has one worker, so at
   most two dedicated tasks have domains at the same time. It starts five
   dedicated tasks, which run until they are told to stop, and then two tasks of
   the pool, one of which waits for the other. The tasks of the pool run, and
   every dedicated task runs in the end. The fourth dedicated task used to run
   in the main domain, which never continued. *)
let flood_with_dedicated_tasks () =
  Lean_task.init ();
  let stop = Atomic.make false in
  let dedicated =
    List.init 5 (fun i ->
        Lean_task.spawn
          (fun () ->
            while not (Atomic.get stop) do
              Unix.sleepf 0.001
            done;
            i)
          ~priority:9)
  in
  let promise : int Lean_task.promise = Lean_task.new_promise () in
  let waiting =
    Lean_task.spawn
      (fun () -> Lean_task.get (Lean_task.promise_result promise))
      ~priority:0
  in
  let resolving =
    Lean_task.spawn
      (fun () ->
        Unix.sleepf 0.01;
        Lean_task.resolve promise 5)
      ~priority:0
  in
  let value = Lean_task.get waiting in
  Lean_task.get resolving;
  Atomic.set stop true;
  let sum =
    List.fold_left (fun sum task -> sum + Lean_task.get task) 0 dedicated
  in
  exit (if value = Some 5 && sum = 10 then 0 else 3)

let check_dedicated_flood () =
  check_with_task_stacks "more dedicated tasks than domains" ~runparam:"d=4"
    ~env:["LEAN_NUM_THREADS=1"] ["dedicated-flood"]

(* Dedicated tasks that wait for dedicated tasks end, however many there are.
   The child, run with the argument [dedicated-chain], may have four domains
   ([d=4]) and has one worker, so at most two dedicated tasks have domains at
   the same time. It starts a chain of five dedicated tasks, each of which
   starts the next one and waits for it. The second task runs the third on its
   own stack, and so on. The third task used to be delayed until one of the
   first two had finished, and both were waiting for it. *)
let rec chain_of_dedicated_tasks length =
  if length = 0
  then 0
  else
    let next () = chain_of_dedicated_tasks (length - 1) in
    1 + Lean_task.get (Lean_task.spawn next ~priority:9)

let wait_in_dedicated_tasks () =
  Lean_task.init ();
  exit (if chain_of_dedicated_tasks 5 = 5 then 0 else 3)

let check_dedicated_chain () =
  check_with_task_stacks "dedicated tasks that wait for dedicated tasks"
    ~runparam:"d=4" ~env:["LEAN_NUM_THREADS=1"] ["dedicated-chain"]

(* The result of a delayed dedicated task that a waiting task has run is
   released once the program drops it. The child, run with the argument
   [delayed-result], may have three domains ([d=3]) and has one worker, so one
   dedicated task has a domain at a time. That task starts a second dedicated
   task, which is delayed, waits for it and so runs it on its own stack. It
   then drops the result and collects. The second task used to stay among the
   delayed tasks, where it kept its result alive until the domain had finished
   the first task. *)
let[@inline never] result_of_delayed_task (result : int ref Weak.t) =
  let task = Lean_task.spawn (fun () -> ref 0) ~priority:9 in
  Weak.set result 0 (Some (Lean_task.get task))

let drop_result_of_delayed_task () =
  Lean_task.init ();
  let kept =
    Lean_task.spawn
      (fun () ->
        let result = Weak.create 1 in
        result_of_delayed_task result;
        Gc.full_major ();
        Weak.check result 0)
      ~priority:9
  in
  exit (if Lean_task.get kept then 3 else 0)

let check_delayed_result () =
  check_with_task_stacks "the result of a delayed dedicated task"
    ~runparam:"d=3" ~env:["LEAN_NUM_THREADS=1"] ["delayed-result"]

(* A dedicated task started while a dedicated domain is ending gets a domain.
   The child, run with the argument [dedicated-turns], may have four domains
   ([d=4]) and has one worker, so two dedicated tasks may have domains. One of
   them runs until it is told to stop. The others are short, and each is
   started as soon as the one before it has finished, while the domain of that
   one is still ending. The child polls for each of them, and exits with status
   3 if one has not finished after ten seconds. A task whose domain could not
   be created at once used to be delayed until the long task had finished. *)
let start_dedicated_tasks_in_turn () =
  Lean_task.init ();
  let stop = Atomic.make false in
  let long =
    Lean_task.spawn
      (fun () ->
        while not (Atomic.get stop) do
          Unix.sleepf 0.001
        done)
      ~priority:9
  in
  (* The pool has its worker from this point. *)
  Lean_task.get (Lean_task.spawn (fun () -> ()) ~priority:0);
  for _ = 1 to 2000 do
    let short = Lean_task.spawn (fun () -> ()) ~priority:9 in
    let start = Unix.gettimeofday () in
    while not (Lean_task.finished short) do
      if Unix.gettimeofday () -. start > 10. then Unix._exit 3;
      Unix.sleepf 0.00001
    done
  done;
  Atomic.set stop true;
  Lean_task.get long;
  exit 0

let check_dedicated_turns () =
  check_with_task_stacks "dedicated tasks started one after another"
    ~runparam:"d=4" ~env:["LEAN_NUM_THREADS=1"] ["dedicated-turns"]

(* A failure to create a domain for the pool is not permanent. The child, run
   with the argument [spawn-recovers], may have three domains ([d=3]). While two
   domains of the host exist, no worker can be created, and a task runs where it
   is created. Once those domains have ended, the pool creates a worker for the
   next task. Every later task used to run where it was created. *)
let recover_from_failed_spawn () =
  Lean_task.init ();
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  let release = Atomic.make false in
  let hosts =
    List.init 2 (fun _ ->
        spawn (fun () ->
            while not (Atomic.get release) do
              Unix.sleepf 0.001
            done))
  in
  let domain () = (Domain.self () :> int) in
  ignore (Lean_task.get (Lean_task.spawn domain ~priority:0) : int);
  Atomic.set release true;
  List.iter Domain.join hosts;
  (* The pool tries again a hundredth of a second after the failure. *)
  Unix.sleepf 0.05;
  let task = Lean_task.spawn domain ~priority:0 in
  (* Not [Lean_task.get], which could run the task in this domain. *)
  while not (Lean_task.finished task) do
    Unix.sleepf 0.001
  done;
  exit (if Lean_task.get task <> domain () then 0 else 3)

let check_spawn_recovers () =
  check_with_task_stacks "a task after a failure to create a domain"
    ~runparam:"d=3" ["spawn-recovers"]

(* A thread that cannot be created ends the program as in Lean, which aborts.
   The runtime first prints a message on standard error. The child, which
   creates a task of the pool, is started by a shell that allows the user no
   further process or thread. A user who is exempt from that limit, as the
   superuser is, can still create threads, and the child then exits normally.
   [Domain.spawn] used to raise an exception that nothing caught. *)
let check_thread_limit () =
  let file = Filename.temp_file "runtime_checks" ".stderr" in
  let stderr = Unix.openfile file [O_WRONLY; O_TRUNC] 0o600 in
  let script =
    "ulimit -c 0; ulimit -u 1 2> /dev/null; exec \"$0\" priority 0"
  in
  let pid =
    Unix.create_process "bash"
      [| "bash"; "-c"; script; Sys.executable_name |]
      Unix.stdin Unix.stdout stderr
  in
  Unix.close stderr;
  let _, status = Unix.waitpid [] pid in
  let text = read_and_remove file in
  let wanted = "Lean runtime: could not create a thread for tasks: " in
  match status with
  | WEXITED 0 when String.equal text "" -> ()
  | WSIGNALED signal
    when signal = Sys.sigabrt && String.starts_with ~prefix:wanted text ->
    ()
  | status ->
    fail
      "a task when no thread can be created: the program %s and prints %S, not \
       SIGABRT and a message that starts with %S"
      (describe_status status) text wanted

(* An asynchronous exception raised while a domain waits for a task leaves the
   mutexes of the scheduler unlocked. The child, run with the argument
   [interrupted-waits], waits again and again for two tasks while a signal
   handler raises [Sys.Break] in the main domain five thousand times a second. A
   handler that ran while the main domain held the mutex in which it sleeps used
   to leave the mutex locked, and every domain then waited for it indefinitely.
   The child ends without waiting for its tasks, since a task that the main
   domain was running when it was interrupted never finishes. *)
let wait_while_interrupted () =
  Lean_task.init ();
  let spin n =
    let sum = ref 0 in
    for i = 1 to n do
      sum := !sum + (i land 3)
    done;
    !sum
  in
  let wait_for_two n =
    List.iter
      (fun task -> ignore (Lean_task.get task : int))
      (List.init 2 (fun _ -> Lean_task.spawn (fun () -> spin n) ~priority:0))
  in
  (* The workers are created while the signal is blocked, so that only the main
     domain runs the handler. *)
  ignore (Unix.sigprocmask SIG_BLOCK [Sys.sigalrm] : int list);
  wait_for_two 50_000_000;
  let armed = ref false in
  (Sys.set_signal [@alert "-unsafe_multidomain"]) Sys.sigalrm
    (Signal_handle (fun _ -> if !armed then raise Sys.Break));
  ignore
    (Unix.setitimer ITIMER_REAL { it_interval = 0.0002; it_value = 0.0002 }
      : Unix.interval_timer_status);
  ignore (Unix.sigprocmask SIG_UNBLOCK [Sys.sigalrm] : int list);
  for _ = 1 to 100_000 do
    match
      Sys.with_async_exns (fun () ->
          armed := true;
          wait_for_two 3_000;
          armed := false)
    with
    | () -> ()
    | exception Sys.Break -> armed := false
  done;
  Unix._exit 0

let check_interrupted_waits () =
  match
    run_again_for_a_while ~env:["LEAN_NUM_THREADS=2"] ["interrupted-waits"]
  with
  | Some (WEXITED 0), _ -> ()
  | Some status, text ->
    fail "waits interrupted by a signal handler: the program %s (%S)"
      (describe_status status) text
  | None, _ ->
    fail "waits interrupted by a signal handler: the program does not end"

(* The error for a conversion of a large number gives its number of bits
   instead of its digits, which take quadratic time to print. *)
let check_large_conversion_errors () =
  let digits = R.lean_nat_big_to_decimal (two_to 2000) in
  let expect what f expected =
    match f () with
    | (_ : int) -> fail "%s raises nothing" what
    | exception Failure message ->
      check
        (String.equal message expected)
        "%s raises %S, not %S" what message expected
  in
  expect "Nat.to_int (2^2000)"
    (fun () ->
      Lean_types.Nat.to_int (Option.get (Lean_types.Nat.of_string digits)))
    (Printf.sprintf "Lean_types.Nat.to_int: a number of 2001 bits outside 0..%d"
       max_int);
  expect "Int.to_int (-2^2000)"
    (fun () ->
      Lean_types.Int.to_int
        (Option.get (Lean_types.Int.of_string ("-" ^ digits))))
    (Printf.sprintf
       "Lean_types.Int.to_int: a negative number of 2001 bits outside %d..%d"
       min_int max_int)

(* An unchecked access out of bounds, which Lean never performs, stops the
   program with a message giving the index and the size. The child is run with
   the arguments [unchecked] and the name of the access. Each access is to an
   array of three elements, at the given index. An index of [max_int] here is
   an index that no [int] represents, which the message reports as [max_int] or
   greater. *)
let unchecked_out_of_bounds : (string * int * (unit -> unit)) list =
  let array () = R.lean_array_mk [1; 2; 3] in
  let nat = R.nat_of_int in
  [ ("fget", 7, fun () -> ignore (R.lean_array_fget (array ()) (nat 7) : int));
    ( "fswap, at its first index",
      5,
      fun () ->
        ignore
          (R.lean_array_fswap (array ()) (nat 5) (nat 1) : int R.lean_array) );
    ( "fswap, at its second index",
      4,
      fun () ->
        ignore
          (R.lean_array_fswap (array ()) (nat 1) (nat 4) : int R.lean_array) );
    ( "fget, at 2^64",
      max_int,
      fun () -> ignore (R.lean_array_fget (array ()) (two_to 64) : int) );
    ( "uget, at 2^63",
      max_int,
      fun () ->
        ignore
          (R.lean_array_uget (array ()) (R.unbox_nativeint Nativeint.min_int)
            : int) )
  ]

let check_unchecked_out_of_bounds () =
  List.iter
    (fun (access, index, _) ->
      let status, text = run_again ["unchecked"; access] in
      let wanted =
        Printf.sprintf
          "INTERNAL PANIC: out of bounds in an unchecked array access: index \
           %d%s outside [0,3)\n"
          index
          (if index = max_int then " or greater" else "")
      in
      check
        (status = WSIGNALED Sys.sigabrt && String.equal text wanted)
        "%s out of bounds %s and prints %S, not SIGABRT and %S" access
        (describe_status status) text wanted)
    unchecked_out_of_bounds

(* [Float.ofBits] of a NaN has the bits of Lean's quiet NaN, which an OxCaml
   client can read. Lean code cannot distinguish one NaN from another. *)
let check_float_of_bits () =
  List.iter
    (fun bits ->
      let result =
        Int64.bits_of_float
          (R.box_float (R.lean_float_of_bits (R.unbox_int64 bits)))
      in
      check
        (Int64.equal result 0x7ff8_0000_0000_0000L)
        "Float.ofBits 0x%Lx has the bits 0x%Lx, not 0x7ff8000000000000" bits
        result)
    [ 0x7ff8_0000_0000_0000L;
      0x7ff8_0000_0000_0001L;
      0x7ff0_0000_0000_0001L;
      0xfff8_0000_0000_0000L;
      0xffff_ffff_ffff_ffffL ]

(* The addresses of [Std.Net], against fixed results. The test module
   Netaddresses compares the same cases with Lean. *)
let check_net_addresses () =
  let show = function
    | None -> "none"
    | Some address ->
      String.concat " "
        (List.map (Printf.sprintf "%x") (R.lean_array_to_list address))
  in
  let parses what parse text expected =
    let result = show (parse text) in
    check
      (String.equal result expected)
      "%s.ofString %S is %s, not %s" what text result expected
  in
  let prints what print segments expected =
    let result = print (R.lean_array_mk segments) in
    check
      (String.equal result expected)
      "%s.toString of %s is %S, not %S" what
      (show (Some (R.lean_array_mk segments)))
      result expected
  in
  List.iter
    (fun (text, expected) ->
      parses "IPv4Addr" R.lean_uv_pton_v4 text expected)
    [ "192.168.0.1", "c0 a8 0 1";
      "0.0.0.0", "0 0 0 0";
      "255.255.255.255", "ff ff ff ff";
      "", "none";
      "1.2.3", "none";
      "1.2.3.4.5", "none";
      "1.2.3.256", "none";
      "1.2.3.4 ", "none";
      "1.2.3.4\0005", "none";
      "::1", "none" ];
  List.iter
    (fun (text, expected) ->
      parses "IPv6Addr" R.lean_uv_pton_v6 text expected)
    [ "::", "0 0 0 0 0 0 0 0";
      "::1", "0 0 0 0 0 0 0 1";
      "2001:db8::ff00:42:8329", "2001 db8 0 0 0 ff00 42 8329";
      "1:2:3:4:5:6:7:8", "1 2 3 4 5 6 7 8";
      "::ffff:1.2.3.4", "0 0 0 0 0 ffff 102 304";
      "", "none";
      "1.2.3.4", "none";
      "1:2:3:4:5:6:7", "none";
      "1:2:3:4:5:6:7:8:9", "none";
      "12345::", "none";
      "::1\000", "none";
      "fe80::1%eth0", "none" ];
  prints "IPv4Addr" R.lean_uv_ntop_v4 [192; 168; 0; 1] "192.168.0.1";
  prints "IPv4Addr" R.lean_uv_ntop_v4 [0; 0; 0; 0] "0.0.0.0";
  List.iter
    (fun (segments, expected) ->
      prints "IPv6Addr" R.lean_uv_ntop_v6 segments expected)
    [ [0; 0; 0; 0; 0; 0; 0; 0], "::";
      [0; 0; 0; 0; 0; 0; 0; 1], "::1";
      [0x2001; 0xdb8; 0; 0; 0; 0xff00; 0x42; 0x8329], "2001:db8::ff00:42:8329";
      [1; 2; 3; 4; 5; 6; 7; 8], "1:2:3:4:5:6:7:8";
      [0xfe80; 0; 0; 0; 0; 0; 0; 0xffff], "fe80::ffff";
      [0; 0; 0; 0; 0; 0xffff; 0x102; 0x304], "::ffff:1.2.3.4" ]

(* [getHardwareConcurrency] is the number of processors that are online, as in
   Lean, even when the program may only run on some of them. The check runs the
   program again on a single processor, with the argument [concurrency]. It
   needs [taskset] and the list of the processors on which this process may
   run, which only Linux provides, and does nothing without them. *)
let print_hardware_concurrency () =
  print_int (R.tag (R.lean_internal_get_hardware_concurrency ()))

let first_allowed_processor () =
  let status = "/proc/self/status" in
  match In_channel.with_open_text status In_channel.input_lines with
  | exception Sys_error _ -> None
  | lines ->
    List.find_map
      (fun line ->
        try Scanf.sscanf line "Cpus_allowed_list: %d" Option.some
        with Scanf.Scan_failure _ | End_of_file | Failure _ -> None)
      lines

let check_hardware_concurrency () =
  let online = R.tag (R.lean_internal_get_hardware_concurrency ()) in
  check (online > 0) "getHardwareConcurrency is %d" online;
  match first_allowed_processor () with
  | None -> ()
  | Some processor -> (
    let null = Unix.openfile "/dev/null" [O_RDWR] 0 in
    let read, write = Unix.pipe ~cloexec:true () in
    let args =
      [| "taskset";
         "-c";
         string_of_int processor;
         Sys.executable_name;
         "concurrency"
      |]
    in
    let pid =
      try Some (Unix.create_process "taskset" args null write null)
      with Unix.Unix_error _ -> None
    in
    Unix.close null;
    Unix.close write;
    let output = Unix.in_channel_of_descr read in
    let text = In_channel.input_all output in
    In_channel.close output;
    match Option.map (fun pid -> snd (Unix.waitpid [] pid)) pid with
    | Some (WEXITED 0) ->
      check
        (String.equal text (string_of_int online))
        "getHardwareConcurrency is %s on one processor of %d" text online
    | Some (WEXITED _ | WSIGNALED _ | WSTOPPED _) | None -> ())

(* The facts about the runtime and its build that differ from those of Lean's
   own runtime, with which the test modules therefore cannot compare them. *)
let check_build_facts () =
  let is_nat name actual expected =
    check
      (to_bool (R.lean_nat_dec_eq actual (nat expected)))
      "%s is not %d" name expected
  in
  let is_empty name actual =
    check (String.equal actual "") "%s is %S; expected the empty string" name
      actual
  in
  is_nat "maxSmallNat" (R.lean_max_small_nat ()) max_int;
  check
    (not
       (Obj.is_int
          (Obj.repr (R.lean_nat_add (R.lean_max_small_nat ()) (nat 1)))))
    "the successor of maxSmallNat is an immediate";
  is_nat "libUVVersion" (R.lean_libuv_version ()) 0;
  is_nat "openSSLVersion" (R.lean_openssl_version ()) 0;
  is_nat "openSSLLinkedVersion" (R.lean_openssl_linked_version ()) 0;
  is_empty "Cadical.signature" (R.lean_cadical_signature ());
  is_empty "getLeancExtraFlags" (R.lean_get_leanc_extra_flags ());
  is_empty "getLeancInternalFlags" (R.lean_get_leanc_internal_flags ());
  is_empty "getBuiltinLinkerFlags false" (R.lean_get_linker_flags (R.untag 0));
  is_empty "getBuiltinLinkerFlags true" (R.lean_get_linker_flags (R.untag 1));
  is_empty "getBuiltinInternalLinkerFlags"
    (R.lean_get_internal_linker_flags ());
  check
    (String.equal (R.lean_internal_get_build_type ()) "Release")
    "getBuildType is %S"
    (R.lean_internal_get_build_type ())

(* The error of [get] in [Lean_types] for an index out of bounds gives the index
   and the length. *)
let check_get_errors () =
  let raises what f expected =
    match f () with
    | () -> fail "%s raises nothing" what
    | exception Invalid_argument message ->
      check
        (String.equal message expected)
        "%s raises %S, not %S" what message expected
  in
  raises "Array.get"
    (fun () ->
      ignore (Lean_types.Array.get (Lean_types.Array.of_list [1; 2]) 5 : int))
    "Lean_types.Array.get: index 5, length 2 (expected 0 <= 5 < 2)";
  raises "Byte_array.get"
    (fun () ->
      ignore
        (Lean_types.Byte_array.get
           (Lean_types.Byte_array.of_bytes (Bytes.of_string "ab"))
           (-1)
          : char))
    "Lean_types.Byte_array.get: index -1, length 2 (expected 0 <= -1 < 2)";
  raises "Float_array.get"
    (fun () ->
      ignore
        (Lean_types.Float_array.get
           (Lean_types.Float_array.of_floatarray (Float.Array.make 1 0.))
           1
          : float))
    "Lean_types.Float_array.get: index 1, length 1 (expected 0 <= 1 < 1)"

(* Exceptions that escape from Lean's [main], run by [Lean_program.run],
   while a never-ending task is running. As in Lean, a stack overflow aborts
   with Lean's message and [Out_of_memory] is an internal panic. Any other
   exception ends the program as in OxCaml. In no case does the program wait
   for the task. Each exception is raised in a new run of this program, with
   the arguments [run] and the name of the exception. *)
let escaping : (string * (unit -> unit)) list =
  ("Failure", fun () -> failwith "escaping") :: uncaught

let run_main_beside_a_task what =
  Lean_program.start ();
  Lean_program.run (fun () ->
      in_place "main, beside a task" (List.assoc what escaping))

let check_escaping_main () =
  List.iter
    (fun (what, wanted_status, wanted) ->
      match run_again_for_a_while ["run"; what] with
      | Some status, text ->
        check
          (status = wanted_status && String.equal text wanted)
          "%s escaping main beside a task %s and prints %S, not %s and %S" what
          (describe_status status) text
          (describe_status wanted_status)
          wanted
      | None, text ->
        fail "%s escaping main beside a task does not end the program (%S)"
          what text)
    [ ( "Stack_overflow",
        Unix.WSIGNALED Sys.sigabrt,
        "\nStack overflow detected. Aborting.\n" );
      "Out_of_memory", WEXITED 1, "INTERNAL PANIC: out of memory\n";
      "Failure", WEXITED 2, "Fatal error: exception Failure(\"escaping\")\n" ]

(* An internal panic runs the functions registered with [at_exit] only on the
   main domain, since the standard library runs them nowhere else. Each panic
   occurs in a new run of this program, with the arguments [at-exit] and the
   place, after such a function has been registered. *)
let panic_after_at_exit place =
  at_exit (fun () ->
      Printf.eprintf "at_exit on the main domain: %b\n%!"
        (Domain.is_main_domain ()));
  in_place place (List.assoc "2^(2^32)" panicking)

let check_at_exit_after_panic () =
  let panic = "INTERNAL PANIC: Nat.pow exponent is too big\n" in
  List.iter
    (fun (place, wanted) ->
      match run_again_for_a_while ["at-exit"; place] with
      | Some status, text ->
        check
          (status = WEXITED 1 && String.equal text wanted)
          "A panic in %s after at_exit %s and prints %S, not status 1 and %S"
          place (describe_status status) text wanted
      | None, text ->
        fail "A panic in %s after at_exit does not end the program (%S)" place
          text)
    [ "main", panic ^ "at_exit on the main domain: true\n";
      "task", panic;
      "dedicated", panic ]

(* A panic whose message cannot be written still aborts (under
   [LEAN_ABORT_ON_PANIC]) or exits, as does a [main] that returns an error.
   Each case occurs in a new run of this program, with standard error on a file
   that is only open for reading and with the arguments [unwritable] and the
   case. *)
let unwritable = function
  | "panic!" -> ignore (R.lean_panic_fn 0 "a panic" : int)
  | "panic! in a task" ->
    in_place "dedicated" (fun () -> ignore (R.lean_panic_fn 0 "a panic" : int))
  | "internal panic" -> (List.assoc "2^(2^32)" panicking) ()
  | "uncaught error" -> Lean_program.uncaught_error "an error"
  | case -> fail "no case %s" case

let check_unwritable () =
  List.iter
    (fun (case, abort, wanted) ->
      let pid, file =
        start_again ~unwritable:true ~abort ["unwritable"; case]
      in
      let _, status = Unix.waitpid [] pid in
      Sys.remove file;
      check (status = wanted)
        "%s with a standard error that cannot be written%s %s, not %s" case
        (if abort then " under LEAN_ABORT_ON_PANIC" else "")
        (describe_status status) (describe_status wanted))
    [ "panic!", true, Unix.WSIGNALED Sys.sigabrt;
      "panic! in a task", true, WSIGNALED Sys.sigabrt;
      "panic!", false, WEXITED 0;
      "internal panic", true, WSIGNALED Sys.sigabrt;
      "internal panic", false, WEXITED 1;
      "uncaught error", false, WEXITED 1 ]

(* The same holds for [IO.Process.exit]. On the main domain it runs the
   functions registered with [at_exit], and elsewhere it only flushes the
   standard channels. The child, run with the arguments [exit-at-exit] and the
   place, writes a line to standard error without flushing it, and exits with
   status 42. *)
let exit_after_at_exit place =
  at_exit (fun () ->
      Printf.eprintf "at_exit on the main domain: %b\n%!"
        (Domain.is_main_domain ()));
  in_place place (fun () ->
      Out_channel.output_string Out_channel.stderr "not flushed\n";
      R.lean_io_exit (R.untag 42))

let check_at_exit_after_process_exit () =
  List.iter
    (fun (place, wanted) ->
      match run_again_for_a_while ["exit-at-exit"; place] with
      | Some status, text ->
        check
          (status = WEXITED 42 && String.equal text wanted)
          "IO.Process.exit in %s after at_exit %s and prints %S, not status \
           42 and %S"
          place (describe_status status) text wanted
      | None, text ->
        fail "IO.Process.exit in %s does not end the program (%S)" place text)
    [ "main", "not flushed\nat_exit on the main domain: true\n";
      "task", "not flushed\n";
      "dedicated", "not flushed\n" ]

(* A promise that has been resolved and then dropped keeps nothing alive.
   Neither the promises that have not yet been dropped nor the finaliser of
   the promise hold its value. A program that creates many promises keeps none
   of their values. *)
let[@inline never] resolve_and_drop weak i =
  let promise = R.lean_io_promise_new () in
  let value = String.make 65536 'a' in
  Weak.set weak i (Some value);
  R.lean_io_promise_resolve value promise;
  match Lean_task.get (Lean_task.promise_result promise) with
  | Some value -> check (String.length value = 65536) "the value of a promise"
  | None -> fail "a promise that has been resolved has no value"

let check_resolved_promises () =
  let count = 1000 in
  let live_words () =
    Gc.full_major ();
    Gc.full_major ();
    (Gc.stat ()).live_words
  in
  let before = live_words () in
  let weak = Weak.create count in
  for i = 0 to count - 1 do
    resolve_and_drop weak i
  done;
  let grown = live_words () - before in
  let kept = List.filter (Weak.check weak) (List.init count Fun.id) in
  check (List.is_empty kept)
    "%d of %d promises resolved and dropped keep their values"
    (List.length kept) count;
  check (grown < 65536)
    "%d promises resolved with 64 KiB each and dropped keep %d words alive"
    count grown

(* Domains waiting for a promise that may be dropped run a collection from time
   to time, but one at a time and less and less often, regardless of the
   number of domains and of promises. The first collection occurs after a
   hundredth of a second, and each interval is twice the previous one, so
   there are at most eight collections in a second. A collection never starts
   sooner after the previous one than ten times the duration of the previous
   one. Twelve domains that waited for a second, with 25,000 promises alive,
   used to run about ten collections. This check runs in a separate process,
   which starts the task manager. *)
let wait_with_many_promises () =
  Lean_task.init ();
  let live = Array.init 25_000 (fun _ -> R.lean_io_promise_new ()) in
  let promise = R.lean_io_promise_new () in
  let task = Lean_task.promise_result promise in
  let waiting = Atomic.make 0 in
  let waiters =
    List.init 12 (fun _ ->
        Lean_task.spawn ~priority:9 (fun () ->
            Atomic.incr waiting;
            Lean_task.get task))
  in
  while Atomic.get waiting < 12 do
    Unix.sleepf 0.001
  done;
  Gc.full_major ();
  let cycles = (Gc.quick_stat ()).major_collections in
  Unix.sleepf 1.;
  let cycles = (Gc.quick_stat ()).major_collections - cycles in
  R.lean_io_promise_resolve 1 promise;
  List.iter (fun t -> ignore (Lean_task.get t : int option)) waiters;
  ignore (Sys.opaque_identity live : int Lean_task.promise array);
  (* A full collection takes three major cycles. One extra collection is
     allowed for a collection that may be in progress when the measured second
     starts. *)
  if cycles > 27
  then (
    prerr_string (Printf.sprintf "%d major cycles" cycles);
    exit 1)
  else exit 0

(* A collection that is due only because of elapsed time is never started
   while another is running. Domains that request one at intervals shorter than
   the duration of a collection, with 250,000 promises alive, obtain a single
   collection between them, which the first domain claims. Several domains
   used to collect simultaneously. *)
let claim_collections () =
  Lean_task.init ();
  let live = Array.init 250_000 (fun _ -> R.lean_io_promise_new ()) in
  let asking = 6 in
  let ready = Atomic.make 0 in
  let start = Atomic.make false in
  let askers =
    List.init asking (fun k ->
        Lean_task.spawn ~priority:9 (fun () ->
            Atomic.incr ready;
            while not (Atomic.get start) do
              Unix.sleepf 0.0001
            done;
            Unix.sleepf (Float.of_int k *. 0.013);
            Lean_task.collect_if_due ()))
  in
  while Atomic.get ready < asking do
    Unix.sleepf 0.001
  done;
  Atomic.set start true;
  let claimed =
    List.length (List.filter (fun t -> Lean_task.get t) askers)
  in
  ignore (Sys.opaque_identity live : int Lean_task.promise array);
  if claimed <> 1
  then (
    prerr_string (Printf.sprintf "%d of %d collected" claimed asking);
    exit 1)
  else exit 0

(* The main domain, with nothing else running, waits for each of sixty
   promises, which another domain resolves at intervals of 15 ms. The main
   domain collects no more often than the backoff allows. It used to collect
   at each wait. *)
let wait_for_pulses () =
  Lean_task.init ();
  let pulses = Array.init 60 (fun _ -> R.lean_io_promise_new ()) in
  let spawn = (Domain.spawn [@alert "-use_multicore-unsafe_multidomain"]) in
  let start = Atomic.make false in
  let sender =
    spawn (fun () ->
        while not (Atomic.get start) do
          Unix.sleepf 0.0001
        done;
        Array.iter
          (fun pulse ->
            Unix.sleepf 0.015;
            R.lean_io_promise_resolve () pulse)
          pulses)
  in
  Gc.full_major ();
  let cycles = (Gc.quick_stat ()).major_collections in
  Atomic.set start true;
  Array.iter
    (fun pulse ->
      ignore (Lean_task.get (Lean_task.promise_result pulse) : unit option))
    pulses;
  Domain.join sender;
  let cycles = (Gc.quick_stat ()).major_collections - cycles in
  if cycles > 27
  then (
    prerr_string (Printf.sprintf "%d major cycles" cycles);
    exit 1)
  else exit 0

(* A program with no promises runs no collections on their account. Here the
   main domain waits for half a second for a sleeping task with a dedicated
   domain. The end of the program then waits as long for a second such task.
   Each task reports the number of major cycles that it observed, and the
   second prints its number after that of the first. *)
let wait_without_promises () =
  Lean_task.init ();
  let sleeper report =
    let started = Atomic.make false in
    let task =
      Lean_task.spawn ~priority:9 (fun () ->
          let cycles = (Gc.quick_stat ()).major_collections in
          Atomic.set started true;
          Unix.sleepf 0.5;
          report ((Gc.quick_stat ()).major_collections - cycles))
    in
    while not (Atomic.get started) do
      Unix.sleepf 0.0001
    done;
    task
  in
  prerr_string (string_of_int (Lean_task.get (sleeper Fun.id)));
  ignore
    (sleeper (fun cycles -> prerr_string (" " ^ string_of_int cycles))
      : unit Lean_task.t)

(* A collection in which a finaliser raises an asynchronous exception still
   counts as finished, so a collection due to elapsed time can run later. The
   claim of the interrupted collection used to persist, and no collection was
   ever due again. *)
let[@inline never] arrange_break () =
  let value = ref 1 in
  Gc.finalise_last (fun () -> raise Sys.Break) value;
  ignore (Sys.opaque_identity value : int ref)

let check_interrupted_collection () =
  arrange_break ();
  (match Sys.with_async_exns Lean_task.collect with
  | () -> ()
  | exception Sys.Break -> ());
  (* Due within ten times the duration of the last collection. *)
  let rec due tries =
    Lean_task.collect_if_due ()
    || tries > 0
       && (Unix.sleepf 0.05;
           due (tries - 1))
  in
  check (due 200) "no collection is due after one that a finaliser interrupted"

let check_waits_with_many_promises () =
  (match run_again_for_a_while ["many-promises"] with
  | Some (WEXITED 0), _ -> ()
  | Some status, text ->
    fail
      "twelve domains that wait for a second with 25,000 promises alive: the \
       program %s (%s), expected at most nine collections"
      (describe_status status) text
  | None, _ ->
    fail
      "twelve domains that wait with 25,000 promises alive: the program does \
       not end");
  (match run_again_for_a_while ["claims"] with
  | Some (WEXITED 0), _ -> ()
  | Some status, text ->
    fail
      "domains that ask for collections at short intervals: the program %s \
       (%s), expected one of them to collect"
      (describe_status status) text
  | None, _ ->
    fail "domains that ask for collections: the program does not end");
  (match run_again_for_a_while ["pulses"] with
  | Some (WEXITED 0), _ -> ()
  | Some status, text ->
    fail
      "the main domain that waits for sixty promises in turn: the program %s \
       (%s), expected at most nine collections"
      (describe_status status) text
  | None, _ ->
    fail "the main domain that waits for sixty promises: the program does \
          not end");
  match run_again_for_a_while ["no-promises"] with
  | Some (WEXITED 0), text -> (
    match List.map int_of_string_opt (String.split_on_char ' ' text) with
    | [Some waiting; Some ending] when waiting <= 2 && ending <= 2 -> ()
    | _ ->
      fail
        "waits in a program without promises saw %S major cycles, expected \
         no collection"
        text)
  | Some status, text ->
    fail "waits in a program without promises: the program %s (%s)"
      (describe_status status) text
  | None, _ ->
    fail "waits in a program without promises: the program does not end"

(* The end of the process has a single owner: the first domain to end it, by
   [IO.Process.exit], an internal panic or the return of [main]. Another
   domain that tries to end the process waits until it has ended, and the exit
   status is that of the owner. The child, run with the arguments [exit-race],
   the case and the priority of its tasks, has one worker for the tasks of the
   pool. *)
let exit_race case priority =
  Lean_program.start ();
  let started = Atomic.make 0 in
  let task f =
    ignore
      (Lean_task.spawn
         (fun () ->
           Atomic.incr started;
           f ())
         ~priority:(int_of_string priority)
        : unit Lean_task.t)
  in
  let wait_for_tasks n =
    while Atomic.get started < n do
      Domain.cpu_relax ()
    done
  in
  let exit status () = R.lean_io_exit (R.untag status) in
  let force status () = R.lean_io_force_exit (R.untag status) in
  let panic = List.assoc "2^(2^32)" panicking in
  Lean_program.run (fun () ->
      match case with
      | "main returns" ->
        task (exit 23);
        wait_for_tasks 1;
        Stdlib.exit 7
      | "two tasks exit" ->
        task (exit 23);
        task (exit 24);
        wait_for_tasks 2;
        let rec forever () =
          Unix.sleepf 0.01;
          forever ()
        in
        forever ()
      | "main panics" ->
        task (exit 23);
        wait_for_tasks 1;
        panic ()
      | "a task panics" ->
        task panic;
        wait_for_tasks 1;
        exit 23 ()
      | "a task and main force the exit" ->
        task (force 23);
        wait_for_tasks 1;
        force 42 ()
      | "a task forces, main exits" ->
        task (force 23);
        wait_for_tasks 1;
        exit 42 ()
      | "a task exits, main forces" ->
        task (exit 23);
        wait_for_tasks 1;
        force 42 ()
      | "a task forces while main returns" ->
        task (force 23);
        wait_for_tasks 1;
        Stdlib.exit 7
      | "forced with output in the buffers" ->
        Out_channel.output_string Out_channel.stderr "not written\n";
        force 5 ()
      | _ -> fail "no case %s" case)

let check_exit_races () =
  let panic = "INTERNAL PANIC: Nat.pow exponent is too big\n" in
  let settings =
    [ "a task of the pool, in a fiber", "0", in_fibers;
      "a dedicated task, in a fiber", "9", in_fibers;
      ( "a task of the pool, on the stack of its domain",
        "0",
        "Xmain_stack_size=2M,Xfiber_stack_size=1M" );
      ( "a dedicated task, on the stack of its domain",
        "9",
        "Xmain_stack_size=2M,Xfiber_stack_size=1M" ) ]
  in
  let cases =
    [ "main returns", 50, [Unix.WEXITED 23, ""];
      "two tasks exit", 10, [WEXITED 23, ""; WEXITED 24, ""];
      "main panics", 10, [WEXITED 23, ""; WEXITED 23, panic; WEXITED 1, panic];
      ( "a task panics",
        10,
        [WEXITED 1, panic; WEXITED 23, ""; WEXITED 23, panic] );
      "a task and main force the exit", 10, [WEXITED 23, ""; WEXITED 42, ""];
      "a task forces, main exits", 10, [WEXITED 23, ""; WEXITED 42, ""];
      "a task exits, main forces", 10, [WEXITED 23, ""; WEXITED 42, ""];
      "a task forces while main returns", 10, [WEXITED 23, ""];
      "forced with output in the buffers", 1, [WEXITED 5, ""] ]
  in
  List.iter
    (fun (setting, priority, runparam) ->
      List.iter
        (fun (case, runs, outcomes) ->
          for _ = 1 to runs do
            match
              run_again_for_a_while ~runparam ~env:["LEAN_NUM_THREADS=1"]
                ["exit-race"; case; priority]
            with
            | Some status, text ->
              check
                (List.mem (status, text) outcomes)
                "%s, with %s: the program %s and prints %S" case setting
                (describe_status status) text
            | None, text ->
              fail "%s, with %s: the program does not end (%S)" case setting
                text
          done)
        cases)
    settings

(* A program that ends with standard output on a full non-blocking pipe
   discards the output that it cannot write, as C's [exit] does, and exits
   with its own status. The child, run with the argument [blocked-stdout],
   makes such a pipe its standard output, fills it, and writes to it before
   [main] returns. *)
let end_with_blocked_stdout () =
  Lean_program.start ();
  let _read, write = Unix.pipe () in
  Unix.set_nonblock write;
  Unix.dup2 write Unix.stdout;
  let block = Bytes.make 65536 'x' in
  (try
     while true do
       ignore (Unix.write Unix.stdout block 0 65536 : int)
     done
   with Unix.Unix_error _ -> ());
  Lean_program.run (fun () -> print_string "not written")

let check_blocked_stdout () =
  match run_again_for_a_while ["blocked-stdout"] with
  | Some status, text ->
    check
      (status = WEXITED 0 && String.equal text "")
      "A program that ends with standard output blocked %s and prints %S, \
       not status 0 and nothing"
      (describe_status status) text
  | None, text ->
    fail "A program that ends with standard output blocked does not end (%S)"
      text

(* The conversions of [Lean_value] for the functions that OxCaml code passes to
   Lean code. The checks apply a converted function as compiled Lean code can:
   to all its arguments, or to some of them first. A converted function that
   does not raise returns what the function returns. A converted action runs no
   code of the function before it receives the token. *)
let as_pure (f : 'f Lean_value.unchecked_pure) : 'f =
  Sys.opaque_identity (Obj.magic f)

let as_action0 (f : 'f Lean_value.action0) : 'f =
  Sys.opaque_identity (Obj.magic f)

let as_action1 (f : 'f Lean_value.action1) : 'f =
  Sys.opaque_identity (Obj.magic f)

let as_action2 (f : 'f Lean_value.action2) : 'f =
  Sys.opaque_identity (Obj.magic f)

let as_action15 (f : 'f Lean_value.action15) : 'f =
  Sys.opaque_identity (Obj.magic f)

let check_conversion_results () =
  let pure = Lean_value.unchecked_pure in
  let token = Lean_value.token in
  check (as_pure (pure (fun a -> a + 1)) 1 = 2) "a function of one parameter";
  check
    (as_pure (pure (fun a b -> a - b)) 5 3 = 2)
    "a function of two parameters";
  let six = as_pure (pure (fun a b c d e f -> a + b + c + d + e + f)) in
  check (six 1 2 3 4 5 6 = 21) "a function of six parameters";
  let three = Sys.opaque_identity (six 1 2 3) in
  check (three 4 5 6 = 21) "a function of six parameters, in two applications";
  let stages = ref 0 in
  let staged =
    as_pure
      (pure (fun a ->
           incr stages;
           fun b -> a + b))
  in
  let second = Sys.opaque_identity (staged 10) in
  check
    (second 1 + second 2 = 23 && !stages = 1)
    "a function that returns a function";
  check
    (as_pure (pure (fun (a, b) -> a - b)) (5, 3) = 2)
    "a function of a pair";
  (* Two functions in one block: the second is not at the start of it. *)
  let base = Sys.opaque_identity 1 in
  let rec even n = if n = 0 then base else odd (n - 1)
  and odd n = if n = 0 then 0 else even (n - 1) in
  check
    (as_pure (pure even) 3 = 0 && as_pure (pure odd) 3 = 1)
    "two functions of one block";
  check (as_pure (pure 7) = 7) "a value that is not a function";
  let before = ref 0 and runs = ref 0 in
  let action =
    as_action1
      (Lean_value.action1 (fun a ->
           incr before;
           fun (_ : Lean_value.token) ->
             incr runs;
             a + !runs))
  in
  let waiting = Sys.opaque_identity (action 10) in
  check (!before = 0 && !runs = 0) "an action runs nothing before the token";
  let first = waiting token in
  let second = waiting token in
  check
    (first = 11 && second = 12 && !before = 2 && !runs = 2)
    "an action runs once for each token";
  let nested =
    as_action0
      (Lean_value.action0 (fun (_ : Lean_value.token) ->
           Lean_value.action0 (fun (_ : Lean_value.token) -> 7)))
  in
  check
    (as_action0 (nested token) token = 7)
    "an action whose value is an action";
  check
    (as_action2 (Lean_value.action2 (fun a b _ -> a - b)) 5 3 token = 2)
    "an action with two parameters";
  let fifteen =
    as_action15
      (Lean_value.action15 (fun a b c d e f g h i j k l m n o _ ->
           a + b + c + d + e + f + g + h + i + j + k + l + m + n + o))
  in
  check
    (fifteen 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 token = 120)
    "an action with fifteen parameters"

(* A converted function that raises ends the program. Each case raises in a new
   run of this program, with the arguments [raising], the name of the case and
   the place. The exception is a [Failure] that carries the name of the case, or
   [Out_of_memory]. The place [unstarted pool] is a task created before the pool
   has started, which runs in the domain that creates it. *)
let raising_conversions : (string * (unit -> unit)) list =
  let pure = Lean_value.unchecked_pure in
  let token = Lean_value.token in
  let ignored (_ : int) = () in
  [ ( "a pure function",
      fun () -> ignored (as_pure (pure (fun _ -> failwith "a pure function")) 0)
    );
    ( "six parameters",
      fun () ->
        ignored
          (as_pure
             (pure (fun _ _ _ _ _ _ -> failwith "six parameters"))
             0 0 0 0 0 0) );
    ( "the second function",
      fun () ->
        let second =
          as_pure (pure (fun a b -> if b = 2 then failwith a else 0))
        in
        ignored (Sys.opaque_identity (second "the second function") 2) );
    ( "a function of a pair",
      fun () ->
        ignored
          (as_pure
             (pure (fun (_, _) -> failwith "a function of a pair"))
             (0, 0)) );
    ( "an action",
      fun () ->
        ignored
          (as_action0
             (Lean_value.action0 (fun _ -> failwith "an action"))
             token) );
    ( "before the token",
      fun () ->
        ignored
          (as_action2
             (Lean_value.action2 (fun _ -> failwith "before the token"))
             0 0 token) );
    ( "Out_of_memory",
      fun () -> ignored (as_pure (pure (fun _ -> raise Out_of_memory)) 0) );
    ( "the value of an action",
      fun () ->
        let inner (_ : Lean_value.token) : int =
          failwith "the value of an action"
        in
        let outer =
          as_action0
            (Lean_value.action0 (fun (_ : Lean_value.token) ->
                 Lean_value.action0 inner))
        in
        ignored (as_action0 (outer token) token) ) ]

let raise_in_place case place =
  let raise_now =
    match case with
    | "a task" -> fun () -> failwith "a task"
    | case -> List.assoc case raising_conversions
  in
  match place with
  | "unstarted pool" ->
    ignore (Lean_task.spawn raise_now ~priority:0 : unit Lean_task.t);
    print_endline "the program goes on"
  | place -> in_place place raise_now

let check_raising_conversions () =
  let check_case case place =
    let wanted =
      Printf.sprintf
        "Lean runtime: an OxCaml function called by Lean code raised %s\n"
        (Printexc.to_string (Failure case))
    in
    match run_again_for_a_while ["raising"; case; place] with
    | Some status, text ->
      check
        (status = WEXITED 2 && String.equal text wanted)
        "%s that raises in %s %s and prints %S, not status 2 and %S" case place
        (describe_status status) text wanted
    | None, text ->
      fail "%s that raises in %s does not end the program (%S)" case place text
  in
  List.iter
    (fun (case, _) ->
      if not (String.equal case "Out_of_memory") then check_case case "main")
    raising_conversions;
  List.iter
    (check_case "a pure function")
    ["task"; "dedicated"; "unstarted pool"];
  List.iter (check_case "an action") ["task"; "dedicated"; "unstarted pool"];
  (* Memory that runs out is an internal panic, as in Lean. *)
  match run_again_for_a_while ["raising"; "Out_of_memory"; "main"] with
  | Some status, text ->
    check
      (status = WEXITED 1
      && String.equal text "INTERNAL PANIC: out of memory\n")
      "A converted function that raises Out_of_memory %s and prints %S"
      (describe_status status) text
  | None, text ->
    fail "A converted function that raises Out_of_memory does not end (%S)" text

(* A task whose function raises ends the program. The function of the child,
   run with the arguments [raising], [a task] and the place, has not been
   through a conversion. *)
let check_raising_tasks () =
  List.iter
    (fun (place, priority) ->
      let wanted =
        Printf.sprintf
          "Lean runtime: a task (Task.spawn, priority %d) raised %s\n" priority
          (Printexc.to_string (Failure "a task"))
      in
      match run_again_for_a_while ["raising"; "a task"; place] with
      | Some status, text ->
        check
          (status = WEXITED 2 && String.equal text wanted)
          "A task that raises in %s %s and prints %S, not status 2 and %S"
          place (describe_status status) text wanted
      | None, text ->
        fail "A task that raises in %s does not end the program (%S)" place
          text)
    ["task", 0; "dedicated", 9; "unstarted pool", 0]

(* The end of the program for a converted function that raises runs no code of
   a host program: the Lean code that called the function is abandoned part of
   the way through, and code of the host could wait indefinitely for a
   reference or a lock of that code. The child, run with the arguments
   [raising-in-host], the name of the exception and the place, registers a
   function with [at_exit] and an exception printer, and writes a line to
   standard error without flushing it. An action then raises an exception of
   the host, or [Out_of_memory]. Neither the function nor the printer runs, and
   the line is written. *)
exception Of_host of string

let raise_in_host case place =
  at_exit (fun () -> prerr_endline "a function registered with at_exit runs");
  Printexc.Safe.register_printer (function
    | Of_host _ -> Some "an exception that the host prints"
    | _ -> None);
  Out_channel.output_string Out_channel.stderr "not flushed\n";
  let action =
    as_action0
      (Lean_value.action0 (fun (_ : Lean_value.token) : unit ->
           if String.equal case "Out_of_memory"
           then raise Out_of_memory
           else raise (Of_host case)))
  in
  let raise_now () = action Lean_value.token in
  match place with
  | "unstarted pool" ->
    ignore (Lean_task.spawn raise_now ~priority:0 : unit Lean_task.t);
    print_endline "the program goes on"
  | place -> in_place place raise_now

let check_host_code_at_the_stop () =
  let check_case case place ~status ~line =
    let wanted = "not flushed\n" ^ line ^ "\n" in
    match run_again_for_a_while ["raising-in-host"; case; place] with
    | Some ended, text ->
      check
        (ended = Unix.WEXITED status && String.equal text wanted)
        "An action that raises %s in %s, in a host with a function for \
         at_exit and a printer, %s and prints %S, not status %d and %S"
        case place (describe_status ended) text status wanted
    | None, text ->
      fail "An action that raises %s in %s does not end the program (%S)" case
        place text
  in
  let case = "an exception of the host" in
  List.iter
    (fun place ->
      check_case case place ~status:2
        ~line:
          ("Lean runtime: an OxCaml function called by Lean code raised "
          ^ Printexc.to_string_default (Of_host case)))
    ["main"; "task"; "dedicated"; "unstarted pool"];
  check_case "Out_of_memory" "main" ~status:1
    ~line:"INTERNAL PANIC: out of memory"

let checks =
  [ "exclusive", check_exclusive;
    "heartbeats", check_heartbeats;
    "scaleb", check_scaleb;
    "order", check_order;
    "budgets", check_budgets;
    "bound_variables", check_bound_variables;
    "internal_panics", check_internal_panics;
    "uncaught", check_uncaught;
    "dropped", check_dropped;
    "task_overflow", check_task_overflow;
    "sizes", check_sizes;
    "stdin", check_stdin;
    "writes", check_writes;
    "substrings", check_substrings;
    "invalid_strings", check_invalid_strings;
    "copy", check_copy;
    "share", check_share;
    "identity", check_identity;
    "repeated_identities", check_repeated_identities;
    "release", check_release;
    "array_versions", check_array_versions;
    "released", check_released;
    "array_equality", check_array_equality;
    "frequent_compaction", check_frequent_compaction;
    "minor_heap", check_minor_heap;
    "conversion_errors", check_conversion_errors;
    "priorities", check_priorities;
    "heartbeats_per_domain", check_heartbeats_per_domain;
    "failing_spawn_hook", check_failing_spawn_hook;
    "num_threads", check_num_threads;
    "polling_callback", check_polling_callback;
    "queued_before_callback", check_queued_before_callback;
    "resumed_worker", check_resumed_worker;
    "taken_reference", check_taken_reference;
    "exit_modify", check_exit_modify;
    "shared_reference", check_shared_reference;
    "moved_modify", check_moved_modify;
    "dedicated_flood", check_dedicated_flood;
    "dedicated_chain", check_dedicated_chain;
    "delayed_result", check_delayed_result;
    "dedicated_turns", check_dedicated_turns;
    "spawn_recovers", check_spawn_recovers;
    "thread_limit", check_thread_limit;
    "interrupted_waits", check_interrupted_waits;
    "large_conversion_errors", check_large_conversion_errors;
    "unchecked_out_of_bounds", check_unchecked_out_of_bounds;
    "float_of_bits", check_float_of_bits;
    "net_addresses", check_net_addresses;
    "hardware_concurrency", check_hardware_concurrency;
    "build_facts", check_build_facts;
    "get_errors", check_get_errors;
    "escaping_main", check_escaping_main;
    "at_exit_after_panic", check_at_exit_after_panic;
    "unwritable", check_unwritable;
    "at_exit_after_process_exit", check_at_exit_after_process_exit;
    "resolved_promises", check_resolved_promises;
    "waits_with_many_promises", check_waits_with_many_promises;
    "exit_races", check_exit_races;
    "blocked_stdout", check_blocked_stdout;
    "interrupted_collection", check_interrupted_collection;
    "conversion_results", check_conversion_results;
    "raising_conversions", check_raising_conversions;
    "raising_tasks", check_raising_tasks;
    "host_code_at_the_stop", check_host_code_at_the_stop ]

let run_checks () =
  running_checks := true;
  let failed =
    List.fold_left
      (fun failed (name, check) ->
        match check () with
        | () ->
          Printf.printf "PASS %s\n%!" name;
          failed
        | exception Failed message ->
          Printf.printf "FAIL %s: %s\n%!" name message;
          true
        | exception exn ->
          Printf.printf "FAIL %s: exception %s\n%!" name
            (Printexc.to_string exn);
          true)
      false checks
  in
  exit (if failed then 1 else 0)

let () =
  match Array.to_list Sys.argv with
  | [_; "panic"; what; place] -> in_place place (List.assoc what panicking)
  | [_; "dropped"] -> wait_for_dropped ()
  | [_; "run"; what] -> run_main_beside_a_task what
  | [_; "at-exit"; place] -> panic_after_at_exit place
  | [_; "unwritable"; case] -> unwritable case
  | [_; "exit-at-exit"; place] -> exit_after_at_exit place
  | [_; "exit-race"; case; priority] -> exit_race case priority
  | [_; "blocked-stdout"] -> end_with_blocked_stdout ()
  | [_; "raising"; case; place] -> raise_in_place case place
  | [_; "raising-in-host"; case; place] -> raise_in_host case place
  | [_; "overflow"; place] ->
    in_place place (fun () -> ignore (deep (Sys.opaque_identity max_int) : int))
  | _ :: "uncaught" :: what :: _ ->
    Lean_program.start ();
    (List.assoc what uncaught) ()
  | [_; "size"; what; e; d; place] ->
    let _, _, make =
      List.find (fun (name, _, _) -> String.equal name what) sized
    in
    in_place place (fun () ->
        make (two_to_minus (int_of_string e) (int_of_string d)))
  | [_; "stdin"] -> read_stdin ()
  | [_; "writes"; stream; length; count] ->
    write_lines stream ~length:(int_of_string length)
      ~count:(int_of_string count)
  | [_; "minor-heap"; start; chosen_by] ->
    minor_heap_after_start start chosen_by
  | [_; "priority"; priority] -> spawn_with_priority (int_of_string priority)
  | [_; "array-equality"] -> compare_arrays_after_a_task ()
  | [_; "failing-hook"] -> spawn_after_failing_hook ()
  | [_; "threads"] -> report_pool ()
  | [_; "polling-callback"] -> poll_in_callback ()
  | [_; "queued-before-callback"] -> poll_for_queued_task ()
  | [_; "resumed-worker"] -> wait_beside_resumed_worker ()
  | [_; "taken-reference"] -> keep_reference_taken ()
  | [_; "exit-modify"] -> modify_at_exit ()
  | [_; "shared-reference"] -> share_reference ()
  | [_; "moved-modify"] -> move_modify ()
  | [_; "dedicated-flood"] -> flood_with_dedicated_tasks ()
  | [_; "dedicated-chain"] -> wait_in_dedicated_tasks ()
  | [_; "delayed-result"] -> drop_result_of_delayed_task ()
  | [_; "dedicated-turns"] -> start_dedicated_tasks_in_turn ()
  | [_; "spawn-recovers"] -> recover_from_failed_spawn ()
  | [_; "interrupted-waits"] -> wait_while_interrupted ()
  | [_; "many-promises"] -> wait_with_many_promises ()
  | [_; "claims"] -> claim_collections ()
  | [_; "pulses"] -> wait_for_pulses ()
  | [_; "no-promises"] -> wait_without_promises ()

  | [_; "unchecked"; access] ->
    let _, _, run =
      List.find
        (fun (name, _, _) -> String.equal name access)
        unchecked_out_of_bounds
    in
    run ()
  | [_; "concurrency"] -> print_hardware_concurrency ()
  | _ -> run_checks ()
