(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

(* Input and output for the Lean runtime. This file is included in
   [lean_runtime.ml]. See [lean_runtime.mli] for how the functions named
   [lean_...] are called and how their arguments are represented.

   An [IO] action takes the "world", which has no runtime representation and so
   is not passed to the functions here. An action represented as a closure (in
   the fields of a stream, for example) takes a unit value instead. A [BaseIO]
   action returns its result. An [IO] action returns [Ok result] or
   [Error error], which has the same layout as Lean's [EST.Out].

   The errors, the streams, the handles, the file system and the processes are
   in the units included below. *)

include Lean_io_error
include Lean_stream
include Lean_handle
include Lean_file_system
include Lean_process

external untag : int -> int# = "%untag_int"

external tag : int# -> int = "%tag_int"

external box_int64 : int64_u -> int64 = "%box_int64"

external unbox_int64 : int64 -> int64_u = "%unbox_int64"

(* The environment, the clock and randomness *)

(* A monotonic clock, which [Unix] does not provide (see [lean_platform.c]). The
   number of nanoseconds is unsigned. *)
external now_nanos : unit -> (int64[@unboxed])
  = "lean_monotonic_nanos_bytecode" "lean_monotonic_nanos"

(* For computing intervals, which fit in an [int]. *)
let nanos () = Int64.to_int (now_nanos ())

let lean_io_getenv name =
  if String.equal name ""
     || String.contains name '='
     || String.contains name '\000'
  then None
  else Option.map make_valid_utf_8 (Sys.getenv_opt name)

let lean_io_mono_nanos_now () =
  Lean_nat.lean_uint64_to_nat (unbox_int64 (now_nanos ()))

let lean_io_mono_ms_now () =
  Lean_nat.lean_uint64_to_nat
    (unbox_int64 (Int64.unsigned_div (now_nanos ()) 1_000_000L))

(* As in Lean, a count too large for a byte array is an [ENOMEM] error, the
   whole array is allocated before it is filled, and only a failure to open the
   device names the device. *)
let lean_io_get_random_bytes count =
  match usize_to_int count with
  | 0 -> Ok (Lean_sarray.Byte_array.create ~capacity:0)
  | count when count > Sys.max_string_length -> Error (decode_unix_error ENOMEM)
  | count -> (
    let buffer = Bytes.create count in
    let opened =
      protect ~file:"/dev/urandom" (fun () ->
          retry_out_of_files (fun () ->
              Unix.openfile "/dev/urandom" [O_RDONLY; O_CLOEXEC] 0))
    in
    match opened with
    | Error _ as error -> error
    | Ok fd ->
      let rec fill pos =
        if pos < count
        then
          match Unix.read fd buffer pos (count - pos) with
          | 0 -> raise End_of_file
          | n -> fill (pos + n)
          | exception Unix.Unix_error (EINTR, _, _) -> fill pos
      in
      protect (fun () ->
          Fun.protect
            ~finally:(fun () ->
              try Unix.close fd with Unix.Unix_error _ -> ())
            (fun () ->
              fill 0;
              Lean_sarray.Byte_array.of_buffer buffer)))

let lean_dbg_sleep ms (f : unit -> 'a) =
  (* Something outside the program, such as a child that writes to a pipe whose
     handle the program has dropped, may be waiting for a handle to be closed
     while the program sleeps. *)
  close_young ();
  let until = nanos () + (tag ms * 1_000_000) in
  let rec wait () =
    let left = until - nanos () in
    if left > 0
    then (
      (try Unix.sleepf (Float.of_int left /. 1e9)
       with Unix.Unix_error (EINTR, _, _) -> ());
      wait ())
  in
  wait ();
  f ()

let lean_io_timeit message (f : unit -> 'a io) =
  let start = nanos () in
  let result = f () in
  let seconds = Float.of_int (nanos () - start) /. 1e9 in
  let text =
    if seconds < 1.
    then Printf.sprintf "%s %.3gms\n" message (seconds *. 1e3)
    else Printf.sprintf "%s %.3gs\n" message seconds
  in
  let (_ : unit io) = (lean_get_stderr ()).put_str text () in
  result

let lean_io_allocprof message (f : unit -> 'a io) =
  let result = f () in
  let text =
    message
    ^ "\nAllocation profiling data is not available, compile lean using `-D \
       RUNTIME_STATS=ON`\n\n"
  in
  let (_ : unit io) = (lean_get_stderr ()).put_str text () in
  result

let initializing = Atomic.make true

let lean_io_mark_end_initialization () = Atomic.set initializing false

let lean_io_initializing () = untag (Bool.to_int (Atomic.get initializing))

(* In Lean, heartbeats count allocations in each thread. Here they count the
   words that the domain has allocated in its minor heap. The count is the
   number last set in the domain, by any task, plus the number of words that the
   domain has allocated since. As in Lean it is a [UInt64]: a number that is set
   is reduced modulo 2^64, and the count wraps around at 2^64. *)
type heartbeats =
  { mutable count : int64; [@atomic]
    mutable words : float [@atomic]
        (** [Gc.minor_words ()] when [count] was set. *)
  }

let heartbeats_key =
  Domain.Safe.DLS.new_key (fun () -> { count = 0L; words = 0. })

let lean_io_get_num_heartbeats () =
  let heartbeats = Domain.Safe.DLS.get heartbeats_key in
  let words = Atomic.Loc.get [%atomic.loc heartbeats.words] in
  let allocated = Float.to_int (Gc.minor_words () -. words) in
  let count = Atomic.Loc.get [%atomic.loc heartbeats.count] in
  let count = Int64.add count (Int64.of_int (Int.max 0 allocated)) in
  Lean_nat.lean_uint64_to_nat (unbox_int64 count)

let lean_io_set_heartbeats (count : Lean_nat.nat) =
  let heartbeats = Domain.Safe.DLS.get heartbeats_key in
  Atomic.Loc.set [%atomic.loc heartbeats.count]
    (box_int64 (Lean_nat.lean_uint64_of_nat count));
  Atomic.Loc.set [%atomic.loc heartbeats.words] (Gc.minor_words ())

(* [Unix] has no [gettid]. Each domain is a thread, and its identifier here is
   the process identifier, which is the identifier of the main thread on Linux,
   plus the number of the domain. A task of the pool may continue in another
   domain after it has waited for a task (see [Lean_task]). *)
let lean_io_get_tid () =
  unbox_int64 (Int64.of_int (Unix.getpid () + (Domain.self () :> int)))

(* Tasks and promises: see [Lean_task]. As in Lean, a program calls
   [lean_init_task_manager] once its modules are initialised, and tasks run
   where they are created until it does. *)

let lean_init_task_manager = Lean_task.init

let lean_finalize_task_manager = Lean_task.finalize

let lean_task_pure (value : 'a) : 'a Lean_task.t = Lean_task.pure value

let[@inline] priority (prio : Lean_nat.nat) = Lean_task.priority_of_nat prio

let[@inline] sync (flag : int#) = tag flag <> 0

let lean_task_spawn (f : unit -> 'a) prio =
  Lean_task.spawn f ~priority:(priority prio)

let lean_task_get = Lean_task.get

let lean_task_get_own = Lean_task.get

let lean_task_map f t prio flag =
  Lean_task.map f t ~priority:(priority prio) ~sync:(sync flag)

let lean_task_bind t f prio flag =
  Lean_task.bind t f ~priority:(priority prio) ~sync:(sync flag)

let lean_io_as_task (act : unit -> 'a) prio =
  Lean_task.spawn act ~priority:(priority prio)

let lean_io_map_task f t prio flag =
  Lean_task.map_io f t ~priority:(priority prio) ~sync:(sync flag)

let lean_io_bind_task t f prio flag =
  Lean_task.bind_io t f ~priority:(priority prio) ~sync:(sync flag)

let lean_io_wait = Lean_task.get

let lean_io_wait_any = Lean_task.wait_any

let lean_io_cancel = Lean_task.cancel

let lean_io_get_task_state t = untag (Lean_task.state t)

let lean_io_promise_new = Lean_task.new_promise

let lean_io_promise_resolve value promise = Lean_task.resolve promise value

let lean_io_promise_result_opt = Lean_task.promise_result

let lean_io_check_canceled () =
  untag (Bool.to_int (Lean_task.check_canceled ()))

(* An initialiser that fails ends the program as the [main] function generated
   by Lean does, regardless of the entry point of the program. Lean has not
   started the task manager at that point, so the program does not wait for
   tasks. In any case, nothing can catch an exception raised while a unit is
   initialised. *)
let oxcaml_run_init (result : Lean_value.t io) =
  match result with
  | Ok value -> value
  | Error error -> Lean_exit.uncaught_error (error_to_string error)
