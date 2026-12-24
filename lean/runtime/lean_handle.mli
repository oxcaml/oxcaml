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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Lean's handles ([IO.FS.Handle]), and the descriptors that the runtime keeps
    open for them. Lean closes a handle as soon as it is unreachable. This
    runtime closes it once a collection has found it unreachable, and collects
    where a program could otherwise observe the difference. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** An [IO.FS.Handle]. *)
type handle

(** Opens the file at a path in an [IO.FS.Mode]: [IO.FS.Handle.mk]. The modes
    are [read], [write], [writeNew], [readWrite] and [append], numbered from 0,
    and the file is opened with the flags that C's [fopen] uses. As in Lean, a
    handle in [append] mode is at position 0 until its first write, where a
    stream of C's [fopen] can start at the end of the file. Writes are flushed
    immediately. The handle is closed once a collection has found it
    unreachable, which may be some time after it becomes unreachable, whereas
    Lean closes it immediately. *)
val lean_io_prim_handle_mk : string -> int# -> handle Lean_io_error.io

(** Reads from a handle until the given number of bytes has been read or the
    input ends, as C's [fread] does: [IO.FS.Handle.read]. As in Lean, after a
    read that returned the last bytes of the input, the next read returns
    nothing, even if more input has arrived, unless it asks for at least as many
    bytes as C's buffer for the file contains. *)
val lean_io_prim_handle_read :
  handle -> nativeint_u -> Lean_sarray.Byte_array.t Lean_io_error.io

(** Reads the next line from a handle, including its terminator:
    [IO.FS.Handle.getLine]. If the input ends before a terminator, returns the
    rest of the input, which is empty if nothing is left. As in Lean, the result
    is also empty after a read that returned the last bytes of the input, even
    if more input has arrived. Invalid UTF-8 is replaced by U+FFFD. *)
val lean_io_prim_handle_get_line : handle -> String.t Lean_io_error.io

(** Writes the bytes to a handle and flushes it: [IO.FS.Handle.write]. An empty
    write succeeds even on a handle that cannot write. On a handle that can
    write, it flushes the bytes that a failed write left in the buffer, and
    fails if that flush fails. *)
val lean_io_prim_handle_write :
  handle -> Lean_sarray.Byte_array.t -> unit Lean_io_error.io

(** Writes the string to a handle and flushes it: [IO.FS.Handle.putStr]. An
    empty write succeeds even on a handle that cannot write. On a handle that
    can write, it flushes the bytes that a failed write left in the buffer, and
    fails if that flush fails. *)
val lean_io_prim_handle_put_str : handle -> string -> unit Lean_io_error.io

(** Flushes a handle: [IO.FS.Handle.flush]. Writes are already flushed
    immediately. *)
val lean_io_prim_handle_flush : handle -> unit Lean_io_error.io

(** Moves a handle to the start of its file: [IO.FS.Handle.rewind]. Like C's
    [fseek], this fails on a pipe. *)
val lean_io_prim_handle_rewind : handle -> unit Lean_io_error.io

(** Truncates the file of a handle at the current position:
    [IO.FS.Handle.truncate]. *)
val lean_io_prim_handle_truncate : handle -> unit Lean_io_error.io

(** Whether a handle is a terminal, as 1 or 0: [IO.FS.Handle.isTty]. *)
val lean_io_prim_handle_is_tty : handle -> lean_bool

(** Acquires the file lock ([flock]) of a handle, waiting until it is available:
    [IO.FS.Handle.lock]. The lock is exclusive if the flag is not 0. A dropped
    handle of this program may hold the lock until a collection finds it, so
    this function collects from time to time. *)
val lean_io_prim_handle_lock : handle -> lean_bool -> unit Lean_io_error.io

(** Acquires the file lock ([flock]) of a handle if it is available immediately,
    and returns whether it did so: [IO.FS.Handle.tryLock]. The lock is exclusive
    if the flag is not 0. *)
val lean_io_prim_handle_try_lock : handle -> lean_bool -> bool Lean_io_error.io

(** Releases the file lock ([flock]) of a handle: [IO.FS.Handle.unlock]. *)
val lean_io_prim_handle_unlock : handle -> unit Lean_io_error.io

(** {1 Handles for the other units of the runtime} *)

(** Creates a handle for [fd], closing [fd] if the handle cannot be created.
    [flags] are the flags with which [fd] was opened. *)
val handle_of_descr : Unix.file_descr -> Unix.open_flag list -> handle

(** The handle of the end that this process keeps of the pipe to the standard
    input of a child. *)
val pipe_to_child : Unix.file_descr -> handle

(** The handle of the end that this process keeps of a pipe from a child. The
    descriptor is made non-blocking. *)
val pipe_from_child : Unix.file_descr -> handle

(** Whether some handle is open, or was when the handles were last swept. *)
val any_open : unit -> bool

(** [using value f] is [f ()], with [value] reachable until [f] returns. The
    channels of a handle are closed once the handle is collected, possibly by
    another domain. The handle, or the value from which it is reachable (a
    child, for its pipes), must therefore remain reachable for as long as [f]
    uses the channels or waits for something that needs them open. This matches
    Lean, where the argument of a call is alive until the call returns. *)
val using : 'a -> (unit -> 'b) -> 'b

(** {1 Closing the handles that the program has dropped} *)

(** Lean closes a handle once it is unreachable, so a program may open many
    files, or start many children, one after the other. Every function that
    creates descriptors goes through this function. When the descriptors run
    out, a collection closes those of the unreachable handles, and [f] is tried
    again. Before that, the sweeps under way on other domains, which may have
    taken the handles that this collection found, finish closing them. Other
    tasks may take the descriptors that the collection freed, so [f] is tried
    for as long as some handle has been closed since its last attempt.
    [out_of_files] tells whether an exception raised by [f] reports that the
    descriptors ran out. It is [Lean_io_error.is_out_of_files] by default. *)
val retry_out_of_files : ?out_of_files:(exn -> bool) -> (unit -> 'a) -> 'a

(** Whether something outside the program may be waiting for an open handle: the
    reader of a pipe waiting for the end of its input, or a process waiting for
    a file lock. While this holds, code that waits for something outside the
    program collects from time to time. *)
val awaited : unit -> bool

(** Collects, so that the unreachable handles are closed, whichever domain
    created them. *)
val close_unreachable : unit -> unit

(** Closes the unreachable handles that a minor collection can find, which are
    those created since the last collection. The collection is only run if there
    is such a handle. *)
val close_young : unit -> unit

(** For a domain that waits for something outside the program (see [awaited]).
    Closes the unreachable handles that a minor collection can find, as
    [close_young] does. If no handle has been created since the last collection,
    the others are closed as by [close_unreachable], unless a collection ended
    recently (see [Lean_task.collect_if_due]). *)
val close_unreachable_if_due : unit -> unit

(** The longest time, in seconds, for which a domain waiting for something
    outside the program goes without collecting. *)
val longest_wait : float
