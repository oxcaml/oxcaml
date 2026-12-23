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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Lean's streams ([IO.FS.Stream]) and the standard streams of a task. The
    streams of the process are channels of the standard library, which are read,
    written and buffered as Lean's runtime reads, writes and buffers C's
    [FILE]s. *)

(** Converts bytes from outside the program to a valid UTF-8 string in the same
    way as Lean's [lean_mk_string_from_bytes]. Each invalid sequence, consisting
    of a byte that does not start a character and the continuation bytes after
    it, is replaced by U+FFFD. *)
val make_valid_utf_8 : string -> string

(** Lean's [IO.FS.Stream], with the same fields in the same order. Lean code
    creates and reads values of this type. *)
type stream =
  { flush : unit -> unit Lean_io_error.io;
    read : nativeint -> unit -> Lean_sarray.Byte_array.t Lean_io_error.io;
    write : Lean_sarray.Byte_array.t -> unit -> unit Lean_io_error.io;
    get_line : unit -> string Lean_io_error.io;
    put_str : string -> unit -> unit Lean_io_error.io;
    is_tty : unit -> bool
  }

(** The standard input of the running task: [IO.getStdin]. Unless it has been
    replaced, this is a stream that reads the standard input of the process, one
    task at a time. A read first flushes standard output if both are terminals.
    C does so only for a read that asks the terminal for input. *)
val lean_get_stdin : unit -> stream

(** The standard output of the running task: [IO.getStdout]. Unless it has been
    replaced, this is a stream that writes to the standard output of the
    process, one complete write at a time. The output reaches the descriptor
    when C's [stdout] would write it: after each line on a terminal, and
    otherwise each time a buffer of the size that C uses for the file is full.
    If standard input and standard output are terminals, every read of standard
    input also flushes it first. *)
val lean_get_stdout : unit -> stream

(** The standard error of the running task: [IO.getStderr]. Unless it has been
    replaced, this is a stream that writes to the standard error of the process,
    one complete write at a time, and flushes after each write. *)
val lean_get_stderr : unit -> stream

(** Replaces the standard input of the running task and returns the old one:
    [IO.setStdin]. The stream moves with the task from one domain to another.
    Other tasks keep their own, except that a synchronous task, and without a
    pool every task, shares the streams of the code that runs it. *)
val lean_get_set_stdin : stream -> stream

(** Replaces the standard output of the running task and returns the old one:
    [IO.setStdout]. The stream moves with the task from one domain to another.
    Other tasks keep their own, except that a synchronous task, and without a
    pool every task, shares the streams of the code that runs it. *)
val lean_get_set_stdout : stream -> stream

(** Replaces the standard error of the running task and returns the old one:
    [IO.setStderr]. The stream moves with the task from one domain to another.
    Other tasks keep their own, except that a synchronous task, and without a
    pool every task, shares the streams of the code that runs it. *)
val lean_get_set_stderr : stream -> stream

(** The standard output of the process is flushed without failing, wherever
    Lean's runtime flushes it and ignores the result. *)
val flush_stdout : unit -> unit

(** {1 Channels read and written as C's streams}

    For [Lean_handle], whose handles read and write channels in the same way as
    the standard streams. *)

(** A number of bytes that Lean passes as a [USize], or [max_int] if the number
    is larger. *)
val usize_to_int : nativeint_u -> int

(** C's end-of-file indicator for an input stream on [descriptor]. [fread] sets
    the indicator when it reaches the end of the input. Lean clears it only
    after a read that returns nothing, so it remains set after a read that
    returns the last bytes of the input. While it is set, C does not read the
    descriptor for a [getc], nor for an [fread] of fewer bytes than its buffer
    has. The next [getLine], or the next such [read], therefore returns nothing,
    even if more input has arrived, and clears the indicator. A longer [fread]
    reads from the descriptor only the whole buffers of its request. *)
type end_of_input

(** The indicator of a new stream on the descriptor, which is not set. *)
val end_of_input : Unix.file_descr -> end_of_input

(** Clears the indicator. *)
val clear_end_of_input : end_of_input -> unit

(** Like [fread], reads until [count] bytes have been read or the input ends. As
    in Lean, a count too large for a byte array is an [ENOMEM] error. The buffer
    grows as the bytes arrive. If the descriptor of the channel is non-blocking,
    [wait] is called each time there is nothing to read yet, and the read is
    then tried again. Without [wait], such a read returns the bytes that it
    already has, or raises [Sys_blocked_io] if it has none. *)
val read_bytes :
  ?wait:(unit -> unit) ->
  end_of_input ->
  In_channel.t ->
  int ->
  Lean_sarray.Byte_array.t

(** Reads a line with its terminator, or the rest of the input at its end, as
    valid UTF-8. The result is empty, and the indicator is cleared, if the
    indicator is set. [wait] is as for [read_bytes]. *)
val read_line : ?wait:(unit -> unit) -> end_of_input -> In_channel.t -> string

(** Writes the bytes to the channel one leaf of the array at a time. For a
    channel that the caller has locked, or that nothing else writes to. *)
val output_byte_array : Out_channel.t -> Lean_sarray.Byte_array.t -> unit

(** The result of a write of [size] bytes to a stream that cannot write. As in
    Lean, an empty write succeeds, and any other fails with [EBADF]. *)
val no_writes : size:int -> unit Lean_io_error.io
