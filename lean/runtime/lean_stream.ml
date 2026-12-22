(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

open Lean_io_error

external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

let usize_to_int i =
  let n = box_nativeint i in
  if Nativeint.compare n 0n < 0
  then max_int
  else
    let i = Nativeint.to_int n in
    if i < 0 then max_int else i

type stream =
  { flush : unit -> unit io;
    read : nativeint -> unit -> Lean_sarray.Byte_array.t io;
    write : Lean_sarray.Byte_array.t -> unit -> unit io;
    get_line : unit -> string io;
    put_str : string -> unit -> unit io;
    is_tty : unit -> bool
  }

(* A channel whose descriptor is non-blocking, such as that of a pipe from a
   child process, raises [Sys_blocked_io] when there is nothing to read yet, and
   in that case has read nothing. Code that reads from such a channel may be
   given a function [wait] to call when this happens. [wait] returns once there
   may be something to read, and the read is then retried. Without [wait], a
   read that already has some bytes returns them, as [fread] does, and a read
   that has none fails ([Lean_io_error.protect]). *)
let blocked wait ~some =
  match wait with
  | Some wait ->
    wait ();
    true
  | None -> if some then false else raise Sys_blocked_io

let make_valid_utf_8 bytes =
  if String.is_valid_utf_8 bytes
  then bytes
  else
    let size = String.length bytes in
    let buffer = Buffer.create (size + 8) in
    let rec valid pos =
      if pos < size
      then
        let decoded = String.get_utf_8_uchar bytes pos in
        if Uchar.utf_decode_is_valid decoded
        then (
          let length = Uchar.utf_decode_length decoded in
          Buffer.add_substring buffer bytes pos length;
          valid (pos + length))
        else (
          Buffer.add_utf_8_uchar buffer Uchar.rep;
          invalid (pos + 1))
    and invalid pos =
      if pos < size && Char.code bytes.[pos] land 0xc0 = 0x80
      then invalid (pos + 1)
      else valid pos
    in
    valid 0;
    Buffer.contents buffer

(* Returns the number of bytes up to the end of the first line in the buffer of
   the channel, filling the buffer if necessary. If the buffer is full
   ([Sys.io_buffer_size] bytes) or the input has ended, without the end of a
   line, returns minus the number of bytes in the buffer. *)
external scan_line : In_channel.t -> int = "caml_ml_input_scan_line"

(* Reads a line with its terminator, or the rest of the input at its end. A line
   is only removed from the channel once all of it has arrived. If the
   descriptor is non-blocking and the rest of the line has not arrived, the read
   fails, as in Lean, and the next read returns the whole line. Only a line
   longer than the buffer of the channel, part of which must be removed to make
   room, is returned as far as it has arrived at that point, rather than
   lost. *)
let input_line_raw ?wait channel =
  let buffer = Buffer.create 80 in
  let take n =
    match In_channel.really_input_string channel n with
    | Some bytes -> Buffer.add_string buffer bytes
    | None -> ()
  in
  let rec loop () =
    match scan_line channel with
    | 0 -> ()
    | n when n > 0 -> take n
    | n ->
      take (-n);
      (* At the end of the input this is the last line. Reading again would wait
         for more input on a terminal. *)
      if -n = Sys.io_buffer_size then loop ()
    | exception Sys_blocked_io ->
      if blocked wait ~some:(Buffer.length buffer > 0) then loop ()
  in
  loop ();
  make_valid_utf_8 (Buffer.contents buffer)

(* The size of the buffer that C's stdio gives a stream on the descriptor (see
   [lean_file_stubs.c]). *)
external stdio_buffer_size : Unix.file_descr -> int = "lean_stdio_buffer_size"
[@@noalloc]

type end_of_input =
  { mutable seen : bool;
    descriptor : Unix.file_descr;
    mutable buffer_size : int
        (* The size of C's buffer, or 0 before the first read. *)
  }

let end_of_input descriptor = { seen = false; descriptor; buffer_size = 0 }

let clear_end_of_input ended = ended.seen <- false

(* C allocates the buffer of a stream at its first read, with the block size
   that the file has at that time. The block size of a file may change as the
   file grows. *)
let buffer_size ended =
  if ended.buffer_size = 0
  then ended.buffer_size <- stdio_buffer_size ended.descriptor;
  ended.buffer_size

let read_bytes ?wait ended channel count =
  if count < 0 || count > Sys.max_string_length
  then raise (Unix.Unix_error (ENOMEM, "read", ""));
  let size = buffer_size ended in
  let nothing = ended.seen && count > 0 && count < size in
  (* While the indicator is set, C reads the whole buffers of the request from
     the descriptor, and nothing for the bytes left over. *)
  let count = if ended.seen then count - (count mod size) else count in
  let rec loop buffer read =
    if read = count
    then buffer, read
    else
      let buffer =
        if read < Bytes.length buffer
        then buffer
        else Bytes.extend buffer 0 (min (count - read) (Bytes.length buffer))
      in
      match
        In_channel.input channel buffer read (Bytes.length buffer - read)
      with
      | 0 ->
        ended.seen <- read > 0;
        buffer, read
      | n -> loop buffer (read + n)
      | exception Sys_blocked_io ->
        if blocked wait ~some:(read > 0) then loop buffer read else buffer, read
  in
  if nothing
  then (
    ended.seen <- false;
    Lean_sarray.Byte_array.empty ())
  else
    let buffer, read = loop (Bytes.create (min count 65536)) 0 in
    Lean_sarray.Byte_array.of_buffer
      (if read = Bytes.length buffer then buffer else Bytes.sub buffer 0 read)

(* [input_line_raw], for a stream with an end-of-file indicator. *)
let read_line ?wait ended channel =
  let (_ : int) = buffer_size ended in
  if ended.seen
  then (
    ended.seen <- false;
    "")
  else input_line_raw ?wait channel

let output_byte_array channel bytes =
  Lean_sarray.Byte_array.iter_leaves bytes (fun leaf ->
      Out_channel.output channel leaf 0 (Bytes.length leaf))

(* The error that Lean's runtime, which reads and writes the standard streams
   and the handles through C's [FILE]s, returns when a stream cannot read or
   cannot write. As in Lean, empty reads and writes always succeed. *)
let bad_file_descriptor () : _ io = Error (decode_unix_error EBADF)

let no_reads count : _ io =
  if Nativeint.equal count 0n
  then Ok (Lean_sarray.Byte_array.empty ())
  else bad_file_descriptor ()

let no_writes ~size : _ io = if size = 0 then Ok () else bad_file_descriptor ()

(* How C's stdio buffers the output to a descriptor. Lean writes through C's
   streams, so their buffering determines when the output of a program appears,
   in which order the output to two streams arrives at a common destination, and
   which write reports an error of the descriptor. The channel has a larger
   buffer, which is flushed where C would write.

   C's [stderr] is unbuffered. C's [stdout] has a buffer of [size] bytes, and is
   line-buffered if it is a terminal. [pending] is the number of bytes written
   since the last flush, which is the number that C's buffer would contain. C
   allocates the buffer at the first write that is not empty, which [started]
   records. Until then the buffer has no room. *)
type buffering =
  | Unbuffered
  | Buffered of
      { size : int;
        by_line : bool;
        pending : int Atomic.t;
        started : bool Atomic.t
      }

(* The number of bytes at the end of a write of [length] bytes that C's [fwrite]
   would leave in its buffer. [fwrite] writes the bytes before them to the
   descriptor, after the bytes already in the buffer. The result is [None] if
   [fwrite] would write nothing to the descriptor.

   A write that fits in the free part of the buffer is added to the buffer. A
   line-buffered stream then writes the buffer up to the last newline of the
   write, if it has one, and keeps the [after_newline ()] bytes that follow.
   Otherwise the write fills the buffer, which is written, and the bytes that
   remain are written directly as far as they amount to whole buffers. The bytes
   left over are kept, except that a line-buffered stream writes those up to the
   last newline. *)
let left_in_buffer buffering ~length ~after_newline =
  match buffering with
  | Unbuffered -> Some 0
  | Buffered { size; by_line; pending; started } -> (
    let after_newline = if by_line then after_newline () else None in
    let free = if Atomic.get started then size - Atomic.get pending else 0 in
    if length <= free
    then after_newline
    else
      let left_over = (length - free) mod size in
      match after_newline with
      | Some rest -> Some (Int.min rest left_over)
      | None -> Some left_over)

let set_started buffering =
  match buffering with
  | Unbuffered -> ()
  | Buffered { started; _ } -> Atomic.set started true

let set_pending buffering count =
  match buffering with
  | Unbuffered -> ()
  | Buffered { pending; _ } -> Atomic.set pending count

let add_pending buffering count =
  match buffering with
  | Unbuffered -> ()
  | Buffered { pending; _ } -> ignore (Atomic.fetch_and_add pending count : int)

(* The number of bytes after the last newline of a string or of a byte array, if
   it has a newline. *)
let string_after_newline string () =
  Option.map
    (fun newline -> String.length string - newline - 1)
    (String.rindex_opt string '\n')

let bytes_after_newline bytes () =
  let before = ref 0 in
  let after_newline = ref None in
  Lean_sarray.Byte_array.iter_leaves bytes (fun leaf ->
      Option.iter
        (fun newline -> after_newline := Some (!before + newline + 1))
        (Bytes.rindex_opt leaf '\n');
      before := !before + Bytes.length leaf);
  Option.map (fun start -> Lean_sarray.size bytes - start) !after_newline

(* [writes] is the lock of the channel, shared by all the streams for that
   channel. It is held for a whole write, so that concurrent writes by several
   tasks come out one after another, as with C's [fwrite], rather than in
   pieces. The channel's own lock does not guarantee this, because it is
   released between two calls, and also within a call that empties the buffer of
   the channel part of the way through.

   Only the channel is used while the lock is held: no Lean code runs, and an
   error releases the lock. The output of an internal panic does not go through
   here, so a panic never waits for the lock. A flush does not take the lock,
   since it only sends earlier what has already been written.

   As with C's streams, a write whose flush fails returns the error, and the
   count of pending bytes starts again from zero. *)
let output_stream ~buffering ~writes channel =
  (* [write ~pos ~len] writes [len] bytes of the data, from [pos], to the
     channel. *)
  let output ~length ~after_newline write =
    protect (fun () ->
        Mutex.protect writes (fun () ->
            let left = left_in_buffer buffering ~length ~after_newline in
            if length > 0 then set_started buffering;
            match left with
            | None ->
              write ~pos:0 ~len:length;
              add_pending buffering length
            | Some rest ->
              write ~pos:0 ~len:(length - rest);
              set_pending buffering 0;
              Out_channel.flush channel;
              write ~pos:(length - rest) ~len:rest;
              set_pending buffering rest))
  in
  { flush =
      (fun () ->
        protect (fun () ->
            set_pending buffering 0;
            Out_channel.flush channel));
    read = (fun count () -> no_reads count);
    write =
      (fun bytes () ->
        let length = Lean_sarray.size bytes in
        output ~length ~after_newline:(bytes_after_newline bytes)
          (fun ~pos ~len ->
            if len = length
            then output_byte_array channel bytes
            else if len > 0
            then
              let part = Lean_sarray.Byte_array.sub bytes ~pos ~len in
              Out_channel.output channel part 0 len));
    get_line = (fun () -> bad_file_descriptor ());
    put_str =
      (fun string () ->
        output ~length:(String.length string)
          ~after_newline:(string_after_newline string) (fun ~pos ~len ->
            Out_channel.output_substring channel string pos len));
    is_tty = (fun () -> Out_channel.isatty channel)
  }

(* The number of bytes that the channel has read from its descriptor and that
   have not been consumed (see [lean_file_stubs.c]). *)
external unread_input : In_channel.t -> int = "lean_unread_input"

(* Only one task reads at a time, as C's streams are locked for a whole
   [getline] or [fread], so that no line is split between several reading tasks.
   [reads] is the lock of the channel, shared by all the streams for that
   channel, and [ended] is the end-of-file indicator of the channel.

   [before] runs before each read. After each read, the number of bytes that the
   channel has read ahead is recorded for the end of the process (see
   [Lean_exit.buffered_stdin]). *)
let input_stream ~reads ~ended ~before channel =
  let reading f =
    protect (fun () ->
        Mutex.protect reads (fun () ->
            before ();
            let result = f () in
            Lean_exit.buffered_stdin (unread_input channel);
            result))
  in
  { flush = (fun () -> Ok ());
    read =
      (fun count () ->
        (* As in Lean, a read of no bytes does not use the stream. *)
        if Nativeint.equal count 0n
        then Ok (Lean_sarray.Byte_array.empty ())
        else
          reading (fun () ->
              read_bytes ended channel
                (if Nativeint.compare count 0n < 0
                 then max_int
                 else Nativeint.to_int count)));
    write = (fun bytes () -> no_writes ~size:(Lean_sarray.size bytes));
    get_line = (fun () -> reading (fun () -> read_line ended channel));
    put_str = (fun string () -> no_writes ~size:(String.length string));
    is_tty = (fun () -> In_channel.isatty channel)
  }

(* The standard streams belong to the running task, as in Lean they belong to
   the thread. Replacing one does not affect the tasks that other domains run,
   and the replacement follows a task that continues in another domain. The
   streams are kept in [Lean_task.streams], which describes who may use them.
   The default streams are created when they are first requested. *)
type stream_key =
  | Stdin
  | Stdout
  | Stderr

let replaced (key : stream_key) (stream : stream) =
  let stream = Some (Lean_task_cell.carry (Lean_task_cell.to_value stream)) in
  let streams = Lean_task.streams () in
  Lean_task.set_streams
    (match key with
    | Stdin -> { streams with input = stream }
    | Stdout -> { streams with output = stream }
    | Stderr -> { streams with error = stream })

let current (key : stream_key) (default : unit -> stream) : stream =
  let streams = Lean_task.streams () in
  let stream =
    match key with
    | Stdin -> streams.input
    | Stdout -> streams.output
    | Stderr -> streams.error
  in
  match stream with
  | Some stream -> Lean_task_cell.of_value (Lean_task_cell.carried stream)
  | None ->
    let stream = default () in
    replaced key stream;
    stream

(* As in Lean, a standard stream that is closed when the program starts is
   connected to the null device. Otherwise the next descriptor to be opened,
   such as a pipe to a child, would take its number, and would be read, written
   and passed to children as that stream. *)
let () =
  List.iter
    (fun fd ->
      match Unix.fstat fd with
      | (_ : Unix.stats) -> ()
      | exception Unix.Unix_error (EBADF, _, _) -> (
        (* The lowest free descriptor is [fd]: no other domain exists yet. *)
        match Unix.openfile "/dev/null" [O_RDWR] 0 with
        | null -> if null <> fd then Unix.close null
        | exception Unix.Unix_error _ -> ())
      | exception Unix.Unix_error _ -> ())
    [Unix.stdin; Unix.stdout; Unix.stderr]

(* A task that requests a standard stream gets its own stream (see [current]).
   All the streams for one channel share a single lock. *)
let stdin_reads = Mutex.create ()

let stdout_writes = Mutex.create ()

let stderr_writes = Mutex.create ()

let stdin_ended = end_of_input Unix.stdin

let stdout_buffering =
  Buffered
    { size = stdio_buffer_size Unix.stdout;
      by_line = Out_channel.isatty Out_channel.stdout;
      pending = Atomic.make 0;
      started = Atomic.make false
    }

let flush_stdout () =
  set_pending stdout_buffering 0;
  Lean_exit.flush_stdout ()

(* When standard input is a terminal, and therefore line-buffered, C flushes a
   line-buffered standard output before it reads from the terminal, so that a
   prompt appears. *)
let prompts =
  In_channel.isatty In_channel.stdin && Out_channel.isatty Out_channel.stdout

let default_stdin () =
  input_stream ~reads:stdin_reads ~ended:stdin_ended
    ~before:(fun () -> if prompts then flush_stdout ())
    In_channel.stdin

let default_stdout () =
  output_stream ~buffering:stdout_buffering ~writes:stdout_writes
    Out_channel.stdout

let default_stderr () =
  output_stream ~buffering:Unbuffered ~writes:stderr_writes Out_channel.stderr

let lean_get_stdin () = current Stdin default_stdin

let lean_get_stdout () = current Stdout default_stdout

let lean_get_stderr () = current Stderr default_stderr

let set (key : stream_key) default (stream : stream) : stream =
  let old = current key default in
  replaced key stream;
  old

let lean_get_set_stdin stream = set Stdin default_stdin stream

let lean_get_set_stdout stream = set Stdout default_stdout stream

let lean_get_set_stderr stream = set Stderr default_stderr stream
