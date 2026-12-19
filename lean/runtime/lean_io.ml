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
   [Error error], which has the same layout as Lean's [EST.Out]. *)

(* Lean's [IO.Error], with the same constructors in the same order. Unboxed
   fields are stored after the others. *)
type io_error =
  | Already_exists of string option * string * int#
  | Other_error of string * int#
  | Resource_busy of string * int#
  | Resource_vanished of string * int#
  | Unsupported_operation of string * int#
  | Hardware_fault of string * int#
  | Unsatisfied_constraints of string * int#
  | Illegal_operation of string * int#
  | Protocol_error of string * int#
  | Time_expired of string * int#
  | Interrupted of string * string * int#
  | No_file_or_directory of string * string * int#
  | Invalid_argument of string option * string * int#
  | Permission_denied of string option * string * int#
  | Resource_exhausted of string option * string * int#
  | Inappropriate_type of string option * string * int#
  | No_such_thing of string option * string * int#
  | Unexpected_eof
  | User_error of string

type 'a io = ('a, io_error) result

external untag : int -> int# = "%untag_int"

external tag : int# -> int = "%tag_int"

external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

external box_int64 : int64_u -> int64 = "%box_int64"

external unbox_int64 : int64 -> int64_u = "%unbox_int64"

let usize_to_int i =
  let n = box_nativeint i in
  if Nativeint.compare n 0n < 0
  then max_int
  else
    let i = Nativeint.to_int n in
    if i < 0 then max_int else i

(* A monotonic clock, which [Unix] does not provide (see [lean_platform.c]).
   The number of nanoseconds is unsigned. *)
external now_nanos : unit -> (int64[@unboxed])
  = "lean_monotonic_nanos_bytecode" "lean_monotonic_nanos"

(* For computing intervals, which fit in an [int]. *)
let nanos () = Int64.to_int (now_nanos ())

(* Errors *)

type error_kind =
  | Already
  | Busy
  | Vanished
  | Unsupported
  | Hardware
  | Unsatisfied
  | Illegal
  | Protocol
  | Timeout
  | Interrupt
  | No_file
  | Invalid
  | Permission
  | Exhausted
  | Inappropriate
  | No_such
  | Other

(* The [Unix.error] for a value of [errno] and the reverse, as [Unix] converts
   them (see [lean_error_stubs.c]). *)
external unix_error_of_code : int -> Unix.error = "lean_unix_error_of_code"

external code_of_unix_error : Unix.error -> int = "lean_code_of_unix_error"
[@@noalloc]

(* The errors that Lean describes and for which [Unix.error] has no constructor,
   in the order of the table in [lean_error_stubs.c], which creates the
   values. *)
type extra_error =
  | ETXTBSY
  | ENOMSG
  | EIDRM
  | EUNATCH
  | ENOSTR
  | ENODATA
  | ETIME
  | ENOSR
  | ENONET
  | ENOLINK
  | EPROTO
  | EBADMSG
  | EILSEQ
  | EREMOTEIO
  | ECANCELED
[@@warning "-unused-constructor"]

external extra_error_of_code : int -> extra_error option
  = "lean_extra_error_of_code"

let make_error kind file code details : io_error =
  let code = untag code in
  let name = Option.value file ~default:"" in
  match kind with
  | Already -> Already_exists (file, details, code)
  | Busy -> Resource_busy (details, code)
  | Vanished -> Resource_vanished (details, code)
  | Unsupported -> Unsupported_operation (details, code)
  | Hardware -> Hardware_fault (details, code)
  | Unsatisfied -> Unsatisfied_constraints (details, code)
  | Illegal -> Illegal_operation (details, code)
  | Protocol -> Protocol_error (details, code)
  | Timeout -> Time_expired (details, code)
  | Interrupt -> Interrupted (name, details, code)
  | No_file -> No_file_or_directory (name, details, code)
  | Invalid -> Invalid_argument (file, details, code)
  | Permission -> Permission_denied (file, details, code)
  | Exhausted -> Resource_exhausted (file, details, code)
  | Inappropriate -> Inappropriate_type (file, details, code)
  | No_such -> No_such_thing (file, details, code)
  | Other -> Other_error (details, code)

(* Lean's error for an error of the system. The description is libuv's, which
   Lean uses, and the constructor is the one that Lean's [decode_io_error]
   chooses after translating some codes into others. [file] is the name that
   Lean attaches to the error, if any. *)
let decode_unix_error ?file (error : Unix.error) =
  let code = code_of_unix_error error in
  let make details kind = make_error kind file code details in
  match error with
  | E2BIG -> make "argument list too long" Exhausted
  | EACCES -> make "permission denied" Permission
  | EAGAIN -> make "resource temporarily unavailable" Exhausted
  | EBADF -> make "bad file descriptor" Invalid
  | EBUSY -> make "resource busy or locked" Busy
  | ECHILD -> make "no such process" No_such
  | EDEADLK -> make "resource busy or locked" Busy
  | EDOM -> make "invalid argument" Invalid
  | EEXIST -> make "file already exists" Already
  | EFAULT -> make "bad address in system call argument" Other
  | EFBIG -> make "file too large" Permission
  | EINTR -> make "interrupted system call" Interrupt
  | EINVAL -> make "invalid argument" Invalid
  | EIO -> make "i/o error" Hardware
  | EISDIR -> make "illegal operation on a directory" Inappropriate
  | EMFILE -> make "too many open files" Exhausted
  | EMLINK -> make "too many links" Exhausted
  | ENAMETOOLONG -> make "name too long" Invalid
  | ENFILE -> make "file table overflow" Exhausted
  | ENODEV -> make "no such device" Unsupported
  | ENOENT -> make "no such file or directory" No_file
  | ENOEXEC -> make "exec format error" Invalid
  | ENOLCK -> make "resource temporarily unavailable" Exhausted
  | ENOMEM -> make "not enough memory" Exhausted
  | ENOSPC -> make "no space left on device" Exhausted
  | ENOSYS -> make "function not implemented" Unsupported
  | ENOTDIR -> make "not a directory" Inappropriate
  | ENOTEMPTY -> make "directory not empty" Unsatisfied
  | ENOTTY -> make "inappropriate ioctl for device" Illegal
  | ENXIO -> make "no such device or address" No_such
  | EPERM -> make "operation not permitted" Permission
  | EPIPE -> make "broken pipe" Vanished
  | ERANGE -> make "result too large" Unsupported
  | EROFS -> make "read-only file system" Permission
  | ESPIPE -> make "invalid seek" Unsupported
  | ESRCH -> make "no such process" No_such
  | EXDEV -> make "cross-device link not permitted" Unsupported
  | EWOULDBLOCK -> make "resource temporarily unavailable" Exhausted
  | EINPROGRESS -> make "socket is already connected" Already
  | EALREADY -> make "connection already in progress" Other
  | ENOTSOCK -> make "socket operation on non-socket" Invalid
  | EDESTADDRREQ -> make "destination address required" Invalid
  | EMSGSIZE -> make "message too long" Exhausted
  | EPROTOTYPE -> make "protocol wrong type for socket" Protocol
  | ENOPROTOOPT -> make "protocol not available" Unsupported
  | EPROTONOSUPPORT -> make "protocol not supported" Protocol
  | ESOCKTNOSUPPORT -> make "socket type not supported" Other
  | EOPNOTSUPP -> make "operation not supported on socket" Unsupported
  | EAFNOSUPPORT -> make "address family not supported" Unsupported
  | EADDRINUSE -> make "address already in use" Busy
  | EADDRNOTAVAIL -> make "address not available" Unsupported
  | ENETDOWN -> make "network is down" Vanished
  | ENETUNREACH -> make "network is unreachable" No_such
  | ENETRESET -> make "connection reset by peer" Vanished
  | ECONNABORTED -> make "software caused connection abort" Permission
  | ECONNRESET -> make "connection reset by peer" Vanished
  | ENOBUFS -> make "no buffer space available" Exhausted
  | EISCONN -> make "socket is already connected" Already
  | ENOTCONN -> make "socket is not connected" Invalid
  | ESHUTDOWN -> make "cannot send after transport endpoint shutdown" Other
  | ETIMEDOUT -> make "connection timed out" Timeout
  | ECONNREFUSED -> make "connection refused" No_such
  | EHOSTDOWN -> make "host is down" Other
  | EHOSTUNREACH -> make "host is unreachable" No_such
  | ELOOP -> make "too many symbolic links encountered" Invalid
  | EOVERFLOW -> make "value too large for defined data type" Other
  | EPFNOSUPPORT | ETOOMANYREFS | EUNKNOWNERR _ -> (
    (* libuv does not describe [EPFNOSUPPORT] or [ETOOMANYREFS]. [Unix.error]
       has no constructor for the codes below, which libuv describes or which
       Lean translates into a code that libuv describes. *)
    match extra_error_of_code code with
    | Some ETXTBSY -> make "text file is busy" Busy
    | Some ENOMSG -> make "no data available" No_such
    | Some EIDRM -> make "broken pipe" Vanished
    | Some EUNATCH -> make "protocol driver not attached" Other
    | Some ENOSTR -> make "invalid argument" Invalid
    | Some ENODATA -> make "no data available" No_such
    | Some ETIME -> make "connection timed out" Timeout
    | Some ENOSR -> make "no buffer space available" Exhausted
    | Some ENONET -> make "machine is not on the network" Other
    | Some ENOLINK -> make "connection reset by peer" Vanished
    | Some EPROTO -> make "protocol error" Protocol
    | Some EBADMSG -> make "protocol error" Protocol
    | Some EILSEQ -> make "illegal byte sequence" Invalid
    | Some EREMOTEIO -> make "remote I/O error" Other
    | Some ECANCELED -> make "operation canceled" Other
    | None ->
      Other_error (Printf.sprintf "Unknown system error %d" (-code), untag code)
    )

(* The code that Lean reports for an error of the system. *)
let errno error = untag (code_of_unix_error error)

(* Whether the error is [ETXTBSY]: a file that is open for writing cannot be
   executed. *)
let is_text_busy (error : Unix.error) =
  match error with
  | EUNKNOWNERR code -> (
    match extra_error_of_code code with
    | Some ETXTBSY -> true
    | Some _ | None -> false)
  | _ -> false

(* The channels of the standard library report a failed system call only by the
   C library's [strerror] text, from which this table recovers the error. The
   table contains the text that the C library in use has for each code up to
   133, the largest on Linux. Any other text becomes [Other_error] with code
   zero. All other operations use [Unix], whose errors carry the error that the
   system reported. *)
let strerror_texts =
  List.init 133 (fun code ->
      let error = unix_error_of_code (code + 1) in
      Unix.error_message error, error)

(* [message] is the text of a [Sys_error] raised by a channel. *)
let unix_error_of_message message = List.assoc_opt message strerror_texts

let decode_error ?file message =
  match unix_error_of_message message with
  | Some error -> decode_unix_error ?file error
  | None -> Other_error (message, untag 0)

let[@inline] protect ?file f : _ io =
  match f () with
  | result -> Ok result
  | exception Sys_error message -> Error (decode_error ?file message)
  | exception Unix.Unix_error (error, _, _) ->
    Error (decode_unix_error ?file error)
  | exception End_of_file -> Error Unexpected_eof
  (* A channel whose descriptor is non-blocking, such as a standard input that
     the parent of the program has made non-blocking, and that has nothing to
     read yet. Lean's read fails with EAGAIN in this case. *)
  | exception Sys_blocked_io -> Error (decode_unix_error ?file EAGAIN)

let nul_error s =
  Invalid_argument (Some s, "string contains NUL bytes", errno EINVAL)

(* As in Lean, a path (or another string passed to the system) that contains a
   NUL byte is rejected before it reaches the system. The system would treat the
   string as ending at that byte, so a path would name a different file. *)
let[@inline] without_nul strings f : _ io =
  match List.find_opt (fun s -> String.contains s '\000') strings with
  | Some s -> Error (nul_error s)
  | None -> f ()

(* Streams: Lean's [IO.FS.Stream], with the same fields in the same order. *)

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
   that has none fails ([protect]). *)
let blocked wait ~some =
  match wait with
  | Some wait ->
    wait ();
    true
  | None -> if some then false else raise Sys_blocked_io

(* Text from outside the program is converted to valid UTF-8 in the same way as
   by Lean's [lean_mk_string_from_bytes]. Each invalid sequence, consisting of a
   byte that does not start a character and the continuation bytes after it, is
   replaced by U+FFFD. *)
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

(* C's end-of-file indicator for an input stream on [descriptor]. [fread] sets
   the indicator when it reaches the end of the input. Lean clears it only after
   a read that returns nothing, so it remains set after a read that returns the
   last bytes of the input. While it is set, C does not read the descriptor for
   a [getc], nor for an [fread] of fewer bytes than its buffer has. The next
   [getLine], or the next such [read], therefore returns nothing, even if more
   input has arrived, and clears the indicator. *)
type end_of_input =
  { mutable seen : bool;
    descriptor : Unix.file_descr
  }

let end_of_input descriptor = { seen = false; descriptor }

(* Like [fread], reads until [count] bytes have been read or the input ends. As
   in Lean, a count too large for a byte array is an [ENOMEM] error. The buffer
   grows as the bytes arrive. *)
let read_bytes ?wait ended channel count =
  if count < 0 || count > Sys.max_string_length
  then raise (Unix.Unix_error (ENOMEM, "read", ""));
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
        if blocked wait ~some:(read > 0)
        then loop buffer read
        else buffer, read
  in
  if ended.seen && count > 0 && count < stdio_buffer_size ended.descriptor
  then (
    ended.seen <- false;
    Lean_sarray.Byte_array.create ~capacity:0)
  else
    let buffer, read = loop (Bytes.create (min count 65536)) 0 in
    Lean_sarray.Byte_array.of_buffer
      (if read = Bytes.length buffer then buffer else Bytes.sub buffer 0 read)

(* [input_line_raw], for a stream with an end-of-file indicator. *)
let read_line ?wait ended channel =
  if ended.seen
  then (
    ended.seen <- false;
    "")
  else input_line_raw ?wait channel

(* Writes the bytes to the channel one leaf of the array at a time. For a
   channel that the caller has locked, or that nothing else writes to. *)
let output_byte_array channel bytes =
  Lean_sarray.Byte_array.iter_leaves bytes (fun leaf ->
      Out_channel.output channel leaf 0 (Bytes.length leaf))

(* The error that Lean's runtime, which reads and writes the standard streams
   and the handles through C's [FILE]s, returns when a stream cannot read or
   cannot write. As in Lean, empty reads and writes always succeed. *)
let bad_file_descriptor () : _ io = Error (decode_unix_error EBADF)

let no_reads count : _ io =
  if Nativeint.equal count 0n
  then Ok (Lean_sarray.Byte_array.create ~capacity:0)
  else bad_file_descriptor ()

let no_writes ~size : _ io = if size = 0 then Ok () else bad_file_descriptor ()

(* How C's stdio buffers the output to a descriptor. Lean writes through C's
   streams, so their buffering determines when the output of a program appears,
   in which order the output to two streams arrives at a common destination, and
   which write reports an error of the descriptor. The channel has a larger
   buffer, which is flushed where C would write.

   C's [stderr] is unbuffered. C's [stdout] has a buffer of [size] bytes, and is
   line-buffered if it is a terminal. [pending] is the number of bytes written
   since the last flush, which is the number that C's buffer would contain. *)
type buffering =
  | Unbuffered
  | Buffered of
      { size : int;
        by_line : bool;
        pending : int Atomic.t
      }

(* The number of bytes at the end of a write of [length] bytes that C's [fwrite]
   would leave in its buffer. [fwrite] writes the bytes before them to the
   descriptor, after the bytes already in the buffer. The result is [None] if
   [fwrite] would write nothing to the descriptor. A line-buffered stream keeps
   the bytes after the last newline of the write, whose number is [after_newline
   ()] if the write has a newline. Any stream writes whole buffers once the
   bytes no longer fit in one. *)
let left_in_buffer buffering ~length ~after_newline =
  match buffering with
  | Unbuffered -> Some 0
  | Buffered { size; by_line; pending } -> (
    match if by_line then after_newline () else None with
    | Some _ as rest -> rest
    | None ->
      let total = Atomic.get pending + length in
      if total > size then Some (Int.min length (total mod size)) else None)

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
            match left_in_buffer buffering ~length ~after_newline with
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

(* Only one task reads at a time, as C's streams are locked for a whole
   [getline] or [fread], so that no line is split between several reading tasks.
   [reads] is the lock of the channel, shared by all the streams for that
   channel, and [ended] is the end-of-file indicator of the channel.

   [before] runs before each read. After each read, the position of the first
   byte not yet consumed is recorded for the end of the process (see
   [Lean_exit.consumed_stdin]). *)
let input_stream ~reads ~ended ~before channel =
  let reading f =
    protect (fun () ->
        Mutex.protect reads (fun () ->
            before ();
            let result = f () in
            Lean_exit.consumed_stdin (In_channel.pos channel);
            result))
  in
  { flush = (fun () -> Ok ());
    read =
      (fun count () ->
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

let stdin_stream = Stdin

let stdout_stream = Stdout

let stderr_stream = Stderr

let replaced (key : stream_key) (stream : stream) =
  let stream =
    Some (Lean_share.share (Lean_value.unsafe_from_obj (Obj.repr stream)))
  in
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
  | Some stream -> Obj.obj (Lean_value.to_obj (Lean_share.get stream))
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
      pending = Atomic.make 0
    }

(* The standard output of the process is flushed without failing, wherever
   Lean's runtime flushes it and ignores the result. *)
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

let lean_get_stdin () = current stdin_stream default_stdin

let lean_get_stdout () = current stdout_stream default_stdout

let lean_get_stderr () = current stderr_stream default_stderr

let set (key : stream_key) default (stream : stream) : stream =
  let old = current key default in
  replaced key stream;
  old

let lean_get_set_stdin stream = set stdin_stream default_stdin stream

let lean_get_set_stdout stream = set stdout_stream default_stdout stream

let lean_get_set_stderr stream = set stderr_stream default_stderr stream

(* Handles: Lean's [IO.FS.Handle]. A handle has an input channel if it can read
   and an output channel if it can write. A handle that does both has two
   descriptors for the same open file, which share its position, and each
   channel has its own buffer. The handle therefore keeps track of the position
   that Lean sees, and [reading] records which channel holds it.

   Lean closes a handle, flushing it, as soon as it is unreachable, and programs
   rely on this: for example, to read back a file written with [IO.FS.withFile],
   to take again a file lock that the handle held, or to let a child process see
   the end of its input. There is no reference counting here, so writes are
   flushed immediately instead, and the descriptors of a handle are closed once
   a collection has found the handle unreachable. [pipe] is set for the ends of
   the pipes to and from child processes.

   Most handles are dropped soon after they are created, as are those that
   [IO.FS.readFile] and [IO.FS.writeFile] open. A handle dropped before the
   first minor collection after its creation is found unreachable by that
   collection, which is cheap. Before an operation whose outcome depends on
   whether a dropped handle is still open, the runtime therefore runs a minor
   collection if a handle has been created since the last one ([close_young]). A
   handle that has survived a collection is found by a major collection.

   A finaliser is run by the domain that created the handle, the next time that
   domain polls. That domain may be asleep, or blocked on something that waits
   for the descriptor to be closed. Every open handle is therefore also recorded
   weakly in [handles], and whichever domain collects closes the handles that
   the collection found unreachable ([sweep]). *)

type channels =
  | Reads of In_channel.t
  | Writes of Out_channel.t
  | Both of
      { input : In_channel.t;
        output : Out_channel.t;
        mutable reading : bool
      }

(* The descriptors of a handle, to which both its finaliser and [handles] refer
   without referring to the handle. Whichever of the two comes first closes
   them, once ([release]). [file_lock] records whether the file lock ([flock])
   is held. [writes_pipe] is set for a handle that writes to a pipe, which is
   either the pipe to the standard input of a child or a FIFO. The reader of the
   pipe may be waiting for the end of its input. *)
type files =
  { open_channels : channels;
    writes_pipe : bool;
    mutable closed : bool [@atomic];
    mutable file_lock : bool [@atomic]
  }

(* [lock] is held for each operation on the channels, for a whole line or a
   whole [read], as C's streams are locked for a whole [getline] or [fread].
   [seekable] is false for a pipe, a terminal or any other file whose position
   the handle does not keep. [ended] is the end-of-file indicator of the
   input. *)
type handle =
  { channels : channels;
    files : files;
    pipe : bool;
    seekable : bool;
    ended : end_of_input;
    lock : Mutex.t
  }

(* How many open handles hold a file lock, and how many write to a pipe. *)
let held_locks = Atomic.make 0

let written_pipes = Atomic.make 0

(* The number of handles closed so far. *)
let released = Atomic.make 0

let holds_lock files holds =
  if Atomic.Loc.exchange [%atomic.loc files.file_lock] holds <> holds
  then if holds then Atomic.incr held_locks else Atomic.decr held_locks

(* Whether something outside the program may be waiting for an open handle: the
   reader of a pipe waiting for the end of its input, or a process waiting for a
   file lock. While this holds, code that waits for something outside the
   program collects from time to time. *)
let[@inline] awaited () =
  Atomic.get written_pipes > 0 || Atomic.get held_locks > 0

let input_of_channels = function
  | Reads input | Both { input; _ } -> Some input
  | Writes _ -> None

let output_of_channels = function
  | Writes output | Both { output; _ } -> Some output
  | Reads _ -> None

let release files =
  if not (Atomic.Loc.exchange [%atomic.loc files.closed] true)
  then (
    holds_lock files false;
    if files.writes_pipe then Atomic.decr written_pipes;
    Option.iter In_channel.close_noerr (input_of_channels files.open_channels);
    Option.iter Out_channel.close_noerr
      (output_of_channels files.open_channels);
    Atomic.incr released)

type registered =
  { owner : handle Weak.t;
    owned : files
  }

(* The open handles, with the number that there were at the last [sweep] and the
   number added since. *)
let handles : registered list Atomic.t = Atomic.make []

let kept_handles = Atomic.make 0

let added_handles = Atomic.make 0

(* [sweep_lock] is held by a [sweep] while it closes the handles that it found,
   and [sweeps] counts the sweeps under way. A domain that has run out of
   descriptors waits for those sweeps before it tries again
   ([retry_out_of_files]). *)
let sweep_lock = Mutex.create ()

let sweeps = Atomic.make 0

(* Closes the handles that a collection has found unreachable. The list is only
   rebuilt if there are some. In either case, the next sweep by [register] is
   due once the list has doubled again. *)
let sweep () =
  let dropped entry = not (Weak.check entry.owner 0) in
  let rec closing () =
    let all = Atomic.get handles in
    if not (List.exists dropped all)
    then (
      Atomic.set kept_handles (List.length all);
      Atomic.set added_handles 0)
    else
      let dropped, kept = List.partition dropped all in
      if Atomic.compare_and_set handles all kept
      then (
        Atomic.set kept_handles (List.length kept);
        Atomic.set added_handles 0;
        List.iter (fun entry -> release entry.owned) dropped)
      else closing ()
  in
  Atomic.incr sweeps;
  Fun.protect
    ~finally:(fun () -> Atomic.decr sweeps)
    (fun () -> Mutex.protect sweep_lock closing)

(* [handles] is swept when it has grown to twice its size at the last sweep, so
   that it does not keep the handles closed by their finalisers indefinitely. On
   average, the creation of each handle pays for examining one other. *)
let rec register entry =
  let all = Atomic.get handles in
  if not (Atomic.compare_and_set handles all (entry :: all))
  then register entry
  else if Atomic.fetch_and_add added_handles 1
          > Int.max 100 (Atomic.get kept_handles)
  then sweep ()

(* Collects, so that the unreachable handles are closed, whichever domain
   created them. *)
let close_unreachable () =
  Lean_task.collect ();
  sweep ()

(* The number of minor collections so far. A major collection ends with a minor
   one, so the number changes whenever a collection of either kind ends. *)
let collections () = (Gc.quick_stat ()).minor_collections

(* The value of [collections ()] when the newest handle was created, and at the
   last sweep by [sweep_if_collected]. *)
let newest_handle = Atomic.make (-1)

let swept_at = Atomic.make 0

(* Sweeps the handles if a collection has ended since they were last swept here.
   The collection may be one that the program's own allocation caused, or that
   [Lean_task] ran for its own purposes. *)
let sweep_if_collected () =
  let now = collections () in
  if Atomic.exchange swept_at now <> now then sweep ()

(* Closes the unreachable handles that a minor collection can find, which are
   those created since the last collection. The collection is only run if there
   is such a handle. *)
let close_young () =
  if Atomic.get newest_handle = collections () then Gc.minor ();
  sweep_if_collected ()

(* For a domain that waits for something outside the program (see [awaited]).
   Closes the unreachable handles that a minor collection can find, as
   [close_young] does. If no handle has been created since the last collection,
   the others are closed as by [close_unreachable], unless a collection ended
   recently (see [Lean_task.collect_if_due]). *)
let close_unreachable_if_due () =
  if Atomic.get newest_handle = collections ()
  then Gc.minor ()
  else ignore (Lean_task.collect_if_due () : bool);
  sweep_if_collected ()

(* The longest time, in seconds, for which a domain waiting for something
   outside the program goes without collecting. *)
let longest_wait = 1.

(* The channels of a handle may seek on a regular file or a block device.
   [lseek] also succeeds on other files, such as /dev/null, without moving to
   the requested position, which a channel treats as a failure. *)
let make_handle ?(pipe = false) channels =
  let fd =
    match channels with
    | Reads input | Both { input; _ } -> Unix.descr_of_in_channel input
    | Writes output -> Unix.descr_of_out_channel output
  in
  let kind =
    match Unix.LargeFile.fstat fd with
    | stats -> Some stats.st_kind
    | exception Unix.Unix_error _ -> None
  in
  let seekable =
    (not pipe)
    &&
    match kind with
    | Some (S_REG | S_BLK) -> true
    | Some (S_DIR | S_CHR | S_LNK | S_FIFO | S_SOCK) | None -> false
  in
  let writes_pipe =
    (pipe || kind = Some Unix.S_FIFO)
    && Option.is_some (output_of_channels channels)
  in
  let files =
    { open_channels = channels; writes_pipe; closed = false; file_lock = false }
  in
  if writes_pipe then Atomic.incr written_pipes;
  let handle =
    { channels;
      files;
      pipe;
      seekable;
      ended = end_of_input fd;
      lock = Mutex.create ()
    }
  in
  let owner = Weak.create 1 in
  Weak.set owner 0 (Some handle);
  register { owner; owned = files };
  (* The number is read after the handle has been allocated. If a collection ran
     in between, the handle is wrongly treated as young, which only costs a
     minor collection. *)
  Atomic.set newest_handle (collections ());
  (* Run once the weak pointer has been cleared. With [Gc.finalise], the
     finaliser would keep the handle alive, so that [sweep] would not see it
     dropped until the domain that created it had polled. *)
  Gc.finalise_last (fun () -> release files) handle;
  handle

(* The channels of a handle are closed once the handle is collected, possibly by
   another domain ([sweep]). The handle, or the value from which it is reachable
   (a child, for its pipes), must therefore remain reachable for as long as [f]
   uses the channels or waits for something that needs them open. This matches
   Lean, where the argument of a call is alive until the call returns. *)
let[@inline] using (value : 'a) f =
  match f () with
  | result ->
    ignore (Sys.opaque_identity value : 'a);
    result
  | exception exn ->
    ignore (Sys.opaque_identity value : 'a);
    raise exn

let is_out_of_files = function
  | Unix.Unix_error ((EMFILE | ENFILE), _, _) -> true
  | Sys_error message -> (
    match unix_error_of_message message with
    | Some (EMFILE | ENFILE) -> true
    | Some _ | None -> false)
  | _ -> false

(* Lean closes a handle once it is unreachable, so a program may open many
   files, or start many children, one after the other. Every function that
   creates descriptors goes through this function. When the descriptors run out,
   a collection closes those of the unreachable handles, and [f] is tried again.
   Before that, the sweeps under way on other domains, which may have taken the
   handles that this collection found, finish closing them. Other tasks may take
   the descriptors that the collection freed, so [f] is tried for as long as
   some handle has been closed since its last attempt. [out_of_files] tells
   whether an exception raised by [f] reports that the descriptors ran out. *)
let retry_out_of_files ?(out_of_files = is_out_of_files) f =
  let rec retry closed =
    match f () with
    | result -> result
    | exception e when out_of_files e ->
      close_unreachable ();
      if Atomic.get sweeps > 0 then Mutex.protect sweep_lock ignore;
      let now = Atomic.get released in
      if now = closed then raise e else retry now
  in
  retry (Atomic.get released)

(* [poll], which [Unix] does not provide and which works for any descriptor.
   Reports whether there is something to read from the descriptor, or the end of
   its input, waiting at most the given number of milliseconds. See
   [lean_file_stubs.c]. *)
external wait_readable : Unix.file_descr -> int -> bool = "lean_wait_readable"

(* As [wait_readable], waiting at most [timeout] seconds. *)
let readable fd ~timeout = wait_readable fd (Float.to_int (timeout *. 1000.))

(* Called by a read from a child process each time there is nothing to read yet
   (see [blocked]). Waits for some time for the child to write or to exit, and
   returns in either case. The child may be waiting for the end of its own
   input, whose handle Lean would have closed when it was dropped. If nothing
   has arrived and an open handle may be awaited ([awaited]), the unreachable
   handles are therefore closed by a collection. This is done after a
   millisecond, and then periodically for as long as the read waits, with the
   interval doubling each time from a hundredth of a second up to
   [longest_wait], since another task may drop a handle in the meantime. The
   first millisecond gives the task that writes the input of the child, as in
   [IO.Process.output], time to finish and drop the handle. A collection run
   while that task still has the handle would move the handle to the major heap,
   where only a major collection finds it. *)
let wait_for_pipe channel =
  let descriptor = Unix.descr_of_in_channel channel in
  let timeout = ref 0. in
  fun () ->
    if not (readable descriptor ~timeout:!timeout)
    then
      if !timeout = 0.
      then timeout := 0.001
      else (
        if awaited () then close_unreachable_if_due ();
        timeout := Float.min longest_wait (Float.max 0.01 (2. *. !timeout)))

(* Channels for a descriptor of any kind, created in the same way as by
   [Stdlib]. [Unix.in_channel_of_descr] rejects a directory, which C's [fopen]
   opens (reading from it then fails). *)
external in_channel_of_descr : Unix.file_descr -> In_channel.t
  = "caml_ml_open_descriptor_in"

external out_channel_of_descr : Unix.file_descr -> Out_channel.t
  = "caml_ml_open_descriptor_out"

(* Creates a handle for [fd], closing [fd] if the handle cannot be created. *)
let handle_of_descr fd (flags : Unix.open_flag list) =
  match
    if List.mem Unix.O_RDWR flags
    then
      let output = Unix.dup ~cloexec:true fd in
      Both
        { input = in_channel_of_descr fd;
          output = out_channel_of_descr output;
          reading = true
        }
    else if List.mem Unix.O_WRONLY flags
    then Writes (out_channel_of_descr fd)
    else Reads (in_channel_of_descr fd)
  with
  | channels -> make_handle channels
  | exception exn ->
    Unix.close fd;
    raise exn

let open_handle path flags =
  protect ~file:path (fun () ->
      retry_out_of_files (fun () ->
          let fd = Unix.openfile path (Unix.O_CLOEXEC :: flags) 0o666 in
          handle_of_descr fd flags))

(* Lean's [IO.FS.Mode]. *)
type mode =
  | Read
  | Write
  | Write_new
  | Read_write
  | Append

let mode_of_int mode =
  match tag mode with
  | 0 -> Read
  | 1 -> Write
  | 2 -> Write_new
  | 3 -> Read_write
  | 4 -> Append
  | _ -> invalid_arg "Lean_io.mode_of_int"

(* Files are opened as C's [fopen] opens them. *)
let open_flags : mode -> Unix.open_flag list = function
  | Read -> [O_RDONLY]
  | Write -> [O_WRONLY; O_CREAT; O_TRUNC]
  | Write_new -> [O_WRONLY; O_CREAT; O_TRUNC; O_EXCL]
  | Read_write -> [O_RDWR]
  | Append -> [O_WRONLY; O_CREAT; O_APPEND]

let lean_io_prim_handle_mk path mode =
  without_nul [path] @@ fun () ->
  open_handle path (open_flags (mode_of_int mode))

(* Moves the input channel to [pos], discarding its buffered input, which the
   output channel may have overwritten. A seek within the buffer would keep the
   buffer, so the channel first seeks beyond it. *)
let resync_input channel pos =
  In_channel.seek channel (Int64.add pos (Int64.of_int 65537));
  In_channel.seek channel pos

(* Runs [f] on the channels of the handle with its lock held. *)
let locked handle f : _ io =
  using handle (fun () ->
      protect (fun () ->
          Mutex.protect handle.lock (fun () -> f handle.channels)))

let input_of handle f : _ io =
  locked handle (fun channels ->
      let input =
        match channels with
        | Reads input -> input
        | Both ({ input; output; reading } as both) ->
          if (not reading) && handle.seekable
          then (
            Out_channel.flush output;
            resync_input input (Out_channel.pos output));
          both.reading <- true;
          input
        | Writes _ -> raise (Unix.Unix_error (EBADF, "read", ""))
      in
      let wait = if handle.pipe then Some (wait_for_pipe input) else None in
      f ?wait input)

let output_of handle f : _ io =
  locked handle (fun channels ->
      let output =
        match channels with
        | Writes output -> output
        | Both ({ input; output; reading } as both) ->
          if reading && handle.seekable
          then Out_channel.seek output (In_channel.pos input);
          both.reading <- false;
          output
        | Reads _ -> raise (Unix.Unix_error (EBADF, "write", ""))
      in
      f output;
      Out_channel.flush output)

(* The position of a flushed handle. The position of the output is obtained from
   the system, because in append mode the system writes at the end of the file,
   wherever that is at the time, and the channel does not know where that
   was. *)
let position = function
  | Reads input | Both { input; reading = true; _ } -> In_channel.pos input
  | Writes output | Both { output; reading = false; _ } ->
    Unix.LargeFile.lseek (Unix.descr_of_out_channel output) 0L SEEK_CUR

(* The file descriptor that writes, if any. *)
let descriptor = function
  | Writes output | Both { output; _ } -> Unix.descr_of_out_channel output
  | Reads input -> Unix.descr_of_in_channel input

let lean_io_prim_handle_read handle count =
  match usize_to_int count with
  | 0 -> Ok (Lean_sarray.Byte_array.create ~capacity:0)
  | count ->
    input_of handle (fun ?wait input ->
        read_bytes ?wait handle.ended input count)

let lean_io_prim_handle_get_line handle =
  input_of handle (fun ?wait input -> read_line ?wait handle.ended input)

let lean_io_prim_handle_write handle bytes =
  match handle.channels with
  | Reads _ -> no_writes ~size:(Lean_sarray.size bytes)
  | Writes _ | Both _ ->
    output_of handle (fun output -> output_byte_array output bytes)

let lean_io_prim_handle_put_str handle string =
  match handle.channels with
  | Reads _ -> no_writes ~size:(String.length string)
  | Writes _ | Both _ ->
    output_of handle (fun output -> Out_channel.output_string output string)

let lean_io_prim_handle_flush handle =
  locked handle (fun channels ->
      match channels with
      | Writes output | Both { output; _ } -> Out_channel.flush output
      | Reads _ -> ())

(* For a handle that cannot seek, only the system is asked to seek. As with C's
   [fseek], this fails for a pipe and succeeds for /dev/null, for example. A
   successful [fseek] clears the end-of-file indicator. *)
let lean_io_prim_handle_rewind handle =
  locked handle (fun channels ->
      (if not handle.seekable
       then
         ignore (Unix.LargeFile.lseek (descriptor channels) 0L SEEK_SET : int64)
       else
         match channels with
         | Reads input -> resync_input input 0L
         | Writes output -> Out_channel.seek output 0L
         | Both ({ input; output; _ } as both) ->
           Out_channel.seek output 0L;
           resync_input input 0L;
           both.reading <- true);
      handle.ended.seen <- false)

(* [ftruncate] at the current position. Lean passes the result of C's [ftello],
   which is -1 for a file that has no position, such as a pipe. [ftruncate] then
   fails with [EINVAL]. *)
let lean_io_prim_handle_truncate handle =
  locked handle (fun channels ->
      (match channels with
      | Writes output | Both { output; _ } -> Out_channel.flush output
      | Reads _ -> ());
      let pos =
        try position channels with Unix.Unix_error (ESPIPE, _, _) -> -1L
      in
      Unix.LargeFile.ftruncate (descriptor channels) pos;
      match channels with
      | Reads input | Both { input; _ } -> resync_input input pos
      | Writes _ -> ())

let lean_io_prim_handle_is_tty handle =
  let tty =
    using handle (fun () ->
        match handle.channels with
        | Reads input | Both { input; _ } -> In_channel.isatty input
        | Writes output -> Out_channel.isatty output)
  in
  untag (Bool.to_int tty)

(* The operations of [flock], in the order of the table in
   [lean_file_stubs.c]. *)
type lock_operation =
  | Unlock
  | Shared
  | Exclusive

(* [flock], which [Unix] does not provide. The lock belongs to the open file,
   which the two descriptors of a handle share. The call does not wait for the
   lock. *)
external flock : Unix.file_descr -> lock_operation -> unit = "lean_flock"

let lock_for ~exclusive = if tag exclusive <> 0 then Exclusive else Shared

(* Whether [operation] could be done immediately. If not, the lock is held
   through another open file. *)
let try_flock handle operation =
  match flock (descriptor handle.channels) operation with
  | () ->
    holds_lock handle.files
      (match operation with Unlock -> false | Shared | Exclusive -> true);
    true
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> false

(* The lock may be held by a handle that the program has dropped, which Lean
   would have closed, releasing the lock. If the lock is held and another handle
   of this process holds a lock, the unreachable handles are therefore closed by
   a collection before the lock is tried again. There is no other way to know
   whether that handle has been dropped in the meantime, so a program that
   repeatedly tries to take a lock held by another process, while itself holding
   another lock, collects each time. With [wait], the lock is then tried
   repeatedly, after a slightly longer delay each time, with a collection from
   time to time as in [wait_for_exit], since another task may drop a handle in
   the meantime. Nothing that other tasks need is held. Returns whether the lock
   was taken. *)
let lock handle operation ~wait =
  using handle (fun () ->
      let collected () =
        if Atomic.get held_locks > (if handle.files.file_lock then 1 else 0)
        then close_unreachable ()
        else close_unreachable_if_due ()
      in
      let rec poll ~delay ~until_collection ~interval =
        if not (try_flock handle operation)
        then
          if until_collection <= 0.
          then (
            close_unreachable_if_due ();
            poll ~delay ~until_collection:interval
              ~interval:(Float.min longest_wait (2. *. interval)))
          else (
            Unix.sleepf delay;
            poll
              ~delay:(Float.min 0.02 (1.5 *. delay))
              ~until_collection:(until_collection -. delay)
              ~interval)
      in
      try_flock handle operation
      || (collected ();
          try_flock handle operation)
      || wait
         && (poll ~delay:0.001 ~until_collection:0.01 ~interval:0.02;
             true))

let lean_io_prim_handle_lock handle exclusive : unit io =
  protect (fun () ->
      ignore (lock handle (lock_for ~exclusive) ~wait:true : bool))

let lean_io_prim_handle_try_lock handle exclusive : bool io =
  protect (fun () -> lock handle (lock_for ~exclusive) ~wait:false)

let lean_io_prim_handle_unlock handle : unit io =
  using handle (fun () ->
      protect (fun () -> ignore (try_flock handle Unlock : bool)))

(* Files and directories *)

let lean_io_remove_file path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.unlink path)

let lean_io_create_dir path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.mkdir path 0o777)

(* A directory that looks empty to the program may still contain a file that a
   dropped handle keeps open. On NFS, a file removed while it is open remains in
   its directory under another name until it is closed. If the directory is not
   empty and some handle is open, the unreachable handles are therefore closed
   and the removal is tried once more. *)
let lean_io_remove_dir path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () ->
      try Unix.rmdir path
      with
      | Unix.Unix_error ((ENOTEMPTY | EEXIST), _, _)
      when not (List.is_empty (Atomic.get handles))
      ->
        close_unreachable_if_due ();
        Unix.rmdir path)

let lean_io_rename source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:(source ^ " and/or " ^ target) (fun () ->
      Unix.rename source target)

(* Lean renames atomically without replacing the target, which [Unix] cannot do
   (see [lean_file_stubs.c]). As in Lean, there is no non-atomic fallback: this
   fails where neither the operating system nor the file system supports such a
   rename. *)
external rename_if_new : string -> string -> unit = "lean_rename_if_new"

let lean_io_rename_if_new source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:(source ^ " and/or " ^ target) (fun () ->
      rename_if_new source target)

let lean_io_hard_link source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:source (fun () -> Unix.link source target)

let lean_chmod path mode =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.chmod path (tag mode))

(* [IO.FS.DirEntry]s, as pairs of root and file name, in the order returned by
   [readdir]. [lean_runtime.ml] creates the array. Here and below, the names
   returned by the system are converted to valid UTF-8, as in Lean. *)
let read_dir_entries path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () ->
      let dir = retry_out_of_files (fun () -> Unix.opendir path) in
      let rec entries acc =
        match Unix.readdir dir with
        | "." | ".." -> entries acc
        | name -> entries ((path, make_valid_utf_8 name) :: acc)
        | exception End_of_file -> List.rev acc
      in
      Fun.protect ~finally:(fun () -> Unix.closedir dir) (fun () -> entries []))

let lean_io_current_dir () =
  protect (fun () -> make_valid_utf_8 (Unix.getcwd ()))

(* As in Lean, any failure is reported as no such file. *)
let realpath path =
  match Unix.realpath path with
  | result -> Ok (make_valid_utf_8 result)
  | exception Unix.Unix_error _ ->
    Error (No_file_or_directory (path, "", errno ENOENT))

let lean_io_realpath path = without_nul [path] @@ fun () -> realpath path

(* Lean locates the running program, and the C library names temporary files,
   differently on Linux and on macOS. *)
let linux = String.starts_with ~prefix:"linux" Lean_target.system

(* As in Lean, the path is read from the system at each call on Linux, where it
   follows the executable when it is renamed. Elsewhere it is the path that the
   program was started with, without its symbolic links. *)
let lean_io_app_path () =
  if linux
  then
    match Unix.readlink "/proc/self/exe" with
    | path -> Ok (make_valid_utf_8 path)
    | exception Unix.Unix_error _ ->
      Error (User_error "failed to locate application")
  else
    match realpath Sys.executable_name with
    | Ok _ as path -> path
    | Error _ ->
      Error
        (User_error
           "failed to resolve symbolic links when locating application")

(* Lean's [IO.FS.SystemTime] and [IO.FS.Metadata]. A time is [Int] seconds and
   [UInt32] nanoseconds. The file type is [dir], [file], [symlink] or
   [other]. *)
type system_time =
  { sec : Lean_nat.lean_int;
    nsec : int#
  }

type metadata =
  { accessed : system_time;
    modified : system_time;
    byte_size : int64_u;
    num_links : int64_u;
    file_type : int#
  }

(* Times are rounded to the precision of a [float], about a tenth of a
   microsecond. *)
let system_time t =
  let sec = Float.floor t in
  let nsec = Int.min (Float.to_int ((t -. sec) *. 1e9)) 999_999_999 in
  { sec = Lean_nat.int_of_int (Float.to_int sec); nsec = untag nsec }

let metadata ~lstat path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () ->
      let stat = if lstat then Unix.LargeFile.lstat else Unix.LargeFile.stat in
      let st = stat path in
      let file_type =
        match st.st_kind with
        | S_DIR -> 0
        | S_REG -> 1
        | S_LNK -> 2
        | S_CHR | S_BLK | S_FIFO | S_SOCK -> 3
      in
      { accessed = system_time st.st_atime;
        modified = system_time st.st_mtime;
        byte_size = unbox_int64 st.st_size;
        num_links = unbox_int64 (Int64.of_int st.st_nlink);
        file_type = untag file_type
      })

let lean_io_metadata path = metadata ~lstat:false path

let lean_io_symlink_metadata path = metadata ~lstat:true path

(* The directory for temporary files, as libuv's [uv_os_tmpdir] chooses it: the
   value of the first of these variables that is set, even if it is empty, or
   /tmp if none is set. One trailing slash is removed from a longer value. *)
let temp_dir_name () =
  let dir =
    match List.find_map Sys.getenv_opt ["TMPDIR"; "TMP"; "TEMP"; "TEMPDIR"] with
    | Some dir -> dir
    | None -> "/tmp"
  in
  let length = String.length dir in
  if length > 1 && dir.[length - 1] = '/'
  then String.sub dir 0 (length - 1)
  else dir

(* Creates a file named after Lean's pattern [tmp.XXXXXXXX] in the directory for
   temporary files with [make], trying other names while the name is taken, as
   [mkstemp] and [mkdtemp] do. The C library replaces the X at the end of the
   pattern with random letters and digits: all of them on macOS, and the last
   six on Linux. As in Lean, an empty name for the directory is an error. *)
let make_temporary make =
  let random = Random.State.make_self_init () in
  let dir = temp_dir_name () in
  if String.equal dir "" then raise (Unix.Unix_error (ENOENT, "mkstemp", ""));
  let dir = if String.ends_with ~suffix:"/" dir then dir else dir ^ "/" in
  let characters =
    "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
  in
  let random_part count =
    String.init count (fun _ ->
        characters.[Random.State.int random (String.length characters)])
  in
  let rec attempt tries =
    let name =
      if linux then "tmp.XX" ^ random_part 6 else "tmp." ^ random_part 8
    in
    let path = dir ^ name in
    match make path with
    | result -> path, result
    | exception Unix.Unix_error (EEXIST, _, _) when tries > 0 ->
      attempt (tries - 1)
  in
  attempt 100

(* As in Lean, the handle is created from the descriptor that created the file.
   The file is removed if the handle cannot be created. *)
let lean_io_create_tempfile () =
  protect (fun () ->
      retry_out_of_files (fun () ->
          let flags = Unix.[O_RDWR; O_CREAT; O_EXCL; O_CLOEXEC] in
          let path, fd =
            make_temporary (fun path -> Unix.openfile path flags 0o600)
          in
          match handle_of_descr fd flags with
          | handle -> handle, make_valid_utf_8 path
          | exception exn ->
            (try Unix.unlink path with Unix.Unix_error _ -> ());
            raise exn))

let lean_io_create_tempdir () =
  protect (fun () ->
      let path, () = make_temporary (fun path -> Unix.mkdir path 0o700) in
      make_valid_utf_8 path)

(* The environment, the clock, randomness and exiting *)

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

(* [IO.sleep] and [dbgSleep]: sleeps for at least [ms] milliseconds, measured by
   the clock of [lean_io_mono_ms_now]. *)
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

(* Allocations are not profiled. As Lean built without [RUNTIME_STATS] does,
   this function prints a message to that effect on the standard error of the
   task, after [f] has run. *)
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

let lean_io_process_get_current_dir () = lean_io_current_dir ()

let lean_io_process_set_current_dir path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.chdir path)

let lean_io_process_get_pid () = untag (Unix.getpid ())

(* [Unix] has no [gettid]. Each domain is a thread, and its identifier here is
   the process identifier, which is the identifier of the main thread on Linux,
   plus the number of the domain. A task of the pool may continue in another
   domain after it has waited for a task (see [Lean_task]). *)
let lean_io_get_tid () =
  unbox_int64 (Int64.of_int (Unix.getpid () + (Domain.self () :> int)))

(* Child processes: Lean's [IO.Process.StdioConfig], whose fields are each
   [piped], [inherit] or [null], and [IO.Process.Child], with the process stored
   after the three fields that Lean sees. In those fields, a stream that is not
   [piped] is [()].

   When tasks run where they are created (before [lean_init_task_manager], or
   without parallelism: see [Lean_task]), [IO.Process.output] reads standard
   output to the end before standard error. A child that fills the pipe of its
   standard error first (about 64KiB) therefore waits indefinitely. *)

type stdio_config =
  { stdin_mode : int#;
    stdout_mode : int#;
    stderr_mode : int#
  }

(* Lean's [IO.Process.Stdio]: how a standard stream of a child is connected. *)
type stdio =
  | Piped
  | Inherit
  | Null

let stdio_of_int mode =
  match tag mode with
  | 0 -> Piped
  | 1 -> Inherit
  | 2 -> Null
  | _ -> invalid_arg "Lean_io.stdio_of_int"

(* Several tasks may wait for a child. Only one of them can be told by the
   system that the child has exited, so the first task to wait asks the system
   ([reaping]) and the others wait for that task, reading the fields with [lock]
   held. The exit status of the child is only ever collected with [lock] held,
   which [lean_io_process_child_kill] also holds. Until the status is collected,
   the identifier of the child is not given to another process. *)
type process =
  { pid : int;
    group : bool;
    mutable exit_code : int option;
    mutable reaping : bool;
    lock : Mutex.t;
    reaped : Condition.t
  }

type child =
  { child_stdin : Lean_value.t;
    child_stdout : Lean_value.t;
    child_stderr : Lean_value.t;
    process : process
  }

let is_env_var_name name =
  not (String.equal name "" || String.contains name '=')

(* The environment of the child, starting from that of this process if
   [from_parent], with [changes] applied in order. As in Lean, an entry of this
   process that has no [=] is left out. A change applies to the first entry with
   its name: a new value replaces the old one in place, or is added at the end
   if there is no such entry, and an unset variable loses that entry only. *)
let child_environment ~from_parent changes =
  let split entry =
    Option.map
      (fun i ->
        ( String.sub entry 0 i,
          String.sub entry (i + 1) (String.length entry - i - 1) ))
      (String.index_opt entry '=')
  in
  let base =
    if from_parent
    then List.filter_map split (Array.to_list (Unix.environment ()))
    else []
  in
  let rec change name value = function
    | [] -> ( match value with Some v -> [name, v] | None -> [])
    | (n, _) :: rest when String.equal n name -> (
      match value with Some v -> (name, v) :: rest | None -> rest)
    | var :: rest -> var :: change name value rest
  in
  let vars =
    List.fold_left
      (fun vars (name, value) ->
        if is_env_var_name name then change name value vars else vars)
      base changes
  in
  Array.of_list (List.map (fun (n, v) -> n ^ "=" ^ v) vars)

(* Starts the child, whose standard streams are [fds], and returns its process
   identifier. Raises [Unix_error] if the child could not be created or could
   not run the command. See [lean_process_stubs.c]. The child cannot be created
   with [Unix.fork], which fails once other domains exist. *)
external spawn_process :
  string ->
  string array ->
  string array option ->
  string option ->
  Unix.file_descr array ->
  bool ->
  int = "lean_spawn_process_bytecode" "lean_spawn_process"

let rec waitpid flags pid =
  try Unix.waitpid flags pid
  with Unix.Unix_error (EINTR, _, _) -> waitpid flags pid

(* As in Lean, the error is about the working directory if that is not a
   directory, and about the command otherwise. *)
let spawn_error ~cmd ~cwd error =
  let cwd_error =
    match cwd with
    | None -> None
    | Some dir -> (
      match (Unix.stat dir).st_kind with
      | S_DIR -> None
      | S_REG | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK ->
        Some (dir, Unix.ENOTDIR)
      | exception Unix.Unix_error (e, _, _) -> Some (dir, e))
  in
  match cwd_error with
  | Some (dir, e) -> decode_unix_error ~file:dir e
  | None -> decode_unix_error ~file:cmd error

let close_noerr fd = try Unix.close fd with Unix.Unix_error _ -> ()

(* The parent's end of a pipe to or from stream [i] of a child, as a handle, or
   [()] if the stream is not piped. Reading from a child does not block in the
   channel, where nothing could be done for a child that waits for the end of
   its own input (see [wait_for_pipe]). Only this process has the end that it
   reads from, so making that end non-blocking does not affect the child. *)
let parent_stream i fd =
  Lean_value.unsafe_from_obj
    (match fd with
    | None -> Obj.repr ()
    | Some fd when i = 0 ->
      Obj.repr (make_handle ~pipe:true (Writes (Unix.out_channel_of_descr fd)))
    | Some fd ->
      Unix.set_nonblock fd;
      Obj.repr (make_handle ~pipe:true (Reads (Unix.in_channel_of_descr fd))))

(* The platform's number for the signal. *)
let signal_code signal =
  match Sys.signal_to_int signal with
  | code -> code
  | exception Invalid_argument _ -> signal

(* As in Lean, a child killed by a signal exits with 128 plus its code. *)
let exit_code (status : Unix.process_status) =
  match status with
  | WEXITED code -> code
  | WSIGNALED signal | WSTOPPED signal -> 128 + signal_code signal

(* The exit code of the child if it has exited, unless a task is waiting for the
   child, in which case that task is the one to find out. Called with the lock
   of [process] held. *)
let exit_code_now process =
  match process.exit_code with
  | Some _ as code -> code
  | None when process.reaping -> None
  | None -> (
    match waitpid [WNOHANG] process.pid with
    | 0, _ -> None
    | _, status ->
      let code = exit_code status in
      process.exit_code <- Some code;
      Some code)

(* The children whose exit codes are not known to have been collected. Lean's
   event loop collects the exit code of a child when it exits, whether or not
   anything waits for it. Here the exit codes of the children that have exited
   are collected whenever a child is started or waited for, so that a child that
   nobody waits for does not remain a zombie indefinitely. The code is kept in
   [process] for anyone who asks later. Only these children are queried, one by
   one, since the process may have other children that do not belong to the
   runtime. When both locks are held, [children_lock] is always taken before the
   lock of a [process]. *)
let children : process list ref = ref []

let children_lock = Mutex.create ()

let reap_children () =
  let running process =
    match Mutex.protect process.lock (fun () -> exit_code_now process) with
    | None -> true
    | Some _ -> false
    | exception Unix.Unix_error _ -> false
  in
  Mutex.protect children_lock (fun () ->
      children := List.filter running !children)

let new_process ~pid ~group =
  let process =
    { pid;
      group;
      exit_code = None;
      reaping = false;
      lock = Mutex.create ();
      reaped = Condition.create ()
    }
  in
  Mutex.protect children_lock (fun () -> children := process :: !children);
  process

(* Held from the creation of the pipes of a child until the child exists. Where
   a pipe cannot be created with its ends already marked to be closed on [exec],
   a child created by another domain in between would inherit them, and the
   reader of the pipe would wait for that child too. *)
let spawn_lock = Mutex.create ()

(* Whether the program is a host that keeps its own handling of [SIGPIPE]. *)
let host_keeps_signals = Atomic.make false

let keep_signals () = Atomic.set host_keeps_signals true

(* Lean ignores [SIGPIPE] when a program starts, so that writing to a child that
   has exited is an error rather than the end of the program. Lean's event loop
   also handles [SIGCHLD]. A program started with that signal ignored could not
   otherwise wait for its children, since the system then discards their exit
   statuses. The default action has the same effect here. The initialisers of
   Lean modules run before [Lean_types.Program.start], and may start children
   too. *)
let set_signals () =
  if not (Atomic.get host_keeps_signals)
  then (
    Sys.Safe.set_signal Sys.sigpipe Signal_ignore;
    Sys.Safe.set_signal Sys.sigchld Signal_default)

(* A standard stream of a child that is being started. [child_fd] becomes the
   stream in the child. [owned] is whether [child_fd] was opened for the child,
   in which case this process closes it once the child exists. [parent_fd] is
   the end that this process keeps of a pipe to or from the child. *)
type child_stream =
  { child_fd : Unix.file_descr;
    owned : bool;
    parent_fd : Unix.file_descr option
  }

(* The child could not be created, or could not run the command. *)
exception Exec_failed of Unix.error

(* Opens stream [i] of a child. There is a pipe for each piped stream. The child
   reads from the first end of the pipe for its standard input, and writes to
   the second end of the others. *)
let open_child_stream i (mode : stdio) =
  match mode with
  | Piped ->
    let read, write = Unix.pipe ~cloexec:true () in
    if i = 0
    then { child_fd = read; owned = true; parent_fd = Some write }
    else { child_fd = write; owned = true; parent_fd = Some read }
  | Inherit ->
    let child_fd = [| Unix.stdin; Unix.stdout; Unix.stderr |].(i) in
    { child_fd; owned = false; parent_fd = None }
  | Null -> (
    (* As libuv does, the null device is opened for reading as standard input,
       and for reading and writing otherwise. Lean reports a failure to open it
       as a failure to run the command. *)
    let access = if i = 0 then Unix.O_RDONLY else Unix.O_RDWR in
    match Unix.openfile "/dev/null" [O_CLOEXEC; access] 0 with
    | child_fd -> { child_fd; owned = true; parent_fd = None }
    | exception Unix.Unix_error (error, _, _) -> raise (Exec_failed error))

let close_child_end stream = if stream.owned then close_noerr stream.child_fd

let close_child_stream stream =
  close_child_end stream;
  Option.iter close_noerr stream.parent_fd

(* Opens the standard streams of a child, in order. Leaves no descriptor open if
   one of them cannot be opened. *)
let open_child_streams stdio =
  let opened =
    List.fold_left
      (fun streams mode ->
        match open_child_stream (List.length streams) mode with
        | stream -> stream :: streams
        | exception exn ->
          List.iter close_child_stream streams;
          raise exn)
      [] stdio
  in
  Array.of_list (List.rev opened)

let spawn config ~cmd ~args ~cwd ~env ~inherit_env ~setsid : child io =
  let strings =
    (cmd :: args) @ Option.to_list cwd
    @ List.concat_map (fun (n, v) -> n :: Option.to_list v) env
  in
  without_nul strings @@ fun () ->
  let stdin_mode = stdio_of_int config.stdin_mode in
  let stdio =
    [ stdin_mode;
      stdio_of_int config.stdout_mode;
      stdio_of_int config.stderr_mode ]
  in
  let argv = Array.of_list (cmd :: args) in
  let env =
    if inherit_env && List.is_empty env
    then None
    else Some (child_environment ~from_parent:inherit_env env)
  in
  (* Returns the process identifier of the child and the ends of its pipes that
     this process keeps. Leaves no descriptor open if it fails. *)
  let start () =
    Mutex.protect spawn_lock (fun () ->
        let streams = open_child_streams stdio in
        let fds = Array.map (fun stream -> stream.child_fd) streams in
        let exec () =
          try spawn_process cmd argv env cwd fds setsid
          with Unix.Unix_error (error, _, _) -> raise (Exec_failed error)
        in
        match exec () with
        | pid ->
          Array.iter close_child_end streams;
          pid, Array.map (fun stream -> stream.parent_fd) streams
        | exception exn ->
          Array.iter close_child_stream streams;
          raise exn)
  in
  (* A file that is open for writing cannot be executed ([ETXTBSY]). The command
     may be a file that the program has written through a handle that it has
     dropped, and that a minor collection can no longer find. *)
  let start () =
    try start ()
    with Exec_failed error when is_text_busy error ->
      close_unreachable ();
      start ()
  in
  let out_of_files = function
    | Exec_failed (EMFILE | ENFILE) -> true
    | exn -> is_out_of_files exn
  in
  set_signals ();
  reap_children ();
  (* The child, or a program that it starts, may execute a file that the program
     has just written. *)
  close_young ();
  (* As in Lean, standard output is flushed if the child inherits standard
     input, and a failure to flush (on a full device, or a full non-blocking
     pipe) is ignored. *)
  (match stdin_mode with Inherit -> flush_stdout () | Piped | Null -> ());
  match retry_out_of_files ~out_of_files start with
  | pid, parent_fds ->
    Ok
      { child_stdin = parent_stream 0 parent_fds.(0);
        child_stdout = parent_stream 1 parent_fds.(1);
        child_stderr = parent_stream 2 parent_fds.(2);
        process = new_process ~pid ~group:setsid
      }
  | exception Exec_failed ENOMEM -> Error (decode_unix_error ENOMEM)
  | exception Exec_failed error -> Error (spawn_error ~cmd ~cwd error)
  | exception Unix.Unix_error (error, _, _) -> Error (decode_unix_error error)

(* Whether the child has exited, waiting for it to exit if [block], without
   collecting its exit status (see [lean_process_stubs.c]). *)
external exited : int -> block:bool -> bool = "lean_child_exited"

(* Waits for the child to exit, without collecting its exit status. The child
   may be waiting for the end of an input that the program writes, or for a file
   lock, which Lean would have closed or released when the handle was dropped.
   While an open handle may be awaited ([awaited]), this function therefore
   collects from time to time, with the interval doubling each time up to
   [longest_wait], to close the unreachable handles. *)
let wait_for_exit pid =
  let rec poll ~delay ~until_collection ~interval =
    if not (exited ~block:false pid)
    then
      if not (awaited ())
      then ignore (exited ~block:true pid : bool)
      else if until_collection <= 0.
      then (
        close_unreachable_if_due ();
        poll ~delay ~until_collection:interval
          ~interval:(Float.min longest_wait (2. *. interval)))
      else (
        Unix.sleepf delay;
        poll
          ~delay:(Float.min 0.02 (1.5 *. delay))
          ~until_collection:(until_collection -. delay)
          ~interval)
  in
  if awaited ()
  then poll ~delay:0.001 ~until_collection:0. ~interval:0.01
  else ignore (exited ~block:true pid : bool)

(* Called with the lock of [process] held. The lock is released while this
   function waits for the child itself, and taken again to collect its exit
   status. *)
let rec wait_for_code process =
  match process.exit_code with
  | Some code -> code
  | None when process.reaping ->
    Condition.wait process.reaped process.lock;
    wait_for_code process
  | None ->
    process.reaping <- true;
    Mutex.unlock process.lock;
    let result =
      match wait_for_exit process.pid with
      | () -> Ok ()
      | exception exn -> Error exn
    in
    Mutex.lock process.lock;
    process.reaping <- false;
    Condition.broadcast process.reaped;
    (match result with
    | Ok () -> (
      match exit_code_now process with
      | Some code -> code
      | None -> wait_for_code process)
    | Error exn -> raise exn)

(* The child keeps its pipes open while this function waits, since the wait may
   collect (see [using]). *)
let lean_io_process_child_wait (_ : stdio_config) child : int io =
  let process = child.process in
  using child (fun () ->
      protect (fun () ->
          reap_children ();
          Mutex.protect process.lock (fun () -> wait_for_code process)))

(* While a task waits for the child, that task is the one to find out that the
   child has exited. A program may call this function repeatedly until the child
   has exited, and the child may be waiting for a handle to be closed, as
   described for [wait_for_exit]. This function therefore collects too, at a
   bounded rate. *)
let lean_io_process_child_try_wait (_ : stdio_config) child : int option io =
  let process = child.process in
  using child (fun () ->
      protect (fun () ->
          if awaited () then close_unreachable_if_due ();
          reap_children ();
          Mutex.protect process.lock (fun () -> exit_code_now process)))

(* A process group is signalled even after its leader has exited. A process that
   has exited and been waited for is not signalled. *)
let lean_io_process_child_kill (_ : stdio_config) child force : unit io =
  let process = child.process in
  let signal = if tag force <> 0 then Sys.sigkill else Sys.sigterm in
  (* With the lock held, the exit status cannot be collected concurrently. Once
     it has been collected, the identifier of the child may belong to another
     process. *)
  Mutex.protect process.lock (fun () ->
      match process.group, process.exit_code with
      | false, Some _ -> Ok ()
      | group, _ -> (
        let pid = if group then -process.pid else process.pid in
        match Unix.kill pid signal with
        | () -> Ok ()
        | exception Unix.Unix_error (ESRCH, _, _) -> Ok ()
        | exception Unix.Unix_error (error, _, _) ->
          Error (decode_unix_error error)))

let lean_io_process_child_pid (_ : stdio_config) child =
  untag child.process.pid

(* The caller must keep [rest], the child without its standard input, and drop
   [child], which holds the handle of that input. Once the handle is
   unreachable, the pipe is closed and the child sees the end of its input. If
   this function were inlined, the compiler could read the other fields from
   [child] instead of [rest], keeping [child] and the pipe alive. The test
   Childinput waits for a child that reads its input to the end. *)
let[@inline never] lean_io_process_child_take_stdin (_ : stdio_config) child =
  let rest =
    Sys.opaque_identity
      { child with child_stdin = Lean_value.unsafe_from_obj (Obj.repr ()) }
  in
  Ok (child.child_stdin, rest)

let lean_io_exit code = Lean_exit.exit_now (tag code)

(* Lean's [IO.Process.forceExit] is C's [_Exit]. It runs, flushes and frees
   nothing. It therefore cannot race with another domain that is ending the
   process, and does not claim the end of the process ([Lean_exit.exit_now]). *)
let lean_io_force_exit code = Unix._exit (tag code)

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

(* Module initialisation *)

(* Lean's [IO.Error.toString]. *)
let error_to_string (error : io_error) =
  let lower = String.uncapitalize_ascii in
  let described gist code details =
    let details =
      match details with None -> "" | Some details -> ", " ^ lower details
    in
    Printf.sprintf "%s (error code: %d%s)" (lower gist) (tag code) details
  in
  let with_file gist file code details =
    let text = described gist code details in
    match file with None -> text | Some file -> text ^ "\n  file: " ^ file
  in
  match error with
  | Unexpected_eof -> "end of file"
  | User_error message -> message
  | Inappropriate_type (file, details, code) ->
    with_file "inappropriate type" file code (Some details)
  | Interrupted (file, details, code) ->
    with_file "interrupted system call" (Some file) code (Some details)
  | Invalid_argument (file, details, code) ->
    with_file "invalid argument" file code (Some details)
  | No_file_or_directory (file, _, code) ->
    with_file "no such file or directory" (Some file) code None
  | No_such_thing (file, details, code) ->
    with_file "no such thing" file code (Some details)
  | Permission_denied (file, details, code) -> with_file details file code None
  | Resource_exhausted (file, details, code) ->
    with_file "resource exhausted" file code (Some details)
  | Already_exists (file, details, code) ->
    with_file "already exists" file code (Some details)
  | Other_error (details, code) -> described details code None
  | Resource_busy (details, code) ->
    described "resource busy" code (Some details)
  | Resource_vanished (details, code) ->
    described "resource vanished" code (Some details)
  | Hardware_fault (_, code) -> described "hardware fault" code None
  | Illegal_operation (details, code) ->
    described "illegal operation" code (Some details)
  | Protocol_error (details, code) ->
    described "protocol error" code (Some details)
  | Time_expired (details, code) ->
    described "time expired" code (Some details)
  | Unsatisfied_constraints (_, code) ->
    described "directory not empty" code None
  | Unsupported_operation (details, code) ->
    described "unsupported operation" code (Some details)

(* This is not a function of Lean's runtime, hence its name. The compiler emits
   a call to it on the result of each action run when a module is initialised.
   An initialiser that fails ends the program as the [main] function generated
   by Lean does, regardless of the entry point of the program. Lean has not
   started the task manager at that point, so the program does not wait for
   tasks. In any case, nothing can catch an exception raised while a unit is
   initialised. *)
let oxcaml_run_init (result : Lean_value.t io) =
  match result with
  | Ok value -> value
  | Error error -> Lean_exit.uncaught_error (error_to_string error)
