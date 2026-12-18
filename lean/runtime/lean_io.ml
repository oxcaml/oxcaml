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

(* Input and output for the Lean runtime, which [lean_runtime.ml] includes:
   see [lean_runtime.mli] for how the functions named [lean_...] are called
   and how their arguments are represented.

   An [IO] action takes the "world", which has no runtime representation and
   so is not passed to the functions here; as a closure (in the fields of a
   stream, for example) it takes a unit value instead. A [BaseIO] action
   returns its result; an [IO] action returns [Ok result] or [Error error],
   which is how Lean's [EST.Out] is laid out. *)

(* Lean's [IO.Error], constructor for constructor. Unboxed fields are stored
   after the others. *)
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

let usize_to_int i =
  let n = box_nativeint i in
  if Nativeint.compare n 0n < 0
  then max_int
  else
    let i = Nativeint.to_int n in
    if i < 0 then max_int else i

(* A clock that is never set, which [Unix] does not have: see
   [lean_spawn.c]. The number of nanoseconds is unsigned. *)
external now_nanos : unit -> (int64[@unboxed])
  = "lean_monotonic_nanos_bytecode" "lean_monotonic_nanos"

(* For differences, which fit. *)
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

(* Some [errno] values differ between Linux and macOS. *)
let linux = String.starts_with ~prefix:"linux" Lean_target.system

(* For each [Unix.error]: [errno] on macOS and on Linux, libuv's description
   (which Lean uses) and the constructor that Lean's [decode_io_error]
   chooses, after its own translation of some codes into others. *)
let unix_errors : (Unix.error * int * int * string * error_kind) list =
  Unix.
    [ E2BIG, 7, 7, "argument list too long", Exhausted;
      EACCES, 13, 13, "permission denied", Permission;
      EAGAIN, 35, 11, "resource temporarily unavailable", Exhausted;
      EBADF, 9, 9, "bad file descriptor", Invalid;
      EBUSY, 16, 16, "resource busy or locked", Busy;
      ECHILD, 10, 10, "no such process", No_such;
      EDEADLK, 11, 35, "resource busy or locked", Busy;
      EDOM, 33, 33, "invalid argument", Invalid;
      EEXIST, 17, 17, "file already exists", Already;
      EFAULT, 14, 14, "bad address in system call argument", Other;
      EFBIG, 27, 27, "file too large", Permission;
      EINTR, 4, 4, "interrupted system call", Interrupt;
      EINVAL, 22, 22, "invalid argument", Invalid;
      EIO, 5, 5, "i/o error", Hardware;
      EISDIR, 21, 21, "illegal operation on a directory", Inappropriate;
      EMFILE, 24, 24, "too many open files", Exhausted;
      EMLINK, 31, 31, "too many links", Exhausted;
      ENAMETOOLONG, 63, 36, "name too long", Invalid;
      ENFILE, 23, 23, "file table overflow", Exhausted;
      ENODEV, 19, 19, "no such device", Unsupported;
      ENOENT, 2, 2, "no such file or directory", No_file;
      ENOEXEC, 8, 8, "exec format error", Invalid;
      ENOLCK, 77, 37, "resource temporarily unavailable", Exhausted;
      ENOMEM, 12, 12, "not enough memory", Exhausted;
      ENOSPC, 28, 28, "no space left on device", Exhausted;
      ENOSYS, 78, 38, "function not implemented", Unsupported;
      ENOTDIR, 20, 20, "not a directory", Inappropriate;
      ENOTEMPTY, 66, 39, "directory not empty", Unsatisfied;
      ENOTTY, 25, 25, "inappropriate ioctl for device", Illegal;
      ENXIO, 6, 6, "no such device or address", No_such;
      EPERM, 1, 1, "operation not permitted", Permission;
      EPIPE, 32, 32, "broken pipe", Vanished;
      ERANGE, 34, 34, "result too large", Unsupported;
      EROFS, 30, 30, "read-only file system", Permission;
      ESPIPE, 29, 29, "invalid seek", Unsupported;
      ESRCH, 3, 3, "no such process", No_such;
      EXDEV, 18, 18, "cross-device link not permitted", Unsupported;
      EWOULDBLOCK, 35, 11, "resource temporarily unavailable", Exhausted;
      EINPROGRESS, 36, 115, "socket is already connected", Already;
      EALREADY, 37, 114, "connection already in progress", Other;
      ENOTSOCK, 38, 88, "socket operation on non-socket", Invalid;
      EDESTADDRREQ, 39, 89, "destination address required", Invalid;
      EMSGSIZE, 40, 90, "message too long", Exhausted;
      EPROTOTYPE, 41, 91, "protocol wrong type for socket", Protocol;
      ENOPROTOOPT, 42, 92, "protocol not available", Unsupported;
      EPROTONOSUPPORT, 43, 93, "protocol not supported", Protocol;
      ESOCKTNOSUPPORT, 44, 94, "socket type not supported", Other;
      EOPNOTSUPP, 102, 95, "operation not supported on socket", Unsupported;
      EPFNOSUPPORT, 46, 96, "protocol family not supported", Other;
      EAFNOSUPPORT, 47, 97, "address family not supported", Unsupported;
      EADDRINUSE, 48, 98, "address already in use", Busy;
      EADDRNOTAVAIL, 49, 99, "address not available", Unsupported;
      ENETDOWN, 50, 100, "network is down", Vanished;
      ENETUNREACH, 51, 101, "network is unreachable", No_such;
      ENETRESET, 52, 102, "connection reset by peer", Vanished;
      ECONNABORTED, 53, 103, "software caused connection abort", Permission;
      ECONNRESET, 54, 104, "connection reset by peer", Vanished;
      ENOBUFS, 55, 105, "no buffer space available", Exhausted;
      EISCONN, 56, 106, "socket is already connected", Already;
      ENOTCONN, 57, 107, "socket is not connected", Invalid;
      ESHUTDOWN, 58, 108, "cannot send after transport endpoint shutdown",
      Other;
      ETOOMANYREFS, 59, 109, "too many references: cannot splice", Other;
      ETIMEDOUT, 60, 110, "connection timed out", Timeout;
      ECONNREFUSED, 61, 111, "connection refused", No_such;
      EHOSTDOWN, 64, 112, "host is down", Other;
      EHOSTUNREACH, 65, 113, "host is unreachable", No_such;
      ELOOP, 62, 40, "too many symbolic links encountered", Invalid;
      EOVERFLOW, 84, 75, "value too large for defined data type", Other ]

let error_of_errno code : Unix.error =
  match
    List.find_opt
      (fun (_, macos, linux_code, _, _) ->
        code = if linux then linux_code else macos)
      unix_errors
  with
  | Some (error, _, _, _, _) -> error
  | None -> EUNKNOWNERR code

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

(* [file] is the name that Lean attaches to the error, if any. *)
let decode_unix_error ?file (error : Unix.error) =
  match error with
  | EUNKNOWNERR code ->
    Other_error (Printf.sprintf "Unknown system error %d" (-code), untag code)
  | _ -> (
    match List.find_opt (fun (e, _, _, _, _) -> e = error) unix_errors with
    | Some (_, macos, linux_code, details, kind) ->
      let code = if linux then linux_code else macos in
      make_error kind file code details
    | None -> Other_error (Unix.error_message error, untag 0))

(* The channels of the stdlib report a failed system call with the C
   library's [strerror] text alone, from which this table recovers the error.
   Texts that it does not list become [Other_error] with code zero. Everything
   else is done with [Unix], whose errors say what the system said. *)
let strerror_texts =
  Unix.
    [ "Operation not permitted", EPERM;
      "No such file or directory", ENOENT;
      "Interrupted system call", EINTR;
      "Input/output error", EIO;
      "Bad file descriptor", EBADF;
      "Cannot allocate memory", ENOMEM;
      "Permission denied", EACCES;
      "Resource busy", EBUSY;
      "Device or resource busy", EBUSY;
      "File exists", EEXIST;
      "Not a directory", ENOTDIR;
      "Is a directory", EISDIR;
      "Invalid argument", EINVAL;
      "Too many open files", EMFILE;
      "File too large", EFBIG;
      "No space left on device", ENOSPC;
      "Illegal seek", ESPIPE;
      "Read-only file system", EROFS;
      "Broken pipe", EPIPE;
      "Too many levels of symbolic links", ELOOP;
      "File name too long", ENAMETOOLONG;
      "Directory not empty", ENOTEMPTY ]

(* [message] is the text of a [Sys_error] that a channel raised. *)
let decode_error ?file message =
  match List.assoc_opt message strerror_texts with
  | Some error -> decode_unix_error ?file error
  | None -> Other_error (message, untag 0)

let[@inline] protect ?file f : _ io =
  match f () with
  | result -> Ok result
  | exception Sys_error message -> Error (decode_error ?file message)
  | exception Unix.Unix_error (error, _, _) ->
    Error (decode_unix_error ?file error)
  | exception End_of_file -> Error Unexpected_eof
  (* A channel whose descriptor does not block, such as a standard input that
     the program's parent has made so, with nothing to read yet: Lean's read
     fails with EAGAIN then. *)
  | exception Sys_blocked_io -> Error (decode_unix_error ?file EAGAIN)

let nul_error s =
  Invalid_argument (Some s, "string contains NUL bytes", untag 22)

(* As in Lean, a path (or another string for the system) with a NUL byte is
   refused before it reaches the system, which would take it to end at that
   byte: a path would name another file. *)
let[@inline] without_nul strings f : _ io =
  match List.find_opt (fun s -> String.contains s '\000') strings with
  | Some s -> Error (nul_error s)
  | None -> f ()

(* References *)

let[@inline] lean_st_mk_ref (a : Obj.t) = Lean_ref.make a

let[@inline] lean_st_ref_get (r : Lean_ref.t) = Lean_ref.get r

let[@inline] lean_st_ref_put (r : Lean_ref.t) (a : Obj.t) = Lean_ref.put r a

let[@inline] lean_st_ref_take (r : Lean_ref.t) = Lean_ref.take r

let[@inline] lean_st_ref_ptr_eq (a : Lean_ref.t) (b : Lean_ref.t) =
  untag (Bool.to_int (a == b))

let[@inline] lean_st_ref_swap (r : Lean_ref.t) (a : Obj.t) = Lean_ref.swap r a

(* Streams: Lean's [IO.FS.Stream], field for field. *)

type stream =
  { flush : unit -> unit io;
    read : nativeint -> unit -> Lean_sarray.Byte_array.t io;
    write : Lean_sarray.Byte_array.t -> unit -> unit io;
    get_line : unit -> string io;
    put_str : string -> unit -> unit io;
    is_tty : unit -> bool
  }

(* A channel whose descriptor does not block, as that of a pipe from a child
   process, raises [Sys_blocked_io] when there is nothing to read yet, and has
   then read nothing. What reads from one is given a function to call then,
   which returns once there may be something to read, and reads again.
   Without one, a read that has some bytes already returns them, as [fread]
   does; one that has none fails ([protect]). *)
let blocked wait ~some =
  match wait with
  | Some wait ->
    wait ();
    true
  | None -> if some then false else raise Sys_blocked_io

(* Text that comes from outside is made valid UTF-8 as Lean's
   [lean_mk_string_from_bytes] makes it: each invalid sequence, which is a
   byte that does not start a character and the continuation bytes after
   it, becomes U+FFFD. *)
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

(* The number of bytes up to the end of the first line in the buffer of the
   channel, which it fills if need be; minus the number of bytes in it if it
   is full ([Sys.io_buffer_size] of them), or at the end of the input,
   without the end of a line. *)
external scan_line : In_channel.t -> int = "caml_ml_input_scan_line"

(* A line with its terminator, or what is left at the end of the input. A
   line is only taken out of the channel once all of it is there: if the
   descriptor does not block and the rest has not come, the read fails, as
   in Lean, and the next one gets the whole line. Only a line longer than the
   buffer of the channel, part of which has to be taken out to make room, is
   returned as far as it has come then, rather than lost. *)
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
      (* At the end of the input, this is the last line: reading again would
         wait for more on a terminal. *)
      if -n = Sys.io_buffer_size then loop ()
    | exception Sys_blocked_io ->
      if blocked wait ~some:(Buffer.length buffer > 0) then loop ()
  in
  loop ();
  make_valid_utf_8 (Buffer.contents buffer)

(* Like [fread], reads until there are [count] bytes or the input ends. As in
   Lean, a count too big for a byte array is [ENOMEM]. The buffer grows as
   the bytes come. *)
let read_bytes ?wait channel count =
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
      | 0 -> buffer, read
      | n -> loop buffer (read + n)
      | exception Sys_blocked_io ->
        if blocked wait ~some:(read > 0)
        then loop buffer read
        else buffer, read
  in
  let buffer, read = loop (Bytes.create (min count 65536)) 0 in
  Lean_sarray.Byte_array.of_buffer
    (if read = Bytes.length buffer then buffer else Bytes.sub buffer 0 read)

(* The bytes go to the channel a leaf of the array at a time: for a channel
   that the caller has locked, or that nothing else writes. *)
let output_byte_array channel bytes =
  Lean_sarray.Byte_array.iter_leaves bytes (fun leaf ->
      Out_channel.output channel leaf 0 (Bytes.length leaf))

(* What Lean's runtime, which reads and writes the standard streams and the
   handles with C's [FILE]s, gives where the stream does not go that way. As
   there, reading nothing and writing nothing succeed in any case. *)
let bad_file_descriptor () : _ io =
  Error (Invalid_argument (None, "bad file descriptor", untag 9))

let no_reads count : _ io =
  if Nativeint.equal count 0n
  then Ok (Lean_sarray.Byte_array.create ~capacity:0)
  else bad_file_descriptor ()

let no_writes ~size : _ io = if size = 0 then Ok () else bad_file_descriptor ()

(* An [unbuffered] stream flushes after each write, as C's [stderr] does.

   [writes] is the lock of the channel, whatever streams there are for it. It
   is held for a whole write, so that what several tasks write at once comes
   out one write after another, as with C's [fwrite], and not in pieces. The
   channel's own lock does not ensure that: it is given up between two calls,
   and within one that empties the buffer of the channel on the way.

   Only the channel is used with the lock held: no Lean code runs, and an
   error gives the lock up. What an internal panic prints does not go through
   here, so it never waits for the lock. A flush does not take it: it only
   sends sooner what has been written. *)
let output_stream ?(unbuffered = false) ~writes channel =
  let output f =
    protect (fun () ->
        Mutex.protect writes (fun () ->
            f channel;
            if unbuffered then Out_channel.flush channel))
  in
  { flush = (fun () -> protect (fun () -> Out_channel.flush channel));
    read = (fun count () -> no_reads count);
    write =
      (fun bytes () -> output (fun channel -> output_byte_array channel bytes));
    get_line = (fun () -> bad_file_descriptor ());
    put_str =
      (fun string () ->
        output (fun channel -> Out_channel.output_string channel string));
    is_tty = (fun () -> Out_channel.isatty channel)
  }

(* As C's line-buffered standard output does, standard output is flushed
   before reading from standard input, so that prompts appear. One task at a
   time reads, as C's streams are locked for a whole [getline] or [fread]: a
   line is not made of the characters that several tasks happened to get.
   [reads] is the lock of the channel, whatever streams there are for it. *)
let input_stream ~reads channel =
  let before () = Out_channel.flush Out_channel.stdout in
  let reading f = protect (fun () -> Mutex.protect reads f) in
  { flush = (fun () -> Ok ());
    read =
      (fun count () ->
        reading (fun () ->
            before ();
            read_bytes channel
              (if Nativeint.compare count 0n < 0
               then max_int
               else Nativeint.to_int count)));
    write = (fun bytes () -> no_writes ~size:(Lean_sarray.size bytes));
    get_line =
      (fun () ->
        reading (fun () ->
            before ();
            input_line_raw channel));
    put_str = (fun string () -> no_writes ~size:(String.length string));
    is_tty = (fun () -> In_channel.isatty channel)
  }

(* The standard streams belong to the task being run, as in Lean they belong
   to the thread: replacing one does not affect the tasks that other domains
   run, and it follows a task that goes on in another domain. They are kept
   in [Lean_task.streams], which says who may use them, and the default ones
   are made when they are first asked for. *)
type stream_key =
  | Stdin
  | Stdout
  | Stderr

let stdin_stream = Stdin

let stdout_stream = Stdout

let stderr_stream = Stderr

let replaced (key : stream_key) (stream : stream) =
  let stream = Some (Lean_share.local (Obj.repr stream)) in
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
  | Some stream -> Obj.obj (Lean_share.get stream)
  | None ->
    let stream = default () in
    replaced key stream;
    stream

(* As in Lean, a standard stream that is closed when the program starts is
   connected to the null device. Otherwise the next descriptor to be opened,
   such as a pipe to a child, would take its number, and be read, written and
   given to children as that stream. *)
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

(* A task that asks for a standard stream gets a stream of its own (see
   [current]): all those for one channel use it under the one lock. *)
let stdin_reads = Mutex.create ()

let stdout_writes = Mutex.create ()

let stderr_writes = Mutex.create ()

let default_stdin () = input_stream ~reads:stdin_reads In_channel.stdin

let default_stdout () = output_stream ~writes:stdout_writes Out_channel.stdout

let default_stderr () =
  output_stream ~unbuffered:true ~writes:stderr_writes Out_channel.stderr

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

(* Handles: Lean's [IO.FS.Handle]. A handle has an input channel if it can
   read and an output channel if it can write. A handle that does both has
   two descriptors for the one open file, which share its position, and the
   channels buffer each on its own: the handle keeps the position that Lean
   sees itself, and [reading] says which channel has it.

   Lean closes a handle (flushing it) as soon as it is unreachable, which
   programs rely on (to read back a file written with [IO.FS.withFile], for
   example, to take again a file lock that the handle held, or to let a
   child process see the end of its input). There is no reference counting
   here, so writes are flushed immediately instead, and the descriptors of a
   handle are closed once it is collected. [pipe] is set for the ends of the
   pipes to and from child processes.

   A finaliser is run by the domain that made the handle, the next time it
   polls, and that domain may be asleep, or blocked on something that waits
   for the descriptor to be closed. So every open handle is also in
   [handles], weakly, and whichever domain collects closes those that the
   collection found unreachable ([sweep]). *)

type channels =
  | Reads of In_channel.t
  | Writes of Out_channel.t
  | Both of
      { input : In_channel.t;
        output : Out_channel.t;
        mutable reading : bool
      }

(* The descriptors of a handle, which its finaliser and [handles] both refer
   to, without the handle: whichever comes first closes them ([release]),
   once. [file_lock] says whether the file lock ([flock]) is taken;
   [child_input] is set for the pipe to the standard input of a child. *)
type files =
  { open_channels : channels;
    child_input : bool;
    mutable closed : bool [@atomic];
    mutable file_lock : bool [@atomic]
  }

(* [lock] is held for each operation on the channels, for a whole line or a
   whole [read], as C's streams are locked for a whole [getline] or
   [fread]. [seekable] is false for a pipe, a terminal and so on, whose
   position the handle does not keep. *)
type handle =
  { channels : channels;
    files : files;
    pipe : bool;
    seekable : bool;
    lock : Mutex.t
  }

(* How many open handles hold a file lock, and how many pipes to the
   standard input of children are open. *)
let held_locks = Atomic.make 0

let child_inputs = Atomic.make 0

let holds_lock files holds =
  if Atomic.Loc.exchange [%atomic.loc files.file_lock] holds <> holds
  then if holds then Atomic.incr held_locks else Atomic.decr held_locks

(* Whether some open handle may be what something outside the program waits
   for: a child, for the end of its input, or a process, for a file lock.
   While there is one, what waits for the outside collects now and then. *)
let[@inline] awaited () =
  Atomic.get child_inputs > 0 || Atomic.get held_locks > 0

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
    if files.child_input then Atomic.decr child_inputs;
    Option.iter In_channel.close_noerr (input_of_channels files.open_channels);
    Option.iter Out_channel.close_noerr
      (output_of_channels files.open_channels))

type registered =
  { owner : handle Weak.t;
    owned : files
  }

(* The open handles, and how many there were at the last [sweep] and have
   been added since. *)
let handles : registered list Atomic.t = Atomic.make []

let kept_handles = Atomic.make 0

let added_handles = Atomic.make 0

(* Held by a [sweep] for as long as it closes what it found, and how many
   sweeps are under way: a domain that has run out of descriptors waits for
   them before it tries again ([retry_out_of_files]). *)
let sweep_lock = Mutex.create ()

let sweeps = Atomic.make 0

(* Closes the handles that a collection has found unreachable. The list is
   only made again if there are some; either way, the next sweep that
   [register] makes is due once the list has doubled again. *)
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

(* [handles] is swept when it has grown to twice what it was at the last
   sweep, so that it does not keep for ever the handles that their finalisers
   have closed: a handle that is made pays for looking at one other, on
   average. *)
let rec register entry =
  let all = Atomic.get handles in
  if not (Atomic.compare_and_set handles all (entry :: all))
  then register entry
  else if Atomic.fetch_and_add added_handles 1
          > Int.max 100 (Atomic.get kept_handles)
  then sweep ()

(* Collects, so that what is unreachable is closed, whichever domain made
   it. *)
let close_unreachable () =
  Lean_task.collect ();
  sweep ()

(* The number of major collections at the last sweep. *)
let swept_at = Atomic.make 0

(* The same for a domain that waits for something outside the program (see
   [awaited]), unless a collection ended recently (see
   [Lean_task.collect_if_due]): then the handles are swept only if a
   collection has ended since they last were, which [Lean_task] may have made
   for its own ends. *)
let close_unreachable_if_due () =
  let collected = Lean_task.collect_if_due () in
  let cycles = (Gc.quick_stat ()).major_collections in
  if Atomic.exchange swept_at cycles <> cycles || collected then sweep ()

(* The longest that a domain that waits for something outside the program
   goes without collecting, in seconds. *)
let longest_wait = 1.

(* Whether the channels of a handle may seek: on a regular file or a block
   device. [lseek] succeeds on other files too, /dev/null for one, without
   going where it was asked, which a channel takes for a failure. *)
let is_seekable fd =
  match (Unix.LargeFile.fstat fd).st_kind with
  | S_REG | S_BLK -> true
  | S_DIR | S_CHR | S_LNK | S_FIFO | S_SOCK -> false
  | exception Unix.Unix_error _ -> false

let make_handle ?(pipe = false) channels =
  let seekable =
    (not pipe)
    &&
    match channels with
    | Reads input | Both { input; _ } ->
      is_seekable (Unix.descr_of_in_channel input)
    | Writes output -> is_seekable (Unix.descr_of_out_channel output)
  in
  let child_input = pipe && Option.is_some (output_of_channels channels) in
  let files =
    { open_channels = channels; child_input; closed = false; file_lock = false }
  in
  if child_input then Atomic.incr child_inputs;
  let handle = { channels; files; pipe; seekable; lock = Mutex.create () } in
  let owner = Weak.create 1 in
  Weak.set owner 0 (Some handle);
  register { owner; owned = files };
  (* Run once the weak pointer is cleared, unlike [Gc.finalise], whose
     finaliser keeps the handle, so that [sweep] does not see it dropped
     until the domain that made it has polled. *)
  Gc.finalise_last (fun () -> release files) handle;
  handle

(* The channels of a handle are closed once the handle is collected, even
   by another domain ([sweep]), so the handle, or what it is reachable from (a
   child, for its pipes), has to be reachable for as long as [f] uses them or
   waits for something that needs them open, as in Lean, where the argument
   of a call is alive until the call returns. *)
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
  | Sys_error message ->
    String.ends_with ~suffix:"Too many open files" message
    || String.ends_with ~suffix:"Too many open files in system" message
  | _ -> false

(* Lean closes a handle once it is unreachable, so a program may open many
   files, or start many children, one after the other. Every function that
   makes descriptors goes through this: when they run out, collecting closes
   those of the unreachable handles, and [f] is tried once more, after the
   sweeps under way on other domains, which may have taken what this
   collection found, have closed it. If that fails too while another sweep is
   under way, [f] is tried once more after that one. *)
let retry_out_of_files f =
  match f () with
  | result -> result
  | exception e when is_out_of_files e -> (
    close_unreachable ();
    match f () with
    | result -> result
    | exception e when is_out_of_files e && Atomic.get sweeps > 0 ->
      Mutex.protect sweep_lock ignore;
      f ())

(* [poll], which [Unix] does not have and which works for any descriptor:
   whether there is something to read from the descriptor, or its end,
   waiting at most the number of milliseconds given. See [lean_spawn.c]. *)
external wait_readable : Unix.file_descr -> int -> int = "lean_wait_readable"

(* The same, waiting at most [timeout] seconds. *)
let readable fd ~timeout =
  match wait_readable fd (Float.to_int (timeout *. 1000.)) with
  | 0 -> false
  | 1 -> true
  | code -> raise (Unix.Unix_error (error_of_errno (-code), "poll", ""))

(* What a read from a child process calls each time there is nothing to
   read yet (see [blocked]): it waits a while for the child to write or to
   end, and returns in any case. The child may be waiting for the end of its
   own input, whose handle Lean would have closed when it was dropped: so if
   nothing has come and an open handle may be awaited ([awaited]), the
   unreachable handles are closed by collecting them. That is done at once,
   and then now and then for as long as the read waits, after twice as long
   each time up to [longest_wait], since another task may drop a handle
   meanwhile. *)
let wait_for_pipe channel =
  let descriptor = Unix.descr_of_in_channel channel in
  let timeout = ref 0. in
  fun () ->
    if not (readable descriptor ~timeout:!timeout)
    then (
      if awaited () then close_unreachable_if_due ();
      timeout := Float.min longest_wait (Float.max 0.01 (2. *. !timeout)))

(* Channels for a descriptor of any kind, as [Stdlib] makes them:
   [Unix.in_channel_of_descr] refuses a directory, which C's [fopen] opens
   (reading from it then fails). *)
external in_channel_of_descr : Unix.file_descr -> In_channel.t
  = "caml_ml_open_descriptor_in"

external out_channel_of_descr : Unix.file_descr -> Out_channel.t
  = "caml_ml_open_descriptor_out"

(* A handle for [fd], which is closed if that cannot be made. *)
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

(* [Handle.mk]: the modes are [read], [write], [writeNew], [readWrite] and
   [append], opened as C's [fopen] opens them. *)
let lean_io_prim_handle_mk path mode =
  without_nul [path] @@ fun () ->
  match tag mode with
  | 0 -> open_handle path [O_RDONLY]
  | 1 -> open_handle path [O_WRONLY; O_CREAT; O_TRUNC]
  | 2 -> open_handle path [O_WRONLY; O_CREAT; O_TRUNC; O_EXCL]
  | 3 -> open_handle path [O_RDWR]
  | _ -> open_handle path [O_WRONLY; O_CREAT; O_APPEND]

(* Moves the input channel to [pos], discarding what it has buffered, which
   the output channel may have overwritten. Seeking within the buffer would
   keep it, so first seek beyond it. *)
let resync_input channel pos =
  In_channel.seek channel (Int64.add pos (Int64.of_int 65537));
  In_channel.seek channel pos

(* [f], run on the channels of the handle with its lock held. *)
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

(* The position of a flushed handle. That of the output is asked of the
   system: in append mode, the system writes at the end of the file, wherever
   that is then, and the channel does not know where that was. *)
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
  | count -> input_of handle (fun ?wait input -> read_bytes ?wait input count)

let lean_io_prim_handle_get_line handle =
  input_of handle (fun ?wait input -> input_line_raw ?wait input)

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

(* A handle that cannot seek is only asked to by the system, which fails, as
   C's [fseek] does, for a pipe, and succeeds for /dev/null, for example. *)
let lean_io_prim_handle_rewind handle =
  locked handle (fun channels ->
      if not handle.seekable
      then
        ignore (Unix.LargeFile.lseek (descriptor channels) 0L SEEK_SET : int64)
      else
        match channels with
        | Reads input -> resync_input input 0L
        | Writes output -> Out_channel.seek output 0L
        | Both ({ input; output; _ } as both) ->
          Out_channel.seek output 0L;
          resync_input input 0L;
          both.reading <- true)

(* [ftruncate] at the current position. *)
let lean_io_prim_handle_truncate handle =
  locked handle (fun channels ->
      (match channels with
      | Writes output | Both { output; _ } -> Out_channel.flush output
      | Reads _ -> ());
      let pos = position channels in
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

(* [flock], which [Unix] does not have: see [lean_spawn.c]. The lock belongs
   to the open file, which the two descriptors of a handle share. *)
external flock : Unix.file_descr -> int -> bool -> int = "lean_flock"

let unlock = 0

let lock_for ~exclusive = if tag exclusive <> 0 then 2 else 1

(* Whether [operation] could be done at once: if not, the lock is held through
   another open file. *)
let try_flock handle operation =
  match flock (descriptor handle.channels) operation false with
  | 0 ->
    holds_lock handle.files (operation <> unlock);
    true
  | code -> (
    match error_of_errno (-code) with
    | EAGAIN | EWOULDBLOCK -> false
    | error -> raise (Unix.Unix_error (error, "flock", "")))

(* The lock may be held by a handle that the program has dropped, which Lean
   would have closed, releasing the lock. So if it is held and another handle
   of this process holds a lock, the unreachable handles are closed by
   collecting them before trying again: whether that handle has been dropped
   meanwhile cannot be known otherwise, so a program that tries again and
   again for a lock that another process holds, while it holds another lock
   itself, collects each time. With [wait], the lock is then tried again
   and again, after a little longer each time, collecting now and then as
   [wait_for_exit] does, since another task may drop a handle meanwhile.
   Nothing that other tasks need is held. Returns whether the lock was
   taken. *)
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
      protect (fun () -> ignore (try_flock handle unlock : bool)))

(* Files and directories *)

let lean_io_remove_file path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.unlink path)

let lean_io_create_dir path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.mkdir path 0o777)

let lean_io_remove_dir path =
  without_nul [path] @@ fun () -> protect ~file:path (fun () -> Unix.rmdir path)

let lean_io_rename source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:(source ^ " and/or " ^ target) (fun () ->
      Unix.rename source target)

(* Lean renames without replacing, atomically, which [Unix] cannot do: see
   [lean_spawn.c]. As in Lean, there is no fallback that is not atomic: this
   fails where neither the system nor the file system has such a rename. *)
external rename_if_new : string -> string -> int = "lean_rename_if_new"

let lean_io_rename_if_new source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:(source ^ " and/or " ^ target) (fun () ->
      match rename_if_new source target with
      | 0 -> ()
      | code ->
        raise (Unix.Unix_error (error_of_errno (-code), "rename", target)))

let lean_io_hard_link source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:source (fun () -> Unix.link source target)

let lean_chmod path mode =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.chmod path (tag mode))

(* [IO.FS.DirEntry]s, as root and file name, in the order of [readdir];
   [lean_runtime.ml] makes the array. The names that the system gives, here
   and below, are made valid UTF-8, as Lean makes them. *)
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
    Error (No_file_or_directory (path, "", untag 2))

let lean_io_realpath path = without_nul [path] @@ fun () -> realpath path

let lean_io_app_path () =
  match realpath Sys.executable_name with
  | Ok _ as path -> path
  | Error _ ->
    Error
      (User_error "failed to resolve symbolic links when locating application")

(* Lean's [IO.FS.SystemTime] and [IO.FS.Metadata]: [Int] seconds and
   [UInt32] nanoseconds; the file type is [dir], [file], [symlink] or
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

external box_int64 : int64_u -> int64 = "%box_int64"

external unbox_int64 : int64 -> int64_u = "%unbox_int64"

(* Times are rounded to what a [float] holds, about a tenth of a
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
        match st.st_kind with S_DIR -> 0 | S_REG -> 1 | S_LNK -> 2 | _ -> 3
      in
      { accessed = system_time st.st_atime;
        modified = system_time st.st_mtime;
        byte_size = unbox_int64 st.st_size;
        num_links = unbox_int64 (Int64.of_int st.st_nlink);
        file_type = untag file_type
      })

let lean_io_metadata path = metadata ~lstat:false path

let lean_io_symlink_metadata path = metadata ~lstat:true path

let temp_dir_name () = Filename.get_temp_dir_name ()

(* Makes [tmp.XXXXXXXX] in the directory for temporary files with [make],
   trying other names while one is taken, as [mkstemp] and [mkdtemp] do. *)
let make_temporary make =
  let random = Random.State.make_self_init () in
  let dir = temp_dir_name () in
  let rec attempt tries =
    let name =
      Printf.sprintf "tmp.%08x" (Random.State.bits random land 0xffff_ffff)
    in
    let path = Filename.concat dir name in
    match make path with
    | result -> path, result
    | exception Unix.Unix_error (EEXIST, _, _) when tries > 0 ->
      attempt (tries - 1)
  in
  attempt 100

(* The handle is made from the descriptor that made the file, as Lean makes
   it, and the file is removed if the handle cannot be made. *)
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


let lean_io_get_random_bytes count =
  let count = usize_to_int count in
  if count = 0
  then Ok (Lean_sarray.Byte_array.create ~capacity:0)
  else
    protect ~file:"/dev/urandom" (fun () ->
        let input =
          retry_out_of_files (fun () -> In_channel.open_bin "/dev/urandom")
        in
        Fun.protect
          ~finally:(fun () -> In_channel.close_noerr input)
          (fun () ->
            let bytes = read_bytes input count in
            if Lean_sarray.size bytes < count then raise End_of_file;
            bytes))

(* [IO.sleep] and [dbgSleep]: at least [ms] milliseconds by the clock of
   [lean_io_mono_ms_now]. *)
let lean_dbg_sleep ms (f : unit -> 'a) =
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
  Out_channel.flush Out_channel.stdout;
  let text =
    if seconds < 1.
    then Printf.sprintf "%s %.3gms\n" message (seconds *. 1e3)
    else Printf.sprintf "%s %.3gs\n" message seconds
  in
  let (_ : unit io) = (lean_get_stderr ()).put_str text () in
  result

(* Allocations are not profiled: as Lean built without [RUNTIME_STATS] does,
   this says so on the standard error of the task, after [f] has run. *)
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

(* Heartbeats count allocations in Lean, in each thread. Here they count the
   words that the domain has allocated in its minor heap: the number is the
   one last set in the domain, by any task, plus what the domain has
   allocated since. As in Lean it is a [UInt64]: a number that is set is
   taken modulo 2^64, and the count wraps there. *)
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

(* [Unix] has no [gettid]. Each domain is a thread: this is the process
   identifier, which is the identifier of the main thread on Linux, plus the
   number of the domain. A task of the pool may go on in another domain
   after it has waited for a task (see [Lean_task]). *)
let lean_io_get_tid () =
  unbox_int64 (Int64.of_int (Unix.getpid () + (Domain.self () :> int)))

(* Child processes: Lean's [IO.Process.StdioConfig], whose fields are
   [piped], [inherit] or [null], and [IO.Process.Child], with the process
   after the three fields that Lean sees. A stream that is not [piped] is
   [()] there.

   When tasks run where they are created (before [lean_init_task_manager],
   or without parallelism: see [Lean_task]), [IO.Process.output] reads
   standard output to the end before standard error, so a child that fills
   the pipe of its standard error first (about 64KiB) waits for ever. *)

type stdio_config =
  { stdin_mode : int#;
    stdout_mode : int#;
    stderr_mode : int#
  }

(* Several tasks may wait for a child. Only one of them can be told by the
   system that it has exited, so the first to wait does that ([reaping]) and
   the others wait for it, with [lock] held to look at the fields. The exit
   status of the child is only ever collected with [lock] held, which
   [lean_io_process_child_kill] holds too: until it is collected, the
   identifier of the child is not given to another process. *)
type process =
  { pid : int;
    group : bool;
    mutable exit_code : int option;
    mutable reaping : bool;
    lock : Mutex.t;
    reaped : Condition.t
  }

type child =
  { child_stdin : Obj.t;
    child_stdout : Obj.t;
    child_stderr : Obj.t;
    process : process
  }

let is_env_var_name name =
  not (String.equal name "" || String.contains name '=')

(* The environment of the child, from that of this process if [inherit],
   with [changes] made. *)
let child_environment ~from_parent changes =
  let split entry =
    match String.index_opt entry '=' with
    | Some i ->
      ( String.sub entry 0 i,
        String.sub entry (i + 1) (String.length entry - i - 1) )
    | None -> entry, ""
  in
  let base =
    if from_parent
    then List.map split (Array.to_list (Unix.environment ()))
    else []
  in
  let vars =
    List.fold_left
      (fun vars (name, value) ->
        if not (is_env_var_name name)
        then vars
        else
          let vars = List.filter (fun (n, _) -> n <> name) vars in
          match value with Some v -> vars @ [name, v] | None -> vars)
      base changes
  in
  Array.of_list (List.map (fun (n, v) -> n ^ "=" ^ v) vars)

(* Starts the child, whose standard streams are [fds], and returns its
   process identifier, or the negation of [errno]. See [lean_spawn.c]: the
   child cannot be made with [Unix.fork], which fails once there are other
   domains. *)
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
      | _ -> Some (dir, Unix.ENOTDIR)
      | exception Unix.Unix_error (e, _, _) -> Some (dir, e))
  in
  match cwd_error with
  | Some (dir, e) -> decode_unix_error ~file:dir e
  | None -> decode_unix_error ~file:cmd error

let close_noerr fd = try Unix.close fd with Unix.Unix_error _ -> ()

(* The parent's end of a pipe to or from stream [i] of a child, as a handle;
   [()] if the stream is not piped. Reading from a child does not block in
   the channel, where nothing could be done for a child that waits for the
   end of its own input: see [wait_for_pipe]. Only this process has the end
   that it reads from, so the child is not affected. *)
let parent_stream i = function
  | None -> Obj.repr ()
  | Some fd when i = 0 ->
    Obj.repr (make_handle ~pipe:true (Writes (Unix.out_channel_of_descr fd)))
  | Some fd ->
    Unix.set_nonblock fd;
    Obj.repr (make_handle ~pipe:true (Reads (Unix.in_channel_of_descr fd)))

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

(* The exit code of the child if it has exited, unless a task is waiting for
   it, which is then the one to find out. Called with the lock of [process]
   held. *)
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
   event loop collects that of a child when it exits, whether or not anything
   waits for it. Here those of the children that have exited are collected
   whenever a child is started or waited for, so that a child nobody waits
   for does not stay a zombie for ever; the code is kept in [process] for
   whoever asks later. Only these children are asked about, one by one: the
   process may have others that are not the runtime's. The lock of a
   [process] is only ever taken after [children_lock], never before. *)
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

(* Held from the making of a child's pipes until the child exists. Where a
   pipe cannot be made with its ends already closed on [exec], a child made
   by another domain in between would inherit them, and the reader of the
   pipe would wait for that child too. *)
let spawn_lock = Mutex.create ()

(* Whether the program is a host that keeps its own handling of [SIGPIPE]. *)
let host_keeps_signals = Atomic.make false

let keep_signals () = Atomic.set host_keeps_signals true

(* Lean ignores [SIGPIPE] when a program starts, so that writing to a child
   that has exited is an error rather than the end of the program. The
   initialisers of Lean modules run before [Lean_types.Program.start], and may
   start children too. *)
let ignore_sigpipe () =
  if not (Atomic.get host_keeps_signals)
  then Sys.Safe.set_signal Sys.sigpipe Signal_ignore

(* [IO.Process.spawn], with [args] and [env] as lists. *)
let spawn config ~cmd ~args ~cwd ~env ~inherit_env ~setsid : child io =
  let strings =
    (cmd :: args) @ Option.to_list cwd
    @ List.concat_map (fun (n, v) -> n :: Option.to_list v) env
  in
  let modes =
    [| tag config.stdin_mode; tag config.stdout_mode; tag config.stderr_mode |]
  in
  (* The pipes are for the piped streams: the child reads from the first end
     of that of its standard input and writes to the second end of the
     others. *)
  let pipes = Array.make 3 None in
  let child_end i =
    Option.map (fun (r, w) -> if i = 0 then r else w) pipes.(i)
  in
  let parent_end i =
    Option.map (fun (r, w) -> if i = 0 then w else r) pipes.(i)
  in
  let null = ref [] in
  let close_null () =
    let fds = !null in
    null := [];
    List.iter close_noerr fds
  in
  let start () =
    let env =
      if inherit_env && env = []
      then None
      else Some (child_environment ~from_parent:inherit_env env)
    in
    (* So that what was written before comes before what the child writes.
       Lean does not fail when this does not work (on a full device, or a
       full pipe that does not block), and nor does this. *)
    List.iter
      (fun channel ->
        try Out_channel.flush channel with Sys_error _ | Sys_blocked_io -> ())
      [Out_channel.stdout; Out_channel.stderr];
    let fd i mode =
      match mode, child_end i with
      | 0, Some fd -> fd
      | 2, _ ->
        let flags = if i = 0 then [Unix.O_RDONLY] else [Unix.O_WRONLY] in
        let fd = Unix.openfile "/dev/null" (O_CLOEXEC :: flags) 0 in
        null := fd :: !null;
        fd
      | _ -> [| Unix.stdin; Unix.stdout; Unix.stderr |].(i)
    in
    let pid =
      Mutex.protect spawn_lock (fun () ->
          Array.iteri
            (fun i mode ->
              if mode = 0 then pipes.(i) <- Some (Unix.pipe ~cloexec:true ()))
            modes;
          let fds = Array.mapi fd modes in
          spawn_process cmd (Array.of_list (cmd :: args)) env cwd fds setsid)
    in
    close_null ();
    if pid < 0
    then raise (Unix.Unix_error (error_of_errno (-pid), "exec", cmd))
    else pid
  in
  let close_child_ends () =
    for i = 0 to 2 do
      Option.iter close_noerr (child_end i)
    done
  in
  let finish pid =
    close_child_ends ();
    Ok
      { child_stdin = parent_stream 0 (parent_end 0);
        child_stdout = parent_stream 1 (parent_end 1);
        child_stderr = parent_stream 2 (parent_end 2);
        process = new_process ~pid ~group:setsid
      }
  in
  (* [start], which leaves no descriptor open if it fails. *)
  let attempt () =
    match start () with
    | pid -> pid
    | exception (Unix.Unix_error _ as exn) ->
      close_null ();
      Array.iteri
        (fun i pipe ->
          Option.iter
            (fun (r, w) ->
              close_noerr r;
              close_noerr w)
            pipe;
          pipes.(i) <- None)
        pipes;
      raise exn
  in
  without_nul strings @@ fun () ->
  ignore_sigpipe ();
  reap_children ();
  match retry_out_of_files attempt with
  | pid -> finish pid
  | exception Unix.Unix_error (error, "exec", _) ->
    Error (spawn_error ~cmd ~cwd error)
  | exception Unix.Unix_error (error, _, _) -> Error (decode_unix_error error)

(* Whether the child has exited, waiting for it to if [block], without
   collecting its exit status: see [lean_spawn.c]. *)
external child_exited : int -> bool -> int = "lean_child_exited"

let exited ~block pid =
  match child_exited pid block with
  | 0 -> false
  | 1 -> true
  | code -> raise (Unix.Unix_error (error_of_errno (-code), "waitid", ""))

(* Waits for the child to exit, without collecting its exit status. It may
   be waiting for the end of its standard input, or for a file lock, which
   Lean would have closed or released when the handle was dropped: while an
   open handle may be awaited ([awaited]), this collects now and then, after
   twice as long each time up to [longest_wait], to close those that are
   unreachable. *)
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

(* Called with the lock of [process] held, which is released while this
   waits for the child itself, and taken again to collect its exit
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

(* The child keeps its pipes open while this waits, which collects: see
   [using]. *)
let lean_io_process_child_wait (_ : stdio_config) child : int io =
  let process = child.process in
  using child (fun () ->
      protect (fun () ->
          reap_children ();
          Mutex.protect process.lock (fun () -> wait_for_code process)))

(* While a task waits for the child, that task is the one to find out that
   it has exited. A program may call this again and again until the child
   has exited, which may wait for a handle to be closed, as [wait_for_exit]
   does: so this collects too, at a bounded rate. *)
let lean_io_process_child_try_wait (_ : stdio_config) child : int option io =
  let process = child.process in
  using child (fun () ->
      protect (fun () ->
          if awaited () then close_unreachable_if_due ();
          reap_children ();
          Mutex.protect process.lock (fun () -> exit_code_now process)))

(* A process group is signalled even after its leader has exited; a
   process that has exited and been waited for is not. *)
let lean_io_process_child_kill (_ : stdio_config) child force : unit io =
  let process = child.process in
  let signal = if tag force <> 0 then Sys.sigkill else Sys.sigterm in
  (* With the lock, the exit status is not being collected meanwhile: once it
     has been, the identifier of the child may be that of another process. *)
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

(* The caller is to keep [rest], the child without its standard input, and
   drop [child], which holds the handle of that input: once the handle is
   unreachable the pipe is closed, and the child sees the end of its input.
   Inlined, this would let the compiler read the other fields from [child]
   instead of [rest], keeping [child] and the pipe alive. Childinput waits
   for a child that reads its input to the end. *)
let[@inline never] lean_io_process_child_take_stdin (_ : stdio_config) child =
  let rest = Sys.opaque_identity { child with child_stdin = Obj.repr () } in
  Ok (child.child_stdin, rest)

let lean_io_exit code = Lean_nat.exit_now (tag code)

(* Lean's [IO.Process.forceExit] is C's [_Exit]: it runs nothing, flushes
   nothing and frees nothing, so it cannot race with another domain that ends
   the process, and owns nothing ([Lean_nat.exit_now]). *)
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

(* Not functions of Lean's runtime, hence their names. The compiler calls
   [oxcaml_run_init] on the result of each action run when a module is
   initialised, and [oxcaml_mark_persistent] on each constant of a module when
   it has been computed: every domain can reach these values, so they are
   shared (see [Lean_share]). An initialiser that fails ends the program as
   the [main] function that Lean generates does, whatever the entry point of
   the program is: nothing can catch an exception raised while a unit is
   initialised either. *)
let oxcaml_mark_persistent (value : Obj.t) = Lean_share.persist value

let oxcaml_run_init (result : Obj.t io) =
  match result with
  | Ok value -> Lean_share.persist value
  | Error error ->
    (try Lean_nat.prerr_line ("uncaught exception: " ^ error_to_string error)
     with _ -> ());
    exit 1
