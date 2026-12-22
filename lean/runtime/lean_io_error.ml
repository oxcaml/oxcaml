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

external untag : int -> int# = "%untag_int"

external tag : int# -> int = "%tag_int"

(* Unboxed fields are stored after the others. *)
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

let errno error = untag (code_of_unix_error error)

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

let is_out_of_files = function
  | Unix.Unix_error ((EMFILE | ENFILE), _, _) -> true
  | Sys_error message -> (
    match unix_error_of_message message with
    | Some (EMFILE | ENFILE) -> true
    | Some _ | None -> false)
  | _ -> false

let protect ?file f : _ io =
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

let without_nul strings f : _ io =
  match List.find_opt (fun s -> String.contains s '\000') strings with
  | Some s -> Error (nul_error s)
  | None -> f ()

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
  | Time_expired (details, code) -> described "time expired" code (Some details)
  | Unsatisfied_constraints (_, code) ->
    described "directory not empty" code None
  | Unsupported_operation (details, code) ->
    described "unsupported operation" code (Some details)
