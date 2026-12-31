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

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Lean's [IO.Error], and the errors of the system as Lean reports them. An
    [IO] action returns [Ok result] or [Error error], which has the same layout
    as Lean's [EST.Out]. *)

(** Lean's [IO.Error], with the same constructors in the same order. Lean code
    reads values of this type, and [Lean_runtime] creates them. *)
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

(** The result of an [IO] action: [Ok] with its value, or [Error] with Lean's
    [IO.Error]. A [BaseIO] action cannot fail, and returns its value. *)
type 'a io = ('a, io_error) result

(** Lean's error for an error of the system. The description is libuv's, which
    Lean uses, and the constructor is the one that Lean's [decode_io_error]
    chooses after translating some codes into others. [file] is the name that
    Lean attaches to the error, if any. *)
val decode_unix_error : ?file:string -> Unix.error -> io_error

(** The code that Lean reports for an error of the system. *)
val errno : Unix.error -> int#

(** Whether the error is [ETXTBSY]: a file that is open for writing cannot be
    executed. *)
val is_text_busy : Unix.error -> bool

(** Whether an exception raised by [Unix], or by a channel of the standard
    library, reports that the process or the system has no descriptor left. *)
val is_out_of_files : exn -> bool

(** The result of [f ()] as that of an [IO] action. An exception with which
    [Unix] or a channel of the standard library reports a failure becomes Lean's
    error for that failure. [file] is the name that Lean attaches to the error,
    if any. *)
val protect : ?file:string -> (unit -> 'a) -> 'a io

(** The result of [f ()], or an error if one of the strings contains a NUL byte.
    As in Lean, a path (or another string passed to the system) that contains a
    NUL byte is rejected before it reaches the system. The system would treat
    the string as ending at that byte, so a path would name a different file. *)
val without_nul : string list -> (unit -> 'a io) -> 'a io

(** The text of an error: [IO.Error.toString]. *)
val error_to_string : io_error -> string
