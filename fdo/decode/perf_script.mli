(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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

(** Reads the LBR samples of a Linux perf profile (recorded with
    [perf record -j any,u]), through [perf script]. *)

module Branch : sig
  (** A taken branch. *)
  type t =
    { source : int64;
      target : int64
    }
end

module Sample : sig
  type t =
    { count : int64;
      branches : Branch.t list  (** Most recent first. *)
    }
end

(** The profiled executable, whose sampled runtime addresses are translated to
    link-time addresses. *)
module Executable : sig
  type t =
    { path : string;
      address_of_offset : int64 -> int64 option
          (** The link-time address of a file offset (see [Elf_info]). *)
    }
end

(** The address of code outside the executable, which no metadata describes. *)
val foreign : int64

(** Raised, with a message, on malformed input. *)
exception Malformed of string

(** Reads the output of
    [perf script -F pid,period,brstack --show-mmap-events --show-task-events],
    translating its addresses to link-time addresses of [executable] with the
    mmap and task events. Samples are delivered in order, as they are: the
    decoder needs the execution order of their branches to track calls. Raises
    [Malformed] on malformed input, and if the profile never maps [executable].
*)
val iter_channel :
  executable:Executable.t -> In_channel.t -> f:(Sample.t -> unit) -> unit

(** Runs [perf script] on [perf_data] and reads its output. Raises [Malformed]
    if perf fails, or if the profile has no branch stacks. *)
val collect :
  executable:Executable.t -> perf_data:string -> f:(Sample.t -> unit) -> unit
