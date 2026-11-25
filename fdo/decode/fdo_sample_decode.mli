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

(** Interprets the LBR samples of a profile against the FDO metadata of the
    profiled executable (see [Fdo_metadata_format]), producing the counted
    stacks. *)

(** What a sample counts: a counter of the metadata ([static], innermost
    position first), in the dynamic context of the calls that led to its
    function ([dynamic], innermost first). *)
module Counted : sig
  type t =
    { static : Fdo_counter.Hashed.t;
      dynamic : Fdo_counter.Hashed.t
    }
end

(** The decisions [process_sample] takes, for tracing it. *)
module Trace_event : sig
  type t =
    | Branch of Perf_script.Branch.t
        (** The next branch of the sample, before its effects. *)
    | Count of Counted.t
    | Call of Fdo_counter.Hashed.t  (** A frame is pushed. *)
    | Tail_call of Fdo_counter.Hashed.t
        (** The context is extended, without a frame to return to. *)
    | Return  (** A RET unwinds to the frame of its return address. *)
    | Unwind_to_handler
        (** An exception handler unwinds to the nearest frame of its function,
            or clears the context. *)
    | Skip_call  (** A call whose source or target is unavailable. *)
    | Discard_context  (** Unavailable code loses the dynamic context. *)
end

(** The metadata, indexed by address. *)
type t

val create : Fdo_metadata_decode.t -> t

(** Interprets one sample, starting with an unknown dynamic context. Branches
    are most recent first. The code from the target of a branch to the source of
    the next executed sequentially: its fallthrough actions apply. The source of
    a taken branch applies its taken actions; the edges of an indirect jump
    count only when it lands at their target.

    The oldest branch only sets up the state: its actions change the dynamic
    context but count nothing, and its target starts the first sequential range.
    Samples that overlap by one branch, as the tests' emulator writes them, then
    count everything once.

    A call pushes a frame of dynamic context only when its source and target
    code are available ([code_byte] reads the executable's code at link-time
    addresses). An x86 RET at the source of a branch unwinds to the frame of the
    matching return address. Leaving the executable's annotated code other than
    by an instrumented call discards the dynamic context. *)
val process_sample :
  ?trace:(Trace_event.t -> unit) ->
  t ->
  code_byte:(int64 -> int option) ->
  branches:Perf_script.Branch.t list ->
  f:(Counted.t -> unit) ->
  unit

(** Prints the trace events of a sample. Code is named by the entry counter of
    the function containing it (or "?"), without addresses; runs of branches in
    unannotated code print as one line. *)
val trace_printer :
  Fdo_metadata_decode.t -> t -> Format.formatter -> Trace_event.t -> unit
