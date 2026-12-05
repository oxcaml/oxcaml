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

[@@@ocaml.warning "+a-40-41-42"]

(** Execution counts of a function's blocks and edges derived from an FDO
    profile ([-fdo-profile]), for the profile-guided optimizations of the
    backend.

    The profile measures edges: the function's entry, and the conditional and
    switch edges whose counters the profiled build had (a counter of a function
    whose body has changed since is unknown, not zero). The other edges are
    solved by flow conservation, exactly where the measurements determine them,
    and otherwise by the profile's estimates and by spreading the flow evenly. A
    block executes as often as flow passes through it. Measurements that the
    solved flow contradicts beyond a tolerance for sampling noise are a fatal
    error (unless [-no-fdo-profile-check]): the profile does not describe this
    code. *)

type t

val compute : Fdo_profile.t -> Cfg_with_layout.t -> t

(** Whether the profiled build compiled the function. Without that, the profile
    says nothing about it. *)
val is_hot : t -> bool

(** The position of a block in the layout the counts were computed on. *)
val position : t -> Label.t -> int

val block_count : t -> Label.t -> int64

(** The normal successor edges of a block, with their counts. *)
val successor_edge_weights : t -> Label.t -> (Label.t * int64) list

(** Prints the function's body status and entry counters, every block's count,
    and the edges with their counters and counts, marking the solved ones
    ([-dfdo]). *)
val dump : Format.formatter -> t -> unit
