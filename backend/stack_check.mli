(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*   Copyright 2024 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-40-41-42"]

val stack_threshold_size : int

(** A function may use less stack than this, in bytes, before it checks for
    space or without checking at all. That has to leave enough of
    [stack_threshold_size] for the calls to the runtime that come before the
    switch to the C stack, including the one that grows the stack. *)
val min_checked_frame_size : int

val linear : Linear.fundecl -> Linear.fundecl
