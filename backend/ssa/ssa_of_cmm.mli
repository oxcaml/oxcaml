(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                 et al.                                 *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*   Copyright 2024--2026 Jane Street Group LLC.                          *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Also returns the let-bindings of the [Cmm] code, for {!Ssa_selection}.
    [ppf_dump] receives the diagnostic context (the [Cmm] function) if the
    conversion fails. *)
val convert :
  ppf_dump:Format.formatter ->
  Cmm.fundecl ->
  keep_unused_ops:bool ->
  Ssa.Unselected.finished Ssa.Unselected.graph * Ssa_selection.cmm_lets
