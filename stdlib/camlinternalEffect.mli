(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

@@ portable

open! Stdlib

(** Run-time support for effect-handler syntax.
    All functions in this module are for system use only, not for the
    casual user. *)

val alloc_cont : 'a -> Obj.t Atomic.t

val unwrap_handled_effect_envelope : 'a eff -> #(bool * Obj.t * Obj.t)
(** Unwrap an envelope created when a handled effect crosses an ordinary
    handler or a C callback barrier, or runs in bytecode, JavaScript, or
    WebAssembly. Returns [#(true, handler, op)] for an envelope and
    [#(false, _, _)] otherwise. *)
