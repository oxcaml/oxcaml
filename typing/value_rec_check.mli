(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*               Jeremy Yallop, University of Cambridge                   *)
(*                                                                        *)
(*   Copyright 2017 Jeremy Yallop                                         *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Why a recursive binding is rejected. *)
type invalid_reason =
  | Invalid_use
  (** The right-hand side uses a recursively-bound identifier in a way that
      is not allowed, e.g. by inspecting it or returning it directly. *)
  | Immutable_cycle
  (** The binding is part of a cycle of definitions that does not go
      through a function, a lazy value or a mutable field. *)

val is_valid_recursive_binding_group :
  (Ident.t list * Typedtree.expression) list ->
  (Value_rec_types.recursive_binding_kind, invalid_reason) result list

val is_valid_class_expr : Ident.t list -> Typedtree.class_expr -> bool
