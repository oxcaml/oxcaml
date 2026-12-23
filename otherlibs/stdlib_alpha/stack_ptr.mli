(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Aspen Smith, Jane Street                         *)
(*                                                                        *)
(*   Copyright 2026 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Unsafe pointers to local values, for sharing them between fibers.

    This is a primitive for implementing safe interfaces, such as concurrent
    scopes whose tasks can use local values of the parent fiber. *)

(** A pointer to a local ['a]. It is global, and otherwise crosses the modes
    which ['a] does. *)
type 'a t : value mod everything with 'a @@ global

(** [expose v ~f] calls [f] with a pointer to [v].

    Other fibers, on any domain, can [use] the pointer until [expose] returns
    or raises. The caller must ensure that:

    - Each [use] of the pointer returns or raises before [expose] does. This
      includes a [use] which has been suspended: dropping its continuation does
      not end it.
    - Any code reaches a local value of another fiber only by [use], even if
      that fiber is an ancestor.
    - While there are such [use]s, if the fiber which called [expose] is
      suspended then its continuation is reachable.

    It is undefined behaviour to break these rules. *)
val expose
  : 'a ('b : value_or_null).
  'a @ local -> f:('a t -> 'b) @ local once -> 'b

(** [use t ~f] calls [f] with the value which was exposed. [f] can mutate the
    value, and can perform effects. *)
val use
  : 'a ('b : value_or_null).
  'a t -> f:('a @ local -> 'b) @ local once -> 'b
