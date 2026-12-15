(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2016 OCamlPro SAS                                    *)
(*   Copyright 2014--2016 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** A label, unique across the whole program, that identifies the value of a
    captured variable in a set of closures. Value slots are assigned integer
    offsets inside [Closure_tag] blocks, where the relevant captured value will
    be stored at runtime, by the [Slot_offsets] module. *)

include Slot.S with type payload := Flambda_kind.t * is_always_immediate:bool

val create :
  Compilation_unit.t ->
  name:string ->
  is_always_immediate:bool ->
  Flambda_kind.t ->
  t

val kind : t -> Flambda_kind.t

(** Whether every value that the slot holds is a tagged integer or null, so that
    the GC need not scan the slot. *)
val is_always_immediate : t -> bool
