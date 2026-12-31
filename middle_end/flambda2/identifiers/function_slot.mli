(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2017 OCamlPro SAS                                    *)
(*   Copyright 2014--2017 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** A label, unique across the whole program, that identifies a function within
    a set of closures. In essence these function slots describe the semantics of
    a particular piece of code when it is executed in the context of a
    particular closure.

    Function slots are assigned integer offsets inside [Closure_tag] blocks,
    where the relevant information (code pointers, arity, etc.) will be stored
    at runtime, by the [Slot_offsets] module. *)

type payload

include Slot.S with type payload := payload

val create :
  Compilation_unit.t ->
  name:string ->
  size:int ->
  arity:[`Complex] Flambda_arity.t ->
  t

val size : t -> int

(** The parameter arity of the slot's code, excluding the closure. Subkinds are
    erased, as later passes such as the reaper can change subkinds of the code
    without updating the slot. The structure of the arity is kept, as it tells
    which parameters are void. *)
val arity : t -> [`Complex] Flambda_arity.t

val size_from_arity : num_complex_params:int -> is_tupled:bool -> int

(** Number of words of header that precede each function slot in a set of
    closures. *)
val header_size : unit -> int
