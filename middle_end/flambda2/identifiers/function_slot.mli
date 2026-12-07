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

(** [arity] is the unarized parameter arity of the slot's code (excluding the
    closure), and [result_arity] its unarized result arity; their subkinds are
    erased. *)
val create :
  Compilation_unit.t ->
  name:string ->
  size:int ->
  arity:[`Unarized] Flambda_arity.t ->
  result_arity:[`Unarized] Flambda_arity.t ->
  t

val size : t -> int

(** The unarized parameter arity of the code bound to this slot (excluding the
    closure), with subkinds erased because the code's subkinds can change later.
    Used by JSIR for wasm_of_ocaml to determine closure types. *)
val arity : t -> [`Unarized] Flambda_arity.t

(** The unarized result arity of the code bound to this slot, with subkinds
    erased. Used by JSIR for wasm_of_ocaml to determine closure types, which
    depend on the number of values that a function returns. *)
val result_arity : t -> [`Unarized] Flambda_arity.t

(** Slot size in words for [create]: 2 or 3 in native code, and 1 for
    wasm_of_ocaml. With [header_size] 0, this puts the function slots of a set
    of closures at offsets 0, 1, 2, ... (in any order), followed by its value
    slots. *)
val size_from_arity : num_complex_params:int -> is_tupled:bool -> int

(** Words reserved by [Slot_offsets] before each function slot: 1 in native code
    (for the closure or infix header) and 0 for wasm_of_ocaml. *)
val header_size : unit -> int
