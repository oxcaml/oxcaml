(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                    Zesen Qian, Jane Street, London                     *)
(*                                                                        *)
(*   Copyright 2024 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Mode

val transl_locality_mode_l : (allowed * 'r) Locality.t -> Lambda.locality_mode

val transl_yielding_mode_l : (allowed * 'r) Yielding.t -> Lambda.yielding_kind

val transl_return_mode_l : (allowed * 'r) Locality.t -> Lambda.return_mode

val transl_typed_locality_mode_l :
  Typedtree.locality_mode_l -> Lambda.locality_mode

val transl_typed_locality_mode_r :
  Typedtree.locality_mode_r -> Lambda.locality_mode

val transl_ret_mode : Typedtree.return_mode -> Lambda.return_mode

val transl_modify_mode : (allowed * 'r) Locality.t -> Lambda.modify_mode

val transl_unique_barrier : Typedtree.Unique_barrier.t -> Lambda.unique_barrier

val transl_staticity_mode : Staticity.Const.t -> Lambda.staticity

(** The mode at which to allocate a box that the compiler creates implicitly for
    a value of type [ty], e.g. a float read from a flat float array or record,
    given the mode [val_mode] of that value. Boxing locally is unsound if [ty]
    crosses locality at all, e.g. [float g] for
    [type 'a g = { g : 'a @@ global } [@@unboxed]]: a local box would then be
    usable beyond its region. Those values are boxed on the heap instead. So are
    values of a type whose kind is not known exactly, e.g. an abstract type,
    because such a type may cross locality.

    [ty] is [None] if the type is not known statically, e.g. for a generic array
    read. A caller can instantiate it with a type that crosses locality, so
    those values are always boxed on the heap. *)
val safe_boxing_locality_mode :
  Env.t ->
  ty:Types.type_expr option ->
  val_mode:Lambda.locality_mode ->
  Lambda.locality_mode
