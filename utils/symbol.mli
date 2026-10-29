(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2016 OCamlPro SAS                                    *)
(*   Copyright 2014--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-30-40-41-42"]

(** Symbols that identify statically-allocated code or data. *)

type t

(* For predefined exception identifiers. *)
val for_predef_ident : Ident.t -> t

(** To be avoided if possible. Linkage names are intended to be generated
    by this module. *)
val unsafe_create : Compilation_unit.t -> Linkage_name.t -> t

val for_name : Compilation_unit.t -> string -> t

val for_structured_mangling_path :
    compilation_unit:Compilation_unit.t ->
    path:Compilation_unit.t Structured_mangling.path ->
    t

val for_compilation_unit : Compilation_unit.t -> t

val compilation_unit : t -> Compilation_unit.t

(** The compilation unit together with the recorded location of its .cmx
    file, if any (see [Compilation_unit.Found]). *)
val found_compilation_unit : t -> Compilation_unit.Found.t

val with_found_compilation_unit : t -> Compilation_unit.Found.t -> t

val linkage_name : t -> Linkage_name.t

(** Linkage names displayed in ocamlobjinfo are formatted differently. *)
val linkage_name_for_ocamlobjinfo : t -> string

include Identifiable.S with type t := t

val is_predef_exn : t -> bool

(** Compilation unit and name in that unit.

    More precisely:

    - [as_compilation_unit_and_name (for_name unit name)] is
      [Some (unit, name)]

    - [as_compilation_unit_and_name (for_predef_ident ident)] is
      [Some (Compilation_unit.predef_exn, (Ident.name ident))]

*)
val as_compilation_unit_and_name :
  t -> (Compilation_unit.t * string) option
