(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2021 OCamlPro SAS                                    *)
(*   Copyright 2014--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** A type that has every value that is in both types. [Bottom] means that there
    is no such value. Not always the greatest lower bound, and the result need
    not be below both types: the meet of two array types can have the element
    kind of the first where it is not [compatible] with that of the second (see
    [Flambda_kind.With_subkind.meet]). *)
val meet :
  Typing_env.t ->
  Type_grammar.t ->
  Type_grammar.t ->
  (Type_grammar.t * Typing_env.t) Or_bottom.t

(** A type that has every value of either type. Not always the least upper
    bound. *)
val join :
  ?bound_name:Name.t ->
  Typing_env.Join_env.t ->
  Type_grammar.t ->
  Type_grammar.t ->
  Type_grammar.t Or_unknown.t

(* This function has a slightly different interface; it is meant to be used only
   by functions in Typing_env *)
val meet_expanded_head : Meet_env.meet_expanded_head
