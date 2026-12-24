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

type t

val print : Format.formatter -> t -> unit

val create :
  Typing_env.t -> left_env:Typing_env.t -> right_env:Typing_env.t -> t

val target_join_env : t -> Typing_env.t

val left_join_env : t -> Typing_env.t

val right_join_env : t -> Typing_env.t

type now_joining_result = private
  | Continue of t
  | Stop

val now_joining : t -> Simple.t -> Simple.t -> now_joining_result

val already_joining : t -> Simple.t -> Simple.t -> bool
