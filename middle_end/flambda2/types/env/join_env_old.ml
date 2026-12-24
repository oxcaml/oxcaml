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

module TE = Typing_env

type t =
  { central_env : TE.t;
    left_join_env : TE.t;
    right_join_env : TE.t;
    already_joining : Name.Pair.Set.t;
    depth : int
  }

let print ppf
    { central_env; left_join_env; right_join_env; already_joining; depth } =
  let join_env name ppf env =
    Format.fprintf ppf "@ @[<hov 1>(%s@ %a)@]@" name TE.print env
  in
  Format.fprintf ppf
    "@[<hov 1>(@[<hov 1>(central_env@ %a)@]%a%a@ (already_joining@ %a)@ (depth \
     %d))@]"
    TE.print central_env (join_env "left_join_env") left_join_env
    (join_env "right_join_env")
    right_join_env Name.Pair.Set.print already_joining depth

let create central_env ~left_env ~right_env =
  { central_env;
    left_join_env = left_env;
    right_join_env = right_env;
    already_joining = Name.Pair.Set.empty;
    depth = 0
  }

let target_join_env t = t.central_env

let left_join_env t = t.left_join_env

let right_join_env t = t.right_join_env

type now_joining_result =
  | Continue of t
  | Stop

let already_joining_names t name1 name2 =
  Name.Pair.Set.mem (name1, name2) t.already_joining
  || Name.Pair.Set.mem (name2, name1) t.already_joining

let now_joining_names t name1 name2 =
  if already_joining_names t name1 name2
  then
    Misc.fatal_errorf "Already joining %a and %a:@ %a" Name.print name1
      Name.print name2 print t;
  let already_joining = Name.Pair.Set.add (name1, name2) t.already_joining in
  { t with already_joining }

let now_joining t simple1 simple2 =
  if t.depth >= Flambda_features.join_depth ()
  then Stop
  else
    let t =
      let const _const = t in
      Simple.pattern_match simple1 ~const ~name:(fun name1 ~coercion:_ ->
          Simple.pattern_match simple2 ~const ~name:(fun name2 ~coercion:_ ->
              now_joining_names t name1 name2))
    in
    Continue { t with depth = t.depth + 1 }

let already_joining t simple1 simple2 =
  let const _const = false in
  Simple.pattern_match simple1 ~const ~name:(fun name1 ~coercion:_ ->
      Simple.pattern_match simple2 ~const ~name:(fun name2 ~coercion:_ ->
          already_joining_names t name1 name2))
