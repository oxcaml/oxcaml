(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2019 OCamlPro SAS                                    *)
(*   Copyright 2014--2019 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

val simplify_apply_cont : Flambda.Apply_cont.t Simplify_common.expr_simplifier

val rebuild_apply_cont :
  args:Simple.t list ->
  rewrite_id:Apply_cont_rewrite_id.t ->
  unproven_immediate_args:Variable.Set.t ->
  Apply_cont_expr.t Simplify_common.rebuild

val refine_immediate_args :
  Downwards_acc.t -> Flambda.Apply_cont.t -> Flambda.Expr.t option
