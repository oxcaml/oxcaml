(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

module Var = Lcnf.Var

type t =
  { vars : (Simple.t * Lcnf.ty) Var.Map.t;
    ctors : Lcnf_ctor.t Var.Map.t;
    join_points : (Continuation.t * Lcnf.binder list) Var.Map.t;
    return_continuation : Continuation.t;
    return_ty : Lcnf.ty;
    exn_continuation : Exn_continuation.t;
    alloc_region : Variable.t;
    recursive_group : (Lcnf.Name.Set.t * Coercion.t) option;
    decl : Lcnf.decl option;
    dbg : Debuginfo.t
  }

let create ~return_continuation ~return_ty ~exn_handler ~alloc_region
    ~recursive_group ~decl ~dbg =
  { vars = Var.Map.empty;
    ctors = Var.Map.empty;
    join_points = Var.Map.empty;
    return_continuation;
    return_ty;
    exn_continuation = Exn_continuation.create ~exn_handler ~extra_args:[];
    alloc_region;
    recursive_group;
    decl;
    dbg
  }

let with_return env return_continuation return_ty =
  { env with return_continuation; return_ty }

let with_declaration env (decl : Lcnf.decl) ~dbg =
  { env with decl = Some decl; dbg; return_ty = decl.result }

let add_var env (binder : Lcnf.binder) simple =
  { env with vars = Var.Map.add binder.var (simple, binder.ty) env.vars }

let find_var env var =
  match Var.Map.find_opt var env.vars with
  | Some binding -> binding
  | None -> Lcnf_error.error (Unbound_variable var)

let simple_of_var env var = fst (find_var env var)

let simple_of_arg acc env (arg : Lcnf.arg) =
  match arg with
  | Var var -> simple_of_var env var
  | Erased_arg -> Lcnf_acc.erased acc

let simples_of_args acc env args = List.map (simple_of_arg acc env) args

let with_known_ctor env var (ctor : Lcnf_ctor.t) =
  if Lcnf_ctor.is_block ctor
  then { env with ctors = Var.Map.add var ctor env.ctors }
  else env

let known_ctor env var = Var.Map.find_opt var env.ctors

let add_join_point env join_point cont params =
  { env with
    join_points = Var.Map.add join_point (cont, params) env.join_points
  }

let find_join_point env join_point = Var.Map.find_opt join_point env.join_points

let return_continuation env = env.return_continuation

let return_ty env = env.return_ty

let exn_continuation env = env.exn_continuation

let alloc_region env = env.alloc_region

let recursive_group env = env.recursive_group

let decl env = env.decl

let dbg env = env.dbg
