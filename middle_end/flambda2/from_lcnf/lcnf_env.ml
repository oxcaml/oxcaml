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

module L = Lcnf
module Int = Numbers.Int

type t =
  { vars : (Simple.t * L.ty) Int.Map.t;
    ctors : Lcnf_ctor.t Int.Map.t;
    join_points : (Continuation.t * L.binder list) Int.Map.t;
    return_continuation : Continuation.t;
    return_ty : L.ty;
    exn_continuation : Exn_continuation.t;
    alloc_region : Variable.t;
    recursive_group : (string list * Coercion.t) option;
    decl : L.decl option;
    dbg : Debuginfo.t
  }

let create ~return_continuation ~return_ty ~exn_handler ~alloc_region
    ~recursive_group ~decl ~dbg =
  { vars = Int.Map.empty;
    ctors = Int.Map.empty;
    join_points = Int.Map.empty;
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

let with_declaration env (decl : L.decl) ~dbg =
  { env with decl = Some decl; dbg; return_ty = decl.result }

let add_var env (binder : L.binder) simple =
  { env with vars = Int.Map.add binder.var (simple, binder.ty) env.vars }

let find_var env var =
  match Int.Map.find_opt var env.vars with
  | Some binding -> binding
  | None -> L.error "Variable %d is used before it is bound" var

let simple_of_var env var = fst (find_var env var)

let simple_of_arg globals env (arg : L.arg) =
  match arg with
  | Var var -> simple_of_var env var
  | Erased_arg -> Lcnf_globals.erased globals

let simples_of_args globals env args = List.map (simple_of_arg globals env) args

let with_known_ctor env var (ctor : Lcnf_ctor.t) =
  if Lcnf_ctor.is_block (Lcnf_ctor.layout ctor)
  then { env with ctors = Int.Map.add var ctor env.ctors }
  else env

let known_ctor env var = Int.Map.find_opt var env.ctors

let add_join_point env join_point cont params =
  { env with
    join_points = Int.Map.add join_point (cont, params) env.join_points
  }

let find_join_point env join_point = Int.Map.find_opt join_point env.join_points

let return_continuation env = env.return_continuation

let return_ty env = env.return_ty

let exn_continuation env = env.exn_continuation

let alloc_region env = env.alloc_region

let recursive_group env = env.recursive_group

let decl env = env.decl

let dbg env = env.dbg
