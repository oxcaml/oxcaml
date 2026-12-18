(******************************************************************************
 *                                  OxCaml                                    *
 *                      Andrej Ivaskovic, Jane Street                         *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

open Asttypes
open Lambda
open Misc
open Typedtree
open Types
open Debuginfo.Scoped_location
open Longident

let camlinternalQuote =
  lazy
    (match
       Env.open_pers_signature "CamlinternalQuote" (Lazy.force Env.initial)
     with
    | exception Not_found ->
      fatal_errorf "Module CamlinternalQuote unavailable."
    | path, env -> path, env)

let use modname field =
  lazy
    (let _, env = Lazy.force camlinternalQuote in
     let lid =
       match unflatten (String.split_on_char '.' modname) with
       | None -> Lident field
       | Some lid -> Ldot (Location.mknoloc lid, Location.mknoloc field)
     in
     match Env.find_value_by_name_lazy lid env with
     | p, _ -> transl_value_path Loc_unknown env p
     | exception Not_found ->
       fatal_errorf "Primitive CamlinternalQuote.%s.%s not found." modname field)

(* Strings and booleans *)

let string ~loc s =
  Lconst (Const_base (Const_string (s, to_location loc, None)))

let true_ = Lconst (Const_base (Const_int 1))

let false_ = Lconst (Const_base (Const_int 0))

let transl_bool b = if b then true_ else false_

(* Lambdas that represent the option type *)

let none = Lconst (Const_base (Const_int 0))

let some ~loc x =
  Lprim (Pmakeblock (0, Immutable, All_value, alloc_heap), [x], loc)

let option ~loc opt = match opt with None -> none | Some x -> some ~loc x

let string_option ~loc s = option ~loc (Option.map (string ~loc) s)

(* Lambdas for lists and tuples *)

let nil = Lconst (Const_base (Const_int 0))

let cons ~loc hd tl =
  Lprim (Pmakeblock (0, Immutable, All_value, alloc_heap), [hd; tl], loc)

let hd ~loc l = Lprim (Pfield (0, Pointer, Reads_agree), [l], loc)

let tl ~loc l = Lprim (Pfield (1, Pointer, Reads_agree), [l], loc)

let rec mk_list ~loc list =
  match list with [] -> nil | hd :: tl -> cons ~loc hd (mk_list ~loc tl)

let pair ~loc (x, y) =
  Lprim (Pmakeblock (0, Immutable, All_value, alloc_heap), [x; y], loc)

let triple ~loc (x, y, z) =
  Lprim (Pmakeblock (0, Immutable, All_value, alloc_heap), [x; y; z], loc)

(* Let-expressions *)

let bind id def body =
  Llet
    ( Strict,
      Pvalue { raw_kind = Pgenval; nullable = Non_nullable },
      id,
      debug_uid_none,
      def,
      body )

(* Utility for loop/comprehension direction *)

let for_dir_as_bool = function Upto -> true | Downto -> false

(* Typed representation of complex lambdas *)

module rec Var : sig
  module Module : sig
    type s

    type t = s Lam.t

    val mk : lambda -> t
  end

  module Value : sig
    type s

    type t = s Lam.t

    val mk : lambda -> t
  end

  module Type_constr : sig
    type s

    type t = s Lam.t

    val mk : lambda -> t
  end

  module Type_var : sig
    type s

    type t = s Lam.t

    val mk : lambda -> t
  end
end = struct
  module Module = struct
    type s = lambda

    type t = s Lam.t

    let mk x = x
  end

  module Value = struct
    type s = lambda

    type t = s Lam.t

    let mk x = x
  end

  module Type_constr = struct
    type s = lambda

    type t = s Lam.t

    let mk x = x
  end

  module Type_var = struct
    type s = lambda

    type t = s Lam.t

    let mk x = x
  end
end

and Lam : sig
  type 'a t

  type 'a param =
    | Var_module : Var.Module.t param
    | Var_value : Var.Value.t param
    | Var_type_constr : Var.Type_constr.t param
    | Var_type_var : Var.Type_var.t param
    | Var_list : 'a param -> 'a list param

  val extract : _ t -> lambda

  val inject : lambda -> 'a t

  val func :
    loc:scoped_location ->
    'a param ->
    ('b -> lambda) ->
    Ident.t ->
    'b ->
    ('a -> 'b) t

  (** Utility function that helps generate calls to Stdlib.CamlinternalQuote for
      constructs that bind variables (such as lets and funs). These typically
      take as arguments a list of names and a function that maps a list of
      variables to an expression in which these names may occur freely. Given a
      list of identifiers [l = [v_1, ..., v_n]] (of the same kind) that appear
      in [e], produce:
      [fun t -> let v_1 = hd t and t = tl t in ... let v_n = hd t in e] *)
  val list_param_binding :
    loc:scoped_location ->
    'a param ->
    ('b -> lambda) ->
    Ident.t list ->
    'b ->
    ('a list -> 'b) t
end = struct
  type 'a t = lambda

  type 'a param =
    | Var_module : Var.Module.t param
    | Var_value : Var.Value.t param
    | Var_type_constr : Var.Type_constr.t param
    | Var_type_var : Var.Type_var.t param
    | Var_list : 'a param -> 'a list param

  let extract x = x

  let inject x = x

  let func_ ~loc _ id body =
    let param_from_name name =
      { name;
        layout = Pvalue { raw_kind = Pgenval; nullable = Non_nullable };
        debug_uid = debug_uid_none;
        attributes = { unbox_param = false };
        mode = alloc_heap
      }
    in
    lfunction
      ~kind:(Curried { nlocal = 0 })
      ~params:[param_from_name id]
      ~return:(Pvalue { raw_kind = Pgenval; nullable = Non_nullable })
      ~attr:default_function_attribute ~body ~loc ~mode:alloc_heap
      ~ret_mode:not_alloc_stack

  let func ~loc arg_sort body_lam id body =
    func_ ~loc arg_sort id (body_lam body)

  (* See comment on signature above. *)
  let list_param_binding (type a b) ~loc (arg_sort : a param)
      (body_lam : b -> lambda) idents (body : b) =
    let fun_body, t_opt =
      List.fold_right
        (fun id (body, t_opt) ->
          let new_t = Ident.create_local "t" in
          let let_t =
            match t_opt with
            | None -> body
            | Some t -> bind t (tl ~loc (Lvar new_t)) body
          in
          bind id (hd ~loc (Lvar new_t)) let_t, Some new_t)
        idents
        (body_lam body, None)
    in
    let list_arg =
      match t_opt with None -> Ident.create_local "t" | Some t -> t
    in
    func_ ~loc (Var_list arg_sort) list_arg fun_body
end

type 'a lam = 'a Lam.t

let extract = Lam.extract

let inject = Lam.inject

let inject_force x = Lam.inject (Lazy.force x)

let option_extract ~loc opt =
  match opt with None -> none | Some x -> some ~loc (extract x)

(* Environments in the context of translating quotations refer to the
 * various variables that quotations need to keep track of. *)

(* free variables referred to using [Ident.t]s throughout the code currently
 * being transl'd *)
type 'a fv_env = (Ident.t, 'a) Hashtbl.t (* maps identifiers to lambda *)

(* free variables referred to using [string]s throughout the code currently
 * being transl'd; which is used by [Var.Type_var.t] polymorphic type
 * variables *)
type 'b pv_env =
  (string, Ident.t * 'b) Hashtbl.t (* maps identifiers to lambda *)

type var_env =
  { env_vals : Var.Value.t fv_env;
    env_tys : Var.Type_constr.t fv_env;
    env_mod : Var.Module.t fv_env;
    env_poly : Var.Type_var.t pv_env
  }

let vars_env =
  { env_vals = Hashtbl.create 64;
    env_tys = Hashtbl.create 64;
    env_mod = Hashtbl.create 64;
    env_poly = Hashtbl.create 64
  }

let with_value ident val_ =
  Hashtbl.add vars_env.env_vals ident (Var.Value.mk val_)

let with_type_constr ident ty_ =
  Hashtbl.add vars_env.env_tys ident (Var.Type_constr.mk ty_)

let with_module ident mod_ =
  Hashtbl.add vars_env.env_mod ident (Var.Module.mk mod_)

let with_new_idents_values = List.iter (fun id -> with_value id (Lvar id))

let with_new_idents_types_constr =
  List.iter (fun id -> with_type_constr id (Lvar id))

let with_new_idents_modules = List.iter (fun id -> with_module id (Lvar id))

let without_value ident = Hashtbl.remove vars_env.env_vals ident

let without_type_constr ident = Hashtbl.remove vars_env.env_tys ident

let without_module ident = Hashtbl.remove vars_env.env_mod ident

let without_idents_values = List.iter without_value

let without_idents_types_constr = List.iter without_type_constr

let without_idents_modules = List.iter without_module

let with_poly_type name =
  let id = Ident.create_local name in
  Hashtbl.add vars_env.env_poly name (id, Var.Type_var.mk (Lvar id))

let with_new_idents_poly = List.iter with_poly_type

let without_poly_type name = Hashtbl.remove vars_env.env_poly name

let without_idents_poly = List.iter without_poly_type

let ident_for_poly_name name =
  let ident, _ = Hashtbl.find vars_env.env_poly name in
  ident

(* Compiling quoted expressions to lambda *)

let apply modname field loc args =
  lazy
    (let comb = use modname field in
     Lambda.Lapply
       { ap_func = Lazy.force comb;
         ap_args = args;
         ap_probe = None;
         (* These combinators build quotation AST; they never run the quoted
            code, so they can't yield *)
         ap_yielding = Unyielding;
         ap_loc = loc;
         ap_result_layout =
           Pvalue { raw_kind = Pgenval; nullable = Non_nullable };
         ap_region_close = Rc_normal;
         ap_mode = not_alloc_stack;
         ap_tailcall = Default_tailcall;
         ap_inlined = Default_inlined;
         ap_specialised = Default_specialise
       })

let apply1 modname field loc arg1 = apply modname field loc [arg1]

let apply2 modname field loc arg1 arg2 = apply modname field loc [arg1; arg2]

let apply3 modname field loc arg1 arg2 arg3 =
  apply modname field loc [arg1; arg2; arg3]

let apply4 modname field loc arg1 arg2 arg3 arg4 =
  apply modname field loc [arg1; arg2; arg3; arg4]

let apply5 modname field loc arg1 arg2 arg3 arg4 arg5 =
  apply modname field loc [arg1; arg2; arg3; arg4; arg5]

let apply6 modname field loc arg1 arg2 arg3 arg4 arg5 arg6 =
  apply modname field loc [arg1; arg2; arg3; arg4; arg5; arg6]

module Loc : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val unknown : t'

  val known :
    Debuginfo.Scoped_location.t -> string -> int -> int -> int -> int -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let unknown = use "Loc" "unknown"

  let known loc file start_line start_col end_line end_col =
    apply5 "Loc" "known" loc
      (Lconst (Const_base (Const_string (file, to_location loc, None))))
      (Lconst (Const_base (Const_int start_line)))
      (Lconst (Const_base (Const_int start_col)))
      (Lconst (Const_base (Const_int end_line)))
      (Lconst (Const_base (Const_int end_col)))
end

module Name : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val mk : Debuginfo.Scoped_location.t -> string -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let mk loc s = apply1 "Name" "mk" loc (string ~loc s)
end

module Constant : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val int : Debuginfo.Scoped_location.t -> int -> t'

  val char : Debuginfo.Scoped_location.t -> char -> t'

  val string : Debuginfo.Scoped_location.t -> string -> string option -> t'

  val float : Debuginfo.Scoped_location.t -> string -> t'

  val float32 : Debuginfo.Scoped_location.t -> string -> t'

  val int8 : Debuginfo.Scoped_location.t -> Numbers.Int8.t -> t'

  val int16 : Debuginfo.Scoped_location.t -> Numbers.Int16.t -> t'

  val int32 : Debuginfo.Scoped_location.t -> int32 -> t'

  val int64 : Debuginfo.Scoped_location.t -> int64 -> t'

  val nativeint : Debuginfo.Scoped_location.t -> Targetint.t -> t'

  val unboxed_float : Debuginfo.Scoped_location.t -> string -> t'

  val unboxed_float32 : Debuginfo.Scoped_location.t -> string -> t'

  val unboxed_int32 : Debuginfo.Scoped_location.t -> int32 -> t'

  val unboxed_int64 : Debuginfo.Scoped_location.t -> int64 -> t'

  val unboxed_nativeint : Debuginfo.Scoped_location.t -> Targetint.t -> t'

  val untagged_char : Debuginfo.Scoped_location.t -> Numbers.Int8.t -> t'

  val untagged_int : Debuginfo.Scoped_location.t -> int -> t'

  val untagged_int8 : Debuginfo.Scoped_location.t -> Numbers.Int8.t -> t'

  val untagged_int16 : Debuginfo.Scoped_location.t -> Numbers.Int16.t -> t'

  val unboxed_uint32 : Debuginfo.Scoped_location.t -> int32 -> t'

  val unboxed_uint64 : Debuginfo.Scoped_location.t -> int64 -> t'

  val unboxed_unativeint : Debuginfo.Scoped_location.t -> Targetint.t -> t'

  val untagged_uint8 : Debuginfo.Scoped_location.t -> Numbers.Int8.t -> t'

  val untagged_uint16 : Debuginfo.Scoped_location.t -> Numbers.Int16.t -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let int loc x =
    apply1 "Constant" "int" loc (Lconst (Const_base (Const_int x)))

  let char loc x =
    apply1 "Constant" "char" loc (Lconst (Const_base (Const_char x)))

  let string loc a1 a2 =
    apply2 "Constant" "string" loc
      (Lconst (Const_base (Const_string (a1, to_location loc, None))))
      (string_option ~loc a2)

  let float loc x =
    apply1 "Constant" "float" loc
      (Lconst (Const_base (Const_string (x, to_location loc, None))))

  let float32 loc x =
    apply1 "Constant" "float32" loc
      (Lconst (Const_base (Const_string (x, to_location loc, None))))

  let int8 loc x =
    apply1 "Constant" "int8" loc
      (Lconst (Const_base (Const_int (Numbers.Int8.to_int x))))

  let int16 loc x =
    apply1 "Constant" "int16" loc
      (Lconst (Const_base (Const_int (Numbers.Int16.to_int x))))

  let int32 loc x =
    apply1 "Constant" "int32" loc (Lconst (Const_base (Const_int32 x)))

  let int64 loc x =
    apply1 "Constant" "int64" loc (Lconst (Const_base (Const_int64 x)))

  let nativeint loc x =
    apply1 "Constant" "nativeint" loc (Lconst (Const_base (Const_nativeint x)))

  let unboxed_float loc x =
    apply1 "Constant" "unboxed_float" loc
      (Lconst (Const_base (Const_string (x, to_location loc, None))))

  let unboxed_float32 loc x =
    apply1 "Constant" "unboxed_float32" loc
      (Lconst (Const_base (Const_string (x, to_location loc, None))))

  let unboxed_int32 loc x =
    apply1 "Constant" "unboxed_int32" loc (Lconst (Const_base (Const_int32 x)))

  let unboxed_int64 loc x =
    apply1 "Constant" "unboxed_int64" loc (Lconst (Const_base (Const_int64 x)))

  let unboxed_nativeint loc x =
    apply1 "Constant" "unboxed_nativeint" loc
      (Lconst (Const_base (Const_nativeint x)))

  let untagged_char loc x =
    apply1 "Constant" "untagged_char" loc
      (Lconst (Const_base (Const_int (Numbers.Int8.to_int x))))

  let untagged_int loc x =
    apply1 "Constant" "untagged_int" loc (Lconst (Const_base (Const_int x)))

  let untagged_int8 loc x =
    apply1 "Constant" "untagged_int8" loc
      (Lconst (Const_base (Const_int (Numbers.Int8.to_int x))))

  let untagged_int16 loc x =
    apply1 "Constant" "untagged_int16" loc
      (Lconst (Const_base (Const_int (Numbers.Int16.to_int x))))

  let unboxed_uint32 loc x =
    apply1 "Constant" "unboxed_uint32" loc (Lconst (Const_base (Const_int32 x)))

  let unboxed_uint64 loc x =
    apply1 "Constant" "unboxed_uint64" loc (Lconst (Const_base (Const_int64 x)))

  let unboxed_unativeint loc x =
    apply1 "Constant" "unboxed_unativeint" loc
      (Lconst (Const_base (Const_nativeint x)))

  let untagged_uint8 loc x =
    apply1 "Constant" "untagged_uint8" loc
      (Lconst (Const_base (Const_int (Numbers.Int8.to_int x))))

  let untagged_uint16 loc x =
    apply1 "Constant" "untagged_uint16" loc
      (Lconst (Const_base (Const_int (Numbers.Int16.to_int x))))
end

module Modes : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val legacy : t'

  val of_string_list : Debuginfo.Scoped_location.t -> string list -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let legacy = use "Modes" "legacy"

  let of_string_list loc a1 =
    apply1 "Modes" "of_string_list" loc
      (mk_list ~loc (List.map (string ~loc) a1))
end

module Exp_attribute : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val inline : t'

  val inlined : t'

  val specialise : t'

  val specialised : t'

  val unrolled : t'

  val nontail : t'

  val tail : t'

  val poll : t'

  val loop : t'

  val tail_mod_cons : t'

  val magic_staged_modes : t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let inline = use "Exp_attribute" "inline"

  let inlined = use "Exp_attribute" "inlined"

  let specialise = use "Exp_attribute" "specialise"

  let specialised = use "Exp_attribute" "specialised"

  let unrolled = use "Exp_attribute" "unrolled"

  let nontail = use "Exp_attribute" "nontail"

  let tail = use "Exp_attribute" "tail"

  let poll = use "Exp_attribute" "poll"

  let loop = use "Exp_attribute" "loop"

  let tail_mod_cons = use "Exp_attribute" "tail_mod_cons"

  let magic_staged_modes = use "Exp_attribute" "magic_staged_modes"
end

module Vb_attribute : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val mk : Debuginfo.Scoped_location.t -> lambda -> lambda -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let mk loc name payload = apply2 "Vb_attribute" "mk" loc name payload
end

module Identifier : sig
  module Module : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val global_module :
      Debuginfo.Scoped_location.t -> Global_module.Name.t -> t'

    val toplevel_module : Debuginfo.Scoped_location.t -> string -> t'

    val dot : Debuginfo.Scoped_location.t -> t -> string -> t'

    val var : Debuginfo.Scoped_location.t -> Var.Module.t -> Loc.t -> t'
  end

  module Value : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val dot : Debuginfo.Scoped_location.t -> Module.t -> string -> t'

    val var : Debuginfo.Scoped_location.t -> Var.Value.t -> Loc.t -> t'
  end

  module Type : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val dot : Debuginfo.Scoped_location.t -> Module.t -> string -> t'

    val var : Debuginfo.Scoped_location.t -> Var.Type_constr.t -> Loc.t -> t'

    val builtin : Debuginfo.Scoped_location.t -> string -> t'
  end

  module Module_type : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val dot : Debuginfo.Scoped_location.t -> Module.t -> string -> t'
  end

  module Constructor : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val dot : Debuginfo.Scoped_location.t -> Module.t -> string -> t'

    val builtin : Debuginfo.Scoped_location.t -> string -> t'
  end

  module Field : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val dot : Debuginfo.Scoped_location.t -> Module.t -> string -> t'

    val wrap : t' -> t
  end
end = struct
  module Module = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let global_module loc a1 =
      let a1 = Global_module.Name.to_string a1 in
      apply1 "Identifier.Module" "global_module" loc (string ~loc a1)

    let toplevel_module loc a1 =
      apply1 "Identifier.Module" "global_module" loc (string ~loc a1)

    let dot loc a1 a2 =
      apply2 "Identifier.Module" "dot" loc (extract a1) (string ~loc a2)

    let var loc a1 a2 =
      apply2 "Identifier.Module" "var" loc (extract a1) (extract a2)
  end

  module Value = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let dot loc a1 a2 =
      apply2 "Identifier.Value" "dot" loc (extract a1) (string ~loc a2)

    let var loc a1 a2 =
      apply2 "Identifier.Value" "var" loc (extract a1) (extract a2)
  end

  module Type = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let dot loc a1 a2 =
      apply2 "Identifier.Type" "dot" loc (extract a1) (string ~loc a2)

    let var loc a1 a2 =
      apply2 "Identifier.Type" "var" loc (extract a1) (extract a2)

    let builtin loc a1 = apply1 "Identifier.Type" "builtin" loc (string ~loc a1)
  end

  module Module_type = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let dot loc a1 a2 =
      apply2 "Identifier.Module_type" "dot" loc (extract a1) (string ~loc a2)
  end

  module Constructor = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let dot loc a1 a2 =
      apply2 "Identifier.Constructor" "dot" loc (extract a1) (string ~loc a2)

    let builtin loc a1 =
      apply1 "Identifier.Constructor" "builtin" loc (string ~loc a1)
  end

  module Field = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let dot loc a1 a2 =
      apply2 "Identifier.Field" "dot" loc (extract a1) (string ~loc a2)
  end
end

module Label : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  module Nonoptional : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val no_label : t'

    val labelled : Debuginfo.Scoped_location.t -> string -> t'
  end

  val no_label : t'

  val labelled : Debuginfo.Scoped_location.t -> string -> t'

  val optional : Debuginfo.Scoped_location.t -> string -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  module Nonoptional = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let no_label = use "Label.Nonoptional" "no_label"

    let labelled loc a1 =
      apply1 "Label.Nonoptional" "labelled" loc (string ~loc a1)
  end

  let no_label = use "Label" "no_label"

  let labelled loc a1 = apply1 "Label" "labelled" loc (string ~loc a1)

  let optional loc a1 = apply1 "Label" "optional" loc (string ~loc a1)
end

module Module_type : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val ident : Debuginfo.Scoped_location.t -> Identifier.Module_type.t -> t'

  val of_string : Debuginfo.Scoped_location.t -> string -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let ident loc a1 = apply1 "Module_type" "ident" loc (extract a1)

  let of_string loc a1 = apply1 "Module_type" "of_string" loc (string ~loc a1)
end

module Modtype_path : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val name : Debuginfo.Scoped_location.t -> string -> t'

  val dot : Debuginfo.Scoped_location.t -> t -> string -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let name loc a1 = apply1 "Modtype_path" "name" loc (string ~loc a1)

  let dot loc a1 a2 =
    apply2 "Modtype_path" "dot" loc (extract a1) (string ~loc a2)
end

module Variant : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val of_string : Debuginfo.Scoped_location.t -> string -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let of_string loc a1 = apply1 "Variant" "of_string" loc (string ~loc a1)
end

module Constructor : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val ident : Debuginfo.Scoped_location.t -> Identifier.Constructor.t -> t'

  val of_string : Debuginfo.Scoped_location.t -> string -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let ident loc a1 = apply1 "Constructor" "ident" loc (extract a1)

  let of_string loc a1 = apply1 "Constructor" "of_string" loc (string ~loc a1)
end

module Field : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val ident : Debuginfo.Scoped_location.t -> Identifier.Field.t -> t'

  val of_string : Debuginfo.Scoped_location.t -> string -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let ident loc a1 = apply1 "Field" "ident" loc (extract a1)

  let of_string loc a1 = apply1 "Field" "of_string" loc (string ~loc a1)
end

module Method : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val of_string : Debuginfo.Scoped_location.t -> string -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let of_string loc a1 = apply1 "Method" "of_string" loc (string ~loc a1)
end

module Module : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val ident : Debuginfo.Scoped_location.t -> Identifier.Module.t -> t'

  val apply : Debuginfo.Scoped_location.t -> t -> t -> t'

  val apply_unit : Debuginfo.Scoped_location.t -> t -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let ident loc a1 = apply1 "Module" "ident" loc (extract a1)

  let apply loc a1 a2 = apply2 "Module" "apply" loc (extract a1) (extract a2)

  let apply_unit loc a1 = apply1 "Module" "apply_unit" loc (extract a1)
end

module rec Object_type : sig
  module Object_closed_flag : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val open_ : t'

    val closed : t'
  end

  module Object_field : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val inherit_ : Debuginfo.Scoped_location.t -> Type.t -> t'

    val tag : Debuginfo.Scoped_location.t -> Method.t -> Type.t -> t'
  end

  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val of_object_fields_list :
    Debuginfo.Scoped_location.t ->
    Object_field.t list ->
    Object_closed_flag.t ->
    t'
end = struct
  module Object_closed_flag = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let open_ = use "Object_type.Object_closed_flag" "open_"

    let closed = use "Object_type.Object_closed_flag" "closed"
  end

  module Object_field = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let inherit_ loc a1 =
      apply1 "Object_type.Object_field" "inherit_" loc (extract a1)

    let tag loc a1 a2 =
      apply2 "Object_type.Object_field" "tag" loc (extract a1) (extract a2)
  end

  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let of_object_fields_list loc a1 a2 =
    apply2 "Object_type" "of_object_fields_list" loc
      (mk_list ~loc (List.map extract a1))
      (extract a2)
end

and Variant_type : sig
  module Variant_form : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val fixed : t'

    val open_ : t'

    val closed : Debuginfo.Scoped_location.t -> string list -> t'
  end

  module Row_field : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val inherit_ : Debuginfo.Scoped_location.t -> Type.t -> t'

    val tag :
      Debuginfo.Scoped_location.t -> Variant.t -> bool -> Type.t list -> t'
  end

  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val of_row_fields_list :
    Debuginfo.Scoped_location.t -> Row_field.t list -> Variant_form.t -> t'
end = struct
  module Variant_form = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let fixed = use "Variant_type.Variant_form" "fixed"

    let open_ = use "Variant_type.Variant_form" "open_"

    let closed loc a1 =
      apply1 "Variant_type.Variant_form" "closed" loc
        (mk_list ~loc (List.map (string ~loc) a1))
  end

  module Row_field = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let inherit_ loc a1 =
      apply1 "Variant_type.Row_field" "inherit_" loc (extract a1)

    let tag loc a1 a2 a3 =
      apply3 "Variant_type.Row_field" "tag" loc (extract a1) (transl_bool a2)
        (mk_list ~loc (List.map extract a3))
  end

  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let of_row_fields_list loc a1 a2 =
    apply2 "Variant_type" "of_row_fields_list" loc
      (mk_list ~loc (List.map extract a1))
      (extract a2)
end

and Type : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val var : Debuginfo.Scoped_location.t -> Var.Type_var.t option -> t'

  val arrow :
    Debuginfo.Scoped_location.t -> Label.t -> t -> Modes.t -> t -> Modes.t -> t'

  val tuple :
    Debuginfo.Scoped_location.t -> (Label.Nonoptional.t * t) list -> t'

  val unboxed_tuple :
    Debuginfo.Scoped_location.t -> (Label.Nonoptional.t * t) list -> t'

  val constr : Debuginfo.Scoped_location.t -> Identifier.Type.t -> t list -> t'

  val object_ : Debuginfo.Scoped_location.t -> Object_type.t -> t'

  val alias : Debuginfo.Scoped_location.t -> t -> Var.Type_var.t -> t'

  val variant : Debuginfo.Scoped_location.t -> Variant_type.t -> t'

  val poly :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t list ->
    (Var.Type_var.t list -> t) lam ->
    t'

  val package :
    Debuginfo.Scoped_location.t ->
    Module_type.t ->
    (Modtype_path.t * t) list ->
    t'

  val quote : Debuginfo.Scoped_location.t -> t -> t'

  val call_pos : t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let var loc a1 = apply1 "Type" "var" loc (option ~loc (Option.map extract a1))

  let arrow loc a1 a2 a3 a4 a5 =
    apply5 "Type" "arrow" loc (extract a1) (extract a2) (extract a3)
      (extract a4) (extract a5)

  let tuple loc a1 =
    apply1 "Type" "tuple" loc
      (mk_list ~loc
         (List.map (fun (lbl, ty) -> pair ~loc (extract lbl, extract ty)) a1))

  let unboxed_tuple loc a1 =
    apply1 "Type" "unboxed_tuple" loc
      (mk_list ~loc
         (List.map (fun (lbl, ty) -> pair ~loc (extract lbl, extract ty)) a1))

  let constr loc a1 a2 =
    apply2 "Type" "constr" loc (extract a1) (mk_list ~loc (List.map extract a2))

  let object_ loc a1 = apply1 "Type" "object_" loc (extract a1)

  let alias loc a1 a2 = apply2 "Type" "alias" loc (extract a1) (extract a2)

  let variant loc a1 = apply1 "Type" "variant" loc (extract a1)

  let poly loc a1 a2 a3 =
    apply3 "Type" "poly" loc (extract a1)
      (mk_list ~loc (List.map extract a2))
      (extract a3)

  let package loc a1 a2 =
    apply2 "Type" "package" loc (extract a1)
      (mk_list ~loc
         (List.map (fun (frag, ty) -> pair ~loc (extract frag, extract ty)) a2))

  let quote loc a1 = apply1 "Type" "quote" loc (extract a1)

  let call_pos = use "Type" "call_pos"
end

module Pat : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val any : t'

  val var : Debuginfo.Scoped_location.t -> Var.Value.t -> t'

  val alias : Debuginfo.Scoped_location.t -> t -> Var.Value.t -> t'

  val constant : Debuginfo.Scoped_location.t -> Constant.t -> t'

  val unboxed_unit : t'

  val unboxed_bool : Debuginfo.Scoped_location.t -> bool -> t'

  val tuple :
    Debuginfo.Scoped_location.t -> (Label.Nonoptional.t * t) list -> t'

  val unboxed_tuple :
    Debuginfo.Scoped_location.t -> (Label.Nonoptional.t * t) list -> t'

  val construct : Debuginfo.Scoped_location.t -> Constructor.t -> t option -> t'

  val variant : Debuginfo.Scoped_location.t -> Variant.t -> t option -> t'

  val record : Debuginfo.Scoped_location.t -> (Field.t * t) list -> bool -> t'

  val unboxed_record :
    Debuginfo.Scoped_location.t -> (Field.t * t) list -> bool -> t'

  val array : Debuginfo.Scoped_location.t -> t list -> t'

  val or_ : Debuginfo.Scoped_location.t -> t -> t -> t'

  val addr : Debuginfo.Scoped_location.t -> t -> bool -> t'

  val deref : Debuginfo.Scoped_location.t -> t -> t'

  val alias_deref : Debuginfo.Scoped_location.t -> t -> Var.Value.t -> t'

  val lazy_ : Debuginfo.Scoped_location.t -> t -> t'

  val any_module : t'

  val unpack : Debuginfo.Scoped_location.t -> Var.Module.t -> t'

  val exception_ : Debuginfo.Scoped_location.t -> t -> t'

  val constraint_ : Debuginfo.Scoped_location.t -> t -> Type.t -> Modes.t -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let any = use "Pat" "any"

  let var loc a1 = apply1 "Pat" "var" loc (extract a1)

  let alias loc a1 a2 = apply2 "Pat" "alias" loc (extract a1) (extract a2)

  let constant loc a1 = apply1 "Pat" "constant" loc (extract a1)

  let unboxed_unit = use "Pat" "unboxed_unit"

  let unboxed_bool loc a1 = apply1 "Pat" "unboxed_bool" loc (transl_bool a1)

  let tuple loc a1 =
    apply1 "Pat" "tuple" loc
      (mk_list ~loc
         (List.map (fun (lbl, ty) -> pair ~loc (extract lbl, extract ty)) a1))

  let unboxed_tuple loc a1 =
    apply1 "Pat" "unboxed_tuple" loc
      (mk_list ~loc
         (List.map (fun (lbl, ty) -> pair ~loc (extract lbl, extract ty)) a1))

  let construct loc a1 a2 =
    apply2 "Pat" "construct" loc (extract a1) (option_extract ~loc a2)

  let variant loc a1 a2 =
    apply2 "Pat" "variant" loc (extract a1) (option_extract ~loc a2)

  let record loc a1 a2 =
    apply2 "Pat" "record" loc
      (mk_list ~loc
         (List.map (fun (f, ty) -> pair ~loc (extract f, extract ty)) a1))
      (transl_bool a2)

  let unboxed_record loc a1 a2 =
    apply2 "Pat" "unboxed_record" loc
      (mk_list ~loc
         (List.map (fun (f, ty) -> pair ~loc (extract f, extract ty)) a1))
      (transl_bool a2)

  let array loc a1 =
    apply1 "Pat" "array" loc (mk_list ~loc (List.map extract a1))

  let or_ loc a1 a2 = apply2 "Pat" "or_" loc (extract a1) (extract a2)

  let addr loc a1 a2 = apply2 "Pat" "addr" loc (extract a1) (transl_bool a2)

  let deref loc a1 = apply1 "Pat" "deref" loc (extract a1)

  let alias_deref loc a1 a2 =
    apply2 "Pat" "alias_deref" loc (extract a1) (extract a2)

  let lazy_ loc a1 = apply1 "Pat" "lazy_" loc (extract a1)

  let any_module = use "Pat" "any_module"

  let unpack loc a1 = apply1 "Pat" "unpack" loc (extract a1)

  let exception_ loc a1 = apply1 "Pat" "exception_" loc (extract a1)

  let constraint_ loc a1 a2 a3 =
    apply3 "Pat" "constraint_" loc (extract a1) (extract a2) (extract a3)
end

module rec Case : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val nonbinding : Debuginfo.Scoped_location.t -> Loc.t -> Pat.t -> Exp.t -> t'

  val simple :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t ->
    (Var.Value.t -> Exp.t) lam ->
    t'

  val pattern :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t list ->
    Name.t list ->
    (Var.Value.t list -> (Var.Module.t list -> Pat.t * Exp.t) lam) lam ->
    t'

  val guarded :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t list ->
    Name.t list ->
    (Var.Value.t list -> (Var.Module.t list -> Pat.t * Exp.t * Exp.t) lam) lam ->
    t'

  val refutation :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t list ->
    Name.t list ->
    (Var.Value.t list -> (Var.Module.t list -> Pat.t) lam) lam ->
    t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let nonbinding loc a1 a2 a3 =
    apply3 "Case" "nonbinding" loc (extract a1) (extract a2) (extract a3)

  let simple loc a1 a2 a3 =
    apply3 "Case" "simple" loc (extract a1) (extract a2) (extract a3)

  let pattern loc a1 a2 a3 a4 =
    apply4 "Case" "pattern" loc (extract a1)
      (mk_list ~loc (List.map extract a2))
      (mk_list ~loc (List.map extract a3))
      (extract a4)

  let guarded loc a1 a2 a3 a4 =
    apply4 "Case" "guarded" loc (extract a1)
      (mk_list ~loc (List.map extract a2))
      (mk_list ~loc (List.map extract a3))
      (extract a4)

  let refutation loc a1 a2 a3 a4 =
    apply4 "Case" "refutation" loc (extract a1)
      (mk_list ~loc (List.map extract a2))
      (mk_list ~loc (List.map extract a3))
      (extract a4)
end

and Type_constraint : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val constraint_ : Debuginfo.Scoped_location.t -> Type.t -> Modes.t -> t'

  val coercion : Debuginfo.Scoped_location.t -> Type.t option -> Type.t -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let constraint_ loc a1 a2 =
    apply2 "Type_constraint" "constraint_" loc (extract a1) (extract a2)

  let coercion loc a1 a2 =
    apply2 "Type_constraint" "coercion" loc
      (option ~loc (Option.map extract a1))
      (extract a2)
end

and Function : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val body :
    Debuginfo.Scoped_location.t -> Exp.t -> Type_constraint.t option -> t'

  val cases :
    Debuginfo.Scoped_location.t -> Case.t list -> Type_constraint.t option -> t'

  val param :
    Debuginfo.Scoped_location.t ->
    Label.t ->
    Exp.t option ->
    Loc.t ->
    Name.t list ->
    (Var.Value.t list -> Pat.t * t) lam ->
    t'

  val param_module_nonbinding :
    Debuginfo.Scoped_location.t -> Label.t -> Loc.t -> Pat.t -> t -> t'

  val param_module :
    Debuginfo.Scoped_location.t ->
    Label.t ->
    Loc.t ->
    Name.t ->
    (Var.Module.t -> Pat.t * t) lam ->
    t'

  val newtype :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t ->
    (Var.Type_constr.t -> t) lam ->
    t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let body loc a1 a2 =
    apply2 "Function" "body" loc (extract a1)
      (option ~loc (Option.map extract a2))

  let cases loc a1 a2 =
    apply2 "Function" "cases" loc
      (mk_list ~loc (List.map extract a1))
      (option ~loc (Option.map extract a2))

  let param loc a1 a2 a3 a4 a5 =
    apply5 "Function" "param" loc (extract a1)
      (option ~loc (Option.map extract a2))
      (extract a3)
      (mk_list ~loc (List.map extract a4))
      (extract a5)

  let param_module_nonbinding loc a1 a2 a3 a4 =
    apply4 "Function" "param_module_nonbinding" loc (extract a1) (extract a2)
      (extract a3) (extract a4)

  let param_module loc a1 a2 a3 a4 =
    apply4 "Function" "param_module" loc (extract a1) (extract a2) (extract a3)
      (extract a4)

  let newtype loc a1 a2 a3 =
    apply3 "Function" "newtype" loc (extract a1) (extract a2) (extract a3)
end

and Comprehension : sig
  module Iterator : sig
    type s

    type t' = s lazy_t

    type t = s lam

    val wrap : t' -> t

    val range :
      Debuginfo.Scoped_location.t -> Var.Value.t -> Exp.t -> Exp.t -> bool -> t'

    val in_ :
      Debuginfo.Scoped_location.t ->
      Loc.t ->
      Var.Value.t list ->
      Pat.t ->
      Exp.t ->
      t'
  end

  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val body : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val when_ : Debuginfo.Scoped_location.t -> Exp.t -> t -> t'

  val for_ :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t list ->
    (Var.Value.t list -> Iterator.t list * t) lam ->
    t'
end = struct
  module Iterator = struct
    type s = lambda

    type t' = s lazy_t

    type t = s lam

    let wrap = inject_force

    let range loc a1 a2 a3 a4 =
      apply4 "Comprehension.Iterator" "range" loc (extract a1) (extract a2)
        (extract a3) (transl_bool a4)

    let in_ loc a1 a2 a3 a4 =
      apply4 "Comprehension.Iterator" "in_" loc (extract a1)
        (mk_list ~loc (List.map extract a2))
        (extract a3) (extract a4)
  end

  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let body loc a1 = apply1 "Comprehension" "body" loc (extract a1)

  let when_ loc a1 a2 =
    apply2 "Comprehension" "when_" loc (extract a1) (extract a2)

  let for_ loc a1 a2 a3 =
    apply3 "Comprehension" "for_" loc (extract a1)
      (mk_list ~loc (List.map extract a2))
      (extract a3)
end

and Exp_desc : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val ident : Debuginfo.Scoped_location.t -> Identifier.Value.t -> t'

  val constant : Debuginfo.Scoped_location.t -> Constant.t -> t'

  val let_rec_simple :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    (Name.t * Type.t option * Vb_attribute.t list) list ->
    (Var.Value.t list -> Exp.t list * Exp.t) lam ->
    t'

  val let_ :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t list ->
    Name.t list ->
    Exp.t list ->
    Vb_attribute.t list list ->
    (Var.Value.t list -> (Var.Module.t list -> Pat.t * Exp.t) lam) lam ->
    t'

  val function_ : Debuginfo.Scoped_location.t -> Function.t -> t'

  val apply :
    Debuginfo.Scoped_location.t -> Exp.t -> (Label.t * Exp.t) list -> t'

  val match_ : Debuginfo.Scoped_location.t -> Exp.t -> Case.t list -> t'

  val try_ : Debuginfo.Scoped_location.t -> Exp.t -> Case.t list -> t'

  val unboxed_unit : t'

  val unboxed_bool : Debuginfo.Scoped_location.t -> bool -> t'

  val tuple :
    Debuginfo.Scoped_location.t -> (Label.Nonoptional.t * Exp.t) list -> t'

  val construct :
    Debuginfo.Scoped_location.t -> Constructor.t -> Exp.t option -> t'

  val variant : Debuginfo.Scoped_location.t -> Variant.t -> Exp.t option -> t'

  val record :
    Debuginfo.Scoped_location.t -> (Field.t * Exp.t) list -> Exp.t option -> t'

  val field : Debuginfo.Scoped_location.t -> Exp.t -> Field.t -> t'

  val setfield : Debuginfo.Scoped_location.t -> Exp.t -> Field.t -> Exp.t -> t'

  val array : Debuginfo.Scoped_location.t -> Exp.t list -> t'

  val ifthenelse :
    Debuginfo.Scoped_location.t -> Exp.t -> Exp.t -> Exp.t option -> t'

  val sequence : Debuginfo.Scoped_location.t -> Exp.t -> Exp.t -> t'

  val while_ : Debuginfo.Scoped_location.t -> Exp.t -> Exp.t -> t'

  val for_simple :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t ->
    Exp.t ->
    Exp.t ->
    bool ->
    (Var.Value.t -> Exp.t) lam ->
    t'

  val send : Debuginfo.Scoped_location.t -> Exp.t -> Method.t -> t'

  val assert_ : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val lazy_ : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val letmodule_nonbinding :
    Debuginfo.Scoped_location.t -> Module.t -> Exp.t -> t'

  val letmodule :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t ->
    Module.t ->
    (Var.Module.t -> Exp.t) lam ->
    t'

  val constraint_ :
    Debuginfo.Scoped_location.t -> Exp.t -> Type_constraint.t -> t'

  val new_ : Debuginfo.Scoped_location.t -> Identifier.Value.t -> t'

  val pack : Debuginfo.Scoped_location.t -> Module.t -> t'

  val unreachable : t'

  val src_pos : t'

  val stack : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val borrow : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val extension_constructor : Debuginfo.Scoped_location.t -> Name.t -> t'

  val let_exception : Debuginfo.Scoped_location.t -> Name.t -> Exp.t -> t'

  val let_op :
    Debuginfo.Scoped_location.t ->
    Identifier.Value.t list ->
    Exp.t list ->
    Case.t ->
    t'

  val let_open :
    Debuginfo.Scoped_location.t -> Identifier.Module.t -> Exp.t -> t'

  val exclave : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val assume_safe : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val proven_safe : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val list_comprehension : Debuginfo.Scoped_location.t -> Comprehension.t -> t'

  val array_comprehension : Debuginfo.Scoped_location.t -> Comprehension.t -> t'

  val immutable_array_comprehension :
    Debuginfo.Scoped_location.t -> Comprehension.t -> t'

  val unboxed_tuple :
    Debuginfo.Scoped_location.t -> (Label.Nonoptional.t * Exp.t) list -> t'

  val unboxed_record_product :
    Debuginfo.Scoped_location.t -> (Field.t * Exp.t) list -> Exp.t option -> t'

  val unboxed_field : Debuginfo.Scoped_location.t -> Exp.t -> Field.t -> t'

  val quote : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val splice : Debuginfo.Scoped_location.t -> Exp.t -> t'

  val unquote : Debuginfo.Scoped_location.t -> Code.t -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let ident loc a1 = apply1 "Exp_desc" "ident" loc (extract a1)

  let constant loc a1 = apply1 "Exp_desc" "constant" loc (extract a1)

  let let_rec_simple loc a1 a2 a3 =
    apply3 "Exp_desc" "let_rec_simple" loc (extract a1)
      (mk_list ~loc
         (List.map
            (fun (name, typ, attrs) ->
              triple ~loc
                ( extract name,
                  option ~loc (Option.map extract typ),
                  mk_list ~loc (List.map extract attrs) ))
            a2))
      (extract a3)

  let let_ loc a1 a2 a3 a4 a5 a6 =
    apply6 "Exp_desc" "let_" loc (extract a1)
      (mk_list ~loc (List.map extract a2))
      (mk_list ~loc (List.map extract a3))
      (mk_list ~loc (List.map extract a4))
      (mk_list ~loc
         (List.map (fun attrs -> mk_list ~loc (List.map extract attrs)) a5))
      (extract a6)

  let function_ loc a1 = apply1 "Exp_desc" "function_" loc (extract a1)

  let apply loc a1 a2 =
    apply2 "Exp_desc" "apply" loc (extract a1)
      (mk_list ~loc
         (List.map (fun (lab, e) -> pair ~loc (extract lab, extract e)) a2))

  let match_ loc a1 a2 =
    apply2 "Exp_desc" "match_" loc (extract a1)
      (mk_list ~loc (List.map extract a2))

  let try_ loc a1 a2 =
    apply2 "Exp_desc" "try_" loc (extract a1)
      (mk_list ~loc (List.map extract a2))

  let unboxed_unit = use "Exp_desc" "unboxed_unit"

  let unboxed_bool loc a1 =
    apply1 "Exp_desc" "unboxed_bool" loc (transl_bool a1)

  let tuple loc a1 =
    apply1 "Exp_desc" "tuple" loc
      (mk_list ~loc
         (List.map (fun (l, e) -> pair ~loc (extract l, extract e)) a1))

  let construct loc a1 a2 =
    apply2 "Exp_desc" "construct" loc (extract a1)
      (option ~loc (Option.map extract a2))

  let variant loc a1 a2 =
    apply2 "Exp_desc" "variant" loc (extract a1)
      (option ~loc (Option.map extract a2))

  let record loc a1 a2 =
    apply2 "Exp_desc" "record" loc
      (mk_list ~loc
         (List.map (fun (f, e) -> pair ~loc (extract f, extract e)) a1))
      (option ~loc (Option.map extract a2))

  let field loc a1 a2 = apply2 "Exp_desc" "field" loc (extract a1) (extract a2)

  let setfield loc a1 a2 a3 =
    apply3 "Exp_desc" "setfield" loc (extract a1) (extract a2) (extract a3)

  let array loc a1 =
    apply1 "Exp_desc" "array" loc (mk_list ~loc (List.map extract a1))

  let ifthenelse loc a1 a2 a3 =
    apply3 "Exp_desc" "ifthenelse" loc (extract a1) (extract a2)
      (option ~loc (Option.map extract a3))

  let sequence loc a1 a2 =
    apply2 "Exp_desc" "sequence" loc (extract a1) (extract a2)

  let while_ loc a1 a2 =
    apply2 "Exp_desc" "while_" loc (extract a1) (extract a2)

  let for_simple loc a1 a2 a3 a4 a5 a6 =
    apply6 "Exp_desc" "for_simple" loc (extract a1) (extract a2) (extract a3)
      (extract a4) (transl_bool a5) (extract a6)

  let send loc a1 a2 = apply2 "Exp_desc" "send" loc (extract a1) (extract a2)

  let assert_ loc a1 = apply1 "Exp_desc" "assert_" loc (extract a1)

  let lazy_ loc a1 = apply1 "Exp_desc" "lazy_" loc (extract a1)

  let letmodule_nonbinding loc a1 a2 =
    apply2 "Exp_desc" "letmodule_nonbinding" loc (extract a1) (extract a2)

  let letmodule loc a1 a2 a3 a4 =
    apply4 "Exp_desc" "letmodule" loc (extract a1) (extract a2) (extract a3)
      (extract a4)

  let constraint_ loc a1 a2 =
    apply2 "Exp_desc" "constraint_" loc (extract a1) (extract a2)

  let new_ loc a1 = apply1 "Exp_desc" "new_" loc (extract a1)

  let pack loc a1 = apply1 "Exp_desc" "pack" loc (extract a1)

  let unreachable = use "Exp_desc" "unreachable"

  let src_pos = use "Exp_desc" "src_pos"

  let stack loc a1 = apply1 "Exp_desc" "stack" loc (extract a1)

  let borrow loc a1 = apply1 "Exp_desc" "borrow" loc (extract a1)

  let extension_constructor loc a1 =
    apply1 "Exp_desc" "extension_constructor" loc (extract a1)

  let let_exception loc a1 a2 =
    apply2 "Exp_desc" "let_exception" loc (extract a1) (extract a2)

  let let_op loc a1 a2 a3 =
    apply3 "Exp_desc" "let_op" loc
      (mk_list ~loc (List.map extract a1))
      (mk_list ~loc (List.map extract a2))
      (extract a3)

  let let_open loc a1 a2 =
    apply2 "Exp_desc" "let_open" loc (extract a1) (extract a2)

  let exclave loc a1 = apply1 "Exp_desc" "exclave" loc (extract a1)

  let assume_safe loc a1 = apply1 "Exp_desc" "assume_safe" loc (extract a1)

  let proven_safe loc a1 = apply1 "Exp_desc" "proven_safe" loc (extract a1)

  let list_comprehension loc a1 =
    apply1 "Exp_desc" "list_comprehension" loc (extract a1)

  let array_comprehension loc a1 =
    apply1 "Exp_desc" "array_comprehension" loc (extract a1)

  let immutable_array_comprehension loc a1 =
    apply1 "Exp_desc" "immutable_array_comprehension" loc (extract a1)

  let unboxed_tuple loc a1 =
    apply1 "Exp_desc" "unboxed_tuple" loc
      (mk_list ~loc
         (List.map (fun (l, e) -> pair ~loc (extract l, extract e)) a1))

  let unboxed_record_product loc a1 a2 =
    apply2 "Exp_desc" "unboxed_record_product" loc
      (mk_list ~loc
         (List.map (fun (f, e) -> pair ~loc (extract f, extract e)) a1))
      (option ~loc (Option.map extract a2))

  let unboxed_field loc a1 a2 =
    apply2 "Exp_desc" "unboxed_field" loc (extract a1) (extract a2)

  let quote loc a1 = apply1 "Exp_desc" "quote" loc (extract a1)

  let splice loc a1 = apply1 "Exp_desc" "splice" loc (extract a1)

  let unquote loc a1 = apply1 "Exp_desc" "unquote" loc (extract a1)
end

and Exp : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val mk :
    Debuginfo.Scoped_location.t -> Exp_desc.t -> Exp_attribute.t list -> t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let mk loc a1 a2 =
    apply2 "Exp" "mk" loc (extract a1) (mk_list ~loc (List.map extract a2))
end

and Code : sig
  type s

  type t' = s lazy_t

  type t = s lam

  val wrap : t' -> t

  val inject : lambda -> t

  val of_exp : Debuginfo.Scoped_location.t -> Loc.t -> Exp.t -> t'

  val of_exp_with_type_vars :
    Debuginfo.Scoped_location.t ->
    Loc.t ->
    Name.t list ->
    (Var.Type_var.t list -> Exp.t) lam ->
    t'
end = struct
  type s = lambda

  type t' = s lazy_t

  type t = s lam

  let wrap = inject_force

  let inject = inject

  let of_exp loc a1 a2 = apply2 "Code" "of_exp" loc (extract a1) (extract a2)

  let of_exp_with_type_vars loc a1 a2 a3 =
    apply3 "Code" "of_exp_with_type_vars" loc (extract a1)
      (mk_list ~loc (List.map extract a2))
      (extract a3)
end

let mk_exp_noattr loc desc = Exp.mk loc desc [] |> Exp.wrap

let name_of_ident loc id = Name.mk loc (Ident.name id) |> Name.wrap

let quote_attributes e =
  let quoted_attr (attr : Typedtree.attribute) =
    (match attr.attr_name.txt with
      | "inline" -> Exp_attribute.inline
      | "inlined" -> Exp_attribute.inlined
      | "specialise" -> Exp_attribute.specialise
      | "specialised" -> Exp_attribute.specialised
      | "unrolled" -> Exp_attribute.unrolled
      | "nontail" -> Exp_attribute.nontail
      | "tail" -> Exp_attribute.tail
      | "poll" -> Exp_attribute.poll
      | "loop" -> Exp_attribute.loop
      | "tail_mod_cons" -> Exp_attribute.tail_mod_cons
      | "magic_staged_modes" -> Exp_attribute.magic_staged_modes
      | s ->
        fatal_errorf "Translquote (at %a): unknown attribute %s"
          Location.print_loc attr.attr_name.loc s)
    |> Exp_attribute.wrap
  in
  (* The attribute marking an eta-expansion synthesized by the type checker
     only guides the translation to Lambda; it has no place in the quoted
     code. *)
  let attributes =
    List.filter
      (fun (attr : Typedtree.attribute) ->
        not (Builtin_attributes.has_eta_expansion_attribute [attr]))
      e.exp_attributes
  in
  List.map quoted_attr attributes

let translattribute_actions =
  List.map
    (fun name -> name, Builtin_attributes.Return)
    [ "inline";
      "specialise";
      "local";
      "loop";
      "tail_mod_cons";
      "poll";
      "opaque";
      "cold";
      "unboxable";
      "regalloc";
      "regalloc_param";
      "zero_alloc" ]

let extract_attr_payload (attr : Parsetree.attribute) =
  match attr.attr_payload with
  | PStr [] -> None
  | PStr
      [ { pstr_desc =
            Pstr_eval
              ({ pexp_desc = Pexp_ident { txt = Longident.Lident s; _ }; _ }, _);
          _
        } ] ->
    Some s
  | _ -> None

let quote_vb_attributes loc (attrs : Typedtree.attributes) =
  let relevant =
    Builtin_attributes.select_attributes translattribute_actions attrs
  in
  List.map
    (fun (attr : Parsetree.attribute) ->
      let name = attr.attr_name.txt in
      if name = "zero_alloc"
      then
        Builtin_attributes.mark_zero_alloc_attribute_checked name
          attr.attr_name.loc;
      let payload = extract_attr_payload attr in
      Vb_attribute.mk loc (string ~loc name) (string_option ~loc payload)
      |> Vb_attribute.wrap)
    relevant

let quote_constant loc (const : Typedtree.constant) =
  (match const with
    | Const_int x -> Constant.int loc x
    | Const_char x -> Constant.char loc x
    | Const_string (x, _, lopt) -> Constant.string loc x lopt
    | Const_float x -> Constant.float loc x
    | Const_float32 x -> Constant.float32 loc x
    | Const_int8 x -> Constant.int8 loc x
    | Const_int16 x -> Constant.int16 loc x
    | Const_int32 x -> Constant.int32 loc x
    | Const_int64 x -> Constant.int64 loc x
    | Const_nativeint x -> Constant.nativeint loc x
    | Const_unboxed_float x -> Constant.unboxed_float loc x
    | Const_unboxed_float32 x -> Constant.unboxed_float32 loc x
    | Const_unboxed_int32 x -> Constant.unboxed_int32 loc x
    | Const_unboxed_int64 x -> Constant.unboxed_int64 loc x
    | Const_unboxed_nativeint x -> Constant.unboxed_nativeint loc x
    | Const_untagged_char x -> Constant.untagged_char loc x
    | Const_untagged_int x -> Constant.untagged_int loc x
    | Const_untagged_int8 x -> Constant.untagged_int8 loc x
    | Const_untagged_int16 x -> Constant.untagged_int16 loc x
    | Const_unboxed_uint32 x -> Constant.unboxed_uint32 loc x
    | Const_unboxed_uint64 x -> Constant.unboxed_uint64 loc x
    | Const_unboxed_unativeint x -> Constant.unboxed_unativeint loc x
    | Const_untagged_uint8 x -> Constant.untagged_uint8 loc x
    | Const_untagged_uint16 x -> Constant.untagged_uint16 loc x)
  |> Constant.wrap

let quote_loc loc =
  match loc with
  | Loc_unknown -> Loc.wrap Loc.unknown
  | Loc_known { loc; scopes } ->
    Loc.wrap
      (Loc.known (of_location ~scopes loc) loc.loc_start.pos_fname
         loc.loc_start.pos_lnum loc.loc_start.pos_cnum loc.loc_end.pos_lnum
         loc.loc_end.pos_cnum)

let quote_name loc str = Name.mk loc str |> Name.wrap

let quote_method loc (meth : Typedtree.meth) =
  let name =
    match meth with
    | Tmeth_name name -> name
    | Tmeth_val id -> Ident.name id
    | Tmeth_ancestor (id, path) -> Path.name path ^ "#" ^ Ident.name id
  in
  Method.of_string loc name |> Method.wrap

let quote_arg_label loc = function
  | Labelled s -> Label.wrap (Label.labelled loc s)
  | Optional s -> Label.wrap (Label.optional loc s)
  | Nolabel -> Label.wrap Label.no_label
  | _ ->
    fatal_errorf
      "Translquote [at %a]: no support for any types of labels other than \
       Labelled, Nolabel and Optional"
      Location.print_loc (to_location loc)

let module_for_path_opt loc env path =
  Env.add_required_global_for_quote (to_location loc) path env;
  let rec go path =
    match path with
    | Path.Pident id ->
      (match Hashtbl.find_opt vars_env.env_mod id with
        | Some m -> Identifier.Module.var loc m (quote_loc loc)
        | None -> (
          match Ident.to_global id with
          | Some global -> Identifier.Module.global_module loc global
          | None ->
            (* We must be in a [Toplevel_lock_for_directive] if we are quoting
             a non-global module. *)
            Ident.name id |> Identifier.Module.toplevel_module loc))
      |> Identifier.Module.wrap |> Option.some
    | Path.Pdot (p, s) ->
      go p
      |> Option.map (fun m ->
          Identifier.Module.dot loc m s |> Identifier.Module.wrap)
    | _ -> None
  in
  go path

let module_type_for_path_opt loc env = function
  | Path.Pident id ->
    Module_type.of_string loc (Ident.name id) |> Module_type.wrap |> Option.some
  | Path.Pdot (p, s) ->
    module_for_path_opt loc env p
    |> Option.map (fun m ->
        Module_type.ident loc
          (Identifier.Module_type.dot loc m s |> Identifier.Module_type.wrap)
        |> Module_type.wrap)
  | _ -> None

let type_for_path_opt loc env = function
  | Path.Pident id ->
    (match Hashtbl.find_opt vars_env.env_tys id with
      | Some t -> Identifier.Type.var loc t (quote_loc loc) |> Option.some
      | None ->
        (* CR-someday jbachurski: I am fairly sure we can retire this check as
           it is redundant with what the environment already does. However,
           we can keep it if it does not get in the way. *)
        let name = Ident.name id in
        if
          List.exists
            (fun (name', _) -> String.equal name name')
            Predef.builtin_type_constrs
        then Some (Identifier.Type.builtin loc name)
        else None)
    |> Option.map Identifier.Type.wrap
  | Path.Pdot (p, s) ->
    module_for_path_opt loc env p
    |> Option.map (fun m -> Identifier.Type.dot loc m s |> Identifier.Type.wrap)
  | _ -> None

let value_for_path_opt loc env = function
  | Path.Pdot (p, s) ->
    module_for_path_opt loc env p
    |> Option.map (fun m ->
        Identifier.Value.dot loc m s |> Identifier.Value.wrap)
  | _ -> None

let try_path kind path_for_kind_opt loc env path =
  match path_for_kind_opt loc env path with
  | Some x -> x
  | None ->
    fatal_errorf
      "Translquote [at %a]: cannot quote %s %s - this is either unsupported or \
       a bug"
      Location.print_loc (to_location loc) kind (Path.name path)

let module_for_path loc env path =
  try_path "module" module_for_path_opt loc env path

let module_type_for_path loc env path =
  try_path "module" module_type_for_path_opt loc env path

let type_for_path loc env path = try_path "type" type_for_path_opt loc env path

let quote_value_ident_path loc env path =
  match value_for_path_opt loc env path with
  | Some ident_val -> ident_val
  | None -> (
    match path with
    | Path.Pident id ->
      if Hashtbl.mem vars_env.env_vals id
      then
        Identifier.Value.var loc (Var.Value.mk (Lvar id)) (quote_loc loc)
        |> Identifier.Value.wrap
      else
        fatal_errorf "Translquote [at %a]: cannot quote free variable %a"
          Location.print_loc (to_location loc) Ident.print id
    | Path.Pdot _ | Path.Papply _ | Path.Pextra_ty _ ->
      fatal_errorf "Translquote [at %a]: no global path for identifier %a"
        Location.print_loc (to_location loc)
        (Format_doc.compat Path.print)
        path)

let quote_value_ident_path_as_exp loc env path =
  Exp_desc.ident loc (quote_value_ident_path loc env path)

let type_path env ty =
  let desc = Types.get_desc (Ctype.expand_head_opt env ty) in
  match desc with Tconstr (p, _, _) -> Some p | _ -> None

let type_constr_for_path loc env path arity =
  Type.constr loc
    (type_for_path loc env path)
    (List.init arity (fun _ -> Type.var loc None |> Type.wrap))
  |> Type.wrap

let quote_record_field loc env (lbl_desc : _ Data_types.gen_label_description) =
  match type_path env lbl_desc.lbl_res with
  | None ->
    fatal_errorf "Translquote [at %a]: no global path for record field"
      Location.print_loc (to_location loc)
  | Some (Path.Pident _) -> Field.of_string loc lbl_desc.lbl_name |> Field.wrap
  | Some (Path.Pdot (p, _)) ->
    Field.ident loc
      (Identifier.Field.dot loc (module_for_path loc env p) lbl_desc.lbl_name
      |> Identifier.Field.wrap)
    |> Field.wrap
  | _ ->
    fatal_errorf "Translquote [at %a]: unsupported constructor type detected."
      Location.print_loc (to_location loc)

let quote_constructor loc env (constr : Data_types.constructor_description) =
  let local id = Constructor.of_string loc id in
  let persistent id =
    id |> Identifier.Constructor.wrap |> Constructor.ident loc
  in
  (* CR-someday jbachurski: Similarly to [type_for_path], I'm fairly sure
     checking for builtin names is redundant. Secondly, I'm not sure
     why these code paths are split between [Extension] and the rest,
     nor certain that the [type_path] check is helpful. *)
  (match constr.cstr_tag with
    | Extension (Path.Pdot (p, name)) ->
      Identifier.Constructor.dot loc (module_for_path loc env p) name
      |> persistent
    | Extension (Path.Pident id) ->
      let name = Ident.name id in
      if
        List.exists
          (fun (name', _) -> String.equal name name')
          Predef.builtin_exns
      then Identifier.Constructor.builtin loc name |> persistent
      else local name
    | Extension _ ->
      fatal_errorf "Translquote [at %a]: Papply in extension constructor."
        Location.print_loc (to_location loc)
    | Ordinary _ | Null -> (
      match type_path env constr.cstr_res with
      | None ->
        fatal_errorf "Translquote [at %a]: no global path for constructor"
          Location.print_loc (to_location loc)
      | Some (Path.Pident _) ->
        let name = constr.cstr_name in
        if
          List.exists
            (fun (name', _) -> String.equal name name')
            Predef.builtin_constrs
        then Identifier.Constructor.builtin loc name |> persistent
        else local name
      | Some (Path.Pdot (p, _)) ->
        Identifier.Constructor.dot loc
          (module_for_path loc env p)
          constr.cstr_name
        |> persistent
      | _ ->
        fatal_errorf
          "Translquote [at %a]: unsupported constructor type detected."
          Location.print_loc (to_location loc)))
  |> Constructor.wrap

let rec quote_modtype_path_of_lid loc = function
  | Lident id -> Modtype_path.name loc id |> Modtype_path.wrap
  | Ldot ({ txt = p; _ }, { txt = s; _ }) ->
    Modtype_path.dot loc (quote_modtype_path_of_lid loc p) s
    |> Modtype_path.wrap
  | _ ->
    fatal_errorf "Translquote [at %a]: unsupported modtype_path type detected."
      Location.print_loc (to_location loc)

let quote_variant loc name = Variant.of_string loc name |> Variant.wrap

let quote_nonopt loc (lbl : string option) =
  match lbl with
  | None -> Label.Nonoptional.no_label |> Label.Nonoptional.wrap
  | Some s -> Label.Nonoptional.labelled loc s |> Label.Nonoptional.wrap

let is_module pat =
  List.mem Tpat_unpack (List.map (fun (extra, _, _) -> extra) pat.pat_extra)

let rec with_new_idents_pat pat =
  match pat.pat_desc with
  | Tpat_any -> ()
  | Tpat_var { id; _ } ->
    if is_module pat
    then with_new_idents_modules [id]
    else with_new_idents_values [id]
  | Tpat_alias { pattern = pat; id; _ } ->
    with_new_idents_values [id];
    with_new_idents_pat pat
  | Tpat_constant _ -> ()
  | Tpat_unboxed_unit -> ()
  | Tpat_unboxed_bool _ -> ()
  | Tpat_tuple args ->
    List.iter (fun (_, pat, _) -> with_new_idents_pat pat) args
  | Tpat_construct (_, _, _, args, _) ->
    List.iter (fun (_, pat) -> with_new_idents_pat pat) args
  | Tpat_variant (_, argo, _) -> (
    match argo with None -> () | Some pat -> with_new_idents_pat pat)
  | Tpat_record (lbl_pats, _, _) ->
    List.iter (fun (_, _, pat) -> with_new_idents_pat pat) lbl_pats
  | Tpat_array (_, _, pats) ->
    List.iter (fun pat -> with_new_idents_pat pat) pats
  | Tpat_or (pat1, pat2, _) ->
    with_new_idents_pat pat1;
    with_new_idents_pat pat2
  | Tpat_unboxed_tuple args ->
    List.iter (fun (_, pat, _) -> with_new_idents_pat pat) args
  | Tpat_record_unboxed_product (lbl_pats, _, _) ->
    List.iter (fun (_, _, pat) -> with_new_idents_pat pat) lbl_pats
  | Tpat_deref { pattern = pat; id; _ } ->
    with_new_idents_values [id];
    Option.iter with_new_idents_pat pat
  | Tpat_addr (_, _, pat) | Tpat_lazy pat -> with_new_idents_pat pat
  | Tpat_fun_layout { id; _ } -> with_new_idents_values [id]

let rec without_idents_pat pat =
  match pat.pat_desc with
  | Tpat_any -> ()
  | Tpat_var { id; _ } ->
    if is_module pat
    then without_idents_modules [id]
    else without_idents_values [id]
  | Tpat_alias { pattern = pat; id; _ } ->
    without_idents_values [id];
    without_idents_pat pat
  | Tpat_constant _ -> ()
  | Tpat_unboxed_unit -> ()
  | Tpat_unboxed_bool _ -> ()
  | Tpat_tuple args ->
    List.iter (fun (_, pat, _) -> without_idents_pat pat) args
  | Tpat_construct (_, _, _, args, _) ->
    List.iter (fun pat -> without_idents_pat pat) (List.map snd args)
  | Tpat_variant (_, argo, _) -> (
    match argo with None -> () | Some pat -> without_idents_pat pat)
  | Tpat_record (lbl_pats, _, _) ->
    List.iter (fun (_, _, pat) -> without_idents_pat pat) lbl_pats
  | Tpat_array (_, _, pats) ->
    List.iter (fun pat -> without_idents_pat pat) pats
  | Tpat_or (pat1, pat2, _) ->
    without_idents_pat pat1;
    without_idents_pat pat2
  | Tpat_unboxed_tuple args ->
    List.iter (fun (_, pat, _) -> without_idents_pat pat) args
  | Tpat_record_unboxed_product (lbl_pats, _, _) ->
    List.iter (fun (_, _, pat) -> without_idents_pat pat) lbl_pats
  | Tpat_deref { pattern = pat; id; _ } ->
    without_idents_values [id];
    Option.iter without_idents_pat pat
  | Tpat_addr (_, _, pat) | Tpat_lazy pat -> without_idents_pat pat
  | Tpat_fun_layout { id; _ } -> without_idents_values [id]

let with_new_param fp =
  let pat_of_param =
    match fp.fp_kind with
    | Tparam_pat pat -> pat
    | Tparam_optional_default (pat, _, _) -> pat
  in
  with_new_idents_pat pat_of_param;
  List.iter
    (fun (id, _, _, _) -> with_new_idents_types_constr [id])
    fp.fp_newtypes

let without_param fp =
  let pat_of_param =
    match fp.fp_kind with
    | Tparam_pat pat -> pat
    | Tparam_optional_default (pat, _, _) -> pat
  in
  without_idents_pat pat_of_param;
  List.iter
    (fun (id, _, _, _) -> without_idents_types_constr [id])
    fp.fp_newtypes

let quote_modes loc modes =
  Typemode.untransl_mode modes
  |> List.map (function
    | { loc = _; txt = Parsetree.Pmode m } -> m
    | { loc = _; txt = Parsetree.(Pmode_var _ | Pmode_bounded _) } ->
      fatal_error "Translquote.quote_modes: non-constant mode")
  |> Modes.of_string_list loc |> Modes.wrap

let type_constraint_of_ambiguity loc env ambiguity =
  match ambiguity with
  | Unambiguous -> None
  | Ambiguous { path; arity } -> Some (type_constr_for_path loc env path arity)

let constrain_exp_with_type loc typ exp_desc =
  Type_constraint.constraint_ loc typ (Modes.wrap Modes.legacy)
  |> Type_constraint.wrap
  |> Exp_desc.constraint_ loc (exp_desc |> mk_exp_noattr loc)

let maybe_constrain_exp_desc_with_type loc typ exp_desc =
  match typ with
  | Some typ -> constrain_exp_with_type loc typ exp_desc |> Exp_desc.wrap
  | None -> exp_desc

let constrain_pat_with_type loc typ pat =
  Pat.constraint_ loc pat typ (Modes.wrap Modes.legacy) |> Pat.wrap

let maybe_constrain_pat_with_type loc typ exp =
  match typ with Some typ -> constrain_pat_with_type loc typ exp | None -> exp

let assert_no_modes modes =
  List.iter
    (fun mode ->
      fatal_errorf
        "Translquote [at %a]:@ no support for mode annotations in this \
         position."
        Location.print_loc (Location.get_loc mode))
    modes.mode_desc

let assert_no_jkinds jkind =
  Option.iter
    (fun ({ pjka_loc; pjka_desc } : Parsetree.jkind_annotation) ->
      (* Naively check if the jkind annotation is trivial *)
      match pjka_desc with
      | Pjk_abbreviation { loc = _; txt = Lident "value" } -> ()
      | _ ->
        fatal_errorf
          "Translquote [at %a]: no support for jkind annotations in this \
           position."
          Location.print_loc pjka_loc)
    jkind

(* wildcard annotations *)
let newvar () = Ctype.newvar (Jkind.Builtin.any ~why:Dummy_jkind)

let newcorevar env loc =
  { ctyp_desc = Ttyp_var (None, None);
    ctyp_type = newvar ();
    ctyp_env = env;
    ctyp_loc = to_location loc;
    ctyp_attributes = []
  }

(* Approximate the [core_type] for type annotation from a given [type_expr].
   Used for annotating the results of type inspections in quotes. *)
let type_for_annotation ~env ~loc typ =
  let unwrap_univar ty =
    match get_desc ty with
    | Tunivar { name = Some name; jkind } ->
      assert_no_jkinds jkind.annotation;
      Some (name, jkind.annotation)
    | Tunivar { name = None; jkind = _ } -> None
    | _ ->
      fatal_errorf
        "Translquote [at %a]:@ A named universal type variable@ was expected \
         to appear@ within this type"
        Location.print_loc_in_lowercase loc
  in
  let aliasable ty =
    match get_desc ty with Tvar _ | Tunivar _ -> false | _ -> true
  in
  let rec go aliased ty =
    (* CR metaprogramming jbachurski: Once jkind annotations are supported
       in quotes, we should use [any] wildcards:
       (Jkind.Builtin.any ~why:Wildcard).annotation *)
    let ctyp_desc =
      if aliasable ty && List.memq ty aliased
      then Ttyp_var (None, None)
      else
        let go = go (ty :: aliased) in
        match get_desc ty with
        | Tvar { name = _; jkind } | Tof_kind jkind ->
          assert_no_jkinds jkind.annotation;
          Ttyp_var (None, jkind.annotation)
        | Tunivar _ ->
          let name, jkind_annotation = unwrap_univar ty |> Option.get in
          Ttyp_var (Some name, jkind_annotation)
        | Tarrow ((arg_label, _, _), ty, ty', _) ->
          Ttyp_arrow
            ( arg_label,
              go ty,
              Typemode.legacy_modes,
              go ty',
              Typemode.legacy_modes )
        | Tpoly (ty, tyl) -> (
          let cty = go ty in
          match List.filter_map unwrap_univar tyl with
          | [] -> cty.ctyp_desc
          | _ :: _ as ctyl -> Ttyp_poly (ctyl, go ty))
        | Trepr _ ->
          Misc.fatal_errorf "Translquote [at %a]: no support for Trepr"
            Location.print_loc_in_lowercase loc
        | Ttuple tyl -> Ttyp_tuple (List.map (fun (l, ty') -> l, go ty') tyl)
        | Tunboxed_tuple tyl ->
          Ttyp_unboxed_tuple (List.map (fun (l, ty') -> l, go ty') tyl)
        | Tconstr (p, tyl, _) ->
          Ttyp_constr
            (p, mkloc (Untypeast.lident_of_path p) loc, List.map go tyl)
        | Tmod _ -> fatal_errorf "Translquote: unexpected Tmod"
        | Tobject (fields, _) ->
          let Out_type.{ fields; open_row } =
            Out_type.tree_of_typobject_repr fields
          in
          let fields =
            List.map
              (fun (label, ty') ->
                { of_desc = OTtag (mkloc label loc, go ty');
                  of_loc = loc;
                  of_attributes = []
                })
              fields
          in
          Ttyp_object (fields, if open_row then Open else Closed)
        | Tvariant row ->
          let Out_type.
                { fields; name = _; closed; present = _; all_present = _; tags }
              =
            Out_type.tree_of_typvariant_repr row
          in
          let fields =
            List.map
              (fun (l, p, tyl) ->
                { rf_desc = Ttag (mkloc l loc, p, List.map go tyl);
                  rf_loc = loc;
                  rf_attributes = []
                })
              fields
          in
          Ttyp_variant (fields, (if closed then Closed else Open), tags)
        | Tquote ty -> Ttyp_quote (go ty)
        | Tbox ty ->
          let lident = Untypeast.lident_of_path Predef.path_box in
          Ttyp_constr (Predef.path_box, mkloc lident loc, [go ty])
        | Tsplice _ ->
          fatal_errorf
            "Translquote [at %a]:@ Splices cannot appear in type annotations \
             inserted in quotations@ for higher-rank or package types."
            Location.print_loc_in_lowercase loc
        | Tquote_eval _ ->
          let lident = Untypeast.lident_of_path Predef.path_eval in
          Ttyp_constr
            (Predef.path_eval, mkloc lident loc, [go (Btype.new_quote_ty ty)])
        | Tpackage { pack_path; pack_cstrs } ->
          Ttyp_package
            { tpt_path = pack_path;
              tpt_cstrs =
                List.map
                  (fun (parts, ty) ->
                    mkloc (Longident.unflatten parts |> Option.get) loc, go ty)
                  pack_cstrs;
              tpt_type = Mty_ident pack_path;
              tpt_txt = mkloc (Untypeast.lident_of_path pack_path) loc
            }
        | Tlink _ | Tsubst _ | Tfield _ | Tnil ->
          fatal_errorf
            "Translquote [at %a]:@ Unexpected type expression@ in a quoted \
             higher-rank function type"
            Location.print_loc_in_lowercase loc
    in
    { ctyp_desc;
      ctyp_type = ty;
      ctyp_env = env;
      ctyp_loc = loc;
      ctyp_attributes = []
    }
  in
  go [] typ

let rec quote_computation_pattern ~scopes p =
  let loc = of_location ~scopes p.pat_loc in
  match p.pat_desc with
  | Tpat_value pat -> quote_value_pattern ~scopes (pat :> value general_pattern)
  | Tpat_exception pat ->
    Pat.exception_ loc (quote_value_pattern ~scopes pat) |> Pat.wrap
  | Tpat_or (pat1, pat2, _) ->
    let pat1 = quote_computation_pattern ~scopes pat1 in
    let pat2 = quote_computation_pattern ~scopes pat2 in
    Pat.or_ loc pat1 pat2 |> Pat.wrap

and quote_pat_extra ~env ~scopes loc pat_lam extra =
  let extra, _, _ = extra in
  match extra with
  | Tpat_constraint (ty, ms) ->
    let ty = Option.value ~default:(newcorevar env loc) ty in
    Pat.constraint_ loc pat_lam
      (quote_core_type ~scopes ty)
      (quote_modes loc ms)
    |> Pat.wrap
  | Tpat_unpack -> pat_lam (* handled elsewhere *)
  | Tpat_type _ ->
    fatal_errorf "Translquote [at %a]: [#tconst] not implemented."
      Location.print_loc (to_location loc)
  | Tpat_open _ -> pat_lam (* handled by path resolution  *)
  | Tpat_inspected_type (Label_disambiguation ambiguity) ->
    pat_lam
    |> maybe_constrain_pat_with_type loc
         (type_constraint_of_ambiguity loc env ambiguity)
  | Tpat_inspected_type (Polymorphic_parameter (Param ty)) ->
    Pat.constraint_ loc pat_lam
      (type_for_annotation ~env ~loc:(to_location loc) ty
      |> quote_core_type ~scopes)
      (Modes.wrap Modes.legacy)
    |> Pat.wrap
  | Tpat_inspected_type (Module_pack pty) ->
    Pat.constraint_ loc pat_lam
      (type_for_annotation ~env ~loc:(to_location loc) pty
      |> quote_core_type ~scopes)
      (Modes.wrap Modes.legacy)
    |> Pat.wrap

and quote_value_pattern ~scopes p =
  let env = p.pat_env and loc = of_location ~scopes p.pat_loc in
  let pat_quoted =
    match p.pat_desc with
    | Tpat_fun_layout { id; _ } ->
      (* Layout polymorphism has a parsetree representation, but not in
         patterns. *)
      Misc.fatal_errorf
        "translquote: layout poly pattern not supported in quote: %s"
        (Ident.name id)
    | Tpat_any -> if is_module p then Pat.any_module else Pat.any
    | Tpat_var { id; _ } ->
      if is_module p
      then Pat.unpack loc (Var.Module.mk (Lvar id))
      else Pat.var loc (Var.Value.mk (Lvar id))
    | Tpat_alias { pattern = pat; id; _ } ->
      let pat = quote_value_pattern ~scopes pat in
      Pat.alias loc pat (Var.Value.mk (Lvar id))
    | Tpat_constant const ->
      let const = quote_constant loc const in
      Pat.constant loc const
    | Tpat_unboxed_unit -> Pat.unboxed_unit
    | Tpat_unboxed_bool b -> Pat.unboxed_bool loc b
    | Tpat_tuple pats ->
      let pats =
        List.map
          (fun (lbl, p, _) ->
            quote_nonopt loc lbl, quote_value_pattern ~scopes p)
          pats
      in
      Pat.tuple loc pats
    | Tpat_construct (lid, constr, _, args, None) ->
      let constr = quote_constructor (of_location ~scopes lid.loc) env constr in
      let args =
        match args with
        | [] -> None
        | _ :: _ ->
          let args =
            List.map (fun (_sort, arg) -> quote_value_pattern ~scopes arg) args
          in
          let with_labels =
            List.map
              (fun a -> Label.Nonoptional.no_label |> Label.Nonoptional.wrap, a)
              args
          in
          Some (Pat.tuple loc with_labels |> Pat.wrap)
      in
      Pat.construct loc constr args
    | Tpat_construct (_, _, _, _, Some _) ->
      fatal_errorf
        "Translquote [at %a]:@ Constructor patterns introducing locally \
         abstract types are not supported in quotes."
        Location.print_loc (to_location loc)
    | Tpat_variant (variant, argo, _) ->
      let argo = Option.map (quote_value_pattern ~scopes) argo in
      Pat.variant loc (Variant.of_string loc variant |> Variant.wrap) argo
    | Tpat_record (lbl_pats, _, closed) ->
      let lbl_pats =
        List.map
          (fun (lid, lbl_desc, pat) ->
            let lid_loc = Asttypes.(lid.loc) in
            let lbl =
              quote_record_field (of_location ~scopes lid_loc) env lbl_desc
            in
            let pat = quote_value_pattern ~scopes pat in
            lbl, pat)
          lbl_pats
      in
      let closed =
        match closed with Asttypes.Closed -> true | Asttypes.Open -> false
      in
      Pat.record loc lbl_pats closed
    | Tpat_array (_, _, pats) ->
      let pats = List.map (quote_value_pattern ~scopes) pats in
      Pat.array loc pats
    | Tpat_or (pat1, pat2, _) ->
      let pat1 = quote_value_pattern ~scopes pat1 in
      let pat2 = quote_value_pattern ~scopes pat2 in
      Pat.or_ loc pat1 pat2
    | Tpat_unboxed_tuple pats ->
      let pats =
        List.map
          (fun (lbl, p, _) ->
            quote_nonopt loc lbl, quote_value_pattern ~scopes p)
          pats
      in
      Pat.unboxed_tuple loc pats
    | Tpat_record_unboxed_product (lbl_pats, _, closed) ->
      let lbl_pats =
        List.map
          (fun (lid, lbl_desc, pat) ->
            let lid_loc = Asttypes.(lid.loc) in
            let lbl =
              quote_record_field (of_location ~scopes lid_loc) env lbl_desc
            in
            let pat = quote_value_pattern ~scopes pat in
            lbl, pat)
          lbl_pats
      in
      let closed =
        match closed with Asttypes.Closed -> true | Asttypes.Open -> false
      in
      Pat.unboxed_record loc lbl_pats closed
    | Tpat_addr (mut, _, pat) ->
      let pat = quote_value_pattern ~scopes pat in
      Pat.addr loc pat (Types.is_mutable mut)
    | Tpat_deref { pattern = None; id; _ } ->
      Pat.deref loc (Pat.wrap (Pat.var loc (Var.Value.mk (Lvar id))))
    | Tpat_deref { pattern = Some pat; id; _ } ->
      let pat = quote_value_pattern ~scopes pat in
      Pat.alias_deref loc pat (Var.Value.mk (Lvar id))
    | Tpat_lazy pat ->
      let pat = quote_value_pattern ~scopes pat in
      Pat.lazy_ loc pat
  in
  List.fold_right
    (fun extra p -> quote_pat_extra ~env ~scopes loc p extra)
    p.pat_extra (Pat.wrap pat_quoted)

and quote_core_type ~scopes ty =
  let env = ty.ctyp_env in
  let loc = of_location ~scopes ty.ctyp_loc in
  match ty.ctyp_desc with
  | Ttyp_var (None, jkind) ->
    assert_no_jkinds jkind;
    Type.var loc None |> Type.wrap
  | Ttyp_var (Some name, jkind) ->
    assert_no_jkinds jkind;
    let var =
      match Hashtbl.find_opt vars_env.env_poly name with
      | Some (_, var) -> var
      | None ->
        with_poly_type name;
        let _, var = Hashtbl.find vars_env.env_poly name in
        var
    in
    Type.var loc (Some var) |> Type.wrap
  | Ttyp_arrow (arg_lab, ty1, ms1, ty2, ms2) ->
    let lab = quote_arg_label loc arg_lab
    and ty1 = quote_core_type ~scopes ty1
    and ms1 = quote_modes loc ms1
    and ty2 = quote_core_type ~scopes ty2
    and ms2 = quote_modes loc ms2 in
    Type.arrow loc lab ty1 ms1 ty2 ms2 |> Type.wrap
  | Ttyp_tuple ts ->
    let tups =
      List.map
        (fun (s_opt, ty) -> quote_nonopt loc s_opt, quote_core_type ~scopes ty)
        ts
    in
    Type.tuple loc tups |> Type.wrap
  | Ttyp_unboxed_tuple ts ->
    let tups =
      List.map
        (fun (s_opt, ty) -> quote_nonopt loc s_opt, quote_core_type ~scopes ty)
        ts
    in
    Type.unboxed_tuple loc tups |> Type.wrap
  | Ttyp_constr (path, _, tys) ->
    let ident = type_for_path loc env path
    and tys = List.map (quote_core_type ~scopes) tys in
    Type.constr loc ident tys |> Type.wrap
  | Ttyp_object (object_fields, closed) ->
    let object_fields =
      List.map
        (fun { of_desc; of_loc = loc; of_attributes } ->
          if of_attributes <> []
          then
            fatal_errorf
              "Translquote [at %a]:@ attributes are not supported@ on fields \
               in object types@ inside quotations"
              Location.print_loc_in_lowercase loc;
          match of_desc with
          | OTtag (name, ty) ->
            Object_type.Object_field.tag (of_location ~scopes loc)
              (Method.of_string (of_location ~scopes name.loc) name.txt
              |> Method.wrap)
              (quote_core_type ~scopes ty)
          | OTinherit ty ->
            Object_type.Object_field.inherit_ (of_location ~scopes loc)
              (quote_core_type ~scopes ty))
        object_fields
    and object_closed_flag =
      match closed with
      | Open -> Object_type.Object_closed_flag.open_
      | Closed -> Object_type.Object_closed_flag.closed
    in
    Object_type.of_object_fields_list loc
      (List.map Object_type.Object_field.wrap object_fields)
      (Object_type.Object_closed_flag.wrap object_closed_flag)
    |> Object_type.wrap |> Type.object_ loc |> Type.wrap
  | Ttyp_class (_, _, _) ->
    fatal_errorf "Translquote [at %a]: Ttyp_class not implemented."
      Location.print_loc_in_lowercase (to_location loc)
  | Ttyp_alias (ty, alias_opt, jkind) -> (
    assert_no_jkinds jkind;
    let ty = quote_core_type ~scopes ty in
    match alias_opt with
    | None -> ty
    | Some { txt; _ } ->
      with_poly_type txt;
      Type.alias loc ty (snd (Hashtbl.find vars_env.env_poly txt)) |> Type.wrap)
  | Ttyp_variant (row_fields, closed_flag, labels) ->
    let row_fields =
      List.map
        (fun { rf_desc; rf_loc; rf_attributes } ->
          if rf_attributes <> []
          then
            fatal_errorf
              "Translquote [at %a]: attributes are not supported on fields in \
               polymorphic variant types"
              Location.print_loc_in_lowercase (to_location loc);
          match rf_desc with
          | Tinherit ty ->
            Variant_type.Row_field.inherit_
              (of_location ~scopes rf_loc)
              (quote_core_type ~scopes ty)
            |> Variant_type.Row_field.wrap
          | Ttag (tag, b, tys) ->
            let variant =
              Variant.of_string (of_location ~scopes tag.loc) tag.txt
              |> Variant.wrap
            in
            Variant_type.Row_field.tag
              (of_location ~scopes rf_loc)
              variant b
              (List.map (quote_core_type ~scopes) tys)
            |> Variant_type.Row_field.wrap)
        row_fields
    and variant_form =
      match closed_flag, labels with
      | Open, None -> Variant_type.Variant_form.open_
      | Closed, None -> Variant_type.Variant_form.fixed
      | _, Some labs -> Variant_type.Variant_form.closed loc labs
    in
    Type.variant loc
      (Variant_type.of_row_fields_list loc row_fields
         (Variant_type.Variant_form.wrap variant_form)
      |> Variant_type.wrap)
    |> Type.wrap
  | Ttyp_poly (tvs, ty) ->
    let names =
      List.map
        (fun (name, jkind) ->
          assert_no_jkinds jkind;
          name)
        tvs
    in
    let names_lam = List.map (fun name -> Name.wrap (Name.mk loc name)) names in
    with_new_idents_poly names;
    let body =
      Lam.list_param_binding ~loc Var_type_var extract
        (List.map ident_for_poly_name names)
        (quote_core_type ~scopes ty)
    in
    without_idents_poly names;
    Type.poly loc (quote_loc loc) names_lam body |> Type.wrap
  | Ttyp_package package ->
    let { tpt_path; tpt_cstrs; tpt_type = _; tpt_txt = _ } = package in
    let mod_type = module_type_for_path loc env tpt_path
    and with_types =
      List.map
        (fun (lid, ty) ->
          ( quote_modtype_path_of_lid
              (of_location ~scopes Asttypes.(lid.loc))
              lid.txt,
            quote_core_type ~scopes ty ))
        tpt_cstrs
    in
    Type.package loc mod_type with_types |> Type.wrap
  | Ttyp_quote ty -> Type.quote loc (quote_core_type ~scopes ty) |> Type.wrap
  | Ttyp_splice _ -> Type.var loc None |> Type.wrap
  | Ttyp_repr _ -> fatal_error "Translquote: Ttyp_repr not implemented."
  | Ttyp_newlayout _ ->
    fatal_error "Translquote: Ttyp_newlayout not implemented."
  | Ttyp_open _ ->
    fatal_errorf "Translquote [at %a]: Ttyp_open not implemented."
      Location.print_loc (to_location loc)
  | Ttyp_of_kind _ ->
    fatal_errorf "Translquote [at %a]: Ttyp_of_kind not implemented."
      Location.print_loc (to_location loc)
  | Ttyp_call_pos -> Type.wrap Type.call_pos

type case_binding =
  | Non_binding of Pat.t * Exp.t
  | Simple of Name.t * (Var.Value.t -> Exp.t) lam
  | Pattern of
      Name.t list
      * Name.t list
      * (Var.Value.t list -> (Var.Module.t list -> Pat.t * Exp.t) lam) lam
  | Guarded of
      Name.t list
      * Name.t list
      * (Var.Value.t list -> (Var.Module.t list -> Pat.t * Exp.t * Exp.t) lam)
        lam
  | Refutation of
      Name.t list
      * Name.t list
      * (Var.Value.t list -> (Var.Module.t list -> Pat.t) lam) lam

let rec case_binding ~scopes ~transl stage case =
  let pat = case.c_lhs in
  let loc = of_location ~scopes pat.pat_loc in
  match case.c_guard with
  | None -> (
    let binding_with_computation_pat () =
      match pat_bound_idents pat with
      | [] ->
        let pat = quote_computation_pattern ~scopes pat in
        let exp = quote_expression ~scopes ~transl stage case.c_rhs in
        Non_binding (pat, exp)
      | ids ->
        let names = List.map (name_of_ident loc) ids in
        let pat = quote_computation_pattern ~scopes pat in
        with_new_idents_values ids;
        let exp = quote_expression ~scopes ~transl stage case.c_rhs in
        let res =
          match case.c_rhs.exp_desc with
          | Texp_unreachable ->
            let body =
              Lam.list_param_binding ~loc Var_value extract ids
                (Lam.list_param_binding ~loc Var_module extract [] pat)
            in
            Refutation (names, [], body)
          | _ ->
            let body =
              Lam.list_param_binding ~loc Var_value extract ids
                (Lam.list_param_binding ~loc Var_module
                   (fun (p, e) -> pair ~loc (extract p, extract e))
                   [] (pat, exp))
            in
            Pattern (names, [], body)
        in
        without_idents_values ids;
        res
    in
    match pat.pat_desc with
    | Tpat_value pat -> (
      match (pat :> value general_pattern).pat_desc with
      | Tpat_var { id; name; _ } ->
        with_new_idents_values [id];
        let exp = quote_expression ~scopes ~transl stage case.c_rhs in
        let res =
          Simple
            (quote_name loc name.txt, Lam.func ~loc Var_value extract id exp)
        in
        without_idents_values [id];
        res
      | _ -> binding_with_computation_pat ())
    | _ -> binding_with_computation_pat ())
  | Some guard ->
    let ids = pat_bound_idents case.c_lhs in
    let names =
      List.map (name_of_ident (of_location ~scopes guard.exp_loc)) ids
    in
    let pat = quote_computation_pattern ~scopes case.c_lhs in
    with_new_idents_values ids;
    let exp = quote_expression ~scopes ~transl stage case.c_rhs in
    let guard = quote_expression ~scopes ~transl stage guard in
    let body =
      Lam.list_param_binding ~loc Var_value extract ids
        (Lam.list_param_binding ~loc Var_module
           (fun (p, g, e) -> triple ~loc (extract p, extract g, extract e))
           [] (pat, guard, exp))
    in
    let res = Guarded (names, [], body) in
    without_idents_values ids;
    res

and case_value_pattern_binding ~transl stage case =
  case_binding ~transl stage
    { case with c_lhs = as_computation_pattern case.c_lhs }

and quote_case_binding loc cb =
  (match cb with
    | Non_binding (pat, exp) -> Case.nonbinding loc (quote_loc loc) pat exp
    | Simple (name, body) -> Case.simple loc (quote_loc loc) name body
    | Pattern (names_vals, names_mods, body) ->
      Case.pattern loc (quote_loc loc) names_vals names_mods body
    | Guarded (names_vals, names_mods, body) ->
      Case.guarded loc (quote_loc loc) names_vals names_mods body
    | Refutation (names_vals, names_mods, body) ->
      Case.refutation loc (quote_loc loc) names_vals names_mods body)
  |> Case.wrap

and quote_case ~scopes ~transl stage loc case =
  quote_case_binding loc (case_binding ~scopes ~transl stage case)

and quote_value_pattern_case ~scopes ~transl stage loc case =
  quote_case_binding loc (case_value_pattern_binding ~scopes ~transl stage case)

and quote_newtype ~scopes loc ident sloc rest =
  Function.newtype loc (quote_loc loc)
    Asttypes.(quote_name (of_location ~scopes sloc.loc) sloc.txt)
    (Lam.func ~loc Var_type_constr extract ident rest)
  |> Function.wrap

and fun_param_binding ~scopes ~transl stage loc param frest =
  let with_newtypes =
    List.fold_right
      (fun (ident, sloc, jkind, _) rest ->
        assert_no_jkinds jkind;
        quote_newtype ~scopes loc ident sloc rest)
      param.fp_newtypes frest
  in
  let pat, opt_exp =
    match param.fp_kind with
    | Tparam_pat pat -> pat, None
    | Tparam_optional_default (pat, exp, _) ->
      pat, Some (quote_expression ~scopes ~transl stage exp)
  in
  let idents = pat_bound_idents pat in
  let pat_quoted = quote_value_pattern ~scopes pat in
  let fun_ =
    if is_module pat
    then
      begin match idents with
      | [] ->
        Function.param_module_nonbinding loc
          (quote_arg_label loc param.fp_arg_label)
          (quote_loc loc) pat_quoted with_newtypes
      | [id] ->
        let fun_rem =
          Lam.func ~loc Var_module
            (fun (p, e) -> pair ~loc (extract p, extract e))
            id
            (pat_quoted, with_newtypes)
        and name = name_of_ident loc id in
        Function.param_module loc
          (quote_arg_label loc param.fp_arg_label)
          (quote_loc loc) name fun_rem
      | _ ->
        fatal_errorf
          "Translquote [at %a]: expected only one module variable in parameter \
           binding."
          Location.print_loc (to_location loc)
      end
    else
      let fun_rem =
        Lam.list_param_binding ~loc Var_value
          (fun (p, f) -> pair ~loc (extract p, extract f))
          idents
          (pat_quoted, with_newtypes)
      and names = List.map (name_of_ident loc) idents in
      Function.param loc
        (quote_arg_label loc param.fp_arg_label)
        opt_exp (quote_loc loc) names fun_rem
  in
  Function.wrap fun_

and quote_function ~scopes ~transl stage loc fn extras =
  match fn with
  | Texp_function fn ->
    List.iter with_new_param fn.params;
    let fn_body =
      match fn.body with
      | Tfunction_body exp ->
        let exp_quoted = quote_expression ~scopes ~transl stage exp in
        Function.body loc exp_quoted None
      | Tfunction_cases cases ->
        (* This case should be impossible, since there is no syntax for
           annotating the mode of the result of all [function] cases. *)
        assert_no_modes fn.ret_mode;
        Function.cases loc
          (List.map
             (fun fc ->
               quote_case_binding
                 (of_location ~scopes fc.c_lhs.pat_loc)
                 (case_value_pattern_binding ~scopes ~transl stage fc))
             cases.fc_cases)
          None
    in
    let fn_def =
      List.fold_right
        (fun_param_binding ~scopes ~transl stage loc)
        fn.params (Function.wrap fn_body)
    in
    List.iter without_param fn.params;
    List.fold_right
      (fun (extra, loc, _) fn ->
        match extra with
        | Texp_newtype (id, sloc, jkind, _) ->
          assert_no_jkinds jkind;
          let loc = of_location ~scopes loc in
          Function.newtype loc
            (quote_loc (of_location ~scopes sloc.loc))
            (quote_name (of_location ~scopes sloc.loc) sloc.txt)
            (Lam.func ~loc Var_type_constr extract id fn)
          |> Function.wrap
        | _ -> fn)
      extras fn_def
  | _ ->
    fatal_errorf "Translquote [at %a]: unexpected usage of quote_function."
      Location.print_loc (to_location loc)

and quote_module_exp ~transl stage loc env mod_exp =
  match mod_exp.mod_desc with
  | Tmod_ident (path, _) ->
    let m = module_for_path loc env path in
    Module.ident loc m |> Module.wrap
  | Tmod_apply (funct, arg, _, _, _) ->
    let transl_funct = quote_module_exp ~transl stage loc env funct in
    let transl_arg = quote_module_exp ~transl stage loc env arg in
    Module.apply loc transl_funct transl_arg |> Module.wrap
  | Tmod_apply_unit (funct, _) ->
    let transl_funct = quote_module_exp ~transl stage loc env funct in
    Module.apply_unit loc transl_funct |> Module.wrap
  | Tmod_constraint (mod_exp, _, _, _) ->
    quote_module_exp ~transl stage loc env mod_exp
  | Tmod_structure _ | Tmod_functor _ ->
    fatal_errorf "Translquote [at %a]: cannot quote struct..end blocks"
      Location.print_loc (to_location loc)
  | Tmod_unpack _ ->
    fatal_errorf
      "Translquote [at %a]: no support for unpacking first-class modules"
      Location.print_loc (to_location loc)

and quote_comprehension ~scopes ~transl stage loc { comp_body; comp_clauses } =
  let add_clb_idents clb =
    match clb.comp_cb_iterator with
    | Texp_comp_range { ident; _ } -> with_new_idents_values [ident]
    | Texp_comp_in { pattern; _ } ->
      with_new_idents_values (pat_bound_idents pattern)
  and remove_clb_idents clb =
    match clb.comp_cb_iterator with
    | Texp_comp_range { ident; _ } -> without_idents_values [ident]
    | Texp_comp_in { pattern; _ } ->
      without_idents_values (pat_bound_idents pattern)
  in
  let add_comprehension_idents = function
    | Texp_comp_when _ -> ()
    | Texp_comp_for clbs -> List.iter add_clb_idents clbs
  and remove_comprehension_idents = function
    | Texp_comp_when _ -> ()
    | Texp_comp_for clbs -> List.iter remove_clb_idents clbs
  in
  let add_clause (body : Comprehension.t) = function
    | Texp_comp_when exp ->
      let exp = quote_expression ~scopes ~transl stage exp in
      Comprehension.when_ loc exp body |> Comprehension.wrap
    | Texp_comp_for clause_bindings ->
      let iterators =
        List.map
          (fun clb ->
            (match clb.comp_cb_iterator with
              | Texp_comp_range rcd ->
                let start = quote_expression ~scopes ~transl stage rcd.start
                and stop = quote_expression ~scopes ~transl stage rcd.stop
                and is_upto = for_dir_as_bool rcd.direction in
                let iter_var = Hashtbl.find vars_env.env_vals rcd.ident in
                Comprehension.Iterator.range loc iter_var start stop is_upto
              | Texp_comp_in { pattern; sequence } ->
                let expr_lam =
                  quote_expression ~scopes ~transl stage sequence
                in
                let pat_lam = quote_value_pattern ~scopes pattern in
                let iter_vars =
                  List.map
                    (Hashtbl.find vars_env.env_vals)
                    (pat_bound_idents pattern)
                in
                Comprehension.Iterator.in_ loc (quote_loc loc) iter_vars pat_lam
                  expr_lam)
            |> Comprehension.Iterator.wrap)
          clause_bindings
      in
      let idents =
        List.concat
          (List.map
             (fun clb ->
               match clb.comp_cb_iterator with
               | Texp_comp_range rcd -> [rcd.ident]
               | Texp_comp_in { pattern; _ } -> pat_bound_idents pattern)
             clause_bindings)
      in
      let names =
        List.map
          (fun ident -> Name.mk loc (Ident.name ident) |> Name.wrap)
          idents
      in
      let body_fn =
        Lam.list_param_binding ~loc Var_value
          (fun (its, compr) ->
            pair ~loc (mk_list ~loc (List.map extract its), extract compr))
          idents (iterators, body)
      in
      Comprehension.for_ loc (quote_loc loc) names body_fn |> Comprehension.wrap
  in
  List.iter add_comprehension_idents comp_clauses;
  let body =
    Comprehension.body loc (quote_expression ~scopes ~transl stage comp_body)
  in
  let comprehension =
    List.fold_right
      (fun comp body -> add_clause body comp)
      comp_clauses (Comprehension.wrap body)
  in
  List.iter remove_comprehension_idents comp_clauses;
  comprehension

and quote_expression_extra ~env ~scopes _stage extra lambda =
  let extra, loc, _ = extra in
  let loc = of_location ~scopes loc in
  match extra with
  | Texp_newtype _ -> lambda
  (* Texp_newtype only relevant for functions, handled elsewhere *)
  | Texp_constraint ty ->
    let constr_ =
      Type_constraint.constraint_ loc
        (quote_core_type ~scopes ty)
        (Modes.wrap Modes.legacy)
      |> Type_constraint.wrap
    in
    Exp_desc.constraint_ loc (mk_exp_noattr loc lambda) constr_ |> Exp_desc.wrap
  | Texp_coerce (ty_opt, ty) ->
    let coerce =
      Type_constraint.coercion loc
        (Option.map (quote_core_type ~scopes) ty_opt)
        (quote_core_type ~scopes ty)
      |> Type_constraint.wrap
    in
    Exp_desc.constraint_ loc (mk_exp_noattr loc lambda) coerce |> Exp_desc.wrap
  | Texp_stack -> Exp_desc.stack loc (mk_exp_noattr loc lambda) |> Exp_desc.wrap
  | Texp_poly _ ->
    fatal_errorf "Translquote [at %a]: Texp_poly not implemented"
      Location.print_loc (to_location loc)
  | Texp_mode modes ->
    Type_constraint.constraint_ loc
      (Type.var loc None |> Type.wrap)
      (quote_modes loc modes)
    |> Type_constraint.wrap
    |> Exp_desc.constraint_ loc (mk_exp_noattr loc lambda)
    |> Exp_desc.wrap
  | Texp_inspected_type (Label_disambiguation ambiguity) ->
    lambda
    |> maybe_constrain_exp_desc_with_type loc
         (type_constraint_of_ambiguity loc env ambiguity)
  | Texp_inspected_type (Polymorphic_parameter poly_param) ->
    (* unused dummy for [core_type.ctyp_type] *)
    let cty =
      match poly_param with
      | Method (met, ty) ->
        let met_cty = type_for_annotation ~env ~loc:(to_location loc) ty in
        let met_field =
          { of_desc = OTtag (met, met_cty);
            of_loc = to_location loc;
            of_attributes = []
          }
        in
        { ctyp_desc = Ttyp_object ([met_field], Open);
          ctyp_type = newvar ();
          ctyp_env = env;
          ctyp_loc = to_location loc;
          ctyp_attributes = []
        }
      | Arrow params ->
        List.fold_right
          (fun (arg_lbl, sch) spine ->
            { ctyp_desc =
                Ttyp_arrow
                  ( arg_lbl,
                    (match sch with
                    | Some sch ->
                      type_for_annotation ~env ~loc:(to_location loc) sch
                    | None -> newcorevar env loc),
                    Typemode.legacy_modes,
                    spine,
                    Typemode.legacy_modes );
              ctyp_type = newvar ();
              ctyp_env = env;
              ctyp_loc = to_location loc;
              ctyp_attributes = []
            })
          params (newcorevar env loc)
    in
    Exp_desc.constraint_ loc (mk_exp_noattr loc lambda)
      (Type_constraint.constraint_ loc
         (quote_core_type ~scopes cty)
         (Modes.wrap Modes.legacy)
      |> Type_constraint.wrap)
    |> Exp_desc.wrap
  | Texp_inspected_type (Module_pack pty) ->
    Exp_desc.constraint_ loc (mk_exp_noattr loc lambda)
      (Type_constraint.constraint_ loc
         (type_for_annotation ~env ~loc:(to_location loc) pty
         |> quote_core_type ~scopes)
         (Modes.wrap Modes.legacy)
      |> Type_constraint.wrap)
    |> Exp_desc.wrap
  | Texp_ghost_region -> lambda
  | Texp_borrowed ->
    Exp_desc.borrow loc (mk_exp_noattr loc lambda) |> Exp_desc.wrap

and update_env_with_extra ~loc extra =
  let extra, _, _ = extra in
  match extra with
  | Texp_newtype (id, _, _, _) -> with_new_idents_types_constr [id]
  | Texp_constraint _ | Texp_coerce _ | Texp_stack -> ()
  | Texp_poly _ ->
    fatal_errorf "Translquote [at %a]: Texp_poly not implemented"
      Location.print_loc (to_location loc)
  | Texp_mode _ -> ()
  | Texp_inspected_type _ -> ()
  | Texp_ghost_region -> ()
  | Texp_borrowed -> ()

and update_env_without_extra ~loc extra =
  let extra, _, _ = extra in
  match extra with
  | Texp_newtype (id, _, _, _) -> without_idents_types_constr [id]
  | Texp_constraint _ | Texp_coerce _ | Texp_stack -> ()
  | Texp_poly _ ->
    fatal_errorf "Translquote [at %a]: Texp_poly not implemented"
      Location.print_loc (to_location loc)
  | Texp_mode _ -> ()
  | Texp_inspected_type _ -> ()
  | Texp_ghost_region -> ()
  | Texp_borrowed -> ()

and quote_expression_desc ~scopes ~transl stage e : Exp_desc.t =
  let env = e.exp_env in
  let loc' = e.exp_loc in
  let loc = of_location ~scopes loc' in
  List.iter (update_env_with_extra ~loc) e.exp_extra;
  let body =
    match e.exp_desc with
    | Texp_ident { path; _ } -> quote_value_ident_path_as_exp loc env path
    | Texp_apply_layout _ ->
      Misc.fatal_error
        "Translquote: translation of layout-polymorphic instantiation is not \
         yet supported"
    | Texp_constant const ->
      let const = quote_constant loc const in
      Exp_desc.constant loc const
    | Texp_let (rec_flag, vbs, exp) -> (
      match rec_flag with
      | Recursive ->
        let names_defs =
          List.map
            (fun vb ->
              let cstr =
                match vb.vb_pat.pat_extra with
                | [(Tpat_constraint (ct, ms), _, _)] ->
                  (* CR-soon metaprogramming jbachurski: Support modes on
                     recursive let bindings after refactoring this mess. *)
                  assert_no_modes ms;
                  ct
                | [] -> None
                | _ ->
                  fatal_errorf
                    "Translquote [at %a]: unexpected pattern annotations in \
                     let rec - only a single constraint is expected"
                    Location.print_loc_in_lowercase loc'
              in
              match vb.vb_pat.pat_desc with
              | Tpat_var { id; _ } -> (id, cstr), vb.vb_expr
              | _ ->
                fatal_errorf
                  "Translquote [at %a]: unexpected pattern in let rec - only a \
                   single variable is expected"
                  Location.print_loc_in_lowercase loc')
            vbs
        in
        let idents_with_cstrs, defs = List.split names_defs in
        let idents, cstrs = List.split idents_with_cstrs in
        with_new_idents_values idents;
        let names_lam = List.map (name_of_ident loc) idents in
        let defs_lam = List.map (quote_expression ~scopes ~transl stage) defs in
        let cstrs_lam = List.map (Option.map (quote_core_type ~scopes)) cstrs in
        let attrs_lam =
          List.map (fun vb -> quote_vb_attributes loc vb.vb_attributes) vbs
        in
        let frest =
          Lam.list_param_binding ~loc Var_value
            (fun (defs, body) ->
              pair ~loc (mk_list ~loc (List.map extract defs), extract body))
            idents
            (defs_lam, quote_expression ~scopes ~transl stage exp)
        in
        without_idents_values idents;
        let names_cstrs_attrs =
          List.map2
            (fun (name, cstr) attrs -> name, cstr, attrs)
            (List.combine names_lam cstrs_lam)
            attrs_lam
        in
        Exp_desc.let_rec_simple loc (quote_loc loc) names_cstrs_attrs frest
      | Nonrecursive ->
        let val_l, _, pats, defs, attrs_l =
          List.fold_left
            (fun (val_l, _, pats, defs, attrs_l) vb ->
              let pat = vb.vb_pat in
              let idents = pat_bound_idents pat in
              let def = quote_expression ~scopes ~transl stage vb.vb_expr in
              let attrs = quote_vb_attributes loc vb.vb_attributes in
              with_new_idents_values idents;
              idents @ val_l, [], pat :: pats, def :: defs, attrs :: attrs_l)
            ([], [], [], [], []) (List.rev vbs)
        in
        let def_pat =
          Pat.tuple loc
            (List.map
               (fun pat ->
                 ( Label.Nonoptional.wrap Label.Nonoptional.no_label,
                   quote_value_pattern ~scopes pat ))
               pats)
          |> Pat.wrap
        in
        let names_lam = List.map (name_of_ident loc) val_l
        and frest =
          Lam.list_param_binding ~loc Var_value extract val_l
            (Lam.list_param_binding ~loc Var_module
               (fun (p, e) -> pair ~loc (extract p, extract e))
               []
               (def_pat, quote_expression ~scopes ~transl stage exp))
        in
        List.iter
          (fun vb -> without_idents_values (pat_bound_idents vb.vb_pat))
          vbs;
        Exp_desc.let_ loc (quote_loc loc) names_lam [] defs attrs_l frest)
    | Texp_function fun_spec ->
      let fn =
        quote_function ~scopes ~transl stage loc (Texp_function fun_spec)
          e.exp_extra
      in
      Exp_desc.function_ loc fn
    | Texp_apply (fn, args, _, _, _, _) ->
      let fn = quote_expression ~scopes ~transl stage fn in
      let args =
        List.filter
          (fun (_, exp) -> match exp with Omitted _ -> false | _ -> true)
          args
      in
      let args =
        List.map
          (fun (lbl, exp) ->
            match exp with
            | Omitted _ -> assert false
            | Arg (exp, _) ->
              let lbl = quote_arg_label loc lbl in
              let exp = quote_expression ~scopes ~transl stage exp in
              lbl, exp)
          args
      in
      Exp_desc.apply loc fn args
    | Texp_match (exp, _, cases, _, _) ->
      let exp = quote_expression ~scopes ~transl stage exp in
      let cases = List.map (quote_case ~scopes ~transl stage loc) cases in
      Exp_desc.match_ loc exp cases
    | Texp_try (exp, cases, _) ->
      let exp = quote_expression ~transl ~scopes stage exp
      and cases =
        List.map (quote_value_pattern_case ~scopes ~transl stage loc) cases
      in
      Exp_desc.try_ loc exp cases
    | Texp_unboxed_unit -> Exp_desc.unboxed_unit
    | Texp_unboxed_bool b -> Exp_desc.unboxed_bool loc b
    | Texp_tuple (exps, _) ->
      let exps =
        List.map
          (fun (lab, exp, _) ->
            quote_nonopt loc lab, quote_expression ~scopes ~transl stage exp)
          exps
      in
      Exp_desc.tuple loc exps
    | Texp_construct (lid, constr, _, args, _) ->
      let constr = quote_constructor (of_location ~scopes lid.loc) env constr in
      let args =
        match args with
        | [] -> None
        | [(_sort, arg)] -> Some (quote_expression ~scopes ~transl stage arg)
        | _ :: _ ->
          let args =
            List.map
              (fun (_, arg) -> quote_expression ~scopes ~transl stage arg)
              args
          in
          let with_labels =
            List.map
              (fun a -> Label.Nonoptional.wrap Label.Nonoptional.no_label, a)
              args
          in
          let as_tuple = Exp_desc.tuple loc with_labels |> Exp_desc.wrap in
          Some (mk_exp_noattr loc as_tuple)
      in
      Exp_desc.construct loc constr args
    | Texp_variant (variant, argo) ->
      let variant = quote_variant loc variant
      and argo =
        Option.map
          (fun (arg, _) -> quote_expression ~scopes ~transl stage arg)
          argo
      in
      Exp_desc.variant loc variant argo
    | Texp_record { fields; extended_expression } ->
      let lbl_exps =
        Array.map
          (fun (lbl, _, def) ->
            let lbl = quote_record_field loc env lbl in
            let exp =
              match def with
              | Overridden (_, exp) ->
                quote_expression ~scopes ~transl stage exp
              | Kept _ ->
                fatal_errorf
                  "Translquote [at %a]: record update syntax not implemented"
                  Location.print_loc (to_location loc)
            in
            lbl, exp)
          fields
      in
      let base =
        Option.map
          (fun (e, _, _, _) -> quote_expression ~scopes ~transl stage e)
          extended_expression
      in
      Exp_desc.record loc (Array.to_list lbl_exps) base
    | Texp_field { record = rcd; lid; label = lbl; _ } ->
      let rcd = quote_expression ~scopes ~transl stage rcd in
      let lbl = quote_record_field (of_location ~scopes lid.loc) env lbl in
      Exp_desc.field loc rcd lbl
    | Texp_setfield { record = rcd; lid; label = lbl; newval = exp; _ } ->
      let rcd = quote_expression ~scopes ~transl stage rcd in
      let lbl = quote_record_field (of_location ~scopes lid.loc) env lbl in
      let exp = quote_expression ~scopes ~transl stage exp in
      Exp_desc.setfield loc rcd lbl exp
    | Texp_array (_, _, exps, _) ->
      let exps = List.map (quote_expression ~scopes ~transl stage) exps in
      Exp_desc.array loc exps
    | Texp_ifthenelse (cond, then_, else_) ->
      let cond = quote_expression ~scopes ~transl stage cond in
      let then_ = quote_expression ~scopes ~transl stage then_ in
      let else_ = Option.map (quote_expression ~scopes ~transl stage) else_ in
      Exp_desc.ifthenelse loc cond then_ else_
    | Texp_sequence (exp1, _, exp2) ->
      let exp1 = quote_expression ~scopes ~transl stage exp1 in
      let exp2 = quote_expression ~scopes ~transl stage exp2 in
      Exp_desc.sequence loc exp1 exp2
    | Texp_while wh ->
      let cond = quote_expression ~scopes ~transl stage wh.wh_cond in
      let body = quote_expression ~scopes ~transl stage wh.wh_body in
      Exp_desc.while_ loc cond body
    | Texp_for floop ->
      let low = quote_expression ~scopes ~transl stage floop.for_from
      and high = quote_expression ~scopes ~transl stage floop.for_to
      and is_upto = for_dir_as_bool floop.for_dir
      and name = quote_name loc (Ident.name floop.for_id) in
      with_new_idents_values [floop.for_id];
      let body = quote_expression ~scopes ~transl stage floop.for_body in
      without_idents_values [floop.for_id];
      Exp_desc.for_simple loc (quote_loc loc) name low high is_upto
        (Lam.func ~loc Var_value extract floop.for_id body)
    | Texp_send (obj, meth, _) ->
      let obj = quote_expression ~scopes ~transl stage obj in
      let meth = quote_method loc meth in
      Exp_desc.send loc obj meth
    | Texp_open
        ( { open_expr = { mod_desc = Tmod_ident (path, _) };
            open_attributes = []
          },
          exp ) ->
      let exp = quote_expression ~scopes ~transl stage exp in
      Exp_desc.let_open loc (module_for_path loc env path) exp
    | Texp_open _ ->
      fatal_errorf "Translquote [at %a]: non-trivial Texp_open not implemented"
        Location.print_loc (to_location loc)
    | Texp_letmodule (ident, _, _, mod_exp, body) -> (
      let mod_exp = quote_module_exp ~transl stage loc env mod_exp in
      match ident with
      | None ->
        Exp_desc.letmodule_nonbinding loc mod_exp
          (quote_expression ~scopes ~transl stage body)
      | Some ident ->
        let name = quote_name loc (Ident.name ident) in
        with_new_idents_modules [ident];
        let body = quote_expression ~scopes ~transl stage body in
        without_idents_modules [ident];
        Exp_desc.letmodule loc (quote_loc loc) name mod_exp
          (Lam.func ~loc Var_module extract ident body))
    | Texp_assert (exp, _) ->
      let exp = quote_expression ~scopes ~transl stage exp in
      Exp_desc.assert_ loc exp
    | Texp_lazy exp ->
      let exp = quote_expression ~scopes ~transl stage exp in
      Exp_desc.lazy_ loc exp
    | Texp_quote exp ->
      let exp = quote_expression ~scopes ~transl (stage + 1) exp in
      Exp_desc.quote loc exp
    | Texp_splice exp ->
      if stage > 0
      then
        let exp = quote_expression ~scopes ~transl (stage - 1) exp in
        Exp_desc.splice loc exp
      else
        let exp =
          (* Local allocations are not expected to escape from this expression.
             If they did, the [ret_mode] on the corresponding [lfunction] would
             need to indicate local mode. *)
          Lregion (transl exp, layout_any_value)
        in
        Exp_desc.unquote loc (Code.inject exp)
    | Texp_new (path, _, _, _) ->
      Exp_desc.new_ loc (quote_value_ident_path loc env path)
    | Texp_pack m ->
      Exp_desc.pack loc (quote_module_exp ~transl stage loc env m)
    | Texp_unreachable -> Exp_desc.unreachable
    | Texp_src_pos -> Exp_desc.src_pos
    | Texp_exclave e ->
      Exp_desc.exclave loc (quote_expression ~scopes ~transl stage e)
    | Texp_safe (Assumed_safe, e) ->
      Exp_desc.assume_safe loc (quote_expression ~scopes ~transl stage e)
    | Texp_safe (Proven_safe, e) ->
      Exp_desc.proven_safe loc (quote_expression ~scopes ~transl stage e)
    | Texp_extension_constructor (_, path) ->
      let name = Name.wrap (Name.mk loc (Path.name path)) in
      Exp_desc.extension_constructor loc name
    | Texp_unboxed_tuple ts ->
      let tups =
        List.map
          (fun (lab_opt, exp, _) ->
            quote_nonopt loc lab_opt, quote_expression ~scopes ~transl stage exp)
          ts
      in
      Exp_desc.unboxed_tuple loc tups
    | Texp_record_unboxed_product { fields; extended_expression } ->
      let lbl_exps =
        Array.map
          (fun (lbl, _, def) ->
            let lbl = quote_record_field loc env lbl in
            let exp =
              match def with
              | Overridden (_, exp) ->
                quote_expression ~scopes ~transl stage exp
              | Kept _ ->
                fatal_errorf
                  "No support for record update syntax in quotations."
            in
            lbl, exp)
          fields
      in
      let base =
        Option.map
          (fun (e, _) -> quote_expression ~scopes ~transl stage e)
          extended_expression
      in
      Exp_desc.unboxed_record_product loc (Array.to_list lbl_exps) base
    | Texp_unboxed_field { record = rcd; lid; label = lbl; _ } ->
      let rcd = quote_expression ~scopes ~transl stage rcd in
      let lbl = quote_record_field (of_location ~scopes lid.loc) env lbl in
      Exp_desc.unboxed_field loc rcd lbl
    | Texp_letexception (ext_const, exp) ->
      let exp = quote_expression ~scopes ~transl stage exp in
      Exp_desc.let_exception loc (quote_name loc ext_const.ext_name.txt) exp
    | Texp_letop rcd ->
      let let_l =
        quote_value_ident_path
          (of_location ~scopes rcd.let_.bop_loc)
          env rcd.let_.bop_op_path
      and ands_l =
        List.map
          (fun bop ->
            quote_value_ident_path
              (of_location ~scopes bop.bop_loc)
              env bop.bop_op_path)
          rcd.ands
      and defs =
        quote_expression ~scopes ~transl stage rcd.let_.bop_exp
        :: List.map
             (fun d -> quote_expression ~scopes ~transl stage d.bop_exp)
             rcd.ands
      and body = quote_value_pattern_case ~scopes ~transl stage loc rcd.body in
      Exp_desc.let_op loc (let_l :: ands_l) defs body
    | Texp_list_comprehension compr ->
      Exp_desc.list_comprehension loc
        (quote_comprehension ~scopes ~transl stage loc compr)
    | Texp_array_comprehension (Immutable, _, compr) ->
      Exp_desc.immutable_array_comprehension loc
        (quote_comprehension ~scopes ~transl stage loc compr)
    | Texp_array_comprehension (Mutable _, _, compr) ->
      Exp_desc.array_comprehension loc
        (quote_comprehension ~scopes ~transl stage loc compr)
    | Texp_overwrite _ ->
      fatal_errorf "Translquote [at %a]: Texp_overwrite" Location.print_loc
        (to_location loc)
    | Texp_hole _ ->
      fatal_errorf "Translquote [at %a]: Texp_hole" Location.print_loc
        (to_location loc)
    | Texp_instvar _ | Texp_setinstvar _ | Texp_override _ ->
      fatal_errorf "Translquote [at %a]: OOP syntax" Location.print_loc
        (to_location loc)
    | Texp_object _ ->
      fatal_errorf "Translquote [at %a]: cannot quote object construction"
        Location.print_loc (to_location loc)
    | Texp_probe _ | Texp_probe_is_enabled _ ->
      fatal_errorf "Translquote [at %a]: probes" Location.print_loc
        (to_location loc)
    | Texp_mutvar _ | Texp_letmutable _ | Texp_setmutvar _ ->
      fatal_errorf "Translquote [at %a]: mutable variables" Location.print_loc
        (to_location loc)
    | Texp_atomic_loc _ ->
      fatal_errorf "Translquote [at %a]: Texp_atomic_loc" Location.print_loc
        (to_location loc)
    | Texp_idx _ ->
      fatal_errorf "Translquote [at %a]: Texp_idx" Location.print_loc
        (to_location loc)
  in
  List.iter (update_env_without_extra ~loc) e.exp_extra;
  List.fold_right
    (quote_expression_extra ~env ~scopes stage)
    e.exp_extra (Exp_desc.wrap body)

and quote_expression ~scopes ~transl stage e : Exp.t =
  let desc = quote_expression_desc ~scopes ~transl stage e
  and attributes = quote_attributes e
  and loc = of_location ~scopes e.exp_loc in
  Exp.mk loc desc attributes |> Exp.wrap

let transl_quote ~scopes ~loc ~transl exp =
  let loc = of_location ~scopes loc in
  let exp_quoted = quote_expression ~scopes ~transl 0 exp in
  let code =
    if Hashtbl.length vars_env.env_poly = 0
    then Code.of_exp loc (quote_loc loc) exp_quoted
    else
      let free_type_vars = Hashtbl.to_seq vars_env.env_poly |> List.of_seq in
      let type_names =
        List.map (fun p -> Name.mk loc (fst p) |> Name.wrap) free_type_vars
      in
      let type_idents = List.map (fun p -> fst (snd p)) free_type_vars in
      let quote_fun =
        Lam.list_param_binding ~loc Var_type_var extract type_idents exp_quoted
      in
      Code.of_exp_with_type_vars loc (quote_loc loc) type_names quote_fun
  in
  extract (Code.wrap code)
