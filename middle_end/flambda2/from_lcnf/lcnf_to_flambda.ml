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
module G = Lcnf_globals
module E = Lcnf_env
module B = Lcnf_build
module Calls = Lcnf_calls
module Ctor = Lcnf_ctor
module Match = Lcnf_match
module Ty = Lcnf_types
module K = Flambda_kind
module KS = Flambda_kind.With_subkind
module P = Flambda_primitive
module RE = Flambda2_simplify.Rebuilt_expr
module Int = Numbers.Int

type result =
  { unit : Flambda_unit.t;
    code_slot_offsets : Slot_offsets.t Code_id.Map.t;
    module_block_size : int;
    exported_symbols : Symbol.t list;
    required_globals : Compilation_unit.t list
  }

let unsupported = Calls.unsupported

(* Allocation of constructors *)

(* Lean gives no instruction for a scalar field whose value is erased, and
   leaves that field of the object as it was allocated; here it is zero. (An
   instruction that does not follow the allocation directly is not missed: it is
   rejected, in [code].) *)
let field_value t fields key ~(ty : L.ty) =
  match List.assoc_opt key fields with
  | Some value -> ty, value
  | None -> ty, B.zero_of_ty t ty

(** Allocates a block for [ctor]: the pointer fields, then the word-sized
    scalars given by [usets] (indexed by field), then the other scalars given by
    [ssets] (indexed by byte offset). *)
let make_block t env ({ layout = ctor; tag } : Ctor.t) obj_args ~usets ~ssets
    ~body =
  let usize_fields =
    List.init ctor.usize (fun i ->
        field_value t usets (ctor.size + i) ~ty:Usize)
  in
  let scalar_fields =
    List.map
      (fun (offset, ty) -> field_value t ssets offset ~ty)
      (Ctor.sorted_scalars ctor)
  in
  if List.compare_length_with obj_args ctor.size <> 0
  then unsupported t env "constructor %s: wrong number of fields" ctor.ctor_name
  else
    let tag = Tag.Scannable.create_exn tag in
    let block_kind : P.Block_kind.t =
      match Ctor.mixed_shape ctor with
      | Some shape -> Mixed (tag, shape)
      | None -> Values (tag, List.map (fun _ -> KS.any_value) obj_args)
    in
    let fields = obj_args @ List.map snd (usize_fields @ scalar_fields) in
    B.bind_prim t env "block"
      (Variadic (Make_block (block_kind, Immutable, B.heap env), fields))
      ~body

(** Binds [binder] to a new block for [ctor]. *)
let bind_block t env (binder : L.binder) (ctor : Ctor.t) args ~usets ~ssets
    ~(body : E.t -> RE.t) =
  make_block t env ctor (E.simples_of_args t env args) ~usets ~ssets
    ~body:(fun block ->
      body (E.with_known_ctor (E.add_var env binder block) binder.var ctor))

(** The scalar fields of a constructor are set by instructions following the
    allocation, possibly with boxing operations in between. This splits the code
    after the allocation bound to [block] into those operations, the fields set,
    and the remaining code. *)
let split_scalar_initialisation ~block (k : L.code) =
  let rec split (k : L.code) hoisted usets ssets =
    let stop () = List.rev hoisted, usets, ssets, k in
    match k with
    | Uset (block', index, value, k') ->
      if Int.equal block block'
      then split k' hoisted ((index, value) :: usets) ssets
      else stop ()
    | Sset (block', offset, value, k') ->
      if Int.equal block block'
      then split k' hoisted usets ((offset, value) :: ssets)
      else stop ()
    | Let (binder, value, k') -> (
      match value with
      | Lit _ | Box _ | Unbox _ ->
        split k' ((binder, value) :: hoisted) usets ssets
      | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _ | Uproj _
      | Sproj _ | Fap _ | Pap _ | Ctor_index _ | Unsupported_value _ ->
        stop ())
    | Jp _ | Jmp _ | Cases _ | Ret _ | Unreach | Unsupported _ -> stop ()
  in
  split k [] [] []

(* Code *)

let is_return_of (k : L.code) var =
  match k with
  | Ret var' -> Int.equal var var'
  | Let _ | Jp _ | Jmp _ | Cases _ | Unreach | Uset _ | Sset _ | Unsupported _
    ->
    false

let rec code t (env : E.t) (c : L.code) : RE.t =
  match c with
  | Let (binder, value, k) -> let_ t env binder value k
  | Jp (join_point, params, handler, k) ->
    let cont = Continuation.create ~name:"jp" () in
    let handler_env, bound = B.bind_params t env params in
    let handler = code t handler_env handler in
    let env = E.add_join_point env join_point cont params in
    B.let_cont cont bound ~handler ~body:(code t env k)
  | Jmp (join_point, args) -> (
    match E.find_join_point env join_point with
    | None -> L.error "malformed LCNF: unbound join point %d" join_point
    | Some (cont, params) ->
      if List.compare_lengths params args <> 0
      then
        L.error "malformed LCNF: wrong number of arguments for join point %d"
          join_point
      else
        B.apply_cont cont
          (Ty.non_void_args params (E.simples_of_args t env args)))
  | Cases (var, type_name, alts) -> cases t env var type_name alts
  | Ret var -> B.apply_cont env.return_continuation [E.simple_of_var env var]
  | Unreach -> RE.create_invalid (Message "LCNF unreach")
  | Uset _ | Sset _ ->
    unsupported t env "scalar field update not following an allocation"
  | Unsupported reason -> unsupported t env "%s" reason

and let_ t (env : E.t) (binder : L.binder) (value : L.value) (k : L.code) : RE.t
    =
  let body env = code t env k in
  let apply (application : Calls.application) =
    match application with
    | Call call when is_return_of k binder.var ->
      (* A tail call. *)
      Calls.create_apply t env call ~continuation:env.return_continuation
    | Call _ | Closure_value _ | Load_constant _ | Inline_value _
    | Force_constant _ | Failing_application _ | Unsupported_application _ ->
      bind_application t env binder application ~body
  in
  match value with
  | Mk (name, args) -> (
    match G.find_ctor t name with
    | Some ctor when ctor.layout.usize > 0 || ctor.layout.ssize > 0 ->
      let_block_with_scalars t env binder ctor args k
    | Some _ | None -> bind_value t env binder value ~body)
  | Fap (name, args) -> apply (Calls.full_application t env name args)
  | Pap (name, args) -> apply (Calls.partial_application t env name args)
  | Ap (closure, args) -> apply (Calls.closure_application t env closure args)
  | Lit _ | Erased_value | Plain_object _ | Oproj _ | Uproj _ | Sproj _ | Box _
  | Unbox _ | Ctor_index _ | Unsupported_value _ ->
    bind_value t env binder value ~body

(** Binds [binder] to the result of an application. *)
and bind_application t env (binder : L.binder) (application : Calls.application)
    ~(body : E.t -> RE.t) : RE.t =
  let define simple = body (E.add_var env binder simple) in
  match application with
  | Call call -> Calls.bind_call t env binder.hint call ~body:define
  | Closure_value callee -> Calls.bind_callee t env callee ~body:define
  | Load_constant { symbol; ty } ->
    B.bind_prim t env binder.hint
      (B.block_load t ~field:0 (Simple.symbol symbol))
      ~body:(fun boxed -> B.bind_unboxed t env ty boxed ~body:define)
  | Inline_value value -> bind_value t env binder value ~body
  | Force_constant { index; force; ty } ->
    Calls.bind_forced t env binder.hint ~index force ~body:(fun boxed ->
        B.bind_unboxed t env ty boxed ~body:define)
  | Failing_application message -> Calls.fail t env message
  | Unsupported_application reason -> unsupported t env "%s" reason

and let_block_with_scalars t env (binder : L.binder) ctor args k =
  let hoisted, usets, ssets, k =
    split_scalar_initialisation ~block:binder.var k
  in
  let rec bind_hoisted env = function
    | (binder', value) :: hoisted ->
      bind_value t env binder' value ~body:(fun env -> bind_hoisted env hoisted)
    | [] ->
      let resolve = List.map (fun (key, var) -> key, E.simple_of_var env var) in
      bind_block t env binder ctor args ~usets:(resolve usets)
        ~ssets:(resolve ssets) ~body:(fun env -> code t env k)
  in
  bind_hoisted env hoisted

and bind_value t env (binder : L.binder) (value : L.value) ~(body : E.t -> RE.t)
    : RE.t =
  let define simple = body (E.add_var env binder simple) in
  let ctor_of_block block name : Ctor.t option =
    match Option.bind name (G.find_ctor t) with
    | Some _ as ctor -> ctor
    | None -> E.known_ctor env block
  in
  let load_unboxed ~field block ctor ~ty =
    match ctor_of_block block ctor with
    | None -> unsupported t env "scalar projection from an unknown constructor"
    | Some (ctor : Ctor.t) -> (
      match B.unboxed_load t ctor ~field ~ty (E.simple_of_var env block) with
      | None ->
        unsupported t env "constructor %s has no unboxed fields"
          ctor.layout.ctor_name
      | Some prim -> B.bind_prim t env binder.hint prim ~body:define)
  in
  match value with
  | Lit lit -> (
    match B.literal t lit, lit with
    | Some simple, _ -> define simple
    | None, Nat digits ->
      Calls.bind_call t env binder.hint
        (Calls.runtime_helper_call "oxcaml_cstr_to_nat"
           [Simple.symbol (G.string_symbol t digits)])
        ~body:define
    | None, Bytes contents ->
      (* A new array each time, made from a string with the same bytes. *)
      Calls.bind_call t env binder.hint
        (Calls.runtime_helper_call "lean_string_to_utf8"
           [Simple.symbol (G.string_symbol t contents)])
        ~body:define
    | None, (Str _ | U8 _ | U16 _ | U32 _ | U64 _ | Usize_lit _ | F64 _ | F32 _)
      ->
      unsupported t env "literal")
  | Erased_value -> define (G.erased t)
  | Mk (name, args) -> (
    match G.find_ctor t name with
    | None -> unsupported t env "unknown constructor %s" name
    | Some ctor ->
      if Ctor.is_block ctor.layout
      then bind_block t env binder ctor args ~usets:[] ~ssets:[] ~body
      else define (G.tagged_int t ctor.tag))
  | Plain_object (tag, args) ->
    let fields = E.simples_of_args t env args in
    let block_kind : P.Block_kind.t =
      Values
        (Tag.Scannable.create_exn tag, List.map (fun _ -> KS.any_value) fields)
    in
    B.bind_prim t env binder.hint
      (Variadic (Make_block (block_kind, Immutable, B.heap env), fields))
      ~body:define
  | Ctor_index (type_name, var) -> (
    match G.find_inductive t type_name with
    | None ->
      unsupported t env
        "constructor index at the type %s, whose constructors are not given"
        type_name
    | Some [] ->
      (* No value has this type. *)
      Calls.fail t env ("constructor index at the empty type " ^ type_name)
    | Some (_ :: _ as ctors) -> ctor_index t env binder var ctors ~body)
  | Oproj (field, block, ctor) ->
    B.bind_prim t env binder.hint
      (B.block_load t ?ctor:(ctor_of_block block ctor) ~field
         (E.simple_of_var env block))
      ~body:define
  | Uproj (field, block, ctor) -> load_unboxed ~field block ctor ~ty:Usize
  | Sproj (offset, block, ctor) -> (
    match ctor_of_block block ctor with
    | None -> unsupported t env "scalar projection from an unknown constructor"
    | Some (ctor : Ctor.t) -> (
      match Ctor.scalar_field ctor.layout ~offset with
      | None ->
        unsupported t env "constructor %s has no scalar at offset %d"
          ctor.layout.ctor_name offset
      | Some (field, ty) ->
        load_unboxed ~field block (Some ctor.layout.ctor_name) ~ty))
  | Box (ty, var) ->
    B.bind_boxed t env ty (E.simple_of_var env var) ~body:define
  | Unbox var ->
    B.bind_unboxed t env binder.ty (E.simple_of_var env var) ~body:define
  | Unsupported_value reason -> unsupported t env "%s" reason
  | Fap (name, args) ->
    bind_application t env binder (Calls.full_application t env name args) ~body
  | Pap (name, args) ->
    bind_application t env binder
      (Calls.partial_application t env name args)
      ~body
  | Ap (closure, args) ->
    bind_application t env binder
      (Calls.closure_application t env closure args)
      ~body

(** Binds [binder] to the index of the constructor of [var] among [ctors], all
    the constructors of its type, as a natural number. *)
and ctor_index t env (binder : L.binder) var ctors ~(body : E.t -> RE.t) : RE.t
    =
  let scrutinee, ty = E.find_var env var in
  let cont = Continuation.create ~name:"ctor_index" () in
  let index, param = B.fresh_param binder.hint KS.any_value in
  let arms =
    List.map
      (fun (ctor : Ctor.t) ->
        Match.arm ctor cont [G.tagged_int t ctor.layout.cidx])
      ctors
  in
  B.let_cont cont [param]
    ~handler:(body (E.add_var env binder (Simple.var index)))
    ~body:(Match.dispatch t env ~scrutinee ~ty arms)

and cases t env var type_name (alts : L.alt list) : RE.t =
  let scrutinee, ty = E.find_var env var in
  let explicit =
    List.filter_map
      (function
        | L.Alt (name, k) ->
          Some
            (Option.map
               (fun ctor -> ctor, k, Continuation.create ~name:"alt" ())
               (G.find_ctor t name))
        | L.Default _ -> None)
      alts
    |> Misc.Stdlib.List.some_if_all_elements_are_some
  in
  let default =
    List.find_map
      (function
        | L.Default k -> Some (k, Continuation.create ~name:"default" ())
        | L.Alt _ -> None)
      alts
  in
  let all_ctors =
    match type_name with None -> [] | Some name -> G.ctors_of_type t name
  in
  let arms explicit =
    Match.arms_with_default ~all_ctors
      ~explicit_arms:
        (List.map (fun (ctor, _, cont) -> Match.arm ctor cont []) explicit)
      ~default_cont:(Option.map snd default)
  in
  match explicit, Option.bind explicit arms with
  | None, _ -> unsupported t env "match on an unknown constructor"
  | Some _, None -> unsupported t env "match with a default on an unknown type"
  | Some explicit, Some arms ->
    let body = Match.dispatch t env ~scrutinee ~ty arms in
    let body =
      match default with
      | None -> body
      | Some (k, cont) -> B.let_cont cont [] ~handler:(code t env k) ~body
    in
    List.fold_left
      (fun body (ctor, k, cont) ->
        B.let_cont cont []
          ~handler:(code t (E.with_known_ctor env var ctor) k)
          ~body)
      body explicit

(* Declarations *)

(** Lean's [@[inline]] is only followed for functions that are not recursive.
    Lean has already done what [@[macro_inline]] and [@[inline_if_reduce]] ask
    for. *)
let inline_attribute (decl : L.decl) ~(recursive : Recursive.t) :
    Inline_attribute.t =
  match decl.inline, recursive with
  | Noinline, _ -> Never_inline
  | (Inline | Always_inline), Non_recursive -> Always_inline
  | (Inline | Always_inline), Recursive
  | (Default_inline | Macro_inline | Inline_if_reduce), _ ->
    Default_inline

let create_code (t : G.t) (decl : L.decl) code_id ~(recursive : Recursive.t)
    params_and_body =
  let params_arity = Ty.param_arity decl.params in
  Code.create code_id
    ~params_and_body:
      (RE.Function_params_and_body.to_function_params_and_body params_and_body
         B.are_rebuilding)
    ~free_names_of_params_and_body:
      (RE.Function_params_and_body.free_names params_and_body)
    ~newer_version_of:None ~params_arity
    ~param_modes:
      (List.map
         (fun _ -> Alloc_mode.For_types.heap)
         (Flambda_arity.unarize params_arity))
    ~first_complex_local_param:
      (First_complex_local_param.Index (Flambda_arity.num_params params_arity))
    ~result_arity:(Ty.result_arity decl.result)
    ~result_types:Unknown ~result_mode:Lambda.not_alloc_stack ~stub:false
    ~inline:(inline_attribute decl ~recursive)
    ~zero_alloc_attribute:Default_zero_alloc ~is_a_functor:false
    ~is_opaque:false ~recursive
    ~cost_metrics:(RE.Function_params_and_body.cost_metrics params_and_body)
    ~inlining_arguments:(Inlining_arguments.create ~round:0)
    ~poll_attribute:Default ~regalloc_attribute:Default_regalloc
    ~regalloc_param_attribute:Default_regalloc_params ~cold:false
    ~dbg:(B.decl_debuginfo t decl)
    ~fdo_entry_annotation:Fdo_annotation.With_body_hash.empty ~is_tupled:false
    ~is_my_closure_used:
      (RE.Function_params_and_body.is_my_closure_used params_and_body)
    ~inlining_decision:Not_yet_decided
    ~absolute_history:(Inlining_history.Absolute.empty t.compilation_unit)
    ~relative_history:Inlining_history.Relative.empty
    ~loopify:Default_loopify_and_not_tailrec

(** The code of a function. If it is defined recursively, [recursive_group]
    names the functions being defined with it; references to those are coerced
    to the next recursion depth, which is how Flambda 2 identifies recursive
    uses. With [finish], the body computes a value of the given type, which that
    function turns into code returning the result of [decl]. *)
let function_code t ~(recursive_group : string list option)
    ~(finish : (L.ty * (E.t -> Simple.t -> RE.t)) option) (decl : L.decl)
    code_id (body : L.code) =
  let my_closure = Variable.create "my_closure" K.value in
  let alloc_region = Variable.create "my_region" K.region in
  let my_depth = Variable.create "my_depth" K.rec_info in
  let next_depth = Variable.create "next_depth" K.rec_info in
  let return_continuation = Continuation.create ~sort:Return () in
  let exn_handler = Continuation.create () in
  let to_next_depth =
    Coercion.change_depth
      ~from:(Rec_info_expr.var my_depth)
      ~to_:(Rec_info_expr.var next_depth)
  in
  let env =
    E.create ~return_continuation ~return_ty:decl.result ~exn_handler
      ~alloc_region
      ~recursive_group:
        (Option.map (fun names -> names, to_next_depth) recursive_group)
      ~dbg:(B.decl_debuginfo t decl)
  in
  let env, params = B.bind_params t env decl.params in
  let body =
    match finish with
    | None -> code t env body
    | Some (ty, finish) ->
      let cont = Continuation.create ~name:"computed" () in
      let var, param = B.fresh_param "computed" (Ty.kind_of_ty ty) in
      B.let_cont cont [param]
        ~handler:(finish env (Simple.var var))
        ~body:
          (code t { env with return_continuation = cont; return_ty = ty } body)
  in
  let body, (recursive : Recursive.t) =
    match recursive_group with
    | None -> body, Non_recursive
    | Some _ ->
      let bound_next_depth =
        Bound_var.create next_depth Flambda_debug_uid.none Name_mode.normal
      in
      ( B.create_let t
          (Bound_pattern.singleton bound_next_depth)
          (Flambda.Named.create_rec_info
             (Rec_info_expr.succ (Rec_info_expr.var my_depth)))
          ~body,
        Recursive )
  in
  RE.Function_params_and_body.create ~return_continuation
    ~exn_continuation:exn_handler
    (Bound_parameters.create params)
    ~body ~my_closure
    ~my_alloc_mode:(Alloc_mode.For_applications.not_alloc_stack ~alloc_region)
    ~my_depth
  |> create_code t decl code_id ~recursive

(** The code of the closure that stands for erased values: it takes one argument
    and returns the closure, so applying it to any number of arguments gives it
    back. *)
let erased_code (t : G.t) =
  let decl : L.decl =
    { name = "erased";
      is_root = false;
      params = [{ var = 0; hint = "argument"; ty = Tobject }];
      result = Tobject;
      loc = None;
      inline = Default_inline;
      body = Code Unreach
    }
  in
  let my_closure = Variable.create "my_closure" K.value in
  let alloc_region = Variable.create "my_region" K.region in
  let return_continuation = Continuation.create ~sort:Return () in
  let exn_handler = Continuation.create () in
  let env =
    E.create ~return_continuation ~return_ty:decl.result ~exn_handler
      ~alloc_region ~recursive_group:None ~dbg:Debuginfo.none
  in
  let (_ : E.t), params = B.bind_params t env decl.params in
  RE.Function_params_and_body.create ~return_continuation
    ~exn_continuation:exn_handler
    (Bound_parameters.create params)
    ~body:(B.apply_cont return_continuation [Simple.var my_closure])
    ~my_closure
    ~my_alloc_mode:(Alloc_mode.For_applications.not_alloc_stack ~alloc_region)
    ~my_depth:(Variable.create "my_depth" K.rec_info)
  |> create_code t decl t.erased.erased_code_id ~recursive:Non_recursive

(* The compilation unit *)

(* Lean's library takes an element out of an array before it computes the one to
   put back, as [Array.modify] does, by storing a placeholder in its place: with
   reference counts the element can then be updated in place. Here that is one
   more update of the array for nothing. So where an array made by storing at an
   index is only ever used to store at that index again, the first store is left
   out and the second is made in the array that the first was given. Nothing
   else could have seen the array in between.

   The unchecked stores of the runtime stop the program if the index is out of
   bounds. So that the program stops no later than it did, the first store is
   only left out after an unchecked read of the same array at the same index:
   the index is then known to be in bounds. *)

type array_index =
  | Nat_index
  | Usize_index

type array_access =
  | Read of array_index
  | Store of array_index

let array_access_of_extern c_name =
  match c_name with
  | "lean_array_fget" | "lean_array_fget_borrowed" -> Some (Read Nat_index)
  | "lean_array_uget" | "lean_array_uget_borrowed" -> Some (Read Usize_index)
  | "lean_array_fset" -> Some (Store Nat_index)
  | "lean_array_uset" -> Some (Store Usize_index)
  | _ -> None

let same_index (a : array_index) (b : array_index) =
  match a, b with
  | Nat_index, Nat_index | Usize_index, Usize_index -> true
  | (Nat_index | Usize_index), _ -> false

let var_of_arg (arg : L.arg) =
  match arg with Var var -> Some var | Erased_arg -> None

let arg_uses var arg =
  match var_of_arg arg with Some v when v = var -> 1 | Some _ | None -> 0

let args_uses var args =
  List.fold_left (fun uses arg -> uses + arg_uses var arg) 0 args

let var_uses var v = if v = var then 1 else 0

let value_uses var (value : L.value) =
  match value with
  | Lit _ | Erased_value | Unsupported_value _ -> 0
  | Ap (closure, args) -> var_uses var closure + args_uses var args
  | Mk (_, args) | Plain_object (_, args) | Fap (_, args) | Pap (_, args) ->
    args_uses var args
  | Oproj (_, v, _)
  | Uproj (_, v, _)
  | Sproj (_, v, _)
  | Box (_, v)
  | Unbox v
  | Ctor_index (_, v) ->
    var_uses var v

let rec code_uses var (c : L.code) =
  match c with
  | Let (_, value, k) -> value_uses var value + code_uses var k
  | Jp (_, _, handler, k) -> code_uses var handler + code_uses var k
  | Jmp (_, args) -> args_uses var args
  | Cases (v, _, alts) ->
    List.fold_left
      (fun uses (alt : L.alt) ->
        match alt with Alt (_, k) | Default k -> uses + code_uses var k)
      (var_uses var v) alts
  | Ret v -> var_uses var v
  | Uset (block, _, v, k) | Sset (block, _, v, k) ->
    var_uses var block + var_uses var v + code_uses var k
  | Unreach | Unsupported _ -> 0

type array_operation =
  { name : string;
    access : array_access;
    array : L.var;
    index : L.var;
    args : L.arg list
  }

(** What [value] does to an array, if it is a call of one of the unchecked
    operations on variables: both take a type, the array and the index first and
    a proof last, and a store takes the element before the proof. *)
let array_operation ~access (value : L.value) =
  match value with
  | Fap (name, args) -> (
    match access name, List.map var_of_arg args with
    | Some (Read _ as access), [None; Some array; Some index; None]
    | ( Some (Store _ as access),
        [None; Some array; Some index; Some (_ : L.var); None] ) ->
      Some { name; access; array; index; args }
    | (Some (Read _ | Store _) | None), _ -> None)
  | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _ | Uproj _
  | Sproj _ | Pap _ | Box _ | Unbox _ | Ctor_index _ | Unsupported_value _ ->
    None

(** [c] with its store by [first.name] at [first.index] into [stored] made in
    [first.array] instead, if it has one. *)
let rec store_into ~access ~(first : array_operation) ~stored (c : L.code) :
    L.code option =
  let store_into = store_into ~access ~first ~stored in
  match c with
  | Let (binder, value, k) -> (
    let second =
      match array_operation ~access value with
      | Some { name; access = Store _; array; index; args }
        when String.equal name first.name
             && array = stored && index = first.index ->
        Some
          (List.map
             (fun (arg : L.arg) : L.arg ->
               match var_of_arg arg with
               | Some v when v = stored -> Var first.array
               | Some _ | None -> arg)
             args)
      | Some { access = Store _ | Read _; _ } | None -> None
    in
    match second with
    | Some args -> Some (Let (binder, Fap (first.name, args), k))
    | None ->
      Option.map (fun k : L.code -> Let (binder, value, k)) (store_into k))
  | Jp (jp, params, handler, k) -> (
    match store_into handler with
    | Some handler -> Some (Jp (jp, params, handler, k))
    | None ->
      Option.map (fun k : L.code -> Jp (jp, params, handler, k)) (store_into k))
  | Cases (v, type_name, alts) ->
    (* The store is in one alternative at most, as it is the only use. *)
    let found = ref false in
    let alts =
      List.map
        (fun (alt : L.alt) : L.alt ->
          let k = match alt with Alt (_, k) | Default k -> k in
          match store_into k, alt with
          | None, _ -> alt
          | Some k, Alt (ctor, _) ->
            found := true;
            Alt (ctor, k)
          | Some k, Default _ ->
            found := true;
            Default k)
        alts
    in
    if !found then Some (Cases (v, type_name, alts)) else None
  | Uset (block, field, v, k) ->
    Option.map (fun k : L.code -> Uset (block, field, v, k)) (store_into k)
  | Sset (block, offset, v, k) ->
    Option.map (fun k : L.code -> Sset (block, offset, v, k)) (store_into k)
  | Jmp _ | Ret _ | Unreach | Unsupported _ -> None

(** [read] lists the unchecked reads that have been made where [c] runs: the
    array, the index and how the index is given. *)
let rec merge_array_stores ~access ~read (c : L.code) : L.code =
  let merge = merge_array_stores ~access in
  match c with
  | Let (binder, value, k) -> (
    let operation = array_operation ~access value in
    let merged =
      match operation with
      | Some ({ access = Store by; array; index; name = _; args = _ } as first)
        when List.exists
               (fun (a, i, by') -> a = array && i = index && same_index by by')
               read
             && code_uses binder.var k = 1 ->
        store_into ~access ~first ~stored:binder.var k
      | Some { access = Store _ | Read _; _ } | None -> None
    in
    match merged with
    | Some k -> merge ~read k
    | None ->
      let read =
        match operation with
        | Some { access = Read by; array; index; name = _; args = _ } ->
          (array, index, by) :: read
        | Some { access = Store _; _ } | None -> read
      in
      Let (binder, value, merge ~read k))
  | Jp (jp, params, handler, k) ->
    Jp (jp, params, merge ~read handler, merge ~read k)
  | Cases (v, type_name, alts) ->
    Cases
      ( v,
        type_name,
        List.map
          (fun (alt : L.alt) : L.alt ->
            match alt with
            | Alt (ctor, k) -> Alt (ctor, merge ~read k)
            | Default k -> Default (merge ~read k))
          alts )
  | Uset (block, field, v, k) -> Uset (block, field, v, merge ~read k)
  | Sset (block, offset, v, k) -> Sset (block, offset, v, merge ~read k)
  | Jmp _ | Ret _ | Unreach | Unsupported _ -> c

let merge_array_stores (program : L.t) : L.t =
  let externs =
    List.fold_left
      (fun externs (decl : L.decl) ->
        match decl.body with
        | Extern c_name -> (
          match array_access_of_extern c_name with
          | Some access -> Misc.Stdlib.String.Map.add decl.name access externs
          | None -> externs)
        | Code _ | Once _ | Init _ | Import _ | Extern_unsupported _ -> externs)
      Misc.Stdlib.String.Map.empty program.decls
  in
  let access name = Misc.Stdlib.String.Map.find_opt name externs in
  let merge c = merge_array_stores ~access ~read:[] c in
  let decls =
    List.map
      (fun (decl : L.decl) ->
        match decl.body with
        | Code c -> { decl with body = Code (merge c) }
        | Once c -> { decl with body = Once (merge c) }
        | Init _ | Import _ | Extern _ | Extern_unsupported _ -> decl)
      program.decls
  in
  { program with decls }

let check_unit_name compilation_unit (program : L.t) =
  let expected = Lcnf_names.unit_name_of_module program.module_name in
  let actual = Compilation_unit.name_as_string compilation_unit in
  if not (String.equal expected actual)
  then
    L.error
      "this file holds the Lean module %s, which must be compiled as the unit \
       %s, not %s"
      program.module_name expected actual

let convert ~machine_width ~compilation_unit (program : L.t) : result =
  L.report_errors ~file:program.file @@ fun () ->
  check_unit_name compilation_unit program;
  Lcnf_runtime.check_is_available ();
  let program = merge_array_stores program in
  let t = G.create ~machine_width ~compilation_unit program in
  let return_continuation =
    Continuation.create ~sort:Toplevel_return ~name:"ret" ()
  in
  let exn_handler = Continuation.create ~name:"exn" () in
  let toplevel_my_alloc_region =
    Variable.create "toplevel_alloc_region" K.region
  in
  (* Nothing returns to the return continuation of this environment: [Lcnf_unit]
     gives the code of each constant its own. *)
  let env =
    E.create ~return_continuation ~return_ty:Tobject ~exn_handler
      ~alloc_region:toplevel_my_alloc_region ~recursive_group:None
      ~dbg:Debuginfo.none
  in
  let module_symbol =
    Flambda2_import.Symbol.for_compilation_unit compilation_unit
    |> Symbol.create_wrapped
  in
  let { Lcnf_unit.body; module_block_size; exported_symbols } =
    Lcnf_unit.create t env program ~module_symbol ~return_continuation
      ~function_code:(function_code t) ~code:(code t) ~erased_code:(fun () ->
        erased_code t)
  in
  Lcnf_unit.report_problems t program;
  let unit =
    Flambda_unit.create ~return_continuation ~exn_continuation:exn_handler
      ~toplevel_my_alloc_region
      ~body:(RE.to_expr body B.are_rebuilding)
      ~module_symbol
  in
  { unit;
    code_slot_offsets = Lcnf_unit.code_slot_offsets t;
    module_block_size;
    exported_symbols;
    required_globals = Lcnf_unit.required_globals t
  }
