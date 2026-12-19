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
module Acc = Lcnf_acc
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

let unsupported = Calls.unsupported

(* Allocation of constructors *)

(* Lean emits no instruction to set a scalar field whose value is erased, and
   leaves that field of the object as it was allocated. Here such a field is set
   to zero. An instruction that does not directly follow the allocation is not
   lost, since [code] rejects it. *)
let field_value t fields key ~(ty : L.ty) =
  match List.assoc_opt key fields with
  | Some value -> ty, value
  | None -> ty, B.zero_of_ty t ty

(** Allocates a block for [ctor], with the word-sized scalars given by [usets]
    (by field) and the other scalars given by [ssets] (by byte offset). *)
let make_block t env (c : Ctor.t) obj_args ~usets ~ssets ~body =
  let ctor = Ctor.layout c in
  let usize_fields =
    List.init ctor.usize (fun i ->
        field_value t usets (ctor.size + i) ~ty:Usize)
  in
  let scalar_fields =
    List.map (fun (offset, ty) -> field_value t ssets offset ~ty) ctor.scalars
  in
  if List.compare_length_with obj_args ctor.size <> 0
  then
    Misc.fatal_errorf
      "Lcnf_to_flambda: %s applied to %d fields (Lcnf.read_file checks their \
       number)"
      ctor.ctor_name (List.length obj_args)
  else
    let tag = Tag.Scannable.create_exn (Ctor.tag c) in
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
let bind_block acc t env (binder : L.binder) (ctor : Ctor.t) args ~usets ~ssets
    ~(body : E.t -> RE.t) =
  make_block t env ctor (E.simples_of_args acc env args) ~usets ~ssets
    ~body:(fun block ->
      body (E.with_known_ctor (E.add_var env binder block) binder.var ctor))

(** The scalar fields of a constructor are set by instructions following the
    allocation, possibly with boxing operations in between. This function splits
    the code after the allocation bound to [block] into those operations, the
    fields set and the remaining code. *)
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
      | Sproj _ | Fap _ | Pap _ | Ctor_index _ ->
        stop ())
    | Jp _ | Jmp _ | Cases _ | Ret _ | Unreach -> stop ()
  in
  split k [] [] []

(* Comparison of addresses *)

let args_use var =
  List.exists (fun (arg : L.arg) ->
      match arg with Var var' -> Int.equal var var' | Erased_arg -> false)

let value_uses var (value : L.value) =
  match value with
  | Lit _ | Erased_value -> false
  | Ap (closure, args) -> Int.equal var closure || args_use var args
  | Mk (_, args) | Plain_object (_, args) | Fap (_, args) | Pap (_, args) ->
    args_use var args
  | Oproj (_, var')
  | Uproj (_, var')
  | Sproj (_, _, var')
  | Box (_, var')
  | Unbox var'
  | Ctor_index (_, var') ->
    Int.equal var var'

(** Whether the code uses the value of the variable. *)
let rec uses var (c : L.code) =
  match c with
  | Let (_, value, k) -> value_uses var value || uses var k
  | Jp (_, _, handler, k) -> uses var handler || uses var k
  | Jmp (_, args) -> args_use var args
  | Cases (scrutinee, _, alts) ->
    Int.equal var scrutinee
    || List.exists
         (fun (alt : L.alt) ->
           match alt with Alt (_, k) | Default k -> uses var k)
         alts
  | Ret var' -> Int.equal var var'
  | Unreach -> false
  | Uset (block, _, value, k) | Sset (block, _, value, k) ->
    Int.equal var block || Int.equal var value || uses var k

(** Whether [name] is the declaration of the function [c_name] of the runtime.
*)
let is_runtime_function t name c_name =
  match G.find_global t name with
  | Some (Runtime { decl; field = _ }) -> (
    match decl.body with
    | Extern c_name' -> String.equal c_name c_name'
    | Code _ | Once _ | Init _ | Import _ | Extern_unsupported _ -> false)
  | Some
      ( Function _ | Constant _ | Inlined_constant _ | Lazy_constant _
      | Recomputed_constant _ | Imported _ | External _ | Missing_extern _
      | Missing_declaration | Unsupported_global _ )
  | None ->
    false

(** The variable whose address the value is, if the value is a call of
    [ptrAddrUnsafe]. *)
let address_operand t (value : L.value) =
  match value with
  | Fap (name, [_; arg]) when is_runtime_function t name "lean_ptr_addr" -> (
    match arg with Var var -> Some var | Erased_arg -> None)
  | Fap _ | Pap _ | Ap _ | Lit _ | Erased_value | Mk _ | Plain_object _
  | Oproj _ | Uproj _ | Sproj _ | Box _ | Unbox _ | Ctor_index _ ->
    None

(** Whether the value is the comparison for equality of the two variables, which
    are of type [USize], in either order. *)
let is_comparison_of t (value : L.value) var var' =
  match value with
  | Fap (name, [x; y]) when is_runtime_function t name "lean_usize_dec_eq" -> (
    match x, y with
    | Var x, Var y ->
      (Int.equal x var && Int.equal y var')
      || (Int.equal x var' && Int.equal y var)
    | Var _, Erased_arg | Erased_arg, (Var _ | Erased_arg) -> false)
  | Fap _ | Pap _ | Ap _ | Lit _ | Erased_value | Mk _ | Plain_object _
  | Oproj _ | Uproj _ | Sproj _ | Box _ | Unbox _ | Ctor_index _ ->
    false

(** Lean inlines [ptrEq a b] to two calls of [ptrAddrUnsafe] followed by a
    comparison of the two addresses. If [value], which is bound to [binder], and
    the code [k] that follows have that form, and the addresses are not used
    again, this function returns the variables [a] and [b], the binder of the
    result of the comparison and the code that follows the comparison.

    Two values have the same address exactly when they are physically equal. The
    address of an immediate is an odd number that determines the immediate. The
    address of an object is an even number that no other object has (see
    [lean_ptr_addr] in the runtime). The comparison is therefore translated to
    physical equality. Unlike [ptrAddrUnsafe], physical equality does not record
    a number for either object. *)
let address_comparison t (binder : L.binder) (value : L.value) (k : L.code) =
  match address_operand t value, k with
  | Some a, Let (binder', value', Let (result, comparison, k)) -> (
    match address_operand t value' with
    | Some b
      when is_comparison_of t comparison binder.var binder'.var
           && (not (uses binder.var k))
           && not (uses binder'.var k) ->
      Some (a, b, result, k)
    | Some _ | None -> None)
  | ( (Some _ | None),
      (Let _ | Jp _ | Jmp _ | Cases _ | Ret _ | Unreach | Uset _ | Sset _) ) ->
    None

(* Code *)

let is_return_of (k : L.code) var =
  match k with
  | Ret var' -> Int.equal var var'
  | Let _ | Jp _ | Jmp _ | Cases _ | Unreach | Uset _ | Sset _ -> false

let rec code acc t (env : E.t) (c : L.code) : RE.t =
  match c with
  | Let (binder, value, k) -> let_ acc t env binder value k
  | Jp (join_point, params, handler, k) ->
    let cont = Continuation.create ~name:"jp" () in
    let handler_env, bound = B.bind_params t env params in
    let handler = code acc t handler_env handler in
    let env = E.add_join_point env join_point cont params in
    B.let_cont cont bound ~handler ~body:(code acc t env k)
  | Jmp (join_point, args) -> (
    match E.find_join_point env join_point with
    | None ->
      L.error "Jump to join point %d, which is not bound here" join_point
    | Some (cont, params) ->
      if List.compare_lengths params args <> 0
      then
        L.error "Jump to join point %d with %d arguments; it has %d parameters"
          join_point (List.length args) (List.length params)
      else
        B.apply_cont cont
          (Ty.non_void_args params (E.simples_of_args acc env args)))
  | Cases (var, type_name, alts) -> cases acc t env var type_name alts
  | Ret var ->
    let return = E.return_continuation env in
    B.apply_cont return [E.simple_of_var env var]
  | Unreach ->
    (* [Invalid] is used deliberately. Lean's compiler has proved that this code
       is not reached, and Simplify may use that fact to remove the branches
       leading to it. Only unsafe code can reach it. Lean panics in that case,
       whereas here the behaviour is undefined (see
       LEAN-SEMANTIC-DIFFERENCES.md). *)
    RE.create_invalid (Message "LCNF unreach")
  | Uset _ | Sset _ ->
    unsupported acc t env
      "uset or sset that does not directly follow the allocation of its block"

and let_ acc t (env : E.t) (binder : L.binder) (value : L.value) (k : L.code) :
    RE.t =
  let body env = code acc t env k in
  match value with
  | Mk (name, args) -> (
    match G.find_ctor t name with
    | Some ctor
      when (Lcnf_ctor.layout ctor).usize > 0
           || (Lcnf_ctor.layout ctor).ssize > 0 ->
      let_block_with_scalars acc t env binder ctor args k
    | Some _ | None -> bind_value acc t env binder value ~body)
  | Fap _ | Pap _ | Ap _ | Lit _ | Erased_value | Plain_object _ | Oproj _
  | Uproj _ | Sproj _ | Box _ | Unbox _ | Ctor_index _ -> (
    match address_comparison t binder value k with
    | Some (a, b, result, k) ->
      B.bind_prim t env result.hint
        (Binary (Phys_equal Eq, E.simple_of_var env a, E.simple_of_var env b))
        ~body:(fun equal -> code acc t (E.add_var env result equal) k)
    | None ->
      bind_value acc t env binder value ~tail:(is_return_of k binder.var) ~body)

(** Binds [binder] to the result of an application. *)
and bind_application acc t env (binder : L.binder)
    (application : Calls.application) ~(body : E.t -> RE.t) : RE.t =
  let define simple = body (E.add_var env binder simple) in
  match application with
  | Call call -> Calls.bind_call acc t env binder.hint call ~body:define
  | Closure_value callee -> Calls.bind_callee acc t env callee ~body:define
  | Load_constant { symbol; ty } ->
    B.bind_prim t env binder.hint
      (B.block_load t ~field:0 (Simple.symbol symbol))
      ~body:(fun boxed -> B.bind_unboxed t env ty boxed ~body:define)
  | Inline_value value -> bind_value acc t env binder value ~body
  | Force_constant { index; force; ty } ->
    Calls.bind_forced acc t env binder.hint ~index force ~body:(fun boxed ->
        B.bind_unboxed t env ty boxed ~body:define)
  | Failing_application message -> Calls.fail acc t env message
  | Unsupported_application reason -> unsupported acc t env "%s" reason

and let_block_with_scalars acc t env (binder : L.binder) ctor args k =
  let hoisted, usets, ssets, k =
    split_scalar_initialisation ~block:binder.var k
  in
  let rec bind_hoisted env = function
    | (binder', value) :: hoisted ->
      bind_value acc t env binder' value ~body:(fun env ->
          bind_hoisted env hoisted)
    | [] ->
      let resolve = List.map (fun (key, var) -> key, E.simple_of_var env var) in
      bind_block acc t env binder ctor args ~usets:(resolve usets)
        ~ssets:(resolve ssets) ~body:(fun env -> code acc t env k)
  in
  bind_hoisted env hoisted

(** [tail] indicates that [body] returns the value, so that a call can be made a
    tail call. *)
and bind_value ?(tail = false) acc t (env : E.t) (binder : L.binder)
    (value : L.value) ~(body : E.t -> RE.t) : RE.t =
  let define simple = body (E.add_var env binder simple) in
  let apply (application : Calls.application) =
    match application with
    | Call call when tail ->
      Calls.create_apply acc t env call
        ~continuation:(E.return_continuation env)
    | Call _ | Closure_value _ | Load_constant _ | Inline_value _
    | Force_constant _ | Failing_application _ | Unsupported_application _ ->
      bind_application acc t env binder application ~body
  in
  let load_unboxed ~field block ~ty =
    match E.known_ctor env block with
    | None ->
      unsupported acc t env
        "projection of an unboxed field of variable %d, whose constructor is \
         not known"
        block
    | Some (ctor : Ctor.t) -> (
      match B.unboxed_load t ctor ~field ~ty (E.simple_of_var env block) with
      | None ->
        unsupported acc t env "constructor %s has no unboxed fields"
          (Lcnf_ctor.layout ctor).ctor_name
      | Some prim -> B.bind_prim t env binder.hint prim ~body:define)
  in
  match value with
  | Lit lit -> Calls.bind_literal acc t env binder.hint lit ~body:define
  | Erased_value -> define (Acc.erased acc)
  | Mk (name, args) -> (
    match G.find_ctor t name with
    | None ->
      Misc.fatal_errorf
        "Lcnf_to_flambda: unknown constructor %s (Lcnf.read_file checks that \
         each is in the file)"
        name
    | Some ctor ->
      if Ctor.is_block (Lcnf_ctor.layout ctor)
      then bind_block acc t env binder ctor args ~usets:[] ~ssets:[] ~body
      else define (G.tagged_int t (Lcnf_ctor.tag ctor)))
  | Plain_object (tag, args) ->
    let fields = E.simples_of_args acc env args in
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
      Misc.fatal_errorf
        "Lcnf_to_flambda: unknown type %s (Lcnf.read_file checks that each is \
         in the file)"
        type_name
    | Some [] ->
      (* No value has this type. *)
      Calls.fail acc t env
        (Printf.sprintf
           "The constructor index of a value of the empty type %s is requested \
            %s"
           (L.display_name type_name) (Calls.site env))
    | Some (_ :: _ as ctors) -> ctor_index acc t env binder var ctors ~body)
  | Oproj (field, block) ->
    B.bind_prim t env binder.hint
      (B.block_load t ?ctor:(E.known_ctor env block) ~field
         (E.simple_of_var env block))
      ~body:define
  | Uproj (field, block) -> load_unboxed ~field block ~ty:Usize
  | Sproj (base, offset, block) -> (
    match E.known_ctor env block with
    | None ->
      unsupported acc t env
        "projection of the scalar at byte %d of variable %d, whose constructor \
         is not known"
        offset block
    | Some (ctor : Ctor.t) -> (
      let layout = Lcnf_ctor.layout ctor in
      if base <> layout.size + layout.usize
      then
        L.error "sproj of %s with base %d; expected %d"
          (L.display_name layout.ctor_name)
          base
          (layout.size + layout.usize);
      match Ctor.scalar_field layout ~offset with
      | None ->
        unsupported acc t env "constructor %s has no scalar at byte %d"
          layout.ctor_name offset
      | Some (field, ty) -> load_unboxed ~field block ~ty))
  | Box (ty, var) ->
    B.bind_boxed t env ty (E.simple_of_var env var) ~body:define
  | Unbox var ->
    B.bind_unboxed t env binder.ty (E.simple_of_var env var) ~body:define
  | Fap (name, args) -> apply (Calls.full_application acc t env name args)
  | Pap (name, args) -> apply (Calls.partial_application acc t env name args)
  | Ap (closure, args) -> apply (Calls.closure_application acc env closure args)

(** Binds [binder] to the index of the constructor of [var] among [ctors], all
    the constructors of its type, as a natural number. *)
and ctor_index acc t env (binder : L.binder) var ctors ~(body : E.t -> RE.t) :
    RE.t =
  let scrutinee, ty = E.find_var env var in
  let cont = Continuation.create ~name:"ctor_index" () in
  let index, param = B.fresh_param binder.hint KS.any_value in
  let arms =
    List.map
      (fun (ctor : Ctor.t) ->
        Match.arm ctor cont [G.tagged_int t (Lcnf_ctor.layout ctor).cidx])
      ctors
  in
  B.let_cont cont [param]
    ~handler:(body (E.add_var env binder (Simple.var index)))
    ~body:(Match.dispatch acc t env ~scrutinee ~ty arms)

and cases acc t env var type_name (alts : L.alt list) : RE.t =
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
  | None, _ ->
    Misc.fatal_errorf
      "Lcnf_to_flambda: match on variable %d with an alternative for an \
       unknown constructor (Lcnf.read_file checks that each is in the file)"
      var
  | Some _, None ->
    unsupported acc t env
      "match on variable %d with a default, whose type is not given or has no \
       constructors"
      var
  | Some explicit, Some arms ->
    let body = Match.dispatch acc t env ~scrutinee ~ty arms in
    let body =
      match default with
      | None -> body
      | Some (k, cont) -> B.let_cont cont [] ~handler:(code acc t env k) ~body
    in
    List.fold_left
      (fun body (ctor, k, cont) ->
        B.let_cont cont []
          ~handler:(code acc t (E.with_known_ctor env var ctor) k)
          ~body)
      body explicit

(* Functions *)

type function_definition =
  { decl : L.decl;
    code_id : Code_id.t;
    function_slot : Function_slot.t;
    closure_symbol : Symbol.t;
    params : L.binder list;
    result : L.ty;
    inline : L.inline_attribute;
    body : L.code;
    cell : (int * L.ty) option
  }

(** Lean's [@[inline]] is only honoured for non-recursive functions. Lean has
    already acted on [@[macro_inline]] and [@[inline_if_reduce]]. *)
let inline_attribute (inline : L.inline_attribute) ~(recursive : Recursive.t) :
    Inline_attribute.t =
  match inline, recursive with
  | Noinline, _ -> Never_inline
  | (Inline | Always_inline), Non_recursive -> Always_inline
  | (Inline | Always_inline), Recursive
  | (Default_inline | Macro_inline | Inline_if_reduce), _ ->
    Default_inline

let create_code (t : G.t) code_id ~params_arity ~(result : L.ty) ~inline ~dbg
    ~(recursive : Recursive.t) params_and_body =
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
    ~result_arity:(Ty.result_arity result) ~result_types:Unknown
    ~result_mode:Lambda.not_alloc_stack ~stub:false
    ~inline:(inline_attribute inline ~recursive)
    ~zero_alloc_attribute:Default_zero_alloc ~is_a_functor:false
    ~is_opaque:false ~recursive
    ~cost_metrics:(RE.Function_params_and_body.cost_metrics params_and_body)
    ~inlining_arguments:(Inlining_arguments.create ~round:0)
    ~poll_attribute:Default ~regalloc_attribute:Default_regalloc
    ~regalloc_param_attribute:Default_regalloc_params ~cold:false ~dbg
    ~fdo_entry_annotation:Fdo_annotation.With_body_hash.empty ~is_tupled:false
    ~is_my_closure_used:
      (RE.Function_params_and_body.is_my_closure_used params_and_body)
    ~inlining_decision:Not_yet_decided
    ~absolute_history:(Inlining_history.Absolute.empty (G.compilation_unit t))
    ~relative_history:Inlining_history.Relative.empty
    ~loopify:Default_loopify_and_not_tailrec

(** The code of a function. [body] receives the environment at the start of the
    function and the variable of the function's closure. It returns the
    parameters of the function and its translated body. References to the
    functions of [recursive_group] are coerced to the next recursion depth,
    which is how Flambda 2 identifies recursive uses. *)
let create_function acc t code_id ~decl ~dbg ~params_arity ~(result : L.ty)
    ~inline ~recursive_group
    ~(body : E.t -> my_closure:Variable.t -> Bound_parameter.t list * RE.t) =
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
    E.create ~return_continuation ~return_ty:result ~exn_handler ~alloc_region
      ~recursive_group:
        (Option.map (fun names -> names, to_next_depth) recursive_group)
      ~decl ~dbg
  in
  Acc.record_code acc code_id;
  let params, body = body env ~my_closure in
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
  |> create_code t code_id ~params_arity ~result ~inline ~dbg ~recursive

(** The end of the function that computes a closed term. The value is boxed and
    stored in the unit's array, unless another domain has already stored a value
    there. The function returns the array element, so that every use of the term
    yields the same object. Lean's initialisers call [lean_mark_persistent] on
    each constant, because every thread can reach it. No such call is emitted,
    as the runtime needs no mark (see [Lean_share]). *)
let keep_closed_term (t : G.t) ~index ~ty (env : E.t) value =
  let unit = G.compilation_unit t in
  let unset = Simple.symbol (Lcnf_names.unset_symbol unit) in
  B.bind_boxed t env ty value ~body:(fun boxed ->
      B.bind_prim t env "closed_terms"
        (B.block_load t ~field:0 (Simple.symbol (Lcnf_names.cells_symbol unit)))
        ~body:(fun cells ->
          B.bind_prim t env "stored"
            (B.cell_store_if_unset t ~index cells ~unset boxed)
            ~body:(fun (_ : Simple.t) ->
              B.bind_prim t env "kept" (B.cell_load t ~index cells)
                ~body:(fun kept ->
                  B.apply_cont (E.return_continuation env) [kept]))))

let function_code acc t ~recursive_group (f : function_definition) =
  L.in_declaration f.decl.name @@ fun () ->
  let params_arity =
    match f.params with
    | [] -> Ty.closed_term_param_arity
    | _ :: _ -> Ty.param_arity f.params
  in
  create_function acc t f.code_id ~decl:(Some f.decl)
    ~dbg:(B.decl_debuginfo t f.decl)
    ~params_arity ~result:f.result ~inline:f.inline ~recursive_group
    ~body:(fun env ~my_closure:_ ->
      let env, params = B.bind_params t env f.params in
      let body =
        match f.cell with
        | None -> code acc t env f.body
        | Some (index, ty) ->
          let cont = Continuation.create ~name:"computed" () in
          let var, param = B.fresh_param "computed" (Ty.kind_of_ty ty) in
          B.let_cont cont [param]
            ~handler:(keep_closed_term t ~index ~ty env (Simple.var var))
            ~body:(code acc t (E.with_return env cont ty) f.body)
      in
      params, body)

let erased_code acc (t : G.t) =
  let kind = Ty.kind_of_ty Tobject in
  create_function acc t (Acc.erased_code_id acc) ~decl:None ~dbg:Debuginfo.none
    ~params_arity:(Flambda_arity.create_singletons [kind])
    ~result:Tobject ~inline:Default_inline ~recursive_group:None
    ~body:(fun (env : E.t) ~my_closure ->
      let (_ : Variable.t), param = B.fresh_param "argument" kind in
      [param], B.apply_cont (E.return_continuation env) [Simple.var my_closure])
