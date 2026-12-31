(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2016--2024 OCamlPro SAS                                    *)
(*   Copyright 2016--2024 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

module Env = Lambda_to_flambda_env
module L = Lambda
module P = Flambda_primitive
module S = Jkind.Sort.Const

(* Transforms that introduce calls or switches change the numbering of FDO
   counters, which [Fdo_body_hash] must reflect. *)

type primitive_transform_result =
  | Primitive of L.primitive * L.lambda list * L.scoped_location
  | Transformed of L.lambda

let mk_switch ~cond ~ifso ~ifnot ~kind =
  let switch : L.lambda_switch =
    { sw_numconsts = 2;
      sw_consts = [0, ifnot; 1, ifso];
      sw_numblocks = 0;
      sw_blocks = [];
      sw_failaction = None
    }
  in
  L.Lswitch (cond, switch, L.try_to_find_location cond, kind)

(* This function helps bind expression to avoid duplicating them in the
   generated code. Currently, this is only used for if-then-else optimization,
   which guarantees that even if expressions are duplicated, they are still only
   evaluated once (but could have been duplicated among multiple code paths), so
   this is for code size optimization mainly. *)
let share_expr ~kind ~expr k =
  let is_simple_duplicable expr =
    match[@warning "-4"] (expr : L.lambda) with
    | Lvar _ | Lconst _ -> true
    | _ -> false
  in
  match[@warning "-4"] (expr : L.lambda) with
  | _ when is_simple_duplicable expr -> k expr
  | Lstaticraise (_, args) when List.for_all is_simple_duplicable args -> k expr
  | _ ->
    let cont = L.next_raise_count () in
    let jump = L.Lstaticraise (cont, []) in
    L.Lstaticcatch (k jump, (cont, []), expr, Same_region, kind)

let switch_for_if_then_else ~loc ~cond ~ifso ~ifnot ~kind =
  let rec aux ~loc ~kind ~cond ~ifso ~ifnot =
    match[@warning "-4"] cond with
    | L.Lconst (Const_base (Const_int 1)) -> ifso
    | L.Lconst (Const_base (Const_int 0)) -> ifnot
    (* CR gbury: should we try to use the locs here, or is it better to keep
       using the locs from each individual condition ? *)
    | L.Lprim (Psequand, [a; b], loc) ->
      share_expr ~kind ~expr:(aux ~loc ~kind ~cond:b ~ifso ~ifnot) (fun ifso ->
          aux ~loc ~kind ~cond:a ~ifso ~ifnot)
    | L.Lifthenelse (a, b, Lconst (Const_base (Const_int 0)), _) ->
      share_expr ~kind ~expr:(aux ~loc ~kind ~cond:b ~ifso ~ifnot) (fun ifso ->
          aux ~loc ~kind ~cond:a ~ifso ~ifnot)
    | L.Lprim (Psequor, [a; b], loc) ->
      share_expr ~kind ~expr:(aux ~loc ~kind ~cond:b ~ifso ~ifnot) (fun ifnot ->
          aux ~loc ~kind ~cond:a ~ifso ~ifnot)
    | L.Lifthenelse (a, Lconst (Const_base (Const_int 1)), b, _) ->
      share_expr ~kind ~expr:(aux ~loc ~kind ~cond:b ~ifso ~ifnot) (fun ifnot ->
          aux ~loc ~kind ~cond:a ~ifso ~ifnot)
    | L.Lprim (Pnot, [c], loc) -> aux ~loc ~kind ~cond:c ~ifso:ifnot ~ifnot:ifso
    | L.Lifthenelse (cond, inner_ifso, inner_ifnot, _) ->
      share_expr ~kind ~expr:(aux ~loc ~kind ~cond:inner_ifso ~ifso ~ifnot)
        (fun new_ifso ->
          share_expr ~kind ~expr:(aux ~loc ~kind ~cond:inner_ifnot ~ifso ~ifnot)
            (fun new_ifnot ->
              aux ~loc ~kind ~cond ~ifso:new_ifso ~ifnot:new_ifnot))
    | _ -> (
      match[@warning "-4"] ifso, ifnot with
      | L.Lconst (Const_base (Const_int 1)), L.Lconst (Const_base (Const_int 0))
        ->
        cond
      | L.Lconst (Const_base (Const_int 0)), L.Lconst (Const_base (Const_int 1))
        ->
        L.Lprim (Pnot, [cond], loc)
      | _ -> mk_switch ~cond ~ifso ~ifnot ~kind)
  in
  share_expr ~kind ~expr:ifso (fun ifso ->
      share_expr ~kind ~expr:ifnot (fun ifnot ->
          aux ~loc ~kind ~cond ~ifso ~ifnot))

let rec_catch_for_while_loop env cond body =
  let cont = L.next_raise_count () in
  let env = Env.mark_as_recursive_static_catch env cont in
  let cond_result = Ident.create_local "while_cond_result" in
  let cond_result_duid = Lambda.debug_uid_none in
  let lam : L.lambda =
    Lstaticcatch
      ( Lstaticraise (cont, []),
        (cont, []),
        Llet
          ( Strict,
            L.layout_int,
            cond_result,
            cond_result_duid,
            cond,
            Lifthenelse
              ( Lvar cond_result,
                Lsequence (body, Lstaticraise (cont, [])),
                Lconst (Const_base (Const_int 0)),
                L.layout_unit ) ),
        Same_region,
        L.layout_unit )
  in
  env, lam

let rec_catch_for_for_loop env loc ident duid start stop
    (dir : Asttypes.direction_flag) body =
  let cont = L.next_raise_count () in
  let env = Env.mark_as_recursive_static_catch env cont in
  let start_ident = Ident.create_local "for_start" in
  let start_ident_duid = Lambda.debug_uid_none in
  let stop_ident = Ident.create_local "for_stop" in
  let stop_ident_duid = Lambda.debug_uid_none in
  let cmp : Scalar.Integer_comparison.t =
    match dir with Upto -> Cle | Downto -> Cge
  in
  let first_test : L.lambda =
    L.icmp cmp L.int (Lvar start_ident) (Lvar stop_ident) ~loc
  in
  (* On targets where naked int64s are expensive (i.e. JavaScript), the counter
     is a tagged int, and we test for the end of the loop before incrementing
     (resp. decrementing) it, so that it cannot overflow when the bound is
     [max_int] (resp. [min_int]). *)
  let loop_with_tagged_counter () : L.lambda =
    let continue_test : L.lambda =
      L.icmp Cne L.int (Lvar ident) (Lvar stop_ident) ~loc
    in
    let next_value_of_counter : L.lambda =
      match dir with
      | Upto -> L.succ L.int (Lvar ident) ~loc
      | Downto -> L.pred L.int (Lvar ident) ~loc
    in
    Lstaticcatch
      ( Lstaticraise (cont, [Lvar start_ident]),
        (cont, [ident, duid, L.layout_int]),
        Lsequence
          ( body,
            Lifthenelse
              ( continue_test,
                Lstaticraise (cont, [next_value_of_counter]),
                L.lambda_unit,
                L.layout_unit ) ),
        Same_region,
        L.layout_unit )
  in
  let loop_with_naked_int64_counter () : L.lambda =
    (* Naked int64 scalar type — the loop counter uses naked int64 to gain one
       extra bit of range, avoiding overflow on increment/decrement. *)
    let naked_int64_scalar : _ Scalar.Integral.t =
      Scalar.naked
        (Scalar.Integral.Width.Boxable (Int64 Scalar.Any_locality_mode))
    in
    let layout_naked_int64 : L.layout =
      Punboxed_or_untagged_integer Unboxed_int64
    in
    let start_naked = Ident.create_local "for_start_naked" in
    let stop_naked = Ident.create_local "for_stop_naked" in
    let counter_naked = Ident.create_local "for_counter_naked" in
    let next_naked = Ident.create_local "for_next_naked" in
    let tagged_to_naked_int64 arg =
      L.static_cast
        ~src:(Scalar.ignore_locality (Scalar.integral L.int))
        ~dst:(Scalar.integral naked_int64_scalar)
        arg ~loc
    in
    let naked_int64_to_tagged arg =
      L.static_cast
        ~src:(Scalar.ignore_locality (Scalar.integral naked_int64_scalar))
        ~dst:(Scalar.integral L.int) arg ~loc
    in
    let next_value_of_counter : L.lambda =
      match dir with
      | Upto -> L.succ naked_int64_scalar (Lvar counter_naked) ~loc
      | Downto -> L.pred naked_int64_scalar (Lvar counter_naked) ~loc
    in
    let continue_test : L.lambda =
      L.icmp cmp
        (Scalar.Integral.ignore_locality naked_int64_scalar)
        (Lvar next_naked) (Lvar stop_naked) ~loc
    in
    (* The loop counter operates on naked int64 values, avoiding overflow when
       incrementing past max_int or decrementing past min_int, since tagged ints
       fit in 63 bits but we operate in 64. This enables us to avoid the problem
       of having two branch instructions (one conditional and one unconditional)
       at the end of "for" loops. *)
    Llet
      ( Strict,
        layout_naked_int64,
        start_naked,
        Lambda.debug_uid_none,
        tagged_to_naked_int64 (Lvar start_ident),
        Llet
          ( Strict,
            layout_naked_int64,
            stop_naked,
            Lambda.debug_uid_none,
            tagged_to_naked_int64 (Lvar stop_ident),
            Lstaticcatch
              ( Lstaticraise (cont, [Lvar start_naked]),
                ( cont,
                  [counter_naked, Lambda.debug_uid_none, layout_naked_int64] ),
                Llet
                  ( Strict,
                    L.layout_int,
                    ident,
                    duid,
                    naked_int64_to_tagged (Lvar counter_naked),
                    Lsequence
                      ( body,
                        Llet
                          ( Strict,
                            layout_naked_int64,
                            next_naked,
                            Lambda.debug_uid_none,
                            next_value_of_counter,
                            Lifthenelse
                              ( continue_test,
                                Lstaticraise (cont, [Lvar next_naked]),
                                L.lambda_unit,
                                L.layout_unit ) ) ) ),
                Same_region,
                L.layout_unit ) ) )
  in
  let loop : L.lambda =
    if Clflags.target_is_jsir ()
    then loop_with_tagged_counter ()
    else loop_with_naked_int64_counter ()
  in
  let lam : L.lambda =
    Llet
      ( Strict,
        L.layout_int,
        start_ident,
        start_ident_duid,
        start,
        Llet
          ( Strict,
            L.layout_int,
            stop_ident,
            stop_ident_duid,
            stop,
            Lifthenelse (first_test, loop, L.lambda_unit, L.layout_unit) ) )
  in
  env, lam

type packed_array_element_width =
  | Eight
  | Sixteen
  | Thirty_two

type initialize_array_element_width =
  | Thirty_two_or_less of
      { width : packed_array_element_width;
        zero_init : L.lambda
      }
  | Sixty_four_or_more

let initialize_array0 env loc ~length array_set_kind width ~init creation_expr =
  let array = Ident.create_local "array" in
  let array_duid = Lambda.debug_uid_none in
  (* If the element size is 32-bit or less, zero-initialize the last 64-bit
     word, to ensure reproducibility. *)
  (* CR mshinwell: why does e.g. caml_make_unboxed_int32_vect not do this? *)
  let maybe_zero_init_last_field =
    match width with
    | Sixty_four_or_more -> L.lambda_unit
    | Thirty_two_or_less { width; zero_init } ->
      if Clflags.target_is_jsir ()
      then L.lambda_unit
      else
        let elements_per_word =
          match width with Eight -> 8 | Sixteen -> 4 | Thirty_two -> 2
        in
        let zero_init_last_field =
          L.Lprim
            ( Parraysetu (array_set_kind, Ptagged_int_index),
              (* [Popaque] is used to conceal the out-of-bounds write. *)
              [ Lprim (Popaque L.layout_unit, [Lvar array], loc);
                Lvar length;
                zero_init ],
              loc )
        in
        let length_is_greater_than_zero_and_is_not_zero_mod_elements_per_word =
          L.Lprim
            ( Psequand,
              [ L.icmp ~loc Cgt L.int (Lvar length) (L.tagged_immediate 0);
                L.icmp ~loc Cne L.int
                  (L.and_ L.int (Lvar length)
                     (L.tagged_immediate (elements_per_word - 1))
                     ~loc)
                  (L.tagged_immediate 0) ],
              loc )
        in
        L.Lifthenelse
          ( length_is_greater_than_zero_and_is_not_zero_mod_elements_per_word,
            zero_init_last_field,
            L.lambda_unit,
            L.layout_unit )
  in
  let env, initialize =
    let index = Ident.create_local "index" in
    let index_duid = Lambda.debug_uid_none in
    rec_catch_for_for_loop env loc index index_duid (L.tagged_immediate 0)
      (L.pred L.int (Lvar length) ~loc)
      Upto
      (Lprim
         ( Parraysetu (array_set_kind, Ptagged_int_index),
           [Lvar array; Lvar index; Lvar init],
           loc ))
  in
  let term =
    L.Llet
      ( Strict,
        Pvalue { raw_kind = Pgenval; nullable = Non_nullable },
        array,
        array_duid,
        creation_expr,
        Lsequence
          (maybe_zero_init_last_field, Lsequence (initialize, Lvar array)) )
  in
  env, Transformed term

let initialize_array env loc ~length array_set_kind width ~init creation_expr =
  match init with
  | None -> env, Transformed creation_expr
  | Some init ->
    initialize_array0 env loc ~length array_set_kind width ~init creation_expr

let makearray_dynamic_singleton name (mode : L.locality_mode) ~length ~init loc
    =
  let non_empty = String.length name > 0 in
  let name =
    if non_empty
    then
      Printf.sprintf "caml_make%s_%s_vect%s"
        (match mode with
        | Alloc_heap -> ""
        | Alloc_local when Clflags.target_is_jsir () -> ""
        | Alloc_local -> "_local")
        name
        (if Clflags.target_is_jsir () then "_bytecode" else "")
    else if
      (* For regular (boxed) arrays, use the new #13003 names. JSOO doesn't have
         the new names yet, so we fall back to the old ones. It also doesn't
         discriminate between local and heap allocations. *)
      Clflags.target_is_jsir ()
    then "caml_make_vect"
    else
      match mode with
      | Alloc_heap -> "caml_array_make"
      | Alloc_local -> "caml_array_make_local"
  in
  let external_call_desc =
    Primitive.make ~name ~alloc:true (* the C stub may raise an exception *)
      ~c_builtin:false ~effects:Arbitrary_effects ~coeffects:Has_coeffects
      ~native_name:name
      ~native_repr_args:
        ([Primitive.Prim_global, L.Same_as_ocaml_repr S.scannable]
        @
        match init with
        | None -> []
        | Some (init_extern_repr, _) -> [Primitive.Prim_local, init_extern_repr]
        )
      ~native_repr_res:
        ( (match mode with
          | Alloc_heap -> Prim_global
          | Alloc_local -> Prim_local),
          L.Same_as_ocaml_repr S.scannable )
      ~is_layout_poly:false
  in
  L.Lprim
    ( Pccall external_call_desc,
      ([L.Lvar length] @ match init with None -> [] | Some (_, init) -> [init]),
      loc )

let makearray_dynamic_singleton_uninitialized name (mode : L.locality_mode)
    ~length loc =
  makearray_dynamic_singleton name
    (mode : L.locality_mode)
    ~length ~init:None loc

let makearray_dynamic_unboxed_products_only_64_bit ~machine_width =
  (* To keep things simple in the C stub as regards array length, we currently
     restrict to 64-bit targets. *)
  if
    not
      (Target_system.Machine_width.is_64_bit machine_width
      || Clflags.target_is_jsir ())
  then
    Misc.fatal_error
      "Cannot compile Pmakearray_dynamic at unboxed product layouts for 32-bit \
       targets"

let makearray_dynamic_unboxed_product_c_stub ~name (mode : L.locality_mode) =
  Primitive.make ~name ~alloc:true (* the C stub may raise an exception *)
    ~c_builtin:false ~effects:Arbitrary_effects ~coeffects:Has_coeffects
    ~native_name:name
    ~native_repr_args:
      [ Prim_global, L.Same_as_ocaml_repr S.scannable;
        Prim_local, L.Same_as_ocaml_repr S.scannable;
        Prim_global, L.Same_as_ocaml_repr S.scannable ]
    ~native_repr_res:
      ( (match mode with Alloc_heap -> Prim_global | Alloc_local -> Prim_local),
        L.Same_as_ocaml_repr S.scannable )
    ~is_layout_poly:false

let makearray_dynamic_non_scannable_unboxed_product env
    (lambda_array_kind : L.array_kind) (mode : L.locality_mode) ~length ~init
    loc =
  makearray_dynamic_unboxed_products_only_64_bit
    ~machine_width:(Env.machine_width env);
  let is_local =
    L.of_bool (match mode with Alloc_heap -> false | Alloc_local -> true)
  in
  let external_call_desc =
    makearray_dynamic_unboxed_product_c_stub
      ~name:"caml_makearray_dynamic_non_scannable_unboxed_product" mode
  in
  let num_components = L.count_initializers_array_kind lambda_array_kind in
  (* Note that we don't check the number of unarized arguments against the
     layout; we trust the front end. If we wanted to do this, it would have to
     be done slightly later, after unarization. *)
  (* CR mshinwell: two things were tried here, but one is dirty and the other
     needed too much work:

     - CPS convert the primitive arguments before getting here. They may then
     have to be converted a second time, in the event that the primitive is
     transformed by this file.

     - For this primitive only, have a function passed in here which when
     called, does the CPS conversion of the arguments and then escapes using an
     exception, returning the number of arguments. This seems dirty.

     Both of these cases introduce complexity as it is necessary to go back to
     using an older accumulator during CPS conversion. This is probably fine but
     is a real change. *)
  let term =
    L.(
      Lprim
        ( Pccall external_call_desc,
          [tagged_immediate num_components; is_local; Lvar length],
          loc ))
  in
  match init with
  | None -> env, Transformed term
  | Some init ->
    initialize_array0 env loc ~length
      (L.array_set_kind
         (match mode with
         | Alloc_heap -> L.modify_heap
         | Alloc_local -> L.modify_maybe_stack)
         lambda_array_kind)
      (* There is no packing in unboxed product arrays, even if the elements are
         all float32_u or int32_u. *)
      Sixty_four_or_more ~init term

let makearray_dynamic_scannable_unboxed_product0 ~machine_width
    (lambda_array_kind : L.array_kind) (mode : L.locality_mode) ~length ~init
    loc =
  makearray_dynamic_unboxed_products_only_64_bit ~machine_width;
  (* Trick: use the local stack as a way of getting the variable argument list
     to the C function. *)
  if not Config.stack_allocation
  then
    Misc.fatal_error
      "Cannot compile Pmakearray_dynamic at unboxed product layouts without \
       stack allocation enabled";
  let args_array = Ident.create_local "args_array" in
  let args_array_duid = Lambda.debug_uid_none in
  let array_layout = L.layout_array lambda_array_kind in
  let is_local =
    L.of_bool (match mode with Alloc_heap -> false | Alloc_local -> true)
  in
  let external_call_desc =
    makearray_dynamic_unboxed_product_c_stub
      ~name:"caml_makearray_dynamic_scannable_unboxed_product" mode
  in
  (* Note that we don't check the number of unarized arguments against the
     layout; we trust the front end. If we wanted to do this, it would have to
     be done slightly later, after unarization. *)
  let body =
    L.Llet
      ( Strict,
        array_layout,
        args_array,
        args_array_duid,
        Lprim
          ( Pmakearray (lambda_array_kind, Immutable, L.alloc_local),
            [Lvar init] (* will be unarized when this term is CPS converted *),
            loc ),
        Lprim
          ( Pccall external_call_desc,
            [Lvar args_array; is_local; Lvar length],
            loc ) )
  in
  (* We must not add a region if the C stub is going to return a local value,
     otherwise we will incorrectly close the region on such live value. *)
  Transformed
    (match mode with
    | Alloc_local -> body
    | Alloc_heap -> L.Lregion (body, array_layout))

let makearray_dynamic_scannable_unboxed_product env
    (lambda_array_kind : L.array_kind) (mode : L.locality_mode) ~length ~init
    loc =
  let must_be_scanned =
    match lambda_array_kind with
    | Pgcignorableproductarray _ -> false
    | Pgcscannableproductarray kinds ->
      let rec must_be_scanned (kind : L.scannable_product_element_kind) =
        match kind with
        | Pint_scannable -> false
        | Paddr_scannable -> true
        | Pproduct_scannable kinds -> List.exists must_be_scanned kinds
      in
      List.exists must_be_scanned kinds
    | Pgenarray | Paddrarray | Pgcignorableaddrarray | Pintarray | Pfloatarray
    | Punboxedfloatarray _ | Punboxedoruntaggedintarray _
    | Punboxedvectorarray _ | Punboxedmaskarray ->
      Misc.fatal_errorf
        "%s: should have been sent to [makearray_dynamic_singleton]"
        (Printlambda.array_kind lambda_array_kind)
    | Punspecializedarray ->
      Misc.fatal_error
        "makearray_dynamic_scannable_unboxed_product: Punspecializedarray"
  in
  if must_be_scanned
  then
    ( env,
      makearray_dynamic_scannable_unboxed_product0
        ~machine_width:(Env.machine_width env) lambda_array_kind mode ~length
        ~init loc )
  else
    makearray_dynamic_non_scannable_unboxed_product env lambda_array_kind mode
      ~length ~init:(Some init) loc

let makearray_dynamic0 env (lambda_array_kind : L.array_kind)
    (mode : L.locality_mode) ~length ~init loc :
    Env.t * primitive_transform_result =
  let dbg = Debuginfo.from_location loc in
  let[@inline] must_have_initializer () =
    match init with
    | Some init -> init
    | None -> (
      match lambda_array_kind with
      | Pintarray | Pgcignorableproductarray _ ->
        (* If we get here for [Pgcignorableproductarray] then a tagged immediate
           is involved: see main [match] below. *)
        Misc.fatal_errorf
          "Cannot compile Pmakearray_dynamic at layout %s without an \
           initializer; otherwise it might be possible for values of type \
           [int] having incorrect representations to be revealed, thus \
           breaking soundness:@ %a"
          (Printlambda.array_kind lambda_array_kind)
          Debuginfo.print_compact dbg
      | Pgenarray | Paddrarray | Pgcignorableaddrarray | Pfloatarray
      | Punboxedfloatarray _ | Punboxedoruntaggedintarray _
      | Punboxedvectorarray _ | Punboxedmaskarray | Pgcscannableproductarray _
        ->
        Misc.fatal_errorf
          "Cannot compile Pmakearray_dynamic at layout %s without an \
           initializer:@ %a"
          (Printlambda.array_kind lambda_array_kind)
          Debuginfo.print_compact dbg
      | Punspecializedarray ->
        Misc.fatal_error
          "makearray_dynamic0: Pmakearray_dynamic on Punspecializedarray")
  in
  match lambda_array_kind with
  | Pgenarray | Paddrarray | Pgcignorableaddrarray | Pintarray | Pfloatarray ->
    let init = must_have_initializer () in
    ( env,
      Transformed
        (makearray_dynamic_singleton "" mode ~length
           ~init:(Some (Same_as_ocaml_repr S.scannable, L.Lvar init))
           loc) )
  | Punboxedfloatarray Unboxed_float32 ->
    makearray_dynamic_singleton_uninitialized "unboxed_float32" ~length mode loc
    |> initialize_array env loc ~length (Punboxedfloatarray_set Unboxed_float32)
         (Thirty_two_or_less
            { width = Thirty_two;
              zero_init = Lconst (Const_base (Const_unboxed_float32 "0"))
            })
         ~init
  | Punboxedfloatarray Unboxed_float64 ->
    makearray_dynamic_singleton_uninitialized "unboxed_float64" ~length mode loc
    |> initialize_array env loc ~length (Punboxedfloatarray_set Unboxed_float64)
         Sixty_four_or_more ~init
  | Punboxedoruntaggedintarray Untagged_int ->
    makearray_dynamic_singleton_uninitialized "untagged_int" ~length mode loc
    |> initialize_array env loc ~length
         (Punboxedoruntaggedintarray_set Untagged_int) Sixty_four_or_more ~init
  | Punboxedoruntaggedintarray Untagged_int8 ->
    makearray_dynamic_singleton_uninitialized "untagged_int8" ~length mode loc
    |> initialize_array env loc ~length
         (Punboxedoruntaggedintarray_set Untagged_int8)
         (Thirty_two_or_less
            { width = Eight;
              zero_init =
                Lconst (Const_base (Const_untagged_int8 Numbers.Int8.zero))
            })
         ~init
  | Punboxedoruntaggedintarray Untagged_int16 ->
    makearray_dynamic_singleton_uninitialized "untagged_int16" ~length mode loc
    |> initialize_array env loc ~length
         (Punboxedoruntaggedintarray_set Untagged_int16)
         (Thirty_two_or_less
            { width = Sixteen;
              zero_init =
                Lconst (Const_base (Const_untagged_int16 Numbers.Int16.zero))
            })
         ~init
  | Punboxedoruntaggedintarray Unboxed_int32 ->
    makearray_dynamic_singleton_uninitialized "unboxed_int32" ~length mode loc
    |> initialize_array env loc ~length
         (Punboxedoruntaggedintarray_set Unboxed_int32)
         (Thirty_two_or_less
            { width = Thirty_two;
              zero_init = Lconst (Const_base (Const_unboxed_int32 0l))
            })
         ~init
  | Punboxedoruntaggedintarray Unboxed_int64 ->
    makearray_dynamic_singleton_uninitialized "unboxed_int64" ~length mode loc
    |> initialize_array env loc ~length
         (Punboxedoruntaggedintarray_set Unboxed_int64) Sixty_four_or_more ~init
  | Punboxedoruntaggedintarray Unboxed_nativeint ->
    makearray_dynamic_singleton_uninitialized "unboxed_nativeint" ~length mode
      loc
    |> initialize_array env loc ~length
         (Punboxedoruntaggedintarray_set Unboxed_nativeint) Sixty_four_or_more
         ~init
  | Punboxedvectorarray Unboxed_vec128 ->
    makearray_dynamic_singleton_uninitialized "unboxed_vec128" ~length mode loc
    |> initialize_array env loc ~length (Punboxedvectorarray_set Unboxed_vec128)
         Sixty_four_or_more ~init
  | Punboxedvectorarray Unboxed_vec256 ->
    makearray_dynamic_singleton_uninitialized "unboxed_vec256" ~length mode loc
    |> initialize_array env loc ~length (Punboxedvectorarray_set Unboxed_vec256)
         Sixty_four_or_more ~init
  | Punboxedvectorarray Unboxed_vec512 ->
    makearray_dynamic_singleton_uninitialized "unboxed_vec512" ~length mode loc
    |> initialize_array env loc ~length (Punboxedvectorarray_set Unboxed_vec512)
         Sixty_four_or_more ~init
  | Punboxedmaskarray ->
    makearray_dynamic_singleton_uninitialized "unboxed_mask" ~length mode loc
    |> initialize_array env loc ~length Punboxedmaskarray_set Sixty_four_or_more
         ~init
  | Pgcscannableproductarray _ ->
    let init = must_have_initializer () in
    makearray_dynamic_scannable_unboxed_product env lambda_array_kind mode
      ~length ~init loc
  | Pgcignorableproductarray ignorable ->
    (* Care: all (unarized) elements that are valid OCaml values, in this case
       of type [int] or equivalent, must be initialized. This is to ensure
       soundness in the event of a read occurring prior to initialization (e.g.
       by ensuring that values without the bottom bit set cannot be returned at
       type [int]). *)
    let init =
      if List.exists L.ignorable_product_element_kind_involves_int ignorable
      then Some (must_have_initializer ())
      else init
    in
    makearray_dynamic_non_scannable_unboxed_product env lambda_array_kind mode
      ~length ~init loc
  | Punspecializedarray ->
    Misc.fatal_error "makearray_dynamic0: Punspecializedarray"

let makearray_dynamic env (lambda_array_kind : L.array_kind)
    (mode : L.locality_mode) (has_init : L.has_initializer) args loc :
    Env.t * primitive_transform_result =
  (* %makearray_dynamic is analogous to (from stdlib/array.ml):
   *   external create: int -> 'a -> 'a array = "caml_array_make"
   * except that it works on any layout, including unboxed products, at both
   * heap and local modes.
   * Additionally, if the initializer is omitted, an uninitialized array will
   * be returned.  Initializers must however be provided when the array kind is
   * Pgenarray, Paddrarray, Pgcignorableaddrarray, Pintarray, Pfloatarray or
   * Pgcscannableproductarray; or when a Pgcignorableproductarray involves an
   * [int].  (See comment below.)
   *)
  let dbg = Debuginfo.from_location loc in
  let length_expr, init =
    match args, has_init with
    | [length_expr], Uninitialized -> length_expr, None
    | [length_expr; init], With_initializer -> length_expr, Some init
    | _, (Uninitialized | With_initializer) ->
      Misc.fatal_errorf
        "Pmakearray_dynamic takes the (non-unarized) length and optionally an \
         initializer (the latter perhaps of unboxed product layout) according \
         to the setting of [Uninitialized] or [With_initializer]:@ %a"
        Debuginfo.print_compact dbg
  in
  let bind = L.bind_with_layout in
  let length = Ident.create_local "length" in
  let length_duid = Lambda.debug_uid_none in
  let init_binding =
    match init with
    | None -> None
    | Some init_expr ->
      let init = Ident.create_local "init" in
      let init_duid = Lambda.debug_uid_none in
      let element_layout = L.element_layout_of_array_kind lambda_array_kind in
      Some (init, init_duid, element_layout, init_expr)
  in
  let init = Option.map (fun (init, _, _, _) -> init) init_binding in
  let env, result =
    makearray_dynamic0 env lambda_array_kind mode ~length ~init loc
  in
  let body =
    match result with
    | Transformed body -> body
    | Primitive (prim, args, loc) -> L.Lprim (prim, args, loc)
  in
  (* Preserve right-to-left evaluation order. *)
  let body = bind Strict (length, length_duid, L.layout_int) length_expr body in
  let body =
    match init_binding with
    | Some (init, init_duid, element_layout, init_expr) ->
      bind Strict (init, init_duid, element_layout) init_expr body
    | None -> body
  in
  env, Transformed body

let wrong_arity_for_arrayblit loc =
  Misc.fatal_errorf
    "Wrong arity for Parrayblit{,_immut} (expected src, src_offset, dst_offset \
     and length):@ %a"
    Debuginfo.print_compact
    (Debuginfo.from_location loc)

let arrayblit_expanded env ~(src_mutability : L.mutable_flag)
    ~(dst_array_set_kind : L.array_set_kind) args loc =
  let src_array_ref_kind =
    (* We don't expect any allocation (e.g. occurring from the reading of a
       [float array]) to persist after simplification. We use [alloc_local] just
       in case that simplification doesn't happen for some reason (this seems
       unlikely). *)
    L.array_ref_kind_of_array_set_kind dst_array_set_kind L.alloc_local
  in
  match args with
  | [src_expr; src_start_pos_expr; dst_expr; dst_start_pos_expr; length_expr] ->
    (* Care: the [args] are arbitrary Lambda expressions, so need to be
       [let]-bound *)
    let id = Ident.create_local in
    let bind = L.bind_with_layout in
    let src = id "src" in
    let src_duid = Lambda.debug_uid_none in
    let src_start_pos = id "src_start_pos" in
    let src_start_pos_duid = Lambda.debug_uid_none in
    let dst = id "dst" in
    let dst_duid = Lambda.debug_uid_none in
    let dst_start_pos = id "dst_start_pos" in
    let dst_start_pos_duid = Lambda.debug_uid_none in
    let length = id "length" in
    let length_duid = Lambda.debug_uid_none in
    (* CR mshinwell: support indexing by other types apart from [int] *)
    let addint x y = L.add L.int x y ~loc in
    let subint x y = L.sub L.int x y ~loc in
    let src_end_pos_exclusive = addint (Lvar src_start_pos) (Lvar length) in
    let src_end_pos_inclusive = L.pred L.int src_end_pos_exclusive ~loc in
    let dst_start_pos_minus_src_start_pos =
      subint (Lvar dst_start_pos) (Lvar src_start_pos)
    in
    let dst_start_pos_minus_src_start_pos_var =
      Ident.create_local "dst_start_pos_minus_src_start_pos"
    in
    let dst_start_pos_minus_src_start_pos_var_duid = Lambda.debug_uid_none in
    let must_copy_backwards =
      L.icmp Cgt L.int (Lvar dst_start_pos) (Lvar src_start_pos) ~loc
    in
    let make_loop env (direction : Asttypes.direction_flag) =
      let src_index = Ident.create_local "index" in
      let src_index_duid = Lambda.debug_uid_none in
      let start_pos, end_pos =
        match direction with
        | Upto -> L.Lvar src_start_pos, src_end_pos_inclusive
        | Downto -> src_end_pos_inclusive, L.Lvar src_start_pos
      in
      rec_catch_for_for_loop env loc src_index src_index_duid start_pos end_pos
        direction
        (Lprim
           ( Parraysetu (dst_array_set_kind, Ptagged_int_index),
             [ Lvar dst;
               addint (Lvar src_index) dst_start_pos_minus_src_start_pos;
               Lprim
                 ( Parrayrefu
                     ( src_array_ref_kind,
                       Ptagged_int_index,
                       match src_mutability with
                       | Immutable | Immutable_unique -> Immutable
                       | Mutable -> Mutable ),
                   [Lvar src; Lvar src_index],
                   loc ) ],
             loc ))
    in
    let env, copy_backwards = make_loop env Downto in
    let env, copy_forwards = make_loop env Upto in
    let body =
      (* The region is expected to be redundant (see comment above about
         modes). *)
      L.Lregion
        ( L.Lifthenelse
            (must_copy_backwards, copy_backwards, copy_forwards, L.layout_unit),
          L.layout_unit )
    in
    let expr =
      (* Preserve right-to-left evaluation order. *)
      bind Strict (length, length_duid, L.layout_int) length_expr
      @@ bind Strict
           (dst_start_pos, dst_start_pos_duid, L.layout_int)
           dst_start_pos_expr
      @@ bind Strict (dst, dst_duid, L.layout_any_value) dst_expr
      @@ bind Strict
           (src_start_pos, src_start_pos_duid, L.layout_int)
           src_start_pos_expr
      @@ bind Strict (src, src_duid, L.layout_any_value) src_expr
      @@ bind Strict
           ( dst_start_pos_minus_src_start_pos_var,
             dst_start_pos_minus_src_start_pos_var_duid,
             L.layout_int )
           dst_start_pos_minus_src_start_pos body
    in
    env, Transformed expr
  | _ -> wrong_arity_for_arrayblit loc

let arrayblit_runtime env args loc =
  (* We preserve the evaluation order by virtue of the parameter ordering of
     [caml_array_blit] being the same as that of [%arrayblit]. *)
  if List.compare_length_with args 5 <> 0 then wrong_arity_for_arrayblit loc;
  let external_call_desc =
    let name = "caml_array_blit" in
    (* Note: [caml_array_blit] can enter the GC, so [alloc] must be [true]. *)
    Primitive.make ~name ~alloc:true ~c_builtin:false ~effects:Arbitrary_effects
      ~coeffects:Has_coeffects ~native_name:name
      ~native_repr_args:
        [ (* The arrays might be local *)
          Primitive.Prim_local, L.Same_as_ocaml_repr S.scannable;
          Primitive.Prim_global, L.Same_as_ocaml_repr S.scannable;
          Primitive.Prim_local, L.Same_as_ocaml_repr S.scannable;
          Primitive.Prim_global, L.Same_as_ocaml_repr S.scannable;
          Primitive.Prim_global, L.Same_as_ocaml_repr S.scannable ]
      ~native_repr_res:(Prim_global, L.Same_as_ocaml_repr S.scannable)
      ~is_layout_poly:false
  in
  env, Primitive (L.Pccall external_call_desc, args, loc)

let arrayblit env ~src_mutability ~(dst_array_set_kind : L.array_set_kind) args
    loc =
  match dst_array_set_kind with
  | Pgenarray_set _ | Paddrarray_set _ | Pgcignorableaddrarray_set ->
    (* Take advantage of various GC-related tricks in [caml_array_blit]. *)
    arrayblit_runtime env args loc
  | Pintarray_set | Pfloatarray_set | Punboxedfloatarray_set _
  | Punboxedoruntaggedintarray_set _ | Punboxedvectorarray_set _
  | Punboxedmaskarray_set | Pgcscannableproductarray_set _
  | Pgcignorableproductarray_set _ ->
    arrayblit_expanded env ~src_mutability ~dst_array_set_kind args loc
  | Punspecializedarray_set _ ->
    Misc.fatal_error "arrayblit: Punspecializedarray_set"

(* Only used on amd64. *)
let cast_vec128_to_vec256 =
  Primitive.make ~name:"caml_simd_bytecode_not_supported" ~alloc:false
    ~c_builtin:true ~effects:No_effects ~coeffects:No_coeffects
    ~native_name:"caml_vec256_low_of_vec128"
    ~native_repr_args:[Prim_global, L.Same_as_ocaml_repr S.vec128]
    ~native_repr_res:(Prim_global, L.Same_as_ocaml_repr S.vec256)
    ~is_layout_poly:false

(* Only used on amd64. *)
let cast_vec256_to_vec128 =
  Primitive.make ~name:"caml_simd_bytecode_not_supported" ~alloc:false
    ~c_builtin:true ~effects:No_effects ~coeffects:No_coeffects
    ~native_name:"caml_vec256_low_to_vec128"
    ~native_repr_args:[Prim_global, L.Same_as_ocaml_repr S.vec256]
    ~native_repr_res:(Prim_global, L.Same_as_ocaml_repr S.vec128)
    ~is_layout_poly:false

(* Only used on amd64. *)
let vec256_insert_vec128 =
  Primitive.make ~name:"caml_simd_bytecode_not_supported" ~alloc:false
    ~c_builtin:true ~effects:No_effects ~coeffects:No_coeffects
    ~native_name:"caml_avx_vec256_insert_128"
    ~native_repr_args:
      [ Prim_global, L.Same_as_ocaml_repr S.bits64;
        Prim_global, L.Same_as_ocaml_repr S.vec256;
        Prim_global, L.Same_as_ocaml_repr S.vec128 ]
    ~native_repr_res:(Prim_global, L.Same_as_ocaml_repr S.vec256)
    ~is_layout_poly:false

(* Only used on amd64. *)
let vec256_extract_vec128 =
  Primitive.make ~name:"caml_simd_bytecode_not_supported" ~alloc:false
    ~c_builtin:true ~effects:No_effects ~coeffects:No_coeffects
    ~native_name:"caml_avx_vec256_extract_128"
    ~native_repr_args:
      [ Prim_global, L.Same_as_ocaml_repr S.bits64;
        Prim_global, L.Same_as_ocaml_repr S.vec256 ]
    ~native_repr_res:(Prim_global, L.Same_as_ocaml_repr S.vec128)
    ~is_layout_poly:false

let offset ~loc ~idx ~index_kind n =
  let kind = L.array_index_to_scalar index_kind in
  L.add kind idx (L.const_scalar kind n) ~loc

(* Split vector operations need to offset the base index by half the vector
   width, which might overflow for small ints, so we convert to nativeint#. *)
let widen_index ~loc ~(index_kind : L.array_index_kind) idx :
    L.array_index_kind * L.lambda =
  match index_kind with
  | Ptagged_int_index
  | Punboxed_or_untagged_integer_index
      (Untagged_int | Unboxed_int64 | Unboxed_nativeint) ->
    index_kind, idx
  | Punboxed_or_untagged_integer_index
      (Untagged_int8 | Untagged_int16 | Unboxed_int32) ->
    let wide : L.array_index_kind =
      Punboxed_or_untagged_integer_index Unboxed_nativeint
    in
    let scalar kind = Scalar.integral (L.array_index_to_scalar kind) in
    ( wide,
      L.static_cast
        ~src:(Scalar.ignore_locality (scalar index_kind))
        ~dst:(scalar wide) idx ~loc )

(* When [L.split_vectors] is set, 256-bit and 512-bit vectors are represented as
   unboxed products of 128-bit vectors (and as mixed blocks of 128-bit vectors,
   when boxed), and masks as 64-bit integers. *)

let vec128s_per_vector (vec : L.boxed_vector) =
  match vec with Boxed_vec128 -> 1 | Boxed_vec256 -> 2 | Boxed_vec512 -> 4

let vector_is_split (vec : L.boxed_vector) =
  L.split_vectors
  &&
  match vec with
  | Boxed_vec128 -> false
  | Boxed_vec256 | Boxed_vec512 -> true

let split_vector_layouts vec =
  Iarray.init (vec128s_per_vector vec) (fun _ ->
      L.Punboxed_vector Unboxed_vec128)

let split_vector_layout vec =
  L.layout_unboxed_tupled_vector (Primitive.unboxed_vector vec)

let split_vector_sort vec =
  S.product (List.init (vec128s_per_vector vec) (fun _ -> S.vec128))

let make_unboxed_vector ~loc vec args =
  L.Lprim (Pmake_unboxed_product (split_vector_layouts vec), args, loc)

let make_boxed_vector ~loc ~mode vec args =
  L.Lprim
    ( Preinterpret_tuple_as_boxed_vector vec,
      [ Lprim
          ( Pmakeblock (0, Immutable, Shape (split_vector_layouts vec), mode),
            args,
            loc ) ],
      loc )

let boxed_vector_to_mixed ~loc vec arg =
  L.Lprim (Preinterpret_boxed_vector_as_tuple vec, [arg], loc)

let unboxed_vector_fields ~loc vec arg =
  List.init (vec128s_per_vector vec) (fun i ->
      L.Lprim (Punboxed_product_field (i, split_vector_layouts vec), [arg], loc))

let boxed_vector_fields ~loc vec arg =
  List.init (vec128s_per_vector vec) (fun i ->
      L.Lprim
        (Pmixedfield ([i], split_vector_layouts vec, Reads_agree), [arg], loc))

let split_mask_layouts : L.mixed_block_shape =
  [| L.Punboxed_or_untagged_integer Unboxed_int64 |]

let make_boxed_mask ~loc ~mode arg =
  L.Lprim
    ( Preinterpret_tuple_as_boxed_mask,
      [ Lprim
          (Pmakeblock (0, Immutable, Shape split_mask_layouts, mode), [arg], loc)
      ],
      loc )

let unbox_mask ~loc arg =
  L.Lprim
    ( Pmixedfield ([0], split_mask_layouts, Reads_agree),
      [Lprim (Preinterpret_boxed_mask_as_tuple, [arg], loc)],
      loc )

let split_mask_load ~loc ~mode ~boxed load_64 args =
  let load = L.Lprim (load_64, args, loc) in
  Transformed (if boxed then make_boxed_mask ~loc ~mode load else load)

let split_mask_store ~loc ~boxed set_64 ~arr ~idx ~value =
  let value = if boxed then unbox_mask ~loc value else value in
  Primitive (set_64, [arr; idx; value], loc)

(* The index of the 128-bit vector [part] of a split vector at [idx], where
   indices are in units of [stride] bytes. *)
let split_vector_index ~loc ~index_kind ~idx ~stride part =
  if part = 0 then idx else offset ~loc ~index_kind ~idx (16 * part / stride)

(* The first 128-bit access performs the checks for the whole vector. *)
let split_bigstring_checks ~size ~part checks =
  if part = 0
  then checks
  else
    let parts = vec128s_per_vector size in
    Option.map
      (fun (~len, ~align) -> ~len:(len / parts), ~align:(align / parts))
      checks

let split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride
    ~load =
  let arr_id = Ident.create_local "arr" in
  let idx_id = Ident.create_local "idx" in
  let duid = Lambda.debug_uid_none in
  let part_ids =
    List.init (vec128s_per_vector size) (fun part ->
        part, Ident.create_local (Printf.sprintf "part%d" part))
  in
  let parts = List.map (fun (_, part_id) -> L.Lvar part_id) part_ids in
  let result =
    if boxed
    then make_boxed_vector ~loc ~mode size parts
    else make_unboxed_vector ~loc size parts
  in
  let index_kind, idx = widen_index ~loc ~index_kind idx in
  (* Bind the parts to do their loads in order *)
  let loads =
    List.fold_right
      (fun (part, part_id) body ->
        let idx =
          split_vector_index ~loc ~index_kind ~idx:(Lvar idx_id) ~stride part
        in
        L.Llet
          ( Strict,
            Punboxed_vector Unboxed_vec128,
            part_id,
            duid,
            Lprim (load ~index_kind part, [Lvar arr_id; idx], loc),
            body ))
      part_ids result
  in
  Transformed
    (Llet
       ( Strict,
         Pvalue L.generic_value,
         arr_id,
         duid,
         arr,
         Llet
           (Strict, L.array_index_to_layout index_kind, idx_id, duid, idx, loads)
       ))

let split_vector_store ~loc ~index_kind ~boxed ~size ~arr ~idx ~value ~stride
    ~check_last ~store =
  let arr_id = Ident.create_local "arr" in
  let idx_id = Ident.create_local "idx" in
  let value_id = Ident.create_local "value" in
  let duid = Lambda.debug_uid_none in
  let value, value_layout, fields =
    if boxed
    then
      ( boxed_vector_to_mixed ~loc size value,
        L.layout_tupled_vector size,
        boxed_vector_fields ~loc size (Lvar value_id) )
    else
      ( value,
        split_vector_layout size,
        unboxed_vector_fields ~loc size (Lvar value_id) )
  in
  let index_kind, idx = widen_index ~loc ~index_kind idx in
  let part_idx part =
    split_vector_index ~loc ~index_kind ~idx:(Lvar idx_id) ~stride part
  in
  let stores =
    List.mapi
      (fun part field ->
        L.Lprim
          (store ~index_kind part, [Lvar arr_id; part_idx part; field], loc))
      fields
  in
  let stores =
    match List.rev stores with
    | [] -> L.lambda_unit
    | last :: rest ->
      List.fold_left (fun body store -> L.Lsequence (store, body)) last rest
  in
  let stores =
    (* If this is a checked store, we do a checked load of the last part before
       writing the first part. The result of the load is unused, so the load is
       eliminated, but the bounds check remains. *)
    match check_last with
    | None -> stores
    | Some load ->
      let last = vec128s_per_vector size - 1 in
      L.Llet
        ( Strict,
          Punboxed_vector Unboxed_vec128,
          Ident.create_local "check_last",
          duid,
          Lprim (load ~index_kind, [Lvar arr_id; part_idx last], loc),
          stores )
  in
  Transformed
    (Llet
       ( Strict,
         value_layout,
         value_id,
         duid,
         value,
         Llet
           ( Strict,
             Pvalue L.generic_value,
             arr_id,
             duid,
             arr,
             Llet
               ( Strict,
                 L.array_index_to_layout index_kind,
                 idx_id,
                 duid,
                 idx,
                 stores ) ) ))

(* The checked load of the last part and the checked store of the first part
   cover all of the parts between them, whose stores are hence unchecked. *)
let split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~idx ~value
    ~stride ~unsafe ~checked_load ~store =
  split_vector_store ~loc ~index_kind ~boxed ~size ~arr ~idx ~value ~stride
    ~check_last:(if unsafe then None else Some checked_load)
    ~store:(fun ~index_kind part ->
      store ~index_kind ~unsafe:(unsafe || part > 0))

(* The sort whose layout is that of [sort] when [L.split_vectors] is set. *)
let rec split_vectors_in_sort (sort : S.t) : S.t =
  match sort with
  | Base Vec256 -> split_vector_sort Boxed_vec256
  | Base Vec512 -> split_vector_sort Boxed_vec512
  | Base Mask -> S.bits64
  | Base
      ( Void | Scannable | Untagged_immediate | Float64 | Float32 | Word | Bits8
      | Bits16 | Bits32 | Bits64 | Vec128 )
  | Univar _ | Genvar _ ->
    sort
  | Product sorts -> S.product (List.map split_vectors_in_sort sorts)
  | Addressable sort -> S.addressable (split_vectors_in_sort sort)

let rec sort_involves_split_vectors (sort : S.t) =
  match sort with
  | Base (Vec256 | Vec512 | Mask) -> true
  | Base
      ( Void | Scannable | Untagged_immediate | Float64 | Float32 | Word | Bits8
      | Bits16 | Bits32 | Bits64 | Vec128 )
  | Univar _ | Genvar _ ->
    false
  | Product sorts -> List.exists sort_involves_split_vectors sorts
  | Addressable sort -> sort_involves_split_vectors sort

let extern_repr_involves_split_vectors (repr : L.extern_repr) =
  match repr with
  | Same_as_ocaml_repr sort | Unpacked_product sort ->
    sort_involves_split_vectors sort
  | Unboxed_vector (Boxed_vec256 | Boxed_vec512) | Unboxed_mask -> true
  | Unboxed_vector Boxed_vec128
  | Unboxed_float _ | Unboxed_or_untagged_integer _ | Raw_pointer ->
    false

let ccall_involves_split_vectors (desc : L.external_call_description) =
  List.exists
    (fun (_, repr) -> extern_repr_involves_split_vectors repr)
    (desc.prim_native_repr_res :: desc.prim_native_repr_args)

let unbox_split_vector ~loc vec arg =
  let arg_id = Ident.create_local "arg" in
  L.Llet
    ( Strict,
      L.layout_tupled_vector vec,
      arg_id,
      Lambda.debug_uid_none,
      boxed_vector_to_mixed ~loc vec arg,
      make_unboxed_vector ~loc vec (boxed_vector_fields ~loc vec (Lvar arg_id))
    )

let box_split_vector ~loc ~mode vec arg =
  let arg_id = Ident.create_local "arg" in
  L.Llet
    ( Strict,
      split_vector_layout vec,
      arg_id,
      Lambda.debug_uid_none,
      arg,
      make_boxed_vector ~loc ~mode vec
        (unboxed_vector_fields ~loc vec (Lvar arg_id)) )

let rec unboxed_product_leaves ~loc (sort : S.t) arg =
  match sort with
  | Product sorts ->
    let layouts =
      Misc.Stdlib.Iarray.of_list_map
        (fun sort -> L.layout_of_extern_repr (Same_as_ocaml_repr sort))
        sorts
    in
    List.mapi
      (fun i sort ->
        unboxed_product_leaves ~loc sort
          (L.Lprim (Punboxed_product_field (i, layouts), [arg], loc)))
      sorts
    |> List.concat
  | Addressable sort -> unboxed_product_leaves ~loc sort arg
  | Base Void -> []
  | Base
      ( Scannable | Untagged_immediate | Float64 | Float32 | Word | Bits8
      | Bits16 | Bits32 | Bits64 | Vec128 | Vec256 | Vec512 | Mask )
  | Univar _ | Genvar _ ->
    [sort, arg]

(* A split vector is passed to and returned from C as the unboxed product of its
   128-bit components, that is, like a struct of 128-bit vectors. Split
   components of [@unpacked] products are *not* themselves unpacked. Mask
   registers are passed and returned as 64-bit integers. *)
let split_vectors_in_ccall ~loc (desc : L.external_call_description) args =
  let bindings = ref [] in
  (* We have no way to respresent a packed vector product inside an unpacked
     product argument, so we split it into multiple arguments here. This results
     in the same calling convention as leaving it as an unpacked product. *)
  let bind (repr : L.extern_repr) (arg : L.lambda) : L.lambda =
    match[@warning "-4"] arg with
    | Lvar _ | Lconst _ -> arg
    | _ ->
      let id = Ident.create_local "arg" in
      bindings := (id, L.layout_of_extern_repr repr, arg) :: !bindings;
      Lvar id
  in
  let split_arg (mode, (repr : L.extern_repr)) arg =
    let arg = bind repr arg in
    match repr with
    | Same_as_ocaml_repr sort ->
      [(mode, L.Same_as_ocaml_repr (split_vectors_in_sort sort)), arg]
    | Unpacked_product sort when sort_involves_split_vectors sort ->
      List.map
        (fun (sort, arg) ->
          (mode, L.Same_as_ocaml_repr (split_vectors_in_sort sort)), arg)
        (unboxed_product_leaves ~loc sort arg)
    | Unpacked_product _ -> [(mode, repr), arg]
    | Unboxed_vector ((Boxed_vec256 | Boxed_vec512) as vec) ->
      [ ( (mode, L.Same_as_ocaml_repr (split_vector_sort vec)),
          L.Lprim (Punbox_vector vec, [arg], loc) ) ]
    | Unboxed_mask ->
      [(mode, L.Same_as_ocaml_repr S.bits64), L.Lprim (Punbox_mask, [arg], loc)]
    | Unboxed_vector Boxed_vec128
    | Unboxed_float _ | Unboxed_or_untagged_integer _ | Raw_pointer ->
      [(mode, repr), arg]
  in
  let native_repr_args, args =
    List.map2 split_arg desc.prim_native_repr_args args
    |> List.concat |> List.split
  in
  let bind_args body =
    List.fold_right
      (fun (id, layout, arg) body ->
        L.Llet (Strict, layout, id, L.debug_uid_none, arg, body))
      !bindings body
  in
  let ccall native_repr_res =
    let desc =
      Primitive.make ~name:desc.prim_name ~alloc:desc.prim_alloc
        ~c_builtin:desc.prim_c_builtin ~effects:desc.prim_effects
        ~coeffects:desc.prim_coeffects ~native_name:desc.prim_native_name
        ~native_repr_args ~native_repr_res
        ~is_layout_poly:desc.prim_is_layout_poly
    in
    L.Lprim (Pccall desc, args, loc)
  in
  let alloc_mode () =
    Lambda.locality_mode_of_primitive_description desc
    |> Option.value ~default:L.alloc_heap
  in
  bind_args
  @@
  match desc.prim_native_repr_res with
  | mode, Same_as_ocaml_repr sort ->
    ccall (mode, L.Same_as_ocaml_repr (split_vectors_in_sort sort))
  | mode, Unpacked_product sort ->
    ccall (mode, L.Unpacked_product (split_vectors_in_sort sort))
  | mode, Unboxed_vector ((Boxed_vec256 | Boxed_vec512) as vec) ->
    L.Lprim
      ( Pbox_vector (vec, alloc_mode ()),
        [ccall (mode, L.Same_as_ocaml_repr (split_vector_sort vec))],
        loc )
  | mode, Unboxed_mask ->
    L.Lprim
      ( Pbox_mask (alloc_mode ()),
        [ccall (mode, L.Same_as_ocaml_repr S.bits64)],
        loc )
  | ( _,
      ( Unboxed_vector Boxed_vec128
      | Unboxed_float _ | Unboxed_or_untagged_integer _ | Raw_pointer ) ) as
    native_repr_res ->
    ccall native_repr_res

let jsir_compile_time_constant (const : L.compile_time_constant) loc : L.lambda
    =
  let int n = L.Lconst (L.const_int n) in
  let bool b = int (Bool.to_int b) in
  let backend_type name =
    (* [Sys.Other name] *)
    L.Lconst (Const_block (0, [Const_immstring name]))
  in
  let runtime_primitive name =
    let desc = L.simple_prim_on_values ~name ~arity:1 ~alloc:false in
    L.Lprim (Pccall desc, [L.lambda_unit], loc)
  in
  match const, Clflags.jsir_target_exn () with
  | Big_endian, (Js | Wasm) -> bool false
  | Word_size, Js -> int 32
  | Word_size, Wasm -> int 64
  | Int_size, Js -> int 32
  | Int_size, Wasm -> int 63
  | Max_wosize, Js -> int 0x1fff_ffff
  | Max_wosize, Wasm -> int 0xfff_ffff
  | Ostype_unix, (Js | Wasm) -> runtime_primitive "caml_sys_const_ostype_unix"
  | Ostype_win32, (Js | Wasm) -> runtime_primitive "caml_sys_const_ostype_win32"
  | Ostype_cygwin, (Js | Wasm) -> bool false
  | Backend_type, Js -> backend_type "js_of_ocaml"
  | Backend_type, Wasm -> backend_type "wasm_of_ocaml"
  | Standard_library_default, (Js | Wasm) ->
    runtime_primitive "caml_sys_const_standard_library_default"
  | Arch_amd64, (Js | Wasm) -> runtime_primitive "caml_sys_const_arch_amd64"
  | Arch_arm64, (Js | Wasm) -> runtime_primitive "caml_sys_const_arch_arm64"
  | Target_is_jsir, (Js | Wasm) -> bool true

let transform_primitive0 env (prim : L.primitive) args loc =
  match prim, args with
  (* For Psequor and Psequand, earlier passes (notably for region handling)
     assume that [b] is in tail-position, so we must keep it so. *)
  | Psequor, [a; b] ->
    let const_true = L.Lconst (Const_base (Const_int 1)) in
    Transformed
      (switch_for_if_then_else ~loc ~cond:a ~ifso:const_true ~ifnot:b
         ~kind:Lambda.layout_int)
  | Psequand, [a; b] ->
    let const_false = L.Lconst (Const_base (Const_int 0)) in
    Transformed
      (switch_for_if_then_else ~loc ~cond:a ~ifso:b ~ifnot:const_false
         ~kind:Lambda.layout_int)
  | (Psequand | Psequor), _ ->
    Misc.fatal_error "Psequand / Psequor must have exactly two arguments"
  | ( (Pbytes_to_string | Pbytes_of_string | Parray_of_iarray | Parray_to_iarray),
      [arg] ) ->
    Transformed arg
  | Pignore, [arg] ->
    let result = L.Lconst (Const_base (Const_int 0)) in
    Transformed (L.Lsequence (arg, result))
  | Pfield _, [L.Lprim (Pgetglobal (cu, _), [], _)]
    when Compilation_unit.equal cu (Env.current_unit env) ->
    Misc.fatal_error
      "[Pfield (Pgetglobal ...)] for the current compilation unit is forbidden \
       upon entry to the middle end"
  | Psetfield (_, _, _), [L.Lprim (Pgetglobal _, [], _); _] ->
    Misc.fatal_error
      "[Psetfield (Pgetglobal ...)] is forbidden upon entry to the middle end"
  | Pfield (index, _, _), _ when index < 0 ->
    Misc.fatal_error "Pfield with negative field index"
  | Pfloatfield (i, _, _), _ when i < 0 ->
    Misc.fatal_error "Pfloatfield with negative field index"
  | Psetfield (index, _, _), _ when index < 0 ->
    Misc.fatal_error "Psetfield with negative field index"
  | Pmakeblock (tag, _, _, _), _ when tag < 0 || tag >= Obj.no_scan_tag ->
    Misc.fatal_errorf "Pmakeblock with wrong or non-scannable block tag %d" tag
  | Pmakefloatblock (_mut, _mode), args when List.length args < 1 ->
    Misc.fatal_errorf "Pmakefloatblock must have at least one argument"
  | ( Pscalar
        (Binary (Fcmp (size, ((CFneq | CFnlt | CFngt | CFnle | CFnge) as cmp)))),
      args ) ->
    let cmp = Scalar.Float_comparison.negate cmp in
    Primitive
      (L.Pnot, [L.Lprim (Pscalar (Binary (Fcmp (size, cmp))), args, loc)], loc)
  | Pbigarrayref (_unsafe, num_dimensions, kind, layout), args -> (
    (* CR mshinwell: factor out with the [Pbigarrayset] case *)
    match
      P.Bigarray_kind.from_lambda kind, P.Bigarray_layout.from_lambda layout
    with
    | Some _, Some _ -> Primitive (prim, args, loc)
    | None, None | None, Some _ | Some _, None ->
      if 1 <= num_dimensions && num_dimensions <= 3
      then
        let arity = 1 + num_dimensions in
        let is_float32_t =
          match kind with
          | Pbigarray_float32_t -> "float32_"
          | Pbigarray_unknown | Pbigarray_float16 | Pbigarray_float32
          | Pbigarray_float64 | Pbigarray_sint8 | Pbigarray_uint8
          | Pbigarray_sint16 | Pbigarray_uint16 | Pbigarray_int32
          | Pbigarray_int64 | Pbigarray_caml_int | Pbigarray_native_int
          | Pbigarray_complex32 | Pbigarray_complex64 ->
            ""
        in
        let name =
          "caml_ba_" ^ is_float32_t ^ "get_" ^ string_of_int num_dimensions
        in
        let desc = L.simple_prim_on_values ~name ~arity ~alloc:true in
        Primitive (L.Pccall desc, args, loc)
      else
        Misc.fatal_errorf
          "Lambda_to_flambda.transform_primitive: Pbigarrayref with unknown \
           layout and elements should only have dimensions between 1 and 3 \
           (see translprim).")
  | Pbigarrayset (_unsafe, num_dimensions, kind, layout), args -> (
    match
      P.Bigarray_kind.from_lambda kind, P.Bigarray_layout.from_lambda layout
    with
    | Some _, Some _ -> Primitive (prim, args, loc)
    | None, None | None, Some _ | Some _, None ->
      if 1 <= num_dimensions && num_dimensions <= 3
      then
        let arity = 2 + num_dimensions in
        let is_float32_t =
          match kind with
          | Pbigarray_float32_t -> "float32_"
          | Pbigarray_unknown | Pbigarray_float16 | Pbigarray_float32
          | Pbigarray_float64 | Pbigarray_sint8 | Pbigarray_uint8
          | Pbigarray_sint16 | Pbigarray_uint16 | Pbigarray_int32
          | Pbigarray_int64 | Pbigarray_caml_int | Pbigarray_native_int
          | Pbigarray_complex32 | Pbigarray_complex64 ->
            ""
        in
        let name =
          "caml_ba_" ^ is_float32_t ^ "set_" ^ string_of_int num_dimensions
        in
        let desc = L.simple_prim_on_values ~name ~arity ~alloc:true in
        Primitive (L.Pccall desc, args, loc)
      else
        Misc.fatal_errorf
          "Lambda_to_flambda.transform_primitive: Pbigarrayset with unknown \
           layout and elements should only have dimensions between 1 and 3 \
           (see translprim).")
  | Pctconst const, [arg] when Clflags.target_is_jsir () ->
    let lam = jsir_compile_time_constant const loc in
    Transformed
      (match arg with L.Lconst _ -> lam | _ -> L.Lsequence (arg, lam))
  | Pstring_load_vec ({ size; mode; index_kind; boxed; _ } as desc), [arr; idx]
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:1
      ~load:(fun ~index_kind _ ->
        L.Pstring_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | Pbytes_load_vec ({ size; mode; index_kind; boxed; _ } as desc), [arr; idx]
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:1
      ~load:(fun ~index_kind _ ->
        L.Pbytes_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Pbigstring_load_vec ({ size; checks; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:1
      ~load:(fun ~index_kind part ->
        let checks = split_bigstring_checks ~size ~part checks in
        L.Pbigstring_load_vec
          { desc with size = Boxed_vec128; checks; index_kind; boxed = false })
  | ( Pfloatarray_load_vec ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:8
      ~load:(fun ~index_kind _ ->
        L.Pfloatarray_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Pint_array_load_vec ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:8
      ~load:(fun ~index_kind _ ->
        L.Pint_array_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Punboxed_float_array_load_vec
        ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:8
      ~load:(fun ~index_kind _ ->
        L.Punboxed_float_array_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Punboxed_float32_array_load_vec
        ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:4
      ~load:(fun ~index_kind _ ->
        L.Punboxed_float32_array_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Puntagged_int8_array_load_vec
        ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:1
      ~load:(fun ~index_kind _ ->
        L.Puntagged_int8_array_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Puntagged_int16_array_load_vec
        ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:2
      ~load:(fun ~index_kind _ ->
        L.Puntagged_int16_array_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Punboxed_int32_array_load_vec
        ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:4
      ~load:(fun ~index_kind _ ->
        L.Punboxed_int32_array_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Punboxed_int64_array_load_vec
        ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:8
      ~load:(fun ~index_kind _ ->
        L.Punboxed_int64_array_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | ( Punboxed_nativeint_array_load_vec
        ({ size; mode; index_kind; boxed; _ } as desc),
      [arr; idx] )
    when vector_is_split size ->
    split_vector_load ~loc ~mode ~index_kind ~boxed ~size ~arr ~idx ~stride:8
      ~load:(fun ~index_kind _ ->
        L.Punboxed_nativeint_array_load_vec
          { desc with size = Boxed_vec128; index_kind; boxed = false })
  | Pbytes_set_vec { size; unsafe; index_kind; boxed }, [arr; idx; value]
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:1 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Pbytes_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Pbytes_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | ( Pbigstring_set_vec ({ size; checks; index_kind; boxed; _ } as desc),
      [arr; idx; value] )
    when vector_is_split size ->
    split_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx ~stride:1
      ~check_last:None ~store:(fun ~index_kind part ->
        let checks = split_bigstring_checks ~size ~part checks in
        L.Pbigstring_set_vec
          { desc with size = Boxed_vec128; checks; index_kind; boxed = false })
  | Pfloatarray_set_vec { size; unsafe; index_kind; boxed }, [arr; idx; value]
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:8 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Pfloatarray_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Pfloatarray_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | Pint_array_set_vec { size; unsafe; index_kind; boxed }, [arr; idx; value]
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:8 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Pint_array_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Pint_array_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | ( Punboxed_float_array_set_vec { size; unsafe; index_kind; boxed },
      [arr; idx; value] )
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:8 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Punboxed_float_array_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Punboxed_float_array_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | ( Punboxed_float32_array_set_vec { size; unsafe; index_kind; boxed },
      [arr; idx; value] )
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:4 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Punboxed_float32_array_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Punboxed_float32_array_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | ( Puntagged_int8_array_set_vec { size; unsafe; index_kind; boxed },
      [arr; idx; value] )
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:1 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Puntagged_int8_array_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Puntagged_int8_array_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | ( Puntagged_int16_array_set_vec { size; unsafe; index_kind; boxed },
      [arr; idx; value] )
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:2 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Puntagged_int16_array_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Puntagged_int16_array_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | ( Punboxed_int32_array_set_vec { size; unsafe; index_kind; boxed },
      [arr; idx; value] )
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:4 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Punboxed_int32_array_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Punboxed_int32_array_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | ( Punboxed_int64_array_set_vec { size; unsafe; index_kind; boxed },
      [arr; idx; value] )
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:8 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Punboxed_int64_array_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Punboxed_int64_array_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | ( Punboxed_nativeint_array_set_vec { size; unsafe; index_kind; boxed },
      [arr; idx; value] )
    when vector_is_split size ->
    split_checked_vector_store ~loc ~index_kind ~boxed ~size ~arr ~value ~idx
      ~stride:8 ~unsafe
      ~checked_load:(fun ~index_kind ->
        L.Punboxed_nativeint_array_load_vec
          { size = Boxed_vec128;
            unsafe = false;
            index_kind;
            mode = L.alloc_heap;
            boxed = false
          })
      ~store:(fun ~index_kind ~unsafe ->
        L.Punboxed_nativeint_array_set_vec
          { size = Boxed_vec128; unsafe; index_kind; boxed = false })
  | Pjoin_vec256, [low; high] ->
    if L.split_vectors
    then
      Transformed
        (Lprim
           ( Pmake_unboxed_product
               [| Punboxed_vector Unboxed_vec128;
                  Punboxed_vector Unboxed_vec128
               |],
             [low; high],
             loc ))
    else
      let low = L.Lprim (Pccall cast_vec128_to_vec256, [low], loc) in
      Transformed
        (Lprim
           ( Pccall vec256_insert_vec128,
             [Lconst (L.const_unboxed_int64 1L); low; high],
             loc ))
  | Psplit_vec256, [arg] ->
    if L.split_vectors
    then Transformed arg
    else
      let arg_id = Ident.create_local "arg" in
      let arg_duid = Lambda.debug_uid_none in
      let low = L.Lprim (Pccall cast_vec256_to_vec128, [Lvar arg_id], loc) in
      let high =
        L.Lprim
          ( Pccall vec256_extract_vec128,
            [Lconst (L.const_unboxed_int64 1L); Lvar arg_id],
            loc )
      in
      let product =
        L.Lprim
          ( Pmake_unboxed_product
              [| Punboxed_vector Unboxed_vec128;
                 Punboxed_vector Unboxed_vec128
              |],
            [low; high],
            loc )
      in
      Transformed
        (Llet
           ( Strict,
             L.layout_unboxed_vector Unboxed_vec256,
             arg_id,
             arg_duid,
             arg,
             product ))
  | Punbox_vector vec, [arg] when vector_is_split vec ->
    Transformed (unbox_split_vector ~loc vec arg)
  | Pbox_vector (vec, mode), [arg] when vector_is_split vec ->
    Transformed (box_split_vector ~loc ~mode vec arg)
  | Punbox_mask, [arg] when L.split_vectors -> Transformed (unbox_mask ~loc arg)
  | Pbox_mask mode, [arg] when L.split_vectors ->
    Transformed (make_boxed_mask ~loc ~mode arg)
  | Pstring_load_mask { unsafe; index_kind; mode; boxed }, _
    when L.split_vectors ->
    split_mask_load ~loc ~mode ~boxed
      (Pstring_load_64 { unsafe; index_kind; mode; boxed = false })
      args
  | Pbytes_load_mask { unsafe; index_kind; mode; boxed }, _ when L.split_vectors
    ->
    split_mask_load ~loc ~mode ~boxed
      (Pbytes_load_64 { unsafe; index_kind; mode; boxed = false })
      args
  | Pbigstring_load_mask { unsafe; index_kind; mode; boxed }, _
    when L.split_vectors ->
    split_mask_load ~loc ~mode ~boxed
      (Pbigstring_load_64 { unsafe; index_kind; mode; boxed = false })
      args
  | Pbytes_set_mask { unsafe; index_kind; boxed }, [arr; idx; value]
    when L.split_vectors ->
    split_mask_store ~loc ~boxed
      (Pbytes_set_64 { unsafe; index_kind; boxed = false })
      ~arr ~idx ~value
  | Pbigstring_set_mask { unsafe; index_kind; boxed }, [arr; idx; value]
    when L.split_vectors ->
    split_mask_store ~loc ~boxed
      (Pbigstring_set_64 { unsafe; index_kind; boxed = false })
      ~arr ~idx ~value
  | Pccall desc, _ when L.split_vectors && ccall_involves_split_vectors desc ->
    Transformed (split_vectors_in_ccall ~loc desc args)
  | _, _ -> Primitive (prim, args, loc)
[@@ocaml.warning "-fragile-match"]

let transform_primitive env (prim : L.primitive) args loc =
  match prim with
  | Pmakearray_dynamic (lambda_array_kind, mode, has_init) ->
    makearray_dynamic env lambda_array_kind mode has_init args loc
  | Parrayblit { src_mutability; dst_array_set_kind } ->
    arrayblit env ~src_mutability ~dst_array_set_kind args loc
  | _ -> env, transform_primitive0 env prim args loc
[@@ocaml.warning "-fragile-match"]
