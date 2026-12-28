(* Random generation of the IR, configurable through [Config]. *)
module Bin_op = Ir.Bin_op
module Byte_access = Ir.Byte_access
module Eff = Ir.Eff
module Binding = Ir.Binding
module Exn = Ir.Exn
module Expr = Ir.Expr
module Function = Ir.Function
module Gc_call = Ir.Gc_call
module Handler = Ir.Handler
module Inline = Ir.Inline
module Name = Ir.Name
module Number = Ir.Number
module NumberTy = Ir.NumberTy
module Place = Ir.Place
module Poly_op = Ir.Poly_op
module Statement = Ir.Statement
module Sum = Ir.Sum
module Ty = Ir.Ty
module Un_op = Ir.Un_op

module State = struct
  type t =
    { random_state : Random.State.t;
      swarm : Config.Swarm.t;
      number_types : NumberTy.t list;
      names : Fresh.t;
      function_names : Fresh.t;
      mutable top_level_functions : Function.t list;
      mutable record_types : Ty.record list;
      mutable exceptions : Exn.t list;
      mutable effects : Eff.t list;
      mutable variant_types : Ty.variant list;
      mutable matches_remaining : int;
      mutable tries_remaining : int;
      mutable closure_calls_remaining : int;
      mutable let_recs_remaining : int;
      mutable recursive_calls_remaining : int;
      mutable recursive_callees : Name.t list;
      mutable handles_remaining : int;
      mutable conditional_expressions_remaining : int;
      mutable stack_functions_remaining : int;
      mutable deep_recursions_remaining : int;
      mutable byte_accesses_remaining : int;
      mutable atomics_remaining : int;
      mutable polymorphic_comparisons_remaining : int;
      mutable array_copies_remaining : int;
      mutable stack_data_remaining : int
    }

  let create random_state =
    let swarm = Config.Swarm.create random_state in
    { random_state;
      swarm;
      number_types = Config.Swarm.number_types swarm;
      names = Fresh.create ~prefix:"x";
      function_names = Fresh.create ~prefix:"f";
      top_level_functions = [];
      record_types = [];
      exceptions = [];
      effects = [];
      variant_types = [];
      matches_remaining = Config.max_match_count;
      tries_remaining = Config.max_try_count;
      closure_calls_remaining = Config.max_closure_call_count;
      let_recs_remaining = Config.max_let_rec_count;
      recursive_calls_remaining = 0;
      recursive_callees = [];
      handles_remaining = Config.max_handle_count;
      conditional_expressions_remaining =
        Config.max_conditional_expression_count;
      stack_functions_remaining = Config.max_stack_function_count;
      deep_recursions_remaining = Config.max_deep_recursion_count;
      byte_accesses_remaining = Config.max_byte_access_count;
      atomics_remaining = Config.max_atomic_count;
      polymorphic_comparisons_remaining =
        Config.max_polymorphic_comparison_count;
      array_copies_remaining = Config.max_array_copy_count;
      stack_data_remaining = Config.max_stack_data_count
    }

  let fresh t = Fresh.next t.names

  let can_create_function t ~max = Fresh.count t.function_names < max

  let reserve_function t = Fresh.next t.function_names
end

module Loop_variable = struct
  type t =
    { name : Name.t;
      lower_bound : int;
      upper_bound : int
    }
end

module Local_function = struct
  type t =
    { name : Name.t;
      params : Ty.t list;
      result : Ty.t
    }
end

(* The functions of a set of local recursive functions. *)
module Recursion = struct
  type member =
    { name : Name.t;
      params : Ty.t list;
      result : Ty.t;
      takes_fuel : bool
          (* Whether the fuel is the first parameter, before [params]. A
             function that does not call the others takes none. *)
    }

  type t =
    { fuel : Name.t;
          (* Calls between the functions decrease it to ensure termination. *)
      members : member list
    }

  let fuel_ty = Ty.Number (NumberTy.boxed Int)

  (* The functions that [roots] call, directly or not, and [roots]. *)
  let reachable ~callees roots =
    let rec visit reached = function
      | [] -> reached
      | name :: names ->
        if List.exists (Name.equal name) reached
        then visit reached names
        else visit (name :: reached) (callees name @ names)
    in
    visit [] roots
end

module Env = struct
  type t =
    { bindings : Binding.t list;
      loop_variables : Loop_variable.t list;
      catchable_exceptions : Exn.t list;
      recursion : Recursion.t option;
      handled_effects : Eff.t list;
      stack_functions : Local_function.t list;
          (** Local, so they can only be applied. *)
      locals : Binding.t list
          (** Local values, which must not escape. The parts of them that can be
              global can be read, their mutable parts can be written to, and
              they can be passed to local parameters and stored in other local
              values. *)
    }

  let empty =
    { bindings = [];
      loop_variables = [];
      catchable_exceptions = [];
      recursion = None;
      handled_effects = [];
      stack_functions = [];
      locals = []
    }

  let can_raise t exn = List.exists (Exn.equal exn) t.catchable_exceptions

  let extend_catchable_exceptions t exns =
    let new_exns = List.filter (fun exn -> not (can_raise t exn)) exns in
    { t with catchable_exceptions = new_exns @ t.catchable_exceptions }

  let extend t binding = { t with bindings = binding :: t.bindings }

  let extend_locals t binding = { t with locals = binding :: t.locals }

  let locals_of_type t ty =
    List.filter (fun (local : Binding.t) -> Ty.equal local.ty ty) t.locals

  let extend_loop t ({ Loop_variable.name; _ } as loop_variable) =
    let t =
      extend t
        { Binding.name;
          ty = Ty.Number (NumberTy.boxed Int);
          is_mutable = false
        }
    in
    { t with loop_variables = loop_variable :: t.loop_variables }

  (* Closures cannot capture mutable variables, which include loop variables.
     They can be called after the handlers around them have been left, so they
     must not raise, nor call the recursive functions around them, which could
     then be called without a bound, nor perform effects. Heap closures cannot
     capture local values either. *)
  let for_closure t =
    let is_loop_variable (binding : Binding.t) =
      List.exists
        (fun ({ name; _ } : Loop_variable.t) -> Name.equal name binding.name)
        t.loop_variables
    in
    { empty with
      bindings =
        List.filter
          (fun (binding : Binding.t) ->
            (not binding.is_mutable) && not (is_loop_variable binding))
          t.bindings
    }
end

(* CR-someday xclerc: We should consider changing this to be a monad, which
   would allow our generators to backtrack and fail. This would mimic
   Quickcheck-style generators more closely. *)
module Gen = struct
  type 'a t = (unit -> 'a) option

  let unavailable : 'a t = None

  let create (f : unit -> 'a) = Some f

  let return x = create (fun () -> x)

  let when_ condition f = if condition then create f else unavailable

  let only_if condition gen = if condition then gen else unavailable

  let map t ~f =
    match t with
    | None -> unavailable
    | Some generate -> create (fun () -> f (generate ()))

  let weighted random_state choices =
    let choices =
      List.filter_map
        (fun (weight, choice) ->
          if weight < 0
          then Misc.fatal_errorf "Gen.weighted: negative weight"
          else if weight = 0
          then None
          else Option.map (fun generate -> weight, generate) choice)
        choices
    in
    match choices with
    | [] -> unavailable
    | _ ->
      create (fun () ->
          let total =
            List.fold_left (fun total (weight, _) -> total + weight) 0 choices
          in
          let rec select index = function
            | [] -> assert false
            | (weight, generate) :: choices ->
              if index < weight
              then generate ()
              else select (index - weight) choices
          in
          select (Random.State.int random_state total) choices)

  let _uniform random_state choices =
    weighted random_state (List.map (fun choice -> 1, choice) choices)

  let run_exn = function
    | None -> Misc.fatal_errorf "Gen.run_exn: no available generator"
    | Some generate -> generate ()
end

let random_element (st : State.t) list =
  List.nth list (Random.State.int st.random_state (List.length list))

let random_number_ty ?(value_only = false) (st : State.t) =
  let number_types =
    if value_only
    then List.filter (fun (nty : NumberTy.t) -> not nty.unboxed) st.number_types
    else st.number_types
  in
  random_element st number_types

let random_exceptions (st : State.t) exceptions ~count =
  let rec pick chosen remaining count =
    if count = 0 || List.is_empty remaining
    then List.rev chosen
    else
      let exn = random_element st remaining in
      pick (exn :: chosen)
        (List.filter (fun other -> not (Exn.equal exn other)) remaining)
        (count - 1)
  in
  pick [] exceptions count

let random_int_in_range (st : State.t) ~min ~max =
  Random.State.int_in_range st.random_state ~min ~max

let with_probability (st : State.t) ~probability =
  Random.State.int st.random_state Config.max_probability < probability

(* [Some prefix] if [types] is [prefix @ suffix] with a nonempty [prefix]. *)
let split_suffix types ~suffix =
  let count = List.length types - List.length suffix in
  if count > 0 && List.equal Ty.equal (List.drop count types) suffix
  then Some (List.take count types)
  else None

let is_value ty =
  match ty with
  | Ty.Number { unboxed; _ } | Ty.Record { unboxed; _ } -> not unboxed
  | Ty.Array _ | Ty.Bool | Ty.String | Ty.Variant _ | Ty.Or_null _ | Ty.Arrow _
    ->
    true
  | Ty.Unboxed_tuple _ | Ty.Unit_u -> false

(* Whether a value of [ty] that is read from a local value can be global. *)
let rec crosses_locality (ty : Ty.t) =
  match ty with
  | Number { unboxed = true; _ }
  | Number { base = Int | Int16 | Int8; _ }
  | Bool | Unit_u ->
    true
  | Number { base = Float | Float32 | Nativeint | Int64 | Int32; _ }
  | String | Array _ | Variant _ | Or_null _ | Arrow _ ->
    false
  | Unboxed_tuple components -> List.for_all crosses_locality components
  | Record { unboxed; fields; _ } ->
    unboxed
    && List.for_all (fun (field : Ty.field) -> crosses_locality field.ty) fields

let is_stack_type (ty : Ty.t) =
  match ty with
  | Record record -> not record.unboxed
  | Variant { constructors; _ } ->
    List.exists
      (fun (constructor : Ty.constructor) ->
        not (List.is_empty constructor.args))
      constructors
  | Array _ -> true
  | Number _ | Bool | String | Unboxed_tuple _ | Or_null _ | Arrow _ | Unit_u ->
    false

let maybe_assert (st : State.t) ~f =
  match st.swarm.assertions with
  | Disabled | Unreachable_only -> f ()
  | May_raise ->
    if with_probability st ~probability:Config.assert_false_probability
    then Expr.Assert_false
    else f ()

(* CR-someday xclerc: Consider deleting this binding and the normalization code.
   The comparisons generated here already return -1, 0, or 1, although their
   public contracts only specify the sign. *)
let normalize_comparison_results = false

(* Comparison APIs specify only the sign of the result. Normalize before using
   it in arithmetic so that different magnitudes do not cause false
   positives. *)
let normalize_comparison (st : State.t) expr =
  let name = State.fresh st in
  let result = Expr.Read (Place.Variable name) in
  let ty = Ty.Number (NumberTy.boxed Int) in
  let const n = Expr.Const { number = Number.Int n; unboxed = false } in
  let test op = Expr.Bin_op { ty; op; lhs = result; rhs = const 0 } in
  Expr.Let
    { name;
      expr;
      body =
        Expr.If
          { condition = test Lt;
            if_true = const (-1);
            if_false =
              Expr.If
                { condition = test Gt; if_true = const 1; if_false = const 0 }
          }
    }

(* Guard integer division and remainder when [Division_by_zero] cannot be
   caught. Evaluate both operands once, right-to-left, even when the divisor is
   zero, returning the dividend in that case. *)
let safe_div_or_rem (st : State.t) (nty : NumberTy.t) op ~lhs ~rhs =
  let lhs_name = State.fresh st in
  let rhs_name = State.fresh st in
  let dividend = Expr.Read (Place.Variable lhs_name) in
  let divisor = Expr.Read (Place.Variable rhs_name) in
  let ty = Ty.Number nty in
  let zero =
    Expr.Const
      { number = Number.of_integral_bits nty.base 0L; unboxed = nty.unboxed }
  in
  let body =
    Expr.If
      { condition = Expr.Bin_op { ty; op = Eq; lhs = divisor; rhs = zero };
        if_true = dividend;
        if_false = Expr.Bin_op { ty; op; lhs = dividend; rhs = divisor }
      }
  in
  Expr.Let
    { name = rhs_name;
      expr = rhs;
      body = Expr.Let { name = lhs_name; expr = lhs; body }
    }

let maybe_opaque st ~enabled ~probability expr =
  if enabled && with_probability st ~probability then Expr.Opaque expr else expr

let gen_array_dimensions (st : State.t) =
  let dimensions =
    if st.swarm.multidimensional_arrays
    then random_int_in_range st ~min:1 ~max:Config.max_array_dimensions
    else 1
  in
  let rec sizes remaining budget =
    if remaining = 0
    then []
    else
      let size =
        random_int_in_range st ~min:1
          ~max:(min Config.max_array_axis_size budget)
      in
      size :: sizes (remaining - 1) (budget / size)
  in
  sizes dimensions Config.max_array_elements

let gen_scalar_type ?(value_only = false) (st : State.t) =
  if with_probability st ~probability:Config.bool_probability
  then Ty.Bool
  else if with_probability st ~probability:Config.string_probability
  then Ty.String
  else Ty.Number (random_number_ty ~value_only st)

(* The components of the elements of an array of unboxed tuples are either all
   values or all ignored by the GC. Immediates are both. *)
let gen_product_array_element_type (st : State.t) =
  let unboxed =
    List.filter_map
      (fun (nty : NumberTy.t) ->
        if nty.unboxed then Some (Ty.Number nty) else None)
      st.number_types
  in
  let gen_leaf =
    if (not (List.is_empty unboxed)) && Random.State.bool st.random_state
    then
      fun () ->
        random_element st (Ty.Bool :: Ty.Number (NumberTy.boxed Int) :: unboxed)
    else fun () -> gen_scalar_type ~value_only:true st
  in
  let rec gen depth =
    Ty.Unboxed_tuple
      (List.init
         (random_int_in_range st ~min:2 ~max:Config.max_unboxed_tuple_arity)
         (fun _ ->
           if
             depth < Config.max_unboxed_tuple_depth
             && with_probability st
                  ~probability:Config.unboxed_tuple_probability
           then gen (depth + 1)
           else gen_leaf ()))
  in
  gen 1

let gen_array_type (st : State.t) =
  let element_ty =
    if
      st.swarm.unboxed_product_arrays
      && with_probability st ~probability:Config.product_array_probability
    then gen_product_array_element_type st
    else gen_scalar_type st
  in
  Ty.Array (element_ty, gen_array_dimensions st)

(* With [value_only], only types of layout value are generated. Arrays are
   values whatever their element type. *)
let gen_scalar_or_array_type ?(value_only = false) (st : State.t) =
  if
    st.swarm.arrays && with_probability st ~probability:Config.array_probability
  then gen_array_type st
  else gen_scalar_type ~value_only st

let gen_type_with_unboxed_tuples (st : State.t) ~leaf =
  let rec gen depth =
    if
      st.swarm.unboxed_tuples
      && depth < Config.max_unboxed_tuple_depth
      && with_probability st ~probability:Config.unboxed_tuple_probability
    then
      Ty.Unboxed_tuple
        (List.init
           (random_int_in_range st ~min:2 ~max:Config.max_unboxed_tuple_arity)
           (fun _ -> gen (depth + 1)))
    else leaf ()
  in
  gen 0

let gen_record_types (st : State.t) =
  let representations =
    List.filter
      (function
        | `Boxed -> st.swarm.boxed_records
        | `Unboxed -> st.swarm.unboxed_records)
      [`Boxed; `Unboxed]
  in
  let count =
    if List.is_empty representations
    then 0
    else random_int_in_range st ~min:1 ~max:Config.max_record_types
  in
  let rec gen id records =
    if id = count
    then List.rev records
    else
      let fields =
        List.init (random_int_in_range st ~min:1 ~max:Config.max_record_fields)
          (fun index ->
            { Ty.index;
              ty =
                gen_type_with_unboxed_tuples st ~leaf:(fun () ->
                    if
                      (not (List.is_empty records))
                      && with_probability st
                           ~probability:Config.nested_record_probability
                    then Ty.Record (random_element st records)
                    else gen_scalar_or_array_type st);
              is_mutable =
                st.swarm.mutable_record_fields
                && with_probability st
                     ~probability:Config.mutable_field_probability
            })
      in
      let variants =
        List.map
          (function
            | `Boxed -> { Ty.id; fields; unboxed = false }
            | `Unboxed -> { Ty.id; fields; unboxed = true })
          representations
      in
      gen (id + 1) (List.rev_append variants records)
  in
  gen 0 []

let gen_record_or_scalar_type ?(value_only = false) (st : State.t) =
  let record_types =
    if value_only
    then
      List.filter
        (fun (record : Ty.record) -> not record.unboxed)
        st.record_types
    else st.record_types
  in
  if
    (not (List.is_empty record_types))
    && with_probability st ~probability:Config.record_probability
  then Ty.Record (random_element st record_types)
  else gen_scalar_or_array_type ~value_only st

let gen_exception (st : State.t) id =
  let payload =
    (* [raise] only accepts values, so the payload must be one too. *)
    if with_probability st ~probability:Config.exception_payload_probability
    then Some (gen_record_or_scalar_type ~value_only:true st)
    else None
  in
  Exn.Generated { id; payload }

let gen_exceptions (st : State.t) =
  if not st.swarm.exceptions
  then []
  else
    Exn.Division_by_zero
    :: List.init
         (random_int_in_range st ~min:1 ~max:Config.max_exception_count)
         (gen_exception st)

let gen_effects (st : State.t) =
  if not st.swarm.effects
  then []
  else
    List.init (random_int_in_range st ~min:1 ~max:Config.max_effect_count)
      (fun id ->
        let payload = Ty.Number (random_number_ty ~value_only:true st) in
        let result = Ty.Number (random_number_ty ~value_only:true st) in
        { Eff.id; payload; result })

let gen_constructor_type (st : State.t) constructor_index =
  let args =
    List.init (random_int_in_range st ~min:0 ~max:Config.max_constructor_args)
      (fun _ ->
        gen_type_with_unboxed_tuples st ~leaf:(fun () ->
            gen_record_or_scalar_type st))
  in
  { Ty.constructor_index; args }

let gen_variant_type (st : State.t) variant_id =
  let constructors =
    List.init
      (random_int_in_range st ~min:1 ~max:Config.max_variant_constructors)
      (gen_constructor_type st)
  in
  { Ty.variant_id; constructors }

(* CR xclerc for xclerc: randomly add [@@unboxed] if legal. *)
let gen_variant_types (st : State.t) =
  if not st.swarm.variants
  then []
  else
    List.init
      (random_int_in_range st ~min:1 ~max:Config.max_variant_types)
      (gen_variant_type st)

(* [or_null] needs a non-null [value] payload. Arrays and boxed aggregates
   qualify even when their contents have unboxed layouts. *)
let gen_or_null_payload_type (st : State.t) =
  if
    st.swarm.arrays && with_probability st ~probability:Config.array_probability
  then gen_array_type st
  else
    let numbers =
      List.filter_map
        (fun (nty : NumberTy.t) ->
          if nty.unboxed then None else Some (Ty.Number nty))
        st.number_types
    in
    let records =
      List.filter_map
        (fun (record : Ty.record) ->
          if record.unboxed then None else Some (Ty.Record record))
        st.record_types
    in
    let variants =
      List.map (fun variant -> Ty.Variant variant) st.variant_types
    in
    random_element st (Ty.Bool :: Ty.String :: (numbers @ records @ variants))

let gen_sum_type (st : State.t) =
  Gen.run_exn
    (Gen.weighted st.random_state
       [ ( 1,
           Gen.when_
             (not (List.is_empty st.variant_types))
             (fun () -> Sum.Variant (random_element st st.variant_types)) );
         ( 1,
           Gen.when_ st.swarm.or_null (fun () ->
               Sum.Or_null (gen_or_null_payload_type st)) ) ])

let rec gen_type ?(arrows = true) (st : State.t) =
  gen_type_with_unboxed_tuples st ~leaf:(fun () ->
      if
        arrows && st.swarm.closures
        && with_probability st ~probability:Config.closure_probability
      then gen_arrow_type st
      else if
        st.swarm.unboxed_unit
        && with_probability st ~probability:Config.unboxed_unit_probability
      then Ty.Unit_u
      else if
        st.swarm.or_null
        && with_probability st ~probability:Config.or_null_probability
      then Ty.Or_null (gen_or_null_payload_type st)
      else if
        (not (List.is_empty st.variant_types))
        && with_probability st ~probability:Config.variant_probability
      then Ty.Variant (random_element st st.variant_types)
      else gen_record_or_scalar_type st)

and gen_arrow_type (st : State.t) =
  let params =
    List.init
      (random_int_in_range st ~min:1 ~max:Config.max_closure_param_count)
      (fun _ -> gen_type ~arrows:false st)
  in
  Ty.curry params (gen_type ~arrows:false st)

let gen_inline (st : State.t) : Inline.t =
  Gen.run_exn
    (Gen.weighted st.random_state
       [ 1, Gen.when_ st.swarm.never_inline (fun () -> Inline.Never);
         1, Gen.when_ st.swarm.always_inline (fun () -> Inline.Always);
         1, Gen.return Inline.Default ])

let gen_gc_call (st : State.t) : Gc_call.t =
  Gen.run_exn
    (Gen.weighted st.random_state
       [ 4, Gen.return Gc_call.Minor;
         2, Gen.return Gc_call.Major_slice;
         1, Gen.return Gc_call.Major;
         1, Gen.return Gc_call.Full_major;
         1, Gen.return Gc_call.Compact ])

let can_convert (st : State.t) from to_ =
  match from, to_ with
  | Ty.Number _, Ty.Number _ -> true
  | Ty.Record left, Ty.Record right ->
    Int.equal left.id right.id
    && (Bool.equal left.unboxed right.unboxed
       || st.swarm.record_representation_conversions)
  | _ -> Ty.equal from to_

let convert_value (st : State.t) from to_ expr =
  if Ty.equal from to_
  then expr
  else
    match from, to_ with
    | Ty.Number from, Ty.Number to_ -> Expr.Convert { expr; from; to_ }
    | Ty.Record from, Ty.Record to_ when Int.equal from.id to_.id ->
      Expr.Record_convert
        { from; to_unboxed = to_.unboxed; source_name = State.fresh st; expr }
    | _ -> Misc.fatal_errorf "convert_value: incompatible types"

let gen_array_index st (env : Env.t) size =
  let variables =
    List.filter
      (fun { Loop_variable.lower_bound; upper_bound; _ } ->
        upper_bound - lower_bound < size)
      env.loop_variables
  in
  if
    (not (List.is_empty variables))
    && with_probability st ~probability:Config.bounded_index_probability
  then
    let { Loop_variable.name; lower_bound; upper_bound } =
      random_element st variables
    in
    (* For a variable close to [min_int] or [max_int], the offset overflows, and
       so does adding it to the variable. *)
    let offset =
      random_int_in_range st ~min:0 ~max:(size - 1 - (upper_bound - lower_bound))
      - lower_bound
    in
    if offset = 0
    then Expr.Read (Place.Variable name)
    else
      Expr.Bin_op
        { ty = Ty.Number (NumberTy.boxed Int);
          op = Bin_op.Add;
          lhs = Expr.Read (Place.Variable name);
          rhs = Expr.Const { number = Number.Int offset; unboxed = false }
        }
  else
    Expr.Const
      { number = Number.Int (random_int_in_range st ~min:0 ~max:(size - 1));
        unboxed = false
      }

let gen_array_indices st env dimensions =
  List.map (gen_array_index st env) dimensions

let places (st : State.t) (env : Env.t) ~for_write =
  (* Only the parts of a local value that can be global are read. The contents
     of mutable fields always are. *)
  let rec collect ~local ty is_mutable make =
    let here =
      if for_write
      then if is_mutable then [ty, make] else []
      else if local && not (crosses_locality ty)
      then []
      else [ty, make]
    in
    let children =
      match ty with
      | Ty.Record record ->
        List.concat_map
          (fun (field : Ty.field) ->
            let is_mutable = (not record.unboxed) && field.is_mutable in
            collect ~local:(local && not is_mutable) field.ty is_mutable
              (fun () -> Place.Field (make (), record, field)))
          record.fields
      | Ty.Array (element_ty, dimensions) ->
        if for_write && not st.swarm.array_writes
        then []
        else
          collect ~local element_ty true (fun () ->
              Place.Element (make (), gen_array_indices st env dimensions))
      | Ty.Unboxed_tuple components ->
        List.mapi
          (fun index ty ->
            collect ~local ty false (fun () ->
                let tuple = make () in
                let name = State.fresh st in
                Place.Unboxed_tuple_component
                  { tuple; arity = List.length components; index; name }))
          components
        |> List.concat
      | Ty.Number _ | Ty.Bool | Ty.String | Ty.Variant _ | Ty.Or_null _
      | Ty.Arrow _ | Ty.Unit_u ->
        []
    in
    here @ children
  in
  let collect ~local bindings =
    List.concat_map
      (fun (binding : Binding.t) ->
        collect ~local binding.ty binding.is_mutable (fun () ->
            Place.Variable binding.name))
      bindings
  in
  collect ~local:false env.bindings @ collect ~local:true env.locals

let gen_existing st env ty =
  let choices =
    List.filter
      (fun (from, _) -> can_convert st from ty)
      (places st env ~for_write:false)
  in
  Gen.when_
    (not (List.is_empty choices))
    (fun () ->
      let from, make = random_element st choices in
      convert_value st from ty (Expr.Read (make ())))

let gen_var (st : State.t) env ty =
  Gen.map (gen_existing st env ty)
    ~f:
      (maybe_opaque st ~enabled:st.swarm.opaque_leaves
         ~probability:Config.opaque_leaf_probability)

let gen_float_bits (st : State.t) ~fraction_bits ~exponent_bits ~bits_of_float
    ~random_bits =
  let sign_bit = Int64.shift_left 1L (fraction_bits + exponent_bits) in
  let min_normal = Int64.shift_left 1L fraction_bits in
  let infinity =
    Int64.shift_left (Int64.of_int ((1 lsl exponent_bits) - 1)) fraction_bits
  in
  let with_sign bits =
    if Random.State.bool st.random_state
    then Int64.logor sign_bit bits
    else bits
  in
  let small =
    Gen.create (fun () ->
        let numerator = Random.State.int st.random_state 17 in
        let exponent = -Random.State.int st.random_state 5 in
        let value = Float.ldexp (float_of_int numerator) exponent in
        with_sign (bits_of_float value))
  in
  let boundary =
    Gen.create (fun () ->
        let powers =
          List.map
            (fun exponent -> bits_of_float (Float.ldexp 1. exponent))
            [ 0;
              7;
              15;
              31;
              Sys.int_size - 1;
              63;
              fraction_bits;
              fraction_bits + 1 ]
        in
        let rounding = List.map bits_of_float [0.5; 1.5; 2.5] in
        let bits =
          random_element st
            ([1L; min_normal; Int64.pred infinity] @ rounding @ powers)
        in
        let offset = random_int_in_range st ~min:(-1) ~max:1 in
        with_sign (Int64.add bits (Int64.of_int offset)))
  in
  (* Explicitly sample infinities and NaNs with either sign. Nonzero payloads
     cover both quiet and signalling NaNs. *)
  let special =
    Gen.create (fun () ->
        let payload =
          if Random.State.bool st.random_state
          then 0L
          else
            Int64.succ
              (Random.State.int64 st.random_state (Int64.pred min_normal))
        in
        with_sign (Int64.logor infinity payload))
  in
  Gen.run_exn
    (Gen.weighted st.random_state
       [10, Gen.create random_bits; 5, small; 4, boundary; 1, special])

let gen_scalar_const (st : State.t) (ty : Ty.t) =
  let gen_const_int base =
    Gen.create (fun () ->
        let small ~min ~max =
          Gen.create (fun () ->
              Random.State.int_in_range st.random_state ~min ~max
              |> Int64.of_int)
        in
        let extrema =
          Gen.create (fun () ->
              let min, max =
                match (base : NumberTy.Base.t) with
                | Int -> Int64.of_int min_int, Int64.of_int max_int
                | Nativeint ->
                  ( Int64.of_nativeint Nativeint.min_int,
                    Int64.of_nativeint Nativeint.max_int )
                | Int64 -> Int64.min_int, Int64.max_int
                | Int32 ->
                  Int64.of_int32 Int32.min_int, Int64.of_int32 Int32.max_int
                | Int16 -> -32768L, 32767L
                | Int8 -> -128L, 127L
                | Float | Float32 ->
                  Misc.fatal_errorf "gen_const_int: expected an integral type"
              in
              if Random.State.bool st.random_state then min else max)
        in
        let bits =
          Gen.run_exn
            (Gen.weighted st.random_state
               [ 5, small ~min:(-1) ~max:1;
                 5, small ~min:(-10) ~max:10;
                 5, extrema;
                 10, Gen.create (fun () -> Random.State.bits64 st.random_state)
               ])
        in
        Number.of_integral_bits base bits)
  in
  let gen_const_float =
    Gen.create (fun () ->
        let bits =
          gen_float_bits st ~fraction_bits:52 ~exponent_bits:11
            ~bits_of_float:Int64.bits_of_float ~random_bits:(fun () ->
              Random.State.bits64 st.random_state)
        in
        Number.Float bits)
  in
  let gen_const_float32 =
    Gen.create (fun () ->
        let bits =
          gen_float_bits st ~fraction_bits:23 ~exponent_bits:8
            ~bits_of_float:(fun x -> Int64.of_int32 (Int32.bits_of_float x))
            ~random_bits:(fun () ->
              Int64.of_int32 (Random.State.bits32 st.random_state))
          |> Int64.to_int32
        in
        Number.Float32 bits)
  in
  let gen_const (nty : NumberTy.t) =
    let number =
      match nty.base with
      | Float -> gen_const_float
      | Float32 -> gen_const_float32
      | (Int | Nativeint | Int64 | Int32 | Int16 | Int8) as base ->
        gen_const_int base
    in
    Gen.map number ~f:(fun number ->
        if nty.unboxed && Random.State.bool st.random_state
        then
          Expr.Convert
            { expr = Expr.Const { number; unboxed = false };
              from = NumberTy.boxed nty.base;
              to_ = nty
            }
        else Expr.Const { number; unboxed = nty.unboxed })
  in
  let const =
    match ty with
    | Number nty -> gen_const nty
    | Bool ->
      Gen.create (fun () -> Expr.Bool_const (Random.State.bool st.random_state))
    | String ->
      Gen.create (fun () ->
          let length =
            if Random.State.bool st.random_state
            then
              random_element st
                [0; min 1 Config.max_string_length; Config.max_string_length]
            else random_int_in_range st ~min:0 ~max:Config.max_string_length
          in
          let value =
            if Random.State.bool st.random_state
            then
              String.make length
                (random_element st ['\000'; '\255'; '"'; '\\'; '\n'; 'a'])
            else
              String.init length (fun _ ->
                  Char.chr (Random.State.int st.random_state 256))
          in
          Expr.String_const value)
    | Array _ | Unboxed_tuple _ | Record _ | Variant _ | Or_null _ | Arrow _
    | Unit_u ->
      Misc.fatal_errorf "gen_scalar_const: expected a scalar type"
  in
  Gen.map const
    ~f:
      (maybe_opaque st ~enabled:st.swarm.opaque_leaves
         ~probability:Config.opaque_leaf_probability)

let rec gen_element_const (st : State.t) (ty : Ty.t) =
  match ty with
  | Unboxed_tuple components ->
    Expr.Unboxed_tuple (List.map (gen_element_const st) components)
  | Number _ | Bool | String | Array _ | Record _ | Variant _ | Or_null _
  | Arrow _ | Unit_u ->
    Gen.run_exn (gen_scalar_const st ty)

(* CR-someday xclerc: Let arrays have arbitrary types, including records. *)
let gen_array st env element_ty dimensions =
  if with_probability st ~probability:Config.array_literal_probability
  then
    let count = List.fold_left ( * ) 1 dimensions in
    let pool =
      List.init
        (random_int_in_range st ~min:1 ~max:(max 1 (count / 2)))
        (fun _ -> gen_element_const st element_ty)
    in
    let rec literal = function
      | [] -> random_element st pool
      | size :: rest ->
        Expr.Array_literal (List.init size (fun _ -> literal rest))
    in
    literal dimensions
  else
    let init =
      match gen_var st env element_ty with
      | Some generate -> generate ()
      | None -> gen_element_const st element_ty
    in
    Expr.Array_make { dimensions; init_name = State.fresh st; init }

(* Whether the polymorphic comparisons apply to [ty] and give the same results
   whatever the representation of the values: there are no functions, on which
   they raise, and no unboxed fields or elements. *)
let rec is_comparable (ty : Ty.t) =
  match ty with
  | Number { unboxed; _ } -> not unboxed
  | Bool | String -> true
  | Array (element_ty, _) -> is_comparable element_ty
  | Record { unboxed; fields; _ } ->
    (not unboxed)
    && List.for_all (fun (field : Ty.field) -> is_comparable field.ty) fields
  | Variant { constructors; _ } ->
    List.for_all
      (fun (constructor : Ty.constructor) ->
        List.for_all is_comparable constructor.args)
      constructors
  | Unboxed_tuple _ | Or_null _ | Arrow _ | Unit_u -> false

let gen_comparable_type (st : State.t) =
  let aggregates =
    List.filter is_comparable
      (List.map (fun record -> Ty.Record record) st.record_types
      @ List.map (fun variant -> Ty.Variant variant) st.variant_types)
  in
  if (not (List.is_empty aggregates)) && Random.State.bool st.random_state
  then random_element st aggregates
  else if
    st.swarm.arrays && with_probability st ~probability:Config.array_probability
  then Ty.Array (gen_scalar_type ~value_only:true st, gen_array_dimensions st)
  else gen_scalar_type ~value_only:true st

(* A number computed from [variables] without calls, loops or exceptions, so
   that it is cheap to evaluate many times. *)
let rec gen_simple_number (st : State.t) variables (nty : NumberTy.t) ~depth =
  let ty = Ty.Number nty in
  let gen_operand () = gen_simple_number st variables nty ~depth:(depth - 1) in
  if depth = 0 || Random.State.bool st.random_state
  then
    if Random.State.bool st.random_state
    then Gen.run_exn (gen_scalar_const st ty)
    else
      let name, from = random_element st variables in
      Expr.Convert { expr = Expr.Read (Place.Variable name); from; to_ = nty }
  else if Random.State.bool st.random_state
  then
    let op =
      Un_op.ops_for_ty ty
      |> List.filter (fun (op : Un_op.t) ->
          match op with
          | Bit_not -> st.swarm.bitwise_operations
          | Neg | Abs | Succ | Pred | Sqrt | Round | Trunc | Ceil | Floor | Not
            ->
            true)
      |> random_element st
    in
    Expr.Un_op { ty; op; arg = gen_operand () }
  else
    let op =
      Bin_op.numeric_ops_for_ty ty
      |> List.filter (fun (op : Bin_op.t) ->
          match op with
          | Add | Sub | Mul | Min | Max | Min_num | Max_num -> true
          | Bit_and | Bit_or | Bit_xor -> st.swarm.bitwise_operations
          | Div | Rem | Unsigned_div | Unsigned_rem | Shift_left | Shift_right
          | Shift_right_logical | Eq | Ne | Lt | Le | Gt | Ge | Compare
          | Unsigned_compare | And | Or ->
            false)
      |> random_element st
    in
    let lhs = gen_operand () in
    let rhs = gen_operand () in
    Expr.Bin_op { ty; op; lhs; rhs }

let can_gen_try (st : State.t) =
  st.swarm.exceptions && st.tries_remaining > 0
  && not (List.is_empty st.exceptions)

let gen_handler (st : State.t) (env : Env.t) ~gen_body ~can_reraise
    (exn : Exn.t) =
  let payload =
    match Exn.payload exn with
    | Some ty
      when with_probability st ~probability:Config.payload_binding_probability
      ->
      Some { Binding.name = State.fresh st; ty; is_mutable = false }
    | Some _ | None -> None
  in
  let reraise =
    if
      can_reraise && st.swarm.reraises && Env.can_raise env exn
      && with_probability st ~probability:Config.reraise_probability
    then
      Some
        { Handler.name = State.fresh st;
          notrace =
            with_probability st ~probability:Config.raise_notrace_probability
        }
    else None
  in
  let env = Option.fold payload ~none:env ~some:(Env.extend env) in
  { Handler.pattern = Exn { exn; payload }; body = gen_body env; reraise }

let gen_handlers (st : State.t) (env : Env.t) ~gen_body ~can_reraise =
  let count =
    random_int_in_range st ~min:1
      ~max:(min Config.max_handler_count (List.length st.exceptions))
  in
  let exceptions = random_exceptions st st.exceptions ~count in
  let catch_all =
    with_probability st ~probability:Config.catch_all_probability
  in
  let body_env =
    Env.extend_catchable_exceptions env
      (if catch_all then st.exceptions else exceptions)
  in
  let handlers =
    List.map (gen_handler st env ~gen_body ~can_reraise) exceptions
  in
  let handlers =
    if catch_all
    then
      handlers
      @ [{ Handler.pattern = Catch_all; body = gen_body env; reraise = None }]
    else handlers
  in
  body_env, handlers

let rec gen_number (st : State.t) (env : Env.t) (nty : NumberTy.t) =
  let gen_ty nty =
    Gen.run_exn
      (Gen.weighted st.random_state
         [1, Gen.create (fun () -> random_number_ty st); 3, Gen.return nty])
  in
  let gen_unop nty =
    Gen.create (fun () ->
        let inner_ty = gen_ty nty in
        let expr = gen_unary st env (Ty.Number inner_ty) in
        Expr.Convert { from = inner_ty; to_ = nty; expr })
  in
  let gen_binop nty =
    Gen.create (fun () ->
        let inner_ty = gen_ty nty in
        let binop =
          Bin_op.numeric_ops_for_ty (Ty.Number inner_ty)
          |> List.filter (fun (op : Bin_op.t) ->
              match op with
              | Bit_and | Bit_or | Bit_xor | Shift_left | Shift_right
              | Shift_right_logical ->
                st.swarm.bitwise_operations
              | _ -> true)
          |> random_element st
        in
        let lhs = gen_value st env (Ty.Number inner_ty) in
        let rhs =
          match binop with
          | Bin_op.Shift_left | Bin_op.Shift_right | Bin_op.Shift_right_logical
            ->
            gen_shift_count st env inner_ty
          | _ -> gen_value st env (Ty.Number inner_ty)
        in
        let expr =
          match binop with
          | (Div | Rem | Unsigned_div | Unsigned_rem)
            when (not (NumberTy.is_floating_point inner_ty))
                 && not (Env.can_raise env Exn.Division_by_zero) ->
            safe_div_or_rem st inner_ty binop ~lhs ~rhs
          | _ -> Expr.Bin_op { ty = Ty.Number inner_ty; op = binop; lhs; rhs }
        in
        Expr.Convert { from = inner_ty; to_ = nty; expr })
  in
  let leaf =
    Gen.weighted st.random_state
      [2, gen_var st env (Ty.Number nty); 1, gen_scalar_const st (Ty.Number nty)]
  in
  Gen.run_exn
    (Gen.weighted st.random_state
       [ 5, leaf;
         2, gen_unop nty;
         3, gen_binop nty;
         ( 1,
           Gen.create (fun () ->
               let expr = gen_compare st env (gen_scalar_type st) in
               let expr =
                 if normalize_comparison_results
                 then normalize_comparison st expr
                 else expr
               in
               Expr.Convert { expr; from = NumberTy.boxed Int; to_ = nty }) );
         ( 1,
           Gen.create (fun () ->
               Expr.Convert
                 { expr = Expr.String_length (gen_value st env Ty.String);
                   from = NumberTy.boxed Int;
                   to_ = nty
                 }) );
         1, gen_fun_call st env (Ty.Number nty);
         1, gen_closure_call st env (Ty.Number nty);
         1, gen_recursive_call st env (Ty.Number nty);
         1, gen_let_rec st env (Ty.Number nty);
         2, gen_deep_recursion st env nty;
         1, gen_perform st env (Ty.Number nty);
         1, gen_let_stack_function st env (Ty.Number nty);
         1, gen_handle st env (Ty.Number nty);
         1, gen_try_expr st env (Ty.Number nty);
         1, gen_match st env (Ty.Number nty);
         1, gen_let_local st env (Ty.Number nty);
         2, gen_any_local_use st env (Ty.Number nty);
         1, gen_string_load st env nty;
         1, gen_bytes_store_and_load st env nty;
         1, gen_atomic_ops st env nty;
         ( 1,
           Gen.map (gen_poly_compare st env Poly_op.Compare) ~f:(fun expr ->
               Expr.Convert { expr; from = NumberTy.boxed Int; to_ = nty }) ) ])

and can_gen_byte_access (st : State.t) =
  st.swarm.byte_accesses && st.byte_accesses_remaining > 0

and gen_string_load (st : State.t) env (nty : NumberTy.t) =
  Gen.when_ (can_gen_byte_access st) (fun () ->
      st.byte_accesses_remaining <- st.byte_accesses_remaining - 1;
      let access = random_element st Byte_access.all in
      let string = gen_value st env Ty.String in
      let index = gen_value st env (Ty.Number (NumberTy.boxed Int)) in
      Expr.Convert
        { expr =
            Expr.String_load { access; string; index; name = State.fresh st };
          from = Byte_access.ty access;
          to_ = nty
        })

and gen_bytes_store (st : State.t) env ~load =
  st.byte_accesses_remaining <- st.byte_accesses_remaining - 1;
  let access = random_element st Byte_access.all in
  let string = gen_value st env Ty.String in
  let index = gen_value st env (Ty.Number (NumberTy.boxed Int)) in
  let value = gen_value st env (Ty.Number (Byte_access.ty access)) in
  Expr.Bytes_store { access; string; index; value; load; name = State.fresh st }

and gen_bytes_store_and_load (st : State.t) env (nty : NumberTy.t) =
  Gen.when_ (can_gen_byte_access st) (fun () ->
      let load = random_element st Byte_access.all in
      Expr.Convert
        { expr = gen_bytes_store st env ~load:(Some load);
          from = Byte_access.ty load;
          to_ = nty
        })

and gen_atomic_ops (st : State.t) env (nty : NumberTy.t) =
  Gen.when_
    (st.swarm.atomics && st.atomics_remaining > 0)
    (fun () ->
      st.atomics_remaining <- st.atomics_remaining - 1;
      let gen_operand () =
        if
          with_probability st
            ~probability:Config.small_atomic_operand_probability
        then
          Expr.Const
            { number =
                Number.Int (random_element st [0; 1; 2; -1; min_int; max_int]);
              unboxed = false
            }
        else gen_value st env (Ty.Number (NumberTy.boxed Int))
      in
      let gen_two_operands make =
        let expected = gen_operand () in
        let desired = gen_operand () in
        make ~expected ~desired
      in
      let gen_op () : Expr.atomic_op =
        match Random.State.int st.random_state 14 with
        | 0 -> Atomic_get
        | 1 -> Atomic_set (gen_operand ())
        | 2 -> Atomic_exchange (gen_operand ())
        | 3 | 4 ->
          gen_two_operands (fun ~expected ~desired ->
              Expr.Atomic_compare_and_set { expected; desired })
        | 5 ->
          gen_two_operands (fun ~expected ~desired ->
              Expr.Atomic_compare_exchange { expected; desired })
        | 6 -> Atomic_fetch_and_add (gen_operand ())
        | 7 -> Atomic_add (gen_operand ())
        | 8 -> Atomic_sub (gen_operand ())
        | 9 -> Atomic_logand (gen_operand ())
        | 10 -> Atomic_logor (gen_operand ())
        | 11 -> Atomic_logxor (gen_operand ())
        | 12 -> Atomic_incr
        | _ -> Atomic_decr
      in
      let init = gen_operand () in
      let ops =
        List.init
          (random_int_in_range st ~min:1 ~max:Config.max_atomic_op_count)
          (fun _ -> gen_op ())
      in
      Expr.Convert
        { expr = Expr.Atomic_ops { init; ops; name = State.fresh st };
          from = NumberTy.boxed Int;
          to_ = nty
        })

and gen_poly_compare (st : State.t) env op =
  Gen.when_
    (st.swarm.polymorphic_comparisons
    && st.polymorphic_comparisons_remaining > 0)
    (fun () ->
      st.polymorphic_comparisons_remaining
        <- st.polymorphic_comparisons_remaining - 1;
      let ty = gen_comparable_type st in
      let lhs = gen_value st env ty in
      let rhs = gen_value st env ty in
      Expr.Poly_compare
        { ty; op; lhs; rhs; opaque = Random.State.bool st.random_state })

and gen_array_copy (st : State.t) env element_ty dimensions =
  let ty = Ty.Array (element_ty, dimensions) in
  match dimensions with
  | length :: rest
    when st.swarm.array_operations
         && st.array_copies_remaining > 0
         && (is_value element_ty || not (List.is_empty rest)) ->
    Gen.create (fun () ->
        st.array_copies_remaining <- st.array_copies_remaining - 1;
        let array = gen_value st env ty in
        if Random.State.bool st.random_state
        then Expr.Array_copy array
        else
          let split = random_int_in_range st ~min:0 ~max:length in
          Expr.Array_split { array; length; split; name = State.fresh st })
  | _ :: _ | [] -> Gen.unavailable

and gen_compare (st : State.t) env ty =
  let op = random_element st (Bin_op.compare_ops_for_ty ty) in
  let lhs = gen_value st env ty in
  let rhs = gen_value st env ty in
  Expr.Bin_op { ty; op; lhs; rhs }

and gen_unary (st : State.t) env ty =
  let op =
    Un_op.ops_for_ty ty
    |> List.filter (fun (op : Un_op.t) ->
        match op with
        | Bit_not -> st.swarm.bitwise_operations
        | Neg | Abs | Succ | Pred | Sqrt | Round | Trunc | Ceil | Floor | Not ->
          true)
    |> random_element st
  in
  let arg = gen_value st env ty in
  Expr.Un_op { ty; op; arg }

and gen_shift_count (st : State.t) env (nty : NumberTy.t) =
  let width =
    match nty.base with
    | Int -> Sys.int_size
    | Nativeint -> Sys.word_size
    | Int64 -> 64
    | Int32 -> 32
    | Int16 -> 16
    | Int8 -> 8
    | Float | Float32 ->
      Misc.fatal_errorf "gen_shift_count: expected an integral type"
  in
  if Random.State.bool st.random_state
  then
    let count =
      if Random.State.bool st.random_state
      then random_element st [0; 1; width - 2; width - 1]
      else Random.State.int st.random_state width
    in
    Expr.Const { number = Number.Int count; unboxed = false }
  else
    let ty = Ty.Number (NumberTy.boxed Int) in
    let expr = gen_value st env ty in
    (* Make the remainder nonnegative, including for [min_int]. Unlike masking
       with [width - 1], this also covers every count for tagged integers. *)
    let nonnegative =
      Expr.Bin_op
        { ty;
          op = Bit_and;
          lhs = expr;
          rhs = Expr.Const { number = Number.Int max_int; unboxed = false }
        }
    in
    Expr.Bin_op
      { ty;
        op = Rem;
        lhs = nonnegative;
        rhs = Expr.Const { number = Number.Int width; unboxed = false }
      }

(* Generates a function call, possibly by creating a new function. This amounts
   to lazy function generation. Note that once [Config.max_function_count] have
   been generated, we do not allow calls to existing functions as well. This
   serves to limit the exponential blowup of nesting loops and functions and
   follows the design of CSmith. *)
and gen_fun_call (st : State.t) (caller_env : Env.t) return_ty =
  if
    (not st.swarm.function_calls)
    || not (State.can_create_function st ~max:Config.max_function_count)
  then Gen.unavailable
  else
    let functions =
      List.filter
        (fun (function_ : Function.t) ->
          can_convert st function_.return_ty return_ty
          && (not function_.returns_local)
          && List.for_all (Env.can_raise caller_env) function_.raises)
        st.top_level_functions
    in
    let existing_function =
      Gen.when_
        (not (List.is_empty functions))
        (fun () ->
          let function_ = random_element st functions in
          convert_value st function_.return_ty return_ty
            (gen_call st caller_env function_))
    in
    let new_function =
      Gen.create (fun () ->
          (* Wide functions take more arguments than fit in registers. *)
          let min, max =
            if
              st.swarm.wide_functions
              && with_probability st
                   ~probability:Config.wide_function_probability
            then
              Config.wide_fun_min_param_count, Config.wide_fun_max_param_count
            else Config.fun_min_param_count, Config.fun_max_param_count
          in
          let params, local_params =
            gen_params st ~count:(random_int_in_range st ~min ~max)
          in
          let raises = gen_raises st caller_env in
          gen_call st caller_env
            (gen_function st ~params ~local_params ~return_ty ~raises))
    in
    Gen.weighted st.random_state [2, existing_function; 1, new_function]

and gen_raises (st : State.t) (env : Env.t) =
  List.filter
    (fun _ -> with_probability st ~probability:Config.callee_raises_probability)
    env.catchable_exceptions

and gen_params (st : State.t) ~count =
  let params =
    List.init count (fun _ ->
        let (param : Binding.t) = gen_param st (gen_type st) in
        if
          st.swarm.stack_data && is_stack_type param.ty
          && with_probability st ~probability:Config.local_param_probability
        then { param with is_mutable = false }, true
        else param, false)
  in
  ( List.map fst params,
    List.filter_map
      (fun ((param : Binding.t), local) ->
        if local then Some param.name else None)
      params )

and gen_call (st : State.t) (env : Env.t) (function_ : Function.t) =
  let args =
    gen_arguments st env ~local_params:function_.local_params function_.params
  in
  let call = Expr.Call_toplevel { fun_name = function_.name; args } in
  (* A local argument cannot be passed in a tail call. *)
  if List.is_empty function_.local_params then call else Expr.Nontail call

and gen_string (st : State.t) env =
  let leaf =
    Gen.weighted st.random_state
      [2, gen_var st env Ty.String; 1, gen_scalar_const st Ty.String]
  in
  let concat =
    Gen.create (fun () ->
        let lhs = gen_value st env Ty.String in
        let rhs = gen_value st env Ty.String in
        (* Bound repeated concatenation in loops as well as literals. *)
        Expr.Bounded_string_concat
          { lhs;
            rhs;
            result_name = State.fresh st;
            max_length = Config.max_string_length
          })
  in
  Gen.run_exn
    (Gen.weighted st.random_state
       [ 5, leaf;
         2, concat;
         1, gen_fun_call st env Ty.String;
         1, gen_closure_call st env Ty.String;
         1, gen_try_expr st env Ty.String;
         1, gen_match st env Ty.String;
         1, gen_let_local st env Ty.String;
         2, gen_any_local_use st env Ty.String;
         ( 1,
           Gen.when_ (can_gen_byte_access st) (fun () ->
               gen_bytes_store st env ~load:None) ) ])

(* Arguments of wide functions are mostly variables, to keep programs small. *)
and gen_arguments (st : State.t) (env : Env.t) ?(local_params = []) params =
  let wide = List.compare_length_with params Config.fun_max_param_count > 0 in
  List.map
    (fun (binding : Binding.t) ->
      let locals =
        if List.exists (Name.equal binding.name) local_params
        then Env.locals_of_type env binding.ty
        else []
      in
      if
        (not (List.is_empty locals))
        && with_probability st ~probability:Config.local_argument_probability
      then
        let (local : Binding.t) = random_element st locals in
        Expr.Read (Place.Variable local.name)
      else
        match gen_existing st env binding.ty with
        | Some generate
          when wide
               && with_probability st
                    ~probability:
                      Config.existing_value_for_wide_argument_probability ->
          generate ()
        | Some _ | None -> gen_value st env binding.ty)
    params

and gen_tail_call (st : State.t) (env : Env.t) return_ty =
  let functions =
    List.filter
      (fun (function_ : Function.t) ->
        Ty.equal function_.return_ty return_ty
        && List.is_empty function_.local_params
        && (not function_.returns_local)
        && List.for_all (Env.can_raise env) function_.raises)
      st.top_level_functions
  in
  Gen.when_
    (st.swarm.function_calls && not (List.is_empty functions))
    (fun () ->
      let function_ = random_element st functions in
      let args = gen_arguments st env function_.params in
      Expr.Call_toplevel { fun_name = function_.name; args })

and gen_param (st : State.t) ty =
  { Binding.name = State.fresh st;
    ty;
    is_mutable =
      st.swarm.mutable_bindings
      && with_probability st ~probability:Config.mutable_binding_probability
  }

(* Generates a top-level function and adds it to [st.top_level_functions]. *)
and gen_function (st : State.t) ~params ~local_params ~return_ty ~raises =
  let name = State.reserve_function st in
  let callee_env = callee_env ~params ~local_params ~raises in
  let inline = gen_inline st in
  let _callee_env, body = gen_fun_body st callee_env 0 in
  (* CR-someday xclerc: Make sure we use a result that uses as many generated
     variables as possible. Otherwise, most of the function might become dead
     code, which is a waste of CPU time for fuzzing. *)
  let result =
    match
      ( gen_tail_call st callee_env return_ty,
        gen_existing st callee_env return_ty )
    with
    | Some generate, _
      when with_probability st ~probability:Config.tail_call_probability ->
      generate ()
    | _, Some generate -> maybe_assert st ~f:generate
    | _, None -> gen_value st callee_env return_ty
  in
  let function_ =
    { Function.name;
      params;
      inline;
      body;
      return_ty;
      result;
      raises;
      local_params;
      returns_local = false
    }
  in
  (* Creating a function after its full body was successfully generated ensures
     that all the functions called by [function_] were already added to
     [st.top_level_functions]. This means that functions are topologically
     sorted by construction. *)
  st.top_level_functions <- function_ :: st.top_level_functions;
  function_

and callee_env ~params ~local_params ~raises =
  List.fold_left
    (fun env (param : Binding.t) ->
      if List.exists (Name.equal param.name) local_params
      then Env.extend_locals env param
      else Env.extend env param)
    { Env.empty with catchable_exceptions = raises }
    params

(* The type of a top-level function as a function value, unless it takes [unit]
   or local values, or returns a local value. *)
and function_type (function_ : Function.t) =
  match function_.params with
  | [] -> None
  | params ->
    if function_.returns_local || not (List.is_empty function_.local_params)
    then None
    else
      Some
        (Ty.curry
           (List.map (fun (binding : Binding.t) -> binding.ty) params)
           function_.return_ty)

(* Calls a function value of [env] whose result can be converted to
   [result_ty]. *)
and gen_closure_call (st : State.t) (env : Env.t) result_ty =
  let functions =
    List.filter_map
      (fun (ty, make) ->
        match Ty.uncurry ty with
        | (_ :: _ as params), result when can_convert st result result_ty ->
          Some (params, result, make)
        | _ -> None)
      (places st env ~for_write:false)
  in
  let over_applications =
    if not st.swarm.partial_applications
    then []
    else
      List.filter_map
        (fun (function_ : Function.t) ->
          match
            function_.return_ty, Option.map Ty.uncurry (function_type function_)
          with
          | Ty.Arrow _, Some (params, result)
            when can_convert st result result_ty
                 && List.for_all (Env.can_raise env) function_.raises ->
            Some
              ( params,
                result,
                fun args ->
                  Expr.Call_toplevel { fun_name = function_.name; args } )
          | _ -> None)
        st.top_level_functions
  in
  let stack_functions =
    List.filter_map
      (fun ({ name; params; result } : Local_function.t) ->
        if can_convert st result result_ty
        then
          Some
            ( params,
              result,
              fun args -> Expr.Apply_stack_function { name; args } )
        else None)
      env.stack_functions
  in
  let functions =
    List.map
      (fun (params, result, make) ->
        ( params,
          result,
          fun args -> Expr.Apply { func = Expr.Read (make ()); args } ))
      functions
    @ over_applications @ stack_functions
  in
  Gen.when_
    (st.closure_calls_remaining > 0 && not (List.is_empty functions))
    (fun () ->
      st.closure_calls_remaining <- st.closure_calls_remaining - 1;
      let params, result, apply = random_element st functions in
      let args = List.map (gen_value st env) params in
      convert_value st result result_ty (apply args))

(* A function value of type [Ty.curry params result], applying a function value
   or a top-level function to the arguments before [params]. *)
and gen_partial_application (st : State.t) (env : Env.t) params result =
  let prefix ty =
    let all, all_result = Ty.uncurry ty in
    if Ty.equal all_result result then split_suffix all ~suffix:params else None
  in
  let closures =
    List.filter_map
      (fun (ty, make) ->
        Option.map
          (fun prefix ->
            prefix, fun args -> Expr.Apply { func = Expr.Read (make ()); args })
          (prefix ty))
      (places st env ~for_write:false)
  in
  (* Without all its arguments, a function does not run, and its result cannot
     raise. *)
  let can_apply (function_ : Function.t) prefix =
    if List.compare_lengths prefix function_.params < 0
    then List.is_empty function_.raises
    else List.for_all (Env.can_raise env) function_.raises
  in
  let functions =
    List.filter_map
      (fun (function_ : Function.t) ->
        match Option.bind (function_type function_) prefix with
        | Some prefix when can_apply function_ prefix ->
          Some
            ( prefix,
              fun args -> Expr.Call_toplevel { fun_name = function_.name; args }
            )
        | Some _ | None -> None)
      st.top_level_functions
  in
  let existing =
    Gen.when_
      (not (List.is_empty (closures @ functions)))
      (fun () ->
        let prefix, apply = random_element st (closures @ functions) in
        let args = List.map (gen_value st env) prefix in
        apply args)
  in
  let new_function =
    Gen.when_
      (st.swarm.function_calls
      && State.can_create_function st ~max:Config.max_function_count)
      (fun () ->
        let prefix =
          List.init
            (random_int_in_range st ~min:1 ~max:Config.max_closure_param_count)
            (fun _ -> gen_param st (gen_type ~arrows:false st))
        in
        let (function_ : Function.t) =
          gen_function st
            ~params:(prefix @ List.map (gen_param st) params)
            ~local_params:[] ~return_ty:result ~raises:[]
        in
        let args =
          List.map
            (fun (binding : Binding.t) -> gen_value st env binding.ty)
            prefix
        in
        Expr.Call_toplevel { fun_name = function_.name; args })
  in
  Gen.only_if st.swarm.partial_applications
    (Gen.weighted st.random_state [2, existing; 1, new_function])

and gen_lambda ?(curried = true) (st : State.t) (env : Env.t) params result_ty =
  (* A curried function takes the first parameters and returns a function taking
     the rest. *)
  let params, result_ty =
    let count = List.length params in
    if
      curried && st.swarm.partial_applications && count > 1
      && with_probability st ~probability:Config.curried_lambda_probability
    then
      let count = random_int_in_range st ~min:1 ~max:(count - 1) in
      List.take count params, Ty.curry (List.drop count params) result_ty
    else params, result_ty
  in
  let params =
    List.map
      (fun ty -> { Binding.name = State.fresh st; ty; is_mutable = false })
      params
  in
  let inline = gen_inline st in
  let body_env = List.fold_left Env.extend (Env.for_closure env) params in
  let body =
    match gen_existing st body_env result_ty with
    | Some generate when Random.State.bool st.random_state ->
      maybe_assert st ~f:generate
    | Some _ | None -> gen_value st body_env result_ty
  in
  Expr.Lambda { params; inline; body; result_ty }

and gen_recursive_call (st : State.t) (env : Env.t) result_ty =
  match env.recursion with
  | None -> Gen.unavailable
  | Some { fuel; members } ->
    let members =
      List.filter
        (fun ({ result; _ } : Recursion.member) ->
          can_convert st result result_ty)
        members
    in
    Gen.when_
      (st.recursive_calls_remaining > 0 && not (List.is_empty members))
      (fun () ->
        st.recursive_calls_remaining <- st.recursive_calls_remaining - 1;
        let { Recursion.name; params; result; takes_fuel } =
          random_element st members
        in
        st.recursive_callees <- name :: st.recursive_callees;
        let func =
          maybe_opaque st ~enabled:true
            ~probability:Config.opaque_recursive_call_probability
            (Expr.Read (Place.Variable name))
        in
        let fuel =
          Expr.Bin_op
            { ty = Recursion.fuel_ty;
              op = Sub;
              lhs = Expr.Read (Place.Variable fuel);
              rhs = Expr.Const { number = Number.Int 1; unboxed = false }
            }
        in
        let args = List.map (gen_value st env) params in
        let args = if takes_fuel then fuel :: args else args in
        convert_value st result result_ty (Expr.Apply { func; args }))

(* Local mutually recursive functions, which capture the immutable variables in
   scope, and a call to the first one with a small amount of fuel. For a
   function type, the call returns a function value: it is a partial
   application, unless the first function takes no other parameter than the fuel
   and returns a function. *)
and gen_let_rec (st : State.t) (env : Env.t) ty =
  Gen.when_
    (st.swarm.recursive_functions && st.let_recs_remaining > 0)
    (fun () ->
      st.let_recs_remaining <- st.let_recs_remaining - 1;
      let shapes = st.swarm.let_rec_shapes in
      let gen_params () =
        List.init
          (random_int_in_range st ~min:0 ~max:Config.max_recursive_param_count)
          (fun _ -> gen_type ~arrows:false st)
      in
      let member ~takes_fuel params result =
        { Recursion.name = State.fresh st; params; result; takes_fuel }
      in
      let first =
        match Ty.uncurry ty with
        | [], _ -> member ~takes_fuel:true (gen_params ()) ty
        | params, result ->
          let count = List.length params in
          let count =
            if
              shapes
              && with_probability st
                   ~probability:Config.recursive_function_result_probability
            then Random.State.int st.random_state count
            else count
          in
          member ~takes_fuel:true (List.take count params)
            (Ty.curry (List.drop count params) result)
      in
      let gen_other () =
        let params = gen_params () in
        let result = gen_type ~arrows:shapes st in
        let fuelless =
          shapes
          && with_probability st
               ~probability:Config.fuelless_recursive_function_probability
        in
        (* A function needs a parameter, which can be one that takes no
           space. *)
        let unit_only =
          fuelless && st.swarm.unboxed_unit
          && (List.is_empty params || Random.State.bool st.random_state)
        in
        match params with
        | _ when unit_only -> member ~takes_fuel:false [Ty.Unit_u] result
        | _ :: _ -> member ~takes_fuel:(not fuelless) params result
        | [] -> member ~takes_fuel:true [] result
      in
      let others =
        List.init
          (random_int_in_range st ~min:0
             ~max:(Config.max_recursive_functions - 1))
          (fun _ -> gen_other ())
      in
      let members = first :: others in
      let generated =
        List.map
          (fun member -> member, gen_recursive_function st env ~members member)
          members
      in
      (* The functions that the body uses, besides the first one. *)
      let used =
        if shapes
        then List.filter (fun _ -> Random.State.bool st.random_state) others
        else []
      in
      let callees name =
        List.concat_map
          (fun (({ name = caller; _ } : Recursion.member), (_, callees)) ->
            if Name.equal caller name then callees else [])
          generated
      in
      let reached =
        Recursion.reachable ~callees
          (List.map
             (fun ({ name; _ } : Recursion.member) -> name)
             (first :: used))
      in
      (* The compiler fails if some closures of the set are global and others
         are local (https://github.com/oxcaml/oxcaml/issues/8139). When the
         first function is the only one that the body uses, it determines the
         modes of the functions that it reaches, and the other functions are
         removed. Otherwise the functions are all annotated as global, which
         also allows unused ones. *)
      let global = not (List.is_empty used) in
      Expr.Let_rec
        { functions =
            List.filter_map
              (fun (({ name; _ } : Recursion.member), (lambda, _)) ->
                if
                  Config.unused_recursive_functions || global
                  || List.exists (Name.equal name) reached
                then Some (name, lambda)
                else None)
              generated;
          global;
          body = gen_let_rec_body st env ty first used
        })

and gen_recursive_function (st : State.t) (env : Env.t) ~members
    ({ params; result; takes_fuel; _ } : Recursion.member) =
  let binding ty = { Binding.name = State.fresh st; ty; is_mutable = false } in
  let fuel = binding Recursion.fuel_ty in
  let params = List.map binding params in
  let inline =
    if st.swarm.let_rec_shapes then gen_inline st else Inline.Default
  in
  if not takes_fuel
  then
    let body_env = List.fold_left Env.extend (Env.for_closure env) params in
    let body = gen_value st body_env result in
    Expr.Lambda { params; inline; body; result_ty = result }, []
  else
    let params = fuel :: params in
    let body_env = List.fold_left Env.extend (Env.for_closure env) params in
    let base = gen_value st body_env result in
    let saved_calls = st.recursive_calls_remaining in
    let saved_callees = st.recursive_callees in
    st.recursive_calls_remaining <- Config.max_recursive_calls;
    st.recursive_callees <- [];
    let step =
      let env =
        { body_env with recursion = Some { fuel = fuel.name; members } }
      in
      match gen_recursive_call st env result with
      | Some generate when Random.State.bool st.random_state -> generate ()
      | Some _ | None -> gen_value st env result
    in
    let callees = st.recursive_callees in
    st.recursive_calls_remaining <- saved_calls;
    st.recursive_callees <- saved_callees;
    let body =
      Expr.If
        { condition =
            Expr.Bin_op
              { ty = Recursion.fuel_ty;
                op = Le;
                lhs = Expr.Read (Place.Variable fuel.name);
                rhs = Expr.Const { number = Number.Int 0; unboxed = false }
              };
          if_true = base;
          if_false = step
        }
    in
    Expr.Lambda { params; inline; body; result_ty = result }, callees

and gen_let_rec_body (st : State.t) (env : Env.t) ty (first : Recursion.member)
    used =
  let gen_fuel () =
    let fuel = random_int_in_range st ~min:0 ~max:Config.max_recursion_fuel in
    Expr.Const { number = Number.Int fuel; unboxed = false }
  in
  let env, bindings =
    List.fold_left
      (fun (env, bindings)
           ({ name; params; result; takes_fuel } : Recursion.member) ->
        let func = Expr.Read (Place.Variable name) in
        let ty, expr =
          if Random.State.bool st.random_state
          then
            let args = List.map (gen_value st env) params in
            let args = if takes_fuel then gen_fuel () :: args else args in
            result, Expr.Apply { func; args }
          else if takes_fuel
          then Ty.curry params result, Expr.Apply { func; args = [gen_fuel ()] }
          else Ty.curry params result, func
        in
        let binding =
          { Binding.name = State.fresh st; ty; is_mutable = false }
        in
        Env.extend env binding, (binding.name, expr) :: bindings)
      (env, []) used
  in
  List.fold_left
    (fun body (name, expr) -> Expr.Let { name; expr; body })
    (gen_let_rec_call st env ty first)
    bindings

and gen_let_rec_call (st : State.t) (env : Env.t) ty (first : Recursion.member)
    =
  let fuel = random_int_in_range st ~min:0 ~max:Config.max_recursion_fuel in
  let fuel = Expr.Const { number = Number.Int fuel; unboxed = false } in
  let func = Expr.Read (Place.Variable first.name) in
  match ty with
  | Ty.Arrow _ -> Expr.Apply { func; args = [fuel] }
  | _ ->
    let partial =
      (not (List.is_empty first.params)) && Random.State.bool st.random_state
    in
    let args = List.map (gen_value st env) first.params in
    if partial
    then
      Expr.Apply
        { func = Expr.Opaque (Expr.Apply { func; args = [fuel] }); args }
    else Expr.Apply { func; args = fuel :: args }

and gen_deep_recursion (st : State.t) (env : Env.t) (nty : NumberTy.t) =
  Gen.when_
    (st.swarm.deep_recursion && st.deep_recursions_remaining > 0)
    (fun () ->
      st.deep_recursions_remaining <- st.deep_recursions_remaining - 1;
      let ty = Ty.Number nty in
      let name = State.fresh st in
      let depth = State.fresh st in
      let accumulator = State.fresh st in
      let live = State.fresh st in
      let live_nty = random_number_ty st in
      let result = State.fresh st in
      let read name = Expr.Read (Place.Variable name) in
      let int n = Expr.Const { number = Number.Int n; unboxed = false } in
      let params = [depth, NumberTy.boxed Int; accumulator, nty] in
      let gen_simple variables nty =
        gen_simple_number st variables nty
          ~depth:Config.max_simple_expression_depth
      in
      let base = gen_simple params nty in
      let live_value =
        Expr.Bin_op
          { ty = Ty.Number live_nty;
            op = Add;
            lhs =
              Expr.Convert
                { expr = read accumulator; from = nty; to_ = live_nty };
            rhs = gen_simple params live_nty
          }
      in
      let variables = (live, live_nty) :: params in
      let argument = gen_simple variables nty in
      let call =
        Expr.Apply
          { func = read name;
            args =
              [ Expr.Bin_op
                  { ty = Recursion.fuel_ty;
                    op = Sub;
                    lhs = read depth;
                    rhs = int 1
                  };
                argument ]
          }
      in
      let combined =
        let offset = gen_simple variables nty in
        let factor = gen_simple ((result, nty) :: variables) nty in
        Expr.Bin_op
          { ty;
            op = Add;
            lhs = Expr.Bin_op { ty; op = Sub; lhs = read result; rhs = offset };
            rhs =
              Expr.Bin_op
                { ty;
                  op = Mul;
                  lhs =
                    Expr.Convert
                      { expr = read live; from = live_nty; to_ = nty };
                  rhs = factor
                }
          }
      in
      let body =
        Expr.If
          { condition =
              Expr.Bin_op
                { ty = Recursion.fuel_ty;
                  op = Le;
                  lhs = read depth;
                  rhs = int 0
                };
            if_true = base;
            if_false =
              Expr.Let
                { name = live;
                  expr = live_value;
                  body =
                    Expr.Let { name = result; expr = call; body = combined }
                }
          }
      in
      let binding (name, nty) =
        { Binding.name; ty = Ty.Number nty; is_mutable = false }
      in
      let lambda =
        Expr.Lambda
          { params = List.map binding params;
            inline = gen_inline st;
            body;
            result_ty = ty
          }
      in
      let initial_depth =
        random_int_in_range st ~min:Config.deep_recursion_min_depth
          ~max:Config.deep_recursion_max_depth
      in
      let initial_depth =
        if Random.State.bool st.random_state
        then Expr.Opaque (int initial_depth)
        else int initial_depth
      in
      let initial = gen_value st env ty in
      Expr.Let_rec
        { functions = [name, lambda];
          global = false;
          body =
            Expr.Apply { func = read name; args = [initial_depth; initial] }
        })

and gen_stack_alloc (st : State.t) (env : Env.t) (ty : Ty.t) =
  (* A mutable field cannot hold a local value. *)
  let gen_field ~is_mutable ty =
    let locals = if is_mutable then [] else Env.locals_of_type env ty in
    if
      (not (List.is_empty locals))
      && with_probability st ~probability:Config.local_field_probability
    then
      let (local : Binding.t) = random_element st locals in
      Expr.Read (Place.Variable local.name)
    else gen_value st env ty
  in
  let alloc =
    match ty with
    | Record record -> (
      match Env.locals_of_type env ty with
      | _ :: _ as locals
        when st.swarm.record_updates && Random.State.bool st.random_state ->
        let (local : Binding.t) = random_element st locals in
        let field = random_element st record.fields in
        Expr.Record_update
          ( record,
            Expr.Read (Place.Variable local.name),
            field,
            gen_field ~is_mutable:field.is_mutable field.ty )
      | _ :: _ | [] ->
        Expr.Record
          ( record,
            List.map
              (fun (field : Ty.field) ->
                gen_field ~is_mutable:field.is_mutable field.ty)
              record.fields ))
    | Variant variant ->
      let constructor =
        variant.constructors
        |> List.filter (fun (constructor : Ty.constructor) ->
            not (List.is_empty constructor.args))
        |> random_element st
      in
      Expr.Construct
        { sum = Sum.Variant variant;
          constructor;
          args = List.map (gen_field ~is_mutable:false) constructor.args
        }
    | Array (element_ty, size :: rest) ->
      let element_ty =
        if List.is_empty rest then element_ty else Ty.Array (element_ty, rest)
      in
      Expr.Array_literal
        (List.init size (fun _ ->
             match gen_var st env element_ty with
             | Some generate when Random.State.bool st.random_state ->
               generate ()
             | Some _ | None ->
               if List.is_empty rest
               then gen_element_const st element_ty
               else gen_value st env element_ty))
    | Array (_, [])
    | Number _ | Bool | String | Unboxed_tuple _ | Or_null _ | Arrow _ | Unit_u
      ->
      Misc.fatal_errorf "gen_stack_alloc: not a stack type"
  in
  Expr.Stack alloc

and gen_local_returning_function (st : State.t) return_ty =
  let name = State.reserve_function st in
  let params, local_params =
    gen_params st
      ~count:
        (random_int_in_range st ~min:Config.fun_min_param_count
           ~max:Config.fun_max_param_count)
  in
  let env = callee_env ~params ~local_params ~raises:[] in
  let inline = gen_inline st in
  let result = gen_stack_alloc st env return_ty in
  let function_ =
    { Function.name;
      params;
      inline;
      body = Statement.Seq [];
      return_ty;
      result;
      raises = [];
      local_params;
      returns_local = true
    }
  in
  st.top_level_functions <- function_ :: st.top_level_functions;
  function_

and gen_local_value (st : State.t) (env : Env.t) ty =
  let can_call =
    st.swarm.function_calls
    && State.can_create_function st ~max:Config.max_function_count
  in
  let functions =
    List.filter
      (fun (function_ : Function.t) ->
        function_.returns_local && Ty.equal function_.return_ty ty)
      st.top_level_functions
  in
  Gen.run_exn
    (Gen.weighted st.random_state
       [ 4, Gen.create (fun () -> gen_stack_alloc st env ty);
         ( 2,
           Gen.when_
             (can_call && not (List.is_empty functions))
             (fun () -> gen_call st env (random_element st functions)) );
         ( 1,
           Gen.when_ can_call (fun () ->
               gen_call st env (gen_local_returning_function st ty)) ) ])

and gen_let_local (st : State.t) (env : Env.t) ty =
  let types =
    List.filter is_stack_type
      (List.map (fun record -> Ty.Record record) st.record_types
      @ List.map (fun variant -> Ty.Variant variant) st.variant_types)
  in
  Gen.when_
    (st.swarm.stack_data
    && st.stack_data_remaining > 0
    && (st.swarm.arrays || not (List.is_empty types)))
    (fun () ->
      st.stack_data_remaining <- st.stack_data_remaining - 1;
      let local_ty =
        if
          st.swarm.arrays
          && (List.is_empty types
             || with_probability st ~probability:Config.array_probability)
        then Ty.Array (gen_scalar_type st, gen_array_dimensions st)
        else random_element st types
      in
      let local =
        { Binding.name = State.fresh st; ty = local_ty; is_mutable = false }
      in
      let expr = gen_local_value st env local_ty in
      let env = Env.extend_locals env local in
      let body =
        match gen_local_use st env local ty with
        | Some generate when Random.State.bool st.random_state -> generate ()
        | Some _ | None -> gen_value st env ty
      in
      Expr.Let { name = local.name; expr; body })

and gen_local_use (st : State.t) (env : Env.t) (local : Binding.t) ty =
  let reads =
    List.filter
      (fun (from, _) -> can_convert st from ty)
      (places st { env with bindings = []; locals = [local] } ~for_write:false)
  in
  let read =
    Gen.when_
      (not (List.is_empty reads))
      (fun () ->
        let from, make = random_element st reads in
        convert_value st from ty (Expr.Read (make ())))
  in
  let can_call =
    st.swarm.function_calls
    && State.can_create_function st ~max:Config.max_function_count
  in
  let functions =
    List.filter
      (fun (function_ : Function.t) ->
        can_convert st function_.return_ty ty
        && (not function_.returns_local)
        && List.for_all (Env.can_raise env) function_.raises
        && List.exists
             (fun (param : Binding.t) ->
               Ty.equal param.ty local.ty
               && List.exists (Name.equal param.name) function_.local_params)
             function_.params)
      st.top_level_functions
  in
  let existing_function =
    Gen.when_
      (can_call && not (List.is_empty functions))
      (fun () ->
        let function_ = random_element st functions in
        convert_value st function_.return_ty ty (gen_call st env function_))
  in
  let new_function =
    Gen.when_ can_call (fun () ->
        let param = { local with name = State.fresh st } in
        let params, local_params =
          gen_params st
            ~count:
              (random_int_in_range st ~min:0
                 ~max:(Config.fun_max_param_count - 1))
        in
        let raises = gen_raises st env in
        gen_call st env
          (gen_function st ~params:(param :: params)
             ~local_params:(param.name :: local_params)
             ~return_ty:ty ~raises))
  in
  let match_ =
    match local.ty with
    | Variant variant when st.swarm.matches && st.matches_remaining > 0 ->
      Gen.create (fun () ->
          st.matches_remaining <- st.matches_remaining - 1;
          let sum = Sum.Variant variant in
          (* The arguments of the constructors are local too. *)
          let cases =
            gen_match_cases st env sum ~merge:false
              ~extend:(fun env (binding : Binding.t) ->
                if crosses_locality binding.ty
                then Env.extend env binding
                else Env.extend_locals env binding)
              ~branch:(fun env _ -> gen_value st env ty)
          in
          Expr.Match
            { ty = local.ty;
              scrutinee = Expr.Read (Place.Variable local.name);
              cases;
              exception_cases = []
            })
    | _ -> Gen.unavailable
  in
  Gen.weighted st.random_state
    [2, read; 2, existing_function; 1, new_function; 2, match_]

and gen_any_local_use (st : State.t) (env : Env.t) ty =
  match env.locals with
  | [] -> Gen.unavailable
  | _ :: _ as locals -> gen_local_use st env (random_element st locals) ty

(* An anonymous function allocated on the stack, then an expression that applies
   it, which is all it can do with a local value. *)
and gen_let_stack_function (st : State.t) (env : Env.t) ty =
  Gen.when_
    (st.swarm.stack_functions && st.stack_functions_remaining > 0)
    (fun () ->
      st.stack_functions_remaining <- st.stack_functions_remaining - 1;
      let name = State.fresh st in
      let params, result = Ty.uncurry (gen_arrow_type st) in
      (* The result of a partial application of a local function is local too,
         so it cannot be applied to more arguments at once. *)
      let lambda = gen_lambda ~curried:false st env params result in
      let env =
        { env with
          stack_functions =
            { Local_function.name; params; result } :: env.stack_functions
        }
      in
      let body =
        match gen_closure_call st env ty with
        | Some generate when Random.State.bool st.random_state -> generate ()
        | Some _ | None -> gen_value st env ty
      in
      Expr.Let_stack_function { name; lambda; body })

and gen_perform (st : State.t) (env : Env.t) ty =
  let effects =
    List.filter
      (fun (eff : Eff.t) -> can_convert st eff.result ty)
      env.handled_effects
  in
  Gen.when_
    (not (List.is_empty effects))
    (fun () ->
      let eff = random_element st effects in
      convert_value st eff.result ty
        (Expr.Perform { eff; arg = gen_value st env eff.payload }))

and gen_handle (st : State.t) (env : Env.t) ty =
  Gen.when_
    (is_value ty && st.handles_remaining > 0 && not (List.is_empty st.effects))
    (fun () ->
      st.handles_remaining <- st.handles_remaining - 1;
      let eff = random_element st st.effects in
      let body_env =
        { (Env.for_closure env) with
          catchable_exceptions = env.catchable_exceptions;
          handled_effects =
            eff
            :: List.filter
                 (fun other -> not (Eff.equal eff other))
                 env.handled_effects
        }
      in
      let resume = gen_lambda st env [eff.payload] eff.result in
      Expr.Handle { eff; ty; body = gen_value st body_env ty; resume })

and gen_bool (st : State.t) env =
  let gen_binop op arg_ty gen_arg =
    Gen.create (fun () ->
        let lhs = gen_arg () in
        let rhs = gen_arg () in
        Expr.Bin_op { ty = arg_ty; op; lhs; rhs })
  in
  let nty = random_number_ty st in
  let gen_number_arg () = gen_value st env (Ty.Number nty) in
  let gen_bool_arg () = gen_value st env Ty.Bool in
  let gen_bool_binop op = gen_binop op Ty.Bool gen_bool_arg in
  let comparison = random_element st Bin_op.[Eq; Ne; Lt; Le; Gt; Ge] in
  let leaf =
    Gen.weighted st.random_state
      [2, gen_var st env Ty.Bool; 1, gen_scalar_const st Ty.Bool]
  in
  Gen.run_exn
    (Gen.weighted st.random_state
       [ 5, leaf;
         5, gen_binop comparison (Ty.Number nty) gen_number_arg;
         ( 1,
           gen_binop comparison Ty.String (fun () -> gen_value st env Ty.String)
         );
         ( 2,
           Gen.create (fun () ->
               let result = gen_compare st env (gen_scalar_type st) in
               Expr.Bin_op
                 { ty = Ty.Number (NumberTy.boxed Int);
                   op = comparison;
                   lhs = result;
                   rhs = Expr.Const { number = Number.Int 0; unboxed = false }
                 }) );
         1, Gen.create (fun () -> gen_unary st env Ty.Bool);
         1, gen_bool_binop (random_element st Bin_op.[Eq; Ne]);
         1, gen_bool_binop Bin_op.And;
         1, gen_bool_binop Bin_op.Or;
         1, gen_fun_call st env Ty.Bool;
         1, gen_closure_call st env Ty.Bool;
         1, gen_recursive_call st env Ty.Bool;
         1, gen_handle st env Ty.Bool;
         1, gen_try_expr st env Ty.Bool;
         1, gen_match st env Ty.Bool;
         1, gen_let_local st env Ty.Bool;
         2, gen_any_local_use st env Ty.Bool;
         ( 2,
           gen_poly_compare st env
             (random_element st Poly_op.[Equal; Less_than; Less_equal]) ) ])

and gen_raise (st : State.t) (env : Env.t) : Expr.raise =
  let exn = random_element st env.catchable_exceptions in
  let payload = Option.map (fun ty -> gen_value st env ty) (Exn.payload exn) in
  let notrace =
    with_probability st ~probability:Config.raise_notrace_probability
  in
  { exn; payload; notrace }

and gen_raise_expr (st : State.t) (env : Env.t) ty =
  Gen.when_
    (is_value ty && not (List.is_empty env.catchable_exceptions))
    (fun () -> Expr.Raise (gen_raise st env))

and gen_try_expr (st : State.t) (env : Env.t) ty =
  Gen.when_ (can_gen_try st) (fun () ->
      st.tries_remaining <- st.tries_remaining - 1;
      let gen_body env =
        Gen.run_exn
          (Gen.weighted st.random_state
             [ 4, Gen.create (fun () -> gen_value st env ty);
               1, gen_raise_expr st env ty ])
      in
      let body_env, handlers =
        gen_handlers st env ~gen_body ~can_reraise:(is_value ty)
      in
      let body = gen_body body_env in
      Expr.Try { ty; body; handlers })

(* In [May_raise] mode, [gen_value] may replace the whole expression with
   [assert false]. Type-specific generators such as [gen_number] and [gen_bool]
   do not inject assertions at the root, but their generated expressions can
   still raise assertions in subexpressions or callees. *)
and gen_value (st : State.t) env ty =
  if
    st.swarm.conditionals
    && st.conditional_expressions_remaining > 0
    && with_probability st
         ~probability:Config.conditional_expression_probability
  then (
    st.conditional_expressions_remaining
      <- st.conditional_expressions_remaining - 1;
    let condition = gen_value st env Ty.Bool in
    let if_true = gen_value st env ty in
    let if_false = gen_value st env ty in
    Expr.If { condition; if_true; if_false })
  else if
    st.swarm.gc_calls
    && with_probability st ~probability:Config.gc_call_probability
  then
    let call = gen_gc_call st in
    Expr.Gc { call; body = gen_value_of_type st env ty }
  else gen_value_of_type st env ty

and gen_value_of_type (st : State.t) env ty =
  maybe_assert st ~f:(fun () ->
      match ty with
      | Ty.Number nty -> gen_number st env nty
      | Ty.Bool -> gen_bool st env
      | Ty.String -> gen_string st env
      | Ty.Array (element_ty, dimensions) ->
        Gen.run_exn
          (Gen.weighted st.random_state
             [ 3, gen_existing st env ty;
               2, Gen.create (fun () -> gen_array st env element_ty dimensions);
               1, gen_array_copy st env element_ty dimensions;
               1, gen_fun_call st env ty;
               1, gen_closure_call st env ty;
               1, gen_try_expr st env ty;
               1, gen_match st env ty ])
      | Ty.Unboxed_tuple components ->
        let construct =
          Gen.create (fun () ->
              Expr.Unboxed_tuple (List.map (gen_value st env) components))
        in
        Gen.run_exn
          (Gen.weighted st.random_state
             [ 3, gen_existing st env ty;
               2, construct;
               1, gen_fun_call st env ty;
               1, gen_closure_call st env ty;
               1, gen_try_expr st env ty;
               1, gen_match st env ty ])
      | Ty.Record record ->
        let existing = gen_existing st env ty in
        let construct =
          Gen.create (fun () ->
              let values =
                List.map
                  (fun (field : Ty.field) -> gen_value st env field.ty)
                  record.fields
              in
              Expr.Record (record, values))
        in
        let update =
          Gen.map existing ~f:(fun base ->
              let field = random_element st record.fields in
              let value = gen_value st env field.ty in
              Expr.Record_update (record, base, field, value))
          |> Gen.only_if st.swarm.record_updates
        in
        Gen.run_exn
          (Gen.weighted st.random_state
             [ 3, existing;
               2, construct;
               1, update;
               1, gen_fun_call st env ty;
               1, gen_closure_call st env ty;
               1, gen_try_expr st env ty;
               1, gen_match st env ty ])
      | Ty.Unit_u ->
        Gen.run_exn
          (Gen.weighted st.random_state
             [ 3, gen_existing st env ty;
               3, Gen.return Expr.Unit_u_const;
               1, gen_fun_call st env ty;
               1, gen_closure_call st env ty;
               1, gen_recursive_call st env ty;
               1, gen_try_expr st env ty;
               1, gen_match st env ty ])
      | Ty.Variant variant -> gen_sum_value st env (Sum.Variant variant)
      | Ty.Or_null payload -> gen_sum_value st env (Sum.Or_null payload)
      | Ty.Arrow _ ->
        let params, result = Ty.uncurry ty in
        Gen.run_exn
          (Gen.weighted st.random_state
             [ 3, gen_existing st env ty;
               2, Gen.create (fun () -> gen_lambda st env params result);
               1, gen_partial_application st env params result;
               1, gen_let_rec st env ty;
               1, gen_fun_call st env ty;
               1, gen_try_expr st env ty;
               1, gen_match st env ty ]))

and gen_sum_value (st : State.t) env sum =
  Gen.run_exn
    (Gen.weighted st.random_state
       [ 5, Gen.create (fun () -> gen_sum st env sum);
         1, gen_match st env (Sum.ty sum) ])

and gen_constructor st env sum (constructor : Ty.constructor) =
  let args = List.map (gen_value st env) constructor.args in
  Expr.Construct { sum; constructor; args }

and gen_sum (st : State.t) env sum =
  let ty = Sum.ty sum in
  Gen.run_exn
    (Gen.weighted st.random_state
       [ 3, gen_existing st env ty;
         ( 2,
           Gen.create (fun () ->
               gen_constructor st env sum
                 (random_element st (Sum.constructors sum))) );
         1, gen_fun_call st env ty;
         1, gen_closure_call st env ty ])

(* Cases for the constructors of [sum], which together match all its values.
   [extend] adds the variable of an argument of a constructor to the environment
   of its branch, and [branch] generates the body of the case of some
   constructors. With [merge], some constructors can share a case, which comes
   last and ignores their arguments. *)
and gen_match_cases (st : State.t) env sum ~merge ~extend ~branch =
  let constructors = Sum.constructors sum in
  let merged =
    if
      merge && st.swarm.patterns
      && with_probability st ~probability:Config.merged_case_probability
    then
      match
        List.filter (fun _ -> Random.State.bool st.random_state) constructors
      with
      | _ :: _ :: _ as merged -> merged
      | [_] | [] -> []
    else []
  in
  let is_merged (constructor : Ty.constructor) =
    List.exists
      (fun (merged : Ty.constructor) ->
        Int.equal merged.constructor_index constructor.constructor_index)
      merged
  in
  let cases =
    List.filter_map
      (fun (constructor : Ty.constructor) ->
        if is_merged constructor
        then None
        else
          let bindings =
            List.map
              (fun ty ->
                { Binding.name = State.fresh st; ty; is_mutable = false })
              constructor.args
          in
          let pattern =
            Expr.P_construct
              ( sum,
                constructor,
                List.map
                  (fun (binding : Binding.t) -> Expr.P_var binding.name)
                  bindings )
          in
          let branch_env = List.fold_left extend env bindings in
          Some
            { Expr.pattern;
              guard = None;
              body = branch branch_env [constructor]
            })
      constructors
  in
  match merged with
  | [] -> cases
  | first :: rest ->
    let pattern (constructor : Ty.constructor) =
      Expr.P_construct
        (sum, constructor, List.map (fun _ -> Expr.P_any) constructor.args)
    in
    let pattern =
      if Random.State.bool st.random_state
      then Expr.P_any
      else
        List.fold_left
          (fun left constructor -> Expr.P_or (left, pattern constructor))
          (pattern first) rest
    in
    cases @ [{ Expr.pattern; guard = None; body = branch env merged }]

and gen_pattern (st : State.t) (ty : Ty.t) ~depth ~bind =
  let leaf () =
    if bind && Random.State.bool st.random_state
    then
      let binding = { Binding.name = State.fresh st; ty; is_mutable = false } in
      Expr.P_var binding.name, [binding]
    else Expr.P_any, []
  in
  let literal () =
    match Gen.run_exn (gen_scalar_const st ty) with
    | Expr.Opaque expr | expr -> Expr.P_literal expr
  in
  let literals () =
    let pattern = literal () in
    if with_probability st ~probability:Config.or_pattern_probability
    then Expr.P_or (pattern, literal ()), []
    else pattern, []
  in
  let gen_patterns types =
    let patterns =
      List.map (fun ty -> gen_pattern st ty ~depth:(depth - 1) ~bind) types
    in
    List.map fst patterns, List.concat_map snd patterns
  in
  let construct sum =
    let gen_constructor () : Ty.constructor =
      random_element st (Sum.constructors sum)
    in
    if with_probability st ~probability:Config.or_pattern_probability
    then
      (* The alternatives ignore the arguments, as or-patterns over unboxed
         records are compiled wrongly
         (https://github.com/oxcaml/oxcaml/issues/8118). *)
      let gen_alternative () =
        let constructor = gen_constructor () in
        Expr.P_construct
          (sum, constructor, List.map (fun _ -> Expr.P_any) constructor.args)
      in
      let left = gen_alternative () in
      let right = gen_alternative () in
      Expr.P_or (left, right), []
    else
      let constructor = gen_constructor () in
      let args, bindings = gen_patterns constructor.args in
      Expr.P_construct (sum, constructor, args), bindings
  in
  if
    depth = 0
    || with_probability st ~probability:Config.pattern_leaf_probability
  then leaf ()
  else
    match ty with
    | Number { base = Int | Nativeint | Int64 | Int32; unboxed = false }
    | Bool | String ->
      literals ()
    | Unboxed_tuple components ->
      let patterns, bindings = gen_patterns components in
      Expr.P_tuple patterns, bindings
    | Record record ->
      let count =
        random_int_in_range st ~min:1 ~max:Config.max_record_pattern_fields
      in
      let fields =
        List.filter_map
          (fun (field : Ty.field) ->
            if
              Random.State.int st.random_state (List.length record.fields)
              < count
            then Some field
            else None)
          record.fields
      in
      let fields =
        if List.is_empty fields
        then [random_element st record.fields]
        else fields
      in
      let patterns, bindings =
        gen_patterns (List.map (fun (field : Ty.field) -> field.ty) fields)
      in
      Expr.P_record (record, List.combine fields patterns), bindings
    | Variant variant -> construct (Sum.Variant variant)
    | Or_null payload -> construct (Sum.Or_null payload)
    | Number _ | Array _ | Arrow _ | Unit_u -> leaf ()

(* A condition without calls, so that it does not write to what is being
   matched. *)
and gen_guard (st : State.t) (env : Env.t) =
  let variables =
    List.filter_map
      (fun (binding : Binding.t) ->
        match binding.ty with
        | Number nty -> Some (binding.name, nty)
        | _ -> None)
      env.bindings
  in
  match variables with
  | [] -> Gen.run_exn (gen_scalar_const st Ty.Bool)
  | _ :: _ ->
    let nty = random_number_ty st in
    let gen_operand () =
      gen_simple_number st variables nty
        ~depth:Config.max_simple_expression_depth
    in
    let lhs = gen_operand () in
    let rhs = gen_operand () in
    Expr.Bin_op
      { ty = Ty.Number nty;
        op = random_element st Bin_op.[Eq; Ne; Lt; Le; Gt; Ge];
        lhs;
        rhs
      }

(* Cases for some values of [ty], which come before the cases that match all the
   values. *)
and gen_specific_cases (st : State.t) env ty ~min ~gen_body =
  if not st.swarm.patterns
  then []
  else
    List.init (random_int_in_range st ~min ~max:Config.max_specific_case_count)
      (fun _ ->
        let pattern, bindings =
          gen_pattern st ty ~depth:Config.max_pattern_depth ~bind:true
        in
        let env = List.fold_left Env.extend env bindings in
        let guard =
          if with_probability st ~probability:Config.guard_probability
          then Some (gen_guard st env)
          else None
        in
        { Expr.pattern; guard; body = gen_body env })

and gen_general_match (st : State.t) env result_ty =
  let ty = gen_type ~arrows:false st in
  let scrutinee =
    maybe_opaque st ~enabled:true
      ~probability:Config.opaque_initializer_probability (gen_value st env ty)
  in
  let gen_body env = gen_value st env result_ty in
  let cases = gen_specific_cases st env ty ~min:1 ~gen_body in
  let default = { Expr.pattern = P_any; guard = None; body = gen_body env } in
  Expr.Match { ty; scrutinee; cases = cases @ [default]; exception_cases = [] }

and gen_match (st : State.t) env result_ty =
  let can_match_sum =
    st.swarm.or_null || not (List.is_empty st.variant_types)
  in
  Gen.when_
    (st.swarm.matches && st.matches_remaining > 0
    && (can_match_sum || st.swarm.patterns))
    (fun () ->
      (* A global budget bounds the extra branching added to expression
         generation. *)
      st.matches_remaining <- st.matches_remaining - 1;
      if
        st.swarm.patterns
        && ((not can_match_sum)
           || with_probability st ~probability:Config.general_match_probability
           )
      then gen_general_match st env result_ty
      else gen_sum_match st env result_ty)

and gen_sum_match (st : State.t) env result_ty =
  let sum = gen_sum_type st in
  let scrutinee_env, exception_cases =
    if
      st.swarm.patterns && can_gen_try st
      && with_probability st ~probability:Config.exception_case_probability
    then (
      st.tries_remaining <- st.tries_remaining - 1;
      let gen_body env =
        Gen.run_exn
          (Gen.weighted st.random_state
             [ 4, Gen.create (fun () -> gen_value st env result_ty);
               1, gen_raise_expr st env result_ty ])
      in
      gen_handlers st env ~gen_body ~can_reraise:(is_value result_ty))
    else env, []
  in
  let nested =
    st.matches_remaining > 0
    && with_probability st ~probability:Config.match_in_match_probability
  in
  let scrutinee, reachable_constructors =
    if nested
    then (
      st.matches_remaining <- st.matches_remaining - 1;
      let input_sum = gen_sum_type st in
      let constructors = Sum.constructors sum in
      let count = List.length constructors in
      let offset = Random.State.int st.random_state count in
      let output_constructor (input_constructor : Ty.constructor) =
        List.nth constructors
          ((input_constructor.constructor_index + offset) mod count)
      in
      let reachable_constructors =
        List.map output_constructor (Sum.constructors input_sum)
      in
      let input =
        Expr.Opaque
          (maybe_assert st ~f:(fun () -> gen_sum st scrutinee_env input_sum))
      in
      (* Hide the input tag, but preserve the produced tags so that the outer
         match can be specialized at the producer's branch exits. *)
      let cases =
        gen_match_cases st scrutinee_env input_sum ~merge:false
          ~extend:Env.extend ~branch:(fun env constructors ->
            gen_constructor st env sum
              (output_constructor (List.hd constructors)))
      in
      let scrutinee =
        Expr.Match
          { ty = Sum.ty input_sum;
            scrutinee = input;
            cases;
            exception_cases = []
          }
      in
      scrutinee, reachable_constructors)
    else
      ( Expr.Opaque (maybe_assert st ~f:(fun () -> gen_sum st scrutinee_env sum)),
        Sum.constructors sum )
  in
  let specific_cases =
    gen_specific_cases st env (Sum.ty sum) ~min:0 ~gen_body:(fun env ->
        gen_value st env result_ty)
  in
  let cases =
    gen_match_cases st env sum ~merge:true ~extend:Env.extend
      ~branch:(fun env constructors ->
        (* A case is reachable if one of its constructors is. *)
        let reachable =
          List.exists
            (fun (constructor : Ty.constructor) ->
              List.exists
                (fun (reachable : Ty.constructor) ->
                  Int.equal reachable.constructor_index
                    constructor.constructor_index)
                reachable_constructors)
            constructors
        in
        match st.swarm.assertions, reachable with
        | (Unreachable_only | May_raise), false -> Expr.Assert_false
        | Disabled, _ | (Unreachable_only | May_raise), true ->
          gen_value st env result_ty)
  in
  Expr.Match
    { ty = Sum.ty sum;
      scrutinee;
      cases = specific_cases @ cases;
      exception_cases
    }

and gen_decl (st : State.t) env =
  let binding =
    { Binding.name = State.fresh st;
      ty = gen_type st;
      is_mutable =
        st.swarm.mutable_bindings
        && with_probability st ~probability:Config.mutable_binding_probability
    }
  in
  let expr =
    maybe_opaque st ~enabled:st.swarm.opaque_initializers
      ~probability:Config.opaque_initializer_probability
      (gen_value st env binding.ty)
  in
  Env.extend env binding, (binding, expr)

and gen_fun_body (st : State.t) (env : Env.t) depth =
  let stmt_count = 1 + Random.State.int st.random_state 4 in
  let rec gen (env : Env.t) remaining =
    if remaining = 0
    then env, Statement.Seq []
    else
      let continue env statement =
        let env, rest = gen env (remaining - 1) in
        env, Statement.sequence statement rest
      in
      let targets = places st env ~for_write:true in
      let gen_assign =
        Gen.when_
          (not (List.is_empty targets))
          (fun () ->
            let ty, make = random_element st targets in
            let target = make () in
            let expr = gen_value st env ty in
            continue env (Statement.Assign (target, expr)))
      in
      let gen_if =
        Gen.when_ st.swarm.conditionals (fun () ->
            let condition = gen_value st env Ty.Bool in
            let _env_l, left = gen_fun_body st env (depth + 1) in
            let _env_r, right = gen_fun_body st env (depth + 1) in
            continue env (Statement.If (condition, left, right)))
      in
      let gen_local_decl =
        Gen.when_ (remaining > 1) (fun () ->
            let env, (binding, expr) = gen_decl st env in
            let env, body = gen env (remaining - 1) in
            env, Statement.Let (binding, expr, body))
      in
      (* CR-someday xclerc: Skew the generation of loop bounds, so that they fit
         inside the bounds of an array dimensions with higher probability.
         (Similar to CSmith) *)
      let gen_bounded_loop =
        Gen.when_ st.swarm.bounded_loops (fun () ->
            let name = State.fresh st in
            (* We iterate 1-3 times, more iterations have diminishing returns of
               bugs found vs CPU time. *)
            let times = 1 + Random.State.int st.random_state 3 in
            let for_loop =
              st.swarm.for_loops
              && with_probability st ~probability:Config.for_loop_probability
            in
            (* Apply [i -> scale * i + offset] to [times; ...; 1], giving a
               stride of [-scale]. *)
            let scale =
              if for_loop
              then 1
              else random_int_in_range st ~min:1 ~max:Config.max_loop_stride
            in
            let scale =
              if Random.State.bool st.random_state then scale else -scale
            in
            let offset =
              (* The variable of a [for] loop can reach [max_int] and [min_int],
                 as the loop does not increment it past its bound. *)
              if
                for_loop
                && with_probability st
                     ~probability:Config.extreme_loop_bound_probability
              then
                let first, last =
                  if Random.State.bool st.random_state
                  then min_int, min_int + times - 1
                  else max_int - times + 1, max_int
                in
                if scale > 0 then first - scale else last - scale
              else
                random_int_in_range st ~min:(-Config.max_loop_offset)
                  ~max:Config.max_loop_offset
            in
            let initial_value = (scale * times) + offset in
            let bound_value = scale + offset in
            let init =
              maybe_opaque st ~enabled:st.swarm.opaque_loop_bounds
                ~probability:Config.opaque_loop_bound_probability
                (Expr.Const
                   { number = Number.Int initial_value; unboxed = false })
            in
            let loop_env =
              Env.extend_loop env
                { Loop_variable.name;
                  lower_bound = min initial_value bound_value;
                  upper_bound = max initial_value bound_value
                }
            in
            let kind : Statement.loop_kind =
              if for_loop
              then For (if scale > 0 then Asttypes.Downto else Asttypes.Upto)
              else While { stride = -scale }
            in
            let _, inner = gen_fun_body st loop_env (depth + 1) in
            continue env
              (Statement.Bounded_loop
                 { var = name;
                   init;
                   bound =
                     Expr.Const
                       { number = Number.Int bound_value; unboxed = false };
                   kind;
                   body = inner
                 }))
      in
      let gen_try_stmt =
        Gen.when_ (can_gen_try st) (fun () ->
            st.tries_remaining <- st.tries_remaining - 1;
            let gen_body env = snd (gen_fun_body st env (depth + 1)) in
            let body_env, handlers =
              gen_handlers st env ~gen_body ~can_reraise:true
            in
            let body = gen_body body_env in
            continue env (Statement.Try { body; handlers }))
      in
      (* A [raise] ends the block, as any statement after it would be dead
         code. *)
      let gen_raise_stmt =
        Gen.when_
          (not (List.is_empty env.catchable_exceptions))
          (fun () -> env, Statement.Raise (gen_raise st env))
      in
      let gen_empty =
        Gen.when_ (List.is_empty targets) (fun () -> env, Statement.Seq [])
      in
      let gen_gc =
        Gen.when_ st.swarm.gc_calls (fun () ->
            continue env (Statement.Gc (gen_gc_call st)))
      in
      (* Copies a part of an array to an array, which can be the same one, or
         fills it with a value. *)
      let gen_array_blit =
        let arrays =
          List.filter_map
            (fun (ty, make) ->
              match ty with
              | Ty.Array (element_ty, length :: rest) ->
                Some (ty, element_ty, length, rest, make)
              | _ -> None)
            (places st env ~for_write:false)
        in
        Gen.when_
          (st.swarm.array_operations && st.swarm.array_writes
          && not (List.is_empty arrays))
          (fun () ->
            let ty, element_ty, length, rest, make = random_element st arrays in
            let dst = make () in
            let count = random_int_in_range st ~min:0 ~max:length in
            let dst_pos = random_int_in_range st ~min:0 ~max:(length - count) in
            (* The functions of [Array] only take arrays of values. *)
            let is_value_array =
              is_value element_ty || not (List.is_empty rest)
            in
            if is_value_array && Random.State.int st.random_state 3 = 0
            then
              let value =
                gen_value st env
                  (if List.is_empty rest
                   then element_ty
                   else Ty.Array (element_ty, rest))
              in
              continue env
                (Statement.Array_fill
                   { array = dst; pos = dst_pos; length = count; value })
            else
              let src = gen_value st env ty in
              let src_pos =
                random_int_in_range st ~min:0 ~max:(length - count)
              in
              continue env
                (Statement.Array_blit
                   { src;
                     src_pos;
                     dst;
                     dst_pos;
                     length = count;
                     stdlib =
                       is_value_array && Random.State.bool st.random_state
                   }))
      in
      let allowed =
        if depth >= Config.max_block_depth
        then [4, gen_assign; 4, gen_empty; 1, gen_raise_stmt]
        else
          [ 4, gen_assign;
            1, gen_if;
            1, gen_bounded_loop;
            1, gen_local_decl;
            1, gen_try_stmt;
            1, gen_raise_stmt;
            1, gen_gc;
            1, gen_array_blit ]
      in
      match Gen.weighted st.random_state allowed with
      | Some generate -> generate ()
      | None -> env, Statement.Seq []
  in
  gen env stmt_count

let gen_program (st : State.t) env =
  let rec gen_vars env count =
    if count = 0
    then env, []
    else
      let env, decl = gen_decl st env in
      let env, decls = gen_vars env (count - 1) in
      env, decl :: decls
  in
  let env, toplevel_decls = gen_vars env Config.toplevel_var_count in
  let _env, toplevel_statement = gen_fun_body st env 0 in
  Program.create ~swarm:st.swarm ~record_types:st.record_types
    ~exceptions:st.exceptions ~effects:st.effects
    ~variant_types:st.variant_types
    ~functions:(List.rev st.top_level_functions)
    ~toplevel_decls ~toplevel_statement

let generate random =
  let state = State.create random in
  state.record_types <- gen_record_types state;
  state.exceptions <- gen_exceptions state;
  state.variant_types <- gen_variant_types state;
  state.effects <- gen_effects state;
  gen_program state Env.empty
