val max_function_count : int

val fun_min_param_count : int

val fun_max_param_count : int

val wide_fun_min_param_count : int

val wide_fun_max_param_count : int

val max_block_depth : int

val max_loop_stride : int

val max_loop_offset : int

val toplevel_var_count : int

val max_array_dimensions : int

val max_array_axis_size : int

val max_array_elements : int

val max_string_length : int

val max_record_types : int

val max_record_fields : int

val max_exception_count : int

val max_handler_count : int

val max_try_count : int

val max_variant_types : int

val max_variant_constructors : int

val max_constructor_args : int

val max_match_count : int

val max_unboxed_tuple_arity : int

val max_unboxed_tuple_depth : int

val max_closure_param_count : int

val max_closure_call_count : int

val max_let_rec_count : int

val max_recursive_functions : int

val max_recursive_param_count : int

val max_recursive_calls : int

val max_recursion_fuel : int

val unused_recursive_functions : bool

val max_effect_count : int

val max_handle_count : int

val max_conditional_expression_count : int

val max_stack_function_count : int

val max_deep_recursion_count : int

val deep_recursion_min_depth : int

val deep_recursion_max_depth : int

val max_simple_expression_depth : int

val max_byte_access_count : int

val max_atomic_count : int

val max_atomic_op_count : int

val max_polymorphic_comparison_count : int

val max_array_copy_count : int

val max_stack_data_count : int

val max_specific_case_count : int

val max_pattern_depth : int

val max_record_pattern_fields : int

val max_probability : int

(* Probabilities out of [max_probability]. *)
val record_probability : int

val variant_probability : int

val or_null_probability : int

val unboxed_tuple_probability : int

val match_in_match_probability : int

val assert_false_probability : int

val nested_record_probability : int

val mutable_binding_probability : int

val mutable_field_probability : int

val array_probability : int

val bool_probability : int

val string_probability : int

val array_literal_probability : int

val bounded_index_probability : int

val opaque_initializer_probability : int

val opaque_leaf_probability : int

val opaque_loop_bound_probability : int

val exception_payload_probability : int

val payload_binding_probability : int

val catch_all_probability : int

val raise_notrace_probability : int

val callee_raises_probability : int

val closure_probability : int

val curried_lambda_probability : int

val opaque_recursive_call_probability : int

val wide_function_probability : int

val tail_call_probability : int

val existing_value_for_wide_argument_probability : int

val reraise_probability : int

val conditional_expression_probability : int

val gc_call_probability : int

val for_loop_probability : int

val extreme_loop_bound_probability : int

val unboxed_unit_probability : int

val fuelless_recursive_function_probability : int

(** When a recursive set is generated for a function type such as [a -> b -> c],
    the probability that its first function returns a closure: it takes [a] (or
    only the fuel) and returns a [b -> c], rather than taking [a] and [b] and
    returning [c]. *)
val recursive_function_result_probability : int

val small_atomic_operand_probability : int

val product_array_probability : int

val local_param_probability : int

val local_argument_probability : int

val local_field_probability : int

val merged_case_probability : int

val pattern_leaf_probability : int

val or_pattern_probability : int

val guard_probability : int

val exception_case_probability : int

val general_match_probability : int

type assertion_mode =
  | Disabled
  | Unreachable_only
  | May_raise

module Swarm : sig
  type t =
    { floats : bool;
      unboxed_numbers : bool;
      arrays : bool;
      multidimensional_arrays : bool;
      boxed_records : bool;
      unboxed_records : bool;
      unboxed_tuples : bool;
      variants : bool;
      or_null : bool;
      matches : bool;
      assertions : assertion_mode;
      record_updates : bool;
      record_representation_conversions : bool;
      mutable_bindings : bool;
      mutable_record_fields : bool;
      array_writes : bool;
      function_calls : bool;
      always_inline : bool;
      never_inline : bool;
      conditionals : bool;
      bounded_loops : bool;
      bitwise_operations : bool;
      opaque_initializers : bool;
      opaque_leaves : bool;
      opaque_loop_bounds : bool;
      exceptions : bool;
      closures : bool;
      partial_applications : bool;
      recursive_functions : bool;
      wide_functions : bool;
      reraises : bool;
      effects : bool;
      stack_functions : bool;
      gc_calls : bool;
      deep_recursion : bool;
      for_loops : bool;
      unboxed_unit : bool;
      let_rec_shapes : bool;
      byte_accesses : bool;
      atomics : bool;
      polymorphic_comparisons : bool;
      array_operations : bool;
      unboxed_product_arrays : bool;
      stack_data : bool;
      patterns : bool
    }

  val create : Random.State.t -> t

  val to_string : t -> string

  val number_types : t -> Ir.NumberTy.t list
end
