(* Wasm_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

(** How to obtain the struct of a mixed block. Only [Resolve] follows
    forwarding pointers. [Reuse] reads a local saved by an earlier [Resolve]. *)
type mixed_base =
  | Direct of Code_generation.expression
  | Resolve of
      { value : Code_generation.expression
      ; save_as : Wasm_ast.var option
      }
  | Reuse of Wasm_ast.var

module type S = sig
  type expression = Code_generation.expression

  module Memory : sig
    val allocate :
         ?safepoint_friendly_array_init:bool
      -> tag:int
      -> Wasm_ast.expression list Code_generation.t
      -> expression

    val allocate_float_array :
      ?safepoint_friendly_array_init:bool -> Wasm_ast.expression list Code_generation.t -> expression

    val load_function_pointer :
         cps:bool
      -> arity:int
      -> ?skip_cast:bool
      -> expression
      -> (Wasm_ast.var * Wasm_ast.expression) Code_generation.t

    val load_real_closure :
         cps:bool
      -> arity:int
      -> expression
      -> (Wasm_ast.var * Wasm_ast.expression) Code_generation.t

    val check_function_arity :
         Code.Var.t
      -> cps:bool
      -> arity:int
      -> (typ:Wasm_ast.value_type option -> expression -> expression)
      -> unit Code_generation.t
      -> unit Code_generation.t

    val tag : expression -> expression

    val block_tag : expression -> expression
    (** The tag of a block, which may be a mixed block. *)

    val field : expression -> int -> expression

    val set_field : expression -> int -> expression -> unit Code_generation.t

    (** Mixed blocks of the OxCaml JSIR backend: a struct per shape (given by
        the Wasm types of its fields, and a [name] for it), which holds
        operations for the runtime ([mixed_ops]), the tag and the fields. *)

    val allocate_mixed :
         name:string
      -> Wasm_ast.value_type list
      -> ops:expression
      -> tag:int
      -> Wasm_ast.expression list Code_generation.t
      -> expression

    val mixed_field :
      name:string -> Wasm_ast.value_type list -> mixed_base -> int -> expression

    val set_mixed_field :
         name:string
      -> Wasm_ast.value_type list
      -> mixed_base
      -> int
      -> expression
      -> unit Code_generation.t

    val mixed_dup : name:string -> Wasm_ast.value_type list -> expression -> expression

    val mixed_ops :
         size:int
      -> value_prefix_size:int
      -> get:Wasm_ast.var
      -> set:Wasm_ast.var
      -> dup:Wasm_ast.var
      -> Wasm_ast.var
      -> expression
    (** Binds a global to the operations of a shape: [get] and [set] access a
        field as a value, and [dup] copies a block. *)

    (** Arrays of unboxed numbers of the OxCaml JSIR backend: Wasm arrays
        whose elements have the given storage type ([name] is a name for the
        kind of the elements). *)

    val allocate_unboxed_array :
         name:string
      -> Wasm_ast.storage_type
      -> Wasm_ast.expression list Code_generation.t
      -> expression

    val unboxed_array_get :
      name:string -> Wasm_ast.storage_type -> expression -> expression -> expression

    val unboxed_array_set :
         name:string
      -> Wasm_ast.storage_type
      -> expression
      -> expression
      -> expression
      -> unit Code_generation.t

    val unboxed_array_length :
      name:string -> Wasm_ast.storage_type -> expression -> expression

    val array_get : expression -> expression -> expression

    val array_set : expression -> expression -> expression -> unit Code_generation.t

    val float_array_get : expression -> expression -> expression

    val float_array_set : expression -> expression -> expression -> unit Code_generation.t

    val check_is_float_array : expression -> expression

    val gen_array_get : expression -> expression -> expression

    val gen_array_set : expression -> expression -> expression -> unit Code_generation.t

    val array_length : expression -> expression

    val float_array_length : expression -> expression

    val gen_array_length : ?any_block:bool -> expression -> expression

    val atomic_load_field : expression -> expression -> expression

    val unit_block : expression -> expression

    val bytes_length : expression -> expression

    val bytes_get : expression -> expression -> expression

    val bytes_set : expression -> expression -> expression -> unit Code_generation.t

    val box_float : expression -> expression

    val unbox_float : expression -> expression

    val box_float32 : expression -> expression

    val unbox_float32 : expression -> expression

    val box_int32 : expression -> expression

    val unbox_int32 : expression -> expression

    val box_int64 : expression -> expression

    val unbox_int64 : expression -> expression

    val box_nativeint : expression -> expression

    val unbox_nativeint : expression -> expression
  end

  module Type : sig
    val value : Wasm_ast.value_type

    val func_type : int -> Wasm_ast.func_type

    val primitive_type : int -> Wasm_ast.func_type

    val mixed_get_type : Wasm_ast.func_type

    val mixed_set_type : Wasm_ast.func_type

    val mixed_dup_type : Wasm_ast.func_type
  end

  module Value : sig
    val unit : expression

    val val_int : expression -> expression

    val int_val : expression -> expression

    val check_is_not_zero : expression -> expression
    (** Returns an int32 value *)

    val check_is_int : expression -> expression
    (** Returns an int32 value *)

    val not : expression -> expression

    val lt : expression -> expression -> expression

    val le : expression -> expression -> expression

    val js_eqeqeq : negate:bool -> expression -> expression -> expression

    val phys_eq : expression -> expression -> expression

    val phys_neq : expression -> expression -> expression

    val ult : expression -> expression -> expression

    val is_int : expression -> expression

    val int_add : expression -> expression -> expression

    val int_sub : expression -> expression -> expression

    val int_mul : expression -> expression -> expression

    val int_div : expression -> expression -> expression

    val int_mod : expression -> expression -> expression

    val int_neg : expression -> expression

    val int_or : expression -> expression -> expression

    val int_and : expression -> expression -> expression

    val int_xor : expression -> expression -> expression

    val int_lsl : expression -> expression -> expression

    val int_lsr : expression -> expression -> expression

    val int_asr : expression -> expression -> expression

    val block_type : Wasm_ast.value_type Code_generation.t

    val dummy_block : expression

    val as_block : expression -> expression
  end

  module Value64 : sig
    val val_int : expression -> expression

    val int_val : expression -> expression

    val check_is_not_zero : expression -> expression
    (** Returns an int32 value *)

    val check_is_int : expression -> expression
    (** Returns an int32 value *)

    val not : expression -> expression

    val lt : expression -> expression -> expression

    val le : expression -> expression -> expression

    val js_eqeqeq : negate:bool -> expression -> expression -> expression

    val phys_eq : expression -> expression -> expression

    val phys_neq : expression -> expression -> expression

    val ult : expression -> expression -> expression

    val int_add : expression -> expression -> expression

    val int_sub : expression -> expression -> expression

    val int_mul : expression -> expression -> expression

    val int_div : expression -> expression -> expression

    val int_mod : expression -> expression -> expression

    val int_neg : expression -> expression

    val int_or : expression -> expression -> expression

    val int_and : expression -> expression -> expression

    val int_xor : expression -> expression -> expression

    val int_lsl : expression -> expression -> expression

    val int_lsr : expression -> expression -> expression

    val int_asr : expression -> expression -> expression
  end

  module Constant : sig
    val translate : unboxed:bool -> Code.constant -> expression
  end

  module Closure : sig
    val translate :
         context:Code_generation.context
      -> closures:Closure_conversion.closure Code.Var.Map.t
      -> cps:bool
      -> no_code_pointer:bool
      -> Code.Var.t
      -> expression

    val bind_environment :
         context:Code_generation.context
      -> closures:Closure_conversion.closure Code.Var.Map.t
      -> cps:bool
      -> no_code_pointer:bool
      -> Code.Var.t
      -> unit Code_generation.t

    val curry_allocate :
         cps:bool
      -> arity:int
      -> int
      -> f:Code.Var.t
      -> closure:Code.Var.t
      -> arg:Code.Var.t
      -> Wasm_ast.expression Code_generation.t

    val curry_load :
         cps:bool
      -> arity:int
      -> int
      -> Code.Var.t
      -> (expression * expression * Wasm_ast.value_type option) Code_generation.t

    val dummy : cps:bool -> arity:int -> Wasm_ast.expression Code_generation.t

    val flambda_set_of_closures :
         safepoint_friendly_array_init:bool
      -> function_slots:(Code.function_slot * Code.Var.t) list
      -> value_slots:(int * Wasm_ast.expression) list
      -> expression
    (** Allocate a {!Code.Set_of_closures} from [(slot, wasm_function)] pairs
        and [(offset, value)] pairs, returning the closure for the first
        function slot. *)

    val flambda_project_value_slot :
         closure:expression
      -> project_from:Code.function_slot
      -> value_slot:int
      -> expression

    val flambda_project_function_slot :
         closure:expression
      -> move_from:Code.function_slot
      -> move_to:Code.function_slot
      -> expression
  end

  module Math : sig
    val cos : expression -> expression

    val sin : expression -> expression

    val tan : expression -> expression

    val acos : expression -> expression

    val asin : expression -> expression

    val atan : expression -> expression

    val atan2 : expression -> expression -> expression

    val cosh : expression -> expression

    val sinh : expression -> expression

    val tanh : expression -> expression

    val acosh : expression -> expression

    val asinh : expression -> expression

    val atanh : expression -> expression

    val cbrt : expression -> expression

    val exp : expression -> expression

    val exp2 : expression -> expression

    val log : expression -> expression

    val expm1 : expression -> expression

    val log1p : expression -> expression

    val log2 : expression -> expression

    val log10 : expression -> expression

    val hypot : expression -> expression -> expression

    val power : expression -> expression -> expression

    val fmod : expression -> expression -> expression
  end

  module Bigarray : sig
    val get :
         bound_error_index:int
      -> unsafe:bool
      -> kind:Optimization_hint.Bigarray.kind
      -> layout:Optimization_hint.Bigarray.layout
      -> expression
      -> indices:expression list
      -> expression

    val set :
         bound_error_index:int
      -> unsafe:bool
      -> kind:Optimization_hint.Bigarray.kind
      -> layout:Optimization_hint.Bigarray.layout
      -> expression
      -> indices:expression list
      -> expression
      -> expression

    val get_raw :
         kind:Optimization_hint.Bigarray.kind
      -> expression
      -> offset:expression
      -> expression
    (** Access at a flat element offset (an [i32]), without bounds checking. *)

    val set_raw :
         kind:Optimization_hint.Bigarray.kind
      -> expression
      -> offset:expression
      -> expression
      -> expression
  end

  val internal_primitives :
    (string
    * Primitive.kind
    * ((Code.prim_arg -> expression) -> Code.prim_arg list -> expression))
    list

  val handle_exceptions :
       result_typ:Wasm_ast.value_type list
    -> fall_through:'a
    -> context:([> `Catch | `Skip ] as 'b) list
    -> (   result_typ:Wasm_ast.value_type list
        -> fall_through:[> `Skip ]
        -> context:'b list
        -> unit Code_generation.t)
    -> Wasm_ast.var
    -> (   result_typ:Wasm_ast.value_type list
        -> fall_through:'a
        -> context:'b list
        -> unit Code_generation.t)
    -> unit Code_generation.t

  val post_process_function_body :
       param_names:Wasm_ast.var list
    -> locals:(Wasm_ast.var * Wasm_ast.value_type) list
    -> Wasm_ast.instruction list
    -> (Wasm_ast.var * Wasm_ast.value_type) list * Wasm_ast.instruction list

  val entry_point :
       toplevel_fun:Wasm_ast.var
    -> Wasm_ast.func_type * Wasm_ast.var list * unit Code_generation.t
end
