module Kind = struct
  type t =
    | Val
    | Type
    | Module
    | Module_type
    | Law
    | Extension_constructor
end

type 'a named =
  { kind : Kind.t
  ; name : string
  ; item : 'a
  }

module Layout = struct
  type nullability =
    | Non_null
    | Nullable

  type bit_width_32_or_64 =
    | Bit_width_32
    | Bit_width_64

  type bit_width_32_or_64_or_native =
    | Native_bit_width
    | Platform_independent of bit_width_32_or_64

  type array_kind =
    | Floats
    | General_values
    | Immediates
    | Non_floats

  type value_kind =
    { non_null : non_null_value_kind
    ; nullability : nullability
    }

  and non_null_value_kind =
    | Array of array_kind
    | Boxed_float of
        { bit_width : bit_width_32_or_64
        }
    | Boxed_int of
        { bit_width : bit_width_32_or_64_or_native
        }
    | General_value
    | Immediate
    | Variant of
        { blocks : block_constructor_kind list
        ; immediates : int list
        }

  and block_constructor_kind =
    { tag : int
    ; shape : block_constructor_shape
    }

  and block_constructor_shape =
    | Undetermined
    | Uniform of value_kind list

  type t =
    | Top
    | Value of
        { value_kind : value_kind
        }
    | Void

  type parameter =
    | Fixed_layout of t
    | Layout_polymorphic
end

type module_path =
  | Apply of
      { functor_ : module_path
      ; argument : module_path
      }
  | Compilation_unit of
      { name : Global_module.Name.t
      }
  | In_context of
      { de_bruijn : int
      }
  | Submodule of
      { within : module_path
      ; index : int
      }

module rec Expr : sig
  type mutability =
    | Immutable
    | Mutable

  module Primitive : sig
    type lazy_block_tag =
      | Lazy
      | Forward

    type compile_time_constant =
      | Big_endian
      | Word_size
      | Int_size
      | Max_wosize
      | Ostype_unix
      | Ostype_win32
      | Ostype_cygwin
      | Backend_type
      | Arch_amd64
      | Arch_arm64

    type load_store_container =
      | String
      | Bytes

    type t =
      | Array_get of
          { bounds_checked : bool
          }
      | Array_length
      | Array_set of
          { bounds_checked : bool
          }
      | Atomic_add_field
      | Atomic_compare_exchange_field
      | Atomic_compare_set_field
      | Atomic_exchange_field
      | Atomic_fetch_add_field
      | Atomic_land_field
      | Atomic_load_field
      | Atomic_lor_field
      | Atomic_lxor_field
      | Atomic_set_field
      | Atomic_sub_field
      | Bigarray_dim of
          { dimension : int
          }
      | Bigarray_get of
          { bounds_checked : bool
          ; dimensions : int
          }
      | Bigarray_set of
          { bounds_checked : bool
          ; dimensions : int
          }
      | Bytes_get of
          { bounds_checked : bool
          }
      | Bytes_length
      | Bytes_set of
          { bounds_checked : bool
          }
      | C_call of
          { name : string
          }
      | Compile_time_constant of
          { constant : compile_time_constant
          }
      | Continue
      | Cpu_relax
      | Discontinue
      | Discontinue_with_backtrace
      | Dls_get
      | Domain_index
      | Duplicate_array of
          { mutability : mutability
          }
      | Float_field of
          { index : int
          }
      | Get_idx
      | Ignore
      | Is_int
      | Is_null
      | Is_out
      | Load of
          { container : load_store_container
          ; bits : int
          ; signed : bool
          ; result : Expr.Scalar_operation.Integral_width.t
          ; bounds_checked : bool
          }
      | Make_array of
          { mutability : mutability
          }
      | Make_block of
          { mutability : mutability
          ; n_fields : int
          ; tag : int
          }
      | Make_float_block of
          { mutability : mutability
          }
      | Make_lazy_block of
          { tag : lazy_block_tag
          }
      | Mutable_field of
          { index : int
          }
      | Not
      | Obj_dup
      | Offset_ref of
          { delta : int
          }
      | Perform
      | Physical_equality
      | Poll
      | Raise
      | Reperform
      | Set_field of
          { index : int
          }
      | Set_field_computed
      | Set_float_field of
          { index : int
          }
      | Set_idx
      | Store of
          { container : load_store_container
          ; bits : int
          ; argument : Expr.Scalar_operation.Integral_width.t
          ; bounds_checked : bool
          }
      | String_get of
          { bounds_checked : bool
          }
      | String_length
      | Thread_self_id
      | Tls_get
      | Unbox_unit
      | With_stack
      | With_stack_preemptible
  end

  module Scalar_operation : sig
    module Integral_width : sig
      type t =
        | Int
        | Int8
        | Int16
        | Int32
        | Int64
        | Nativeint
        | Untagged_int
        | Untagged_int8
        | Untagged_int16
        | Unboxed_int32
        | Unboxed_int64
        | Unboxed_nativeint
    end

    module Float_width : sig
      type t =
        | Float32
        | Float64
        | Unboxed_float32
        | Unboxed_float64
    end

    module Width : sig
      type t =
        | Integral of Integral_width.t
        | Floating of Float_width.t
    end

    module Unary : sig
      type t =
        | Bswap
        | Neg
        | Not
        | Pred
        | Succ
    end

    module Binary : sig
      module Integral : sig
        type division_is_safe =
          | Safe
          | Unsafe

        type signedness =
          | Signed
          | Unsigned

        type t =
          | Add
          | And
          | Div of
              { is_safe : division_is_safe
              ; signedness : signedness
              }
          | Mod of
              { is_safe : division_is_safe
              ; signedness : signedness
              }
          | Mul
          | Or
          | Sub
          | Xor
      end

      module Shift : sig
        type t =
          | Asr
          | Lsl
          | Lsr
      end

      module Integer_comparison : sig
        type t =
          | Eq
          | Ne
          | Lt
          | Gt
          | Le
          | Ge
          | Ult
          | Ugt
          | Ule
          | Uge
      end

      type t =
        | Integral of Integral.t
        | Shift of Shift.t
        | Integer_comparison of Integer_comparison.t
        | Three_way_compare of Integral.signedness
    end

    module Float_unary : sig
      type t =
        | Abs
        | Neg
    end

    module Float_binary : sig
      module Arithmetic : sig
        type t =
          | Add
          | Div
          | Mul
          | Sub
      end

      module Comparison : sig
        type t =
          | Eq
          | Ne
          | Lt
          | Not_lt
          | Gt
          | Not_gt
          | Le
          | Not_le
          | Ge
          | Not_ge
      end

      type t =
        | Arithmetic of Arithmetic.t
        | Comparison of Comparison.t
        | Three_way_compare
    end

    type t =
      | Cast of
          { source : Width.t
          ; destination : Width.t
          ; arg : Expr.t
          }
      | Unary of
          { width : Integral_width.t
          ; operation : Unary.t
          ; arg : Expr.t
          }
      | Binary of
          { width : Integral_width.t
          ; operation : Binary.t
          ; lhs : Expr.t
          ; rhs : Expr.t
          }
      | Float_unary of
          { width : Float_width.t
          ; operation : Float_unary.t
          ; arg : Expr.t
          }
      | Float_binary of
          { width : Float_width.t
          ; operation : Float_binary.t
          ; lhs : Expr.t
          ; rhs : Expr.t
          }
  end

  type method_kind =
    | Cached
    | Public
    | Self

  type binder =
    { name_or_anonymous : string option
    ; layout : Layout.t
    ; type_or_unknown : Type.t option
    }

  type t =
    | Apply of
        { func : t
        ; arg : t
        }
    (** Opaque but can nondeterministically step to any value. *)
    | Arbitrary
    | Assign of
        { de_bruijn : int
        ; value : t
        }
    | Field of
        { within : t
        ; index : int
        }
    | For of
        { start : t
        ; stop : t
        ; direction : direction
        ; body : t
        }
    | Function of
        { parameter : binder
        ; body : t
        }
    | In_context of
        { ident : Ident.t
        }
    | Let_binding of
        { bound : bound
        ; body : t
        }
    | Let_rec of
        { bindings : bound list
        ; body : t
        }
    | Mutable_let of
        { bound : bound
        ; body : t
        }
    | Mutable_var of
        { de_bruijn : int
        }
    | Predef_exception of
        { name : string
        }
    | Primitive of Primitive.t
    | Scalar_operation of Scalar_operation.t
    | Send of
        { kind : method_kind
        ; method_ : t
        ; obj : t
        ; args : t list
        }
    (* CR-soon wsturgeon: encode using a common mechanism with `Try_with` *)
    | Static_catch of
        { body : t
        ; parameters : binder list
        ; handler : t
        }
    (* CR-soon wsturgeon: encode using a common mechanism with `Try_with` *)
    | Static_raise of
        { label : int
        ; args : t list
        }
    | String_switch of
        { scrutinee : t
        ; cases : string_switch_case list
        ; default : t option
        }
    (** Opaque and cannot reduce at all, as if evaluation hit a fatal error. *)
    | Stuck
    | Switch of
        { scrutinee : t
        ; n_consts : int
        ; n_blocks : int
        ; consts : switch_case list
        ; blocks : switch_case list
        ; failaction : t option
        }
    (* CR-soon wsturgeon: encode static raise/catch with this *)
    | Try_with of
        { body : t
        ; exn : binder
        ; handler : t
        }
    | Value of Value.t
    | Var of
        { de_bruijn : int
        }
    | While of
        { condition : t
        ; body : t
        }

  and bound =
    { binder : binder
    ; value : t
    }

  and closure =
    { parameter : binder
    ; body : t
    }

  and direction =
    | Upto
    | Downto

  and string_switch_case =
    { string : string
    ; body_if_string_matched : t
    }

  and switch_case =
    { case : int
    ; body_if_matched : t
    }
end = Expr

and Value : sig
  type t =
    | Block of indirection
    | Immediate of
        { bits_above_lsb : int
        }
    | Null
    (* CR wsturgeon: unboxed types as bit/byte vectors *)

  and indirection =
    | No_mutable_fields of
        { block : block
        }

  and block =
    { tag : int
    ; contents : contents
    }

  and contents =
    | Values of
        { values : t list
        }
    | Bytes of
        { bytes : int list
        }
    | Closure of
        { body : Expr.t
        }
    | Custom of
        { operations : custom_operations
        ; payload : int64
        }

  and custom_operations =
    | Boxed_int32
    | Boxed_int64
    | Boxed_nativeint
end = Value

and Type : sig
  type module_type =
    | Signature of signature
    | Functor of
        { parameter : functor_parameter
        ; result : module_type
        }

  and signature =
    { absent : module_item_absent_at_runtime named list
    ; present : module_item_present_at_runtime named list
    }

  and functor_parameter =
    | Generative
    | Applicative of module_type

  and decl =
    { parameter_layouts : Layout.parameter list
    ; manifest : manifest
    }

  and manifest =
    | Abstract of
        { layout : Layout.parameter
        }
    | Variant of
        { layout : Layout.parameter
        ; n_constants : int
        ; block_fields : t list list
        }
    | Manifest of
        { definition : t
        }

  and law_decl =
    { flag : Asttypes.law_flag
    ; type_parameter_layouts : Layout.parameter list
    ; params : t list
    ; assumptions : law_clause list
    ; conclusion : law_clause
    }

  and law_clause =
    { type_of_lhs_and_rhs : t
    ; lhs : Expr.t
    ; rhs : Expr.t
    }

  and module_item_absent_at_runtime =
    | Type of decl
    | Law of law_decl
    | Erased

  and module_item_present_at_runtime =
    | Type_extension
    | Module of module_type (* ...and not just an alias like [module M = N] *)
    | Val of t

  and t =
    | Arrow of
        { domain : t
        ; codomain : t
        }
    | Constr of
        { constr : constr
        ; args : t list
        }
    | First_class_module of
        { signature : module_type
        }
    | Object of
        { method_names : string list
        ; method_types : t list
        ; rest : t option
        }
    | Poly of
        { layout : Layout.parameter
        ; body : t
        }
    | Product of
        { components : t list
        }
    | Quote of
        { body : t
        }
    | Type_var of
        { de_bruijn : int
        }

  and constr =
    | In_module of
        { within : module_path
        ; index : int
        }
    | Predef of predef

  and predef =
    | Addr
    | Addr_imm
    | Array
    | Atomic_loc
    | Bool
    | Box
    | Bytes
    | Char
    | Continuation
    | Eff
    | Eval
    | Exn
    | Expr
    | Extension_constructor
    | Float
    | Float16x16
    | Float16x32
    | Float16x8
    | Float32
    | Float32_u
    | Float32x16
    | Float32x4
    | Float32x8
    | Float64x2
    | Float64x4
    | Float64x8
    | Floatarray
    | Iarray
    | Idx_atomic
    | Idx_imm
    | Idx_mut
    | Int
    | Int16
    | Int16x16
    | Int16x32
    | Int16x8
    | Int32
    | Int32_u
    | Int32x16
    | Int32x4
    | Int32x8
    | Int64
    | Int64_u
    | Int64x2
    | Int64x4
    | Int64x8
    | Int8
    | Int8x16
    | Int8x32
    | Int8x64
    | Lazy_t
    | Lexing_position
    | List
    | Mask
    | Nativeint
    | Nativeint_u
    | Option
    | Or_null
    | String
    | Uint16_u
    | Uint32_u
    | Uint64_u
    | Uint8_u
    | Unativeint_u
    | Unit
end = Type

module Obligation = struct
  type context =
    | Enclosing_module of
        { signature : Type.module_type
        }
    | Function_parameter of
        { ident : Ident.t
        ; type_ : Type.t option
        }
    | Let_binding of
        { ident : Ident.t
        ; expr : Expr.t
        }
    | Then_branch of
        { condition : Expr.t
        }
    | Else_branch of
        { condition : Expr.t
        }

  type unsafe =
    | Inhabits of
        { expr : Expr.t
        ; type_ : Type.t
        }
    | Law of
        { decl : Type.law_decl
        }

  type t =
    { name : string
    ; context : context list
    ; unsafe_operation : unsafe
    }
end

module Focus = struct
  type precondition =
    | Bind of
        { ident : Ident.t
        ; semantic_type : Type.t
        ; definition : Expr.t
        }
    | Evaluated_to of
        { expr : Expr.t
        ; value : Value.t
        }

  type t =
    | Precondition of
        { precondition : precondition
        ; after : t
        }
    | Semantic_type_obligation of
        { expr : Expr.t
        ; semantic_type : Type.t
        }
    | Equal of
        { semantic_type : Type.t
        ; lhs : Expr.t
        ; rhs : Expr.t
        }
end
