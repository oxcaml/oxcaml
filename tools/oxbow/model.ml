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
      | Get_idx
      | Ignore
      | Is_int
      | Is_out
      | Make_array of
          { mutability : mutability
          }
      | Make_block of
          { mutability : mutability
          ; n_fields : int
          ; tag : int
          }
      | Make_lazy_block of
          { tag : lazy_block_tag
          }
      | Mutable_field of
          { index : int
          }
      | Not
      | Physical_equality
      | Raise
      | Set_field of
          { index : int
          }
      | Set_field_computed
      | Set_idx
      | String_get of
          { bounds_checked : bool
          }
      | String_length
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

    type t =
      | Cast of
          { source : Integral_width.t
          ; destination : Integral_width.t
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
  end

  type t =
    | Apply of
        { func : t
        ; arg : t
        }
    | Assign of
        { de_bruijn : int
        ; value : t
        }
    | Compilation_unit of
        { name : Global_module.Name.t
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
        { body : t
        }
    | Let_binding of
        { bound : t
        ; body : t
        }
    | Let_rec of
        { bindings : t list
        ; body : t
        }
    | Mutable_let of
        { bound : t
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
    (* CR-soon wsturgeon: encode using a common mechanism with `Try_width` *)
    | Static_catch of
        { body : t
        ; n_params : int
        ; handler : t
        }
    (* CR-soon wsturgeon: encode using a common mechanism with `Try_width` *)
    | Static_raise of
        { label : int
        ; args : t list
        }
    | String_switch of
        { scrutinee : t
        ; cases : string_switch_case list
        ; default : t option
        }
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

  and direction =
    | Upto
    | Downto

  and string_switch_case =
    { string : string
    ; body : t
    }

  and switch_case =
    { case : int
    ; body_if_matched : t
    }
end = Expr

and Value : sig
  type t =
    | Immediate of
        { bits_above_lsb : int
        }
    | Indirection of indirection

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

type module_path =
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

type module_type =
  | Signature of signature
  | Functor of
      { parameter : functor_parameter
      ; result : module_type
      }

and signature =
  { absent : module_item_absent_at_runtime list
  ; present : module_item_present_at_runtime list
  }

and functor_parameter =
  | Generative
  | Applicative of module_type

and type_decl =
  { arity : int
  ; manifest : val_type option
  }

and law_decl =
  { params : val_type list
  ; assumptions : Expr.t list
  ; conclusion : Expr.t
  }

and module_item_absent_at_runtime =
  | Type of type_decl
  | Law of law_decl
  | Erased

and module_item_present_at_runtime =
  | Type_extension
  | Module of module_type (* ...and not just an alias like [module M = N] *)
  | Val of val_type

and val_type =
  | Arrow of
      { domain : val_type
      ; codomain : val_type
      }
  | Constr of
      { constr : type_constr
      ; args : val_type list
      }
  | First_class_module of
      { signature : module_type
      }
  | Poly of
      { body : val_type
      }
  | Product of
      { components : val_type list
      }
  | Type_var of
      { de_bruijn : int
      }

and type_constr =
  | In_module of
      { within : module_path
      ; index : int
      }
  | Predef of predef

and predef =
  | Array
  | Atomic_loc
  | Bool
  | Bytes
  | Char
  | Exn
  | Extension_constructor
  | Float
  | Int
  | Int32
  | Int64
  | Lazy_t
  | List
  | Nativeint
  | Option
  | Or_null
  | String
  | Unit
