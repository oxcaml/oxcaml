(* CR-someday xclerc: Turn on strong warnings (unused value etc.). *)
module Name : sig
  type t

  val of_string : string -> t

  val to_string : t -> string

  val equal : t -> t -> bool
end

module NumberTy : sig
  module Base : sig
    type t =
      | Float
      | Float32
      | Int
      | Nativeint
      | Int64
      | Int32
      | Int16
      | Int8

    val all : t list

    val equal : t -> t -> bool

    val to_module : t -> string

    val is_floating_point : t -> bool
  end

  type t =
    { base : Base.t;
      unboxed : bool
    }

  val boxed : Base.t -> t

  val unboxed : Base.t -> t

  val equal : t -> t -> bool

  val to_module : t -> string

  val to_string : ?no_hash:bool -> t -> string

  val to_code : t -> Parsetree.core_type

  val converter_name : from:t -> to_:t -> string

  val is_floating_point : t -> bool

  val all : t list
end

module Number : sig
  type t =
    | Float of int64
    | Float32 of int32
    | Int of int
    | Nativeint of Nativeint.t
    | Int64 of int64
    | Int32 of int32
    | Int16 of int
    | Int8 of int

  val of_integral_bits : NumberTy.Base.t -> int64 -> t

  val to_code : unboxed:bool -> t -> Parsetree.expression
end

module Ty : sig
  type t =
    | Number of NumberTy.t
    | Array of t * int list
    | Unboxed_tuple of t list
    | Record of record
    | Variant of variant
    | Or_null of t
    | Bool
    | String
    | Arrow of t * t
    | Unit_u

  and record =
    { id : int;
      fields : field list;
      unboxed : bool
    }

  and field =
    { index : int;
      ty : t;
      is_mutable : bool
    }

  and variant =
    { variant_id : int;
      constructors : constructor list
    }

  and constructor =
    { constructor_index : int;
      args : t list
    }

  val equal : t -> t -> bool

  (** [curry [a; b] c] is [a -> b -> c]. *)
  val curry : t list -> t -> t

  (** [uncurry (a -> b -> c)] is [([a; b], c)], and [uncurry ty] is [([], ty)]
      if [ty] is not a function type. *)
  val uncurry : t -> t list * t

  val variant_name : variant -> string

  val constructor_name : variant -> constructor -> string

  val record_name : record -> string

  val field_name : record -> field -> string

  val to_code : t -> Parsetree.core_type
end

module Sum : sig
  type t =
    | Variant of Ty.variant
    | Or_null of Ty.t

  val ty : t -> Ty.t

  val constructors : t -> Ty.constructor list

  val constructor_name : t -> Ty.constructor -> string

  val constructor_pattern :
    t -> Ty.constructor -> Name.t list -> Parsetree.pattern
end

module Binding : sig
  type t =
    { name : Name.t;
      ty : Ty.t;
      is_mutable : bool
    }
end

module Exn : sig
  type t =
    | Division_by_zero
    | Generated of
        { id : int;
          payload : Ty.t option  (** Must be a value type (boxed). *)
        }

  val equal : t -> t -> bool

  val name : t -> string

  val payload : t -> Ty.t option

  (** Built-in exceptions need no declaration. *)
  val to_code : t -> Parsetree.structure_item option
end

(** Effects, each with a handler function that runs a computation and resumes
    every [perform] with a function of its payload. *)
module Eff : sig
  type t =
    { id : int;
      payload : Ty.t;  (** A value type. *)
      result : Ty.t  (** The type of [perform]. A value type. *)
    }

  val equal : t -> t -> bool

  (** The declaration of the effect and of its handler function. *)
  val to_code : t -> Parsetree.structure_item list
end

module Handler : sig
  type pattern =
    | Exn of
        { exn : Exn.t;
          payload : Binding.t option
        }
    | Catch_all

  (** Raise the caught exception, bound to [name], again after the body. *)
  type reraise =
    { name : Name.t;
      notrace : bool
    }

  type 'body t =
    { pattern : pattern;
      body : 'body;
      reraise : reraise option  (** Only for [Exn] patterns. *)
    }
end

module Un_op : sig
  type t =
    | Neg
    | Abs
    | Succ
    | Pred
    | Sqrt
    | Round
    | Trunc
    | Ceil
    | Floor
    | Bit_not
    | Not

  val ops_for_ty : Ty.t -> t list

  val to_code : Ty.t -> t -> arg:Parsetree.expression -> Parsetree.expression
end

module Bin_op : sig
  type t =
    | Add
    | Sub
    | Mul
    | Div
    | Rem
    | Min
    | Max
    | Min_num
    | Max_num
    | Unsigned_div
    | Unsigned_rem
    | Bit_and
    | Bit_or
    | Bit_xor
    | Shift_left
    | Shift_right
    | Shift_right_logical
    | Eq
    | Ne
    | Lt
    | Le
    | Gt
    | Ge
    | Compare
    | Unsigned_compare
    | And
    | Or

  (** Numeric operations returning [ty]. *)
  val numeric_ops_for_ty : Ty.t -> t list

  (** Comparisons of operands of type [ty], returning a boxed [int]. *)
  val compare_ops_for_ty : Ty.t -> t list

  val to_code :
    Ty.t ->
    t ->
    lhs:Parsetree.expression ->
    rhs:Parsetree.expression ->
    Parsetree.expression
end

module Inline : sig
  type t =
    | Never
    | Always
    | Default
end

module Gc_call : sig
  type t =
    | Minor
    | Major_slice
    | Major
    | Full_major
    | Compact
end

module Byte_access : sig
  type width =
    | W8
    | W16
    | W32
    | W64

  type endianness =
    | Little
    | Big
    | Native

  (** [signed] distinguishes the accesses of 8 and 16 bits only, and
      [endianness] those of more than 8 bits. *)
  type t =
    { width : width;
      signed : bool;
      endianness : endianness
    }

  val all : t list

  (** The type of the integers: [int], [int32] or [int64]. *)
  val ty : t -> NumberTy.t
end

module Poly_op : sig
  type t =
    | Compare
    | Equal
    | Less_than
    | Less_equal

  (** The functions that opaque comparisons call. *)
  val opaque_definitions : Parsetree.structure_item list
end

module Expr : sig
  type t =
    | Const of
        { number : Number.t;
          unboxed : bool
        }
    | Bool_const of bool
    | String_const of string
    | Unit_u_const
    | String_length of t
    | Bounded_string_concat of
        { lhs : t;
          rhs : t;
          result_name : Name.t;
          max_length : int
        }
    | Assert_false
        (** Non-returning expression, valid at any result type or layout. *)
    | Let of
        { name : Name.t;
          expr : t;
          body : t
        }  (** Immutable binding. *)
    | If of
        { condition : t;
          if_true : t;
          if_false : t
        }
    | Read of place
    | Array_literal of t list
    | Array_make of
        { dimensions : int list;
          init_name : Name.t;
          init : t
        }
    | Unboxed_tuple of t list
    | Record of Ty.record * t list
    | Record_update of Ty.record * t * Ty.field * t
    | Record_convert of
        { from : Ty.record;
          to_unboxed : bool;
          source_name : Name.t;
          expr : t
        }
    | Construct of
        { sum : Sum.t;
          constructor : Ty.constructor;
          args : t list
        }
    | Match of
        { ty : Ty.t;
          scrutinee : t;
          cases : case list;
              (** Tried in order. They must match all the values of [ty]. *)
          exception_cases : t Handler.t list
        }
    | Opaque of t
    | Un_op of
        { ty : Ty.t;
          op : Un_op.t;
          arg : t
        }
    | Bin_op of
        { ty : Ty.t;
          op : Bin_op.t;
          lhs : t;
          rhs : t
        }
    | Convert of
        { expr : t;
          from : NumberTy.t;
          to_ : NumberTy.t
        }
    | Call_toplevel of
        { fun_name : Name.t;
          args : t list
        }
    | Raise of raise
    | Try of
        { ty : Ty.t;
          body : t;
          handlers : t Handler.t list
        }
    | Lambda of
        { params : Binding.t list;
          inline : Inline.t;
          body : t;
          result_ty : Ty.t
        }  (** An anonymous function, which may capture variables. *)
    | Apply of
        { func : t;
          args : t list
        }  (** Application of a function value. *)
    | Let_rec of
        { functions : (Name.t * t) list;
              (** Each function must be a [Lambda]. *)
          global : bool;  (** Whether the closures are annotated as global. *)
          body : t
        }  (** Local mutually recursive functions. *)
    | Perform of
        { eff : Eff.t;
          arg : t
        }
    | Handle of
        { eff : Eff.t;
          ty : Ty.t;  (** A value type. *)
          body : t;
          resume : t  (** A function from the payload of [eff] to its result. *)
        }
        (** Evaluates [body] in a handler of [eff], which resumes every
            [perform] with [resume] applied to its payload. *)
    | Let_stack_function of
        { name : Name.t;
          lambda : t;  (** A [Lambda], allocated on the stack. *)
          body : t
        }
    | Apply_stack_function of
        { name : Name.t;
          args : t list
        }  (** Not a tail call, as a local function cannot be one. *)
    | Gc of
        { call : Gc_call.t;
          body : t
        }
    | String_load of
        { access : Byte_access.t;
          string : t;
          index : t;
          name : Name.t
        }
        (** Reads an integer from [string] at [index], which is brought into
            range. Zero if [string] is too short. *)
    | Bytes_store of
        { access : Byte_access.t;
          string : t;
          index : t;
          value : t;
          load : Byte_access.t option;
          name : Name.t
        }
        (** Writes [value] to a copy of [string] at [index], which is brought
            into range, unless [string] is too short. The result is the copy, as
            a string, or with [load], an integer read from the copy at [index],
            as for [String_load]. *)
    | Atomic_ops of
        { init : t;
          ops : atomic_op list;
          name : Name.t
        }
        (** Applies [ops] in order to a new [int Atomic.t] that contains [init].
            The result is an [int] computed from their results. *)
    | Poly_compare of
        { ty : Ty.t;
          op : Poly_op.t;
          lhs : t;
          rhs : t;
          opaque : bool
              (** Whether the comparison is in a function that is not inlined,
                  so that it is not specialised to [ty]. *)
        }  (** [ty] is a type of values without functions or mixed blocks. *)
    | Array_copy of t
    | Array_split of
        { array : t;
          length : int;
          split : int;
          name : Name.t
        }
        (** A new array, made of the first [split] elements of [array] and of
            the others. [length] is that of [array]. *)
    | Stack of t
        (** Allocates on the stack a record, a constructor with arguments or an
            array literal. The value is local. *)
    | Nontail of t
        (** A function call that is not a tail call, as it must be if an
            argument is local. *)

  and atomic_op =
    | Atomic_get
    | Atomic_set of t
    | Atomic_exchange of t
    | Atomic_compare_and_set of
        { expected : t;
          desired : t
        }
    | Atomic_compare_exchange of
        { expected : t;
          desired : t
        }
    | Atomic_fetch_and_add of t
    | Atomic_add of t
    | Atomic_sub of t
    | Atomic_logand of t
    | Atomic_logor of t
    | Atomic_logxor of t
    | Atomic_incr
    | Atomic_decr

  and raise =
    { exn : Exn.t;
      payload : t option;
      notrace : bool
    }

  and case =
    { pattern : pattern;
      guard : t option;
      body : t
    }

  and pattern =
    | P_any
    | P_var of Name.t
    | P_literal of t  (** An integer, boolean or string constant. *)
    | P_construct of Sum.t * Ty.constructor * pattern list
    | P_tuple of pattern list  (** For an unboxed tuple. *)
    | P_record of Ty.record * (Ty.field * pattern) list
        (** For some fields of a record, of which there is at least one. *)
    | P_or of pattern * pattern  (** Neither pattern binds variables. *)

  and place =
    | Variable of Name.t
    | Field of place * Ty.record * Ty.field
    | Element of place * t list
    | Unboxed_tuple_component of
        { tuple : place;
          arity : int;
          index : int;
          name : Name.t
        }

  val convert_num :
    Parsetree.expression ->
    from:NumberTy.t ->
    to_:NumberTy.t ->
    Parsetree.expression

  val to_code : t -> Parsetree.expression

  val raise_to_code : raise -> Parsetree.expression

  val place_to_code : place -> Parsetree.expression

  val assignment_to_code : place -> t -> Parsetree.expression
end

module Place : sig
  type t = Expr.place =
    | Variable of Name.t
    | Field of t * Ty.record * Ty.field
    | Element of t * Expr.t list
    | Unboxed_tuple_component of
        { tuple : t;
          arity : int;
          index : int;
          name : Name.t
        }

  val to_code : t -> Parsetree.expression
end

module Statement : sig
  type loop_kind =
    | For of Asttypes.direction_flag
    | While of { stride : int }

  type t =
    | Assign of Place.t * Expr.t
    | Seq of t list
    | If of Expr.t * t * t
    | Let of Binding.t * Expr.t * t
    | Bounded_loop of
        { var : Name.t;
          init : Expr.t;
          bound : Expr.t;
          kind : loop_kind;
          body : t
        }
    | Raise of Expr.raise
    | Try of
        { body : t;
          handlers : t Handler.t list
        }
    | Gc of Gc_call.t
    | Array_blit of
        { src : Expr.t;
          src_pos : int;
          dst : Place.t;
          dst_pos : int;
          length : int;
          stdlib : bool
              (** Whether to call [Array.blit], which only takes arrays of
                  values, rather than the primitive. *)
        }
    | Array_fill of
        { array : Place.t;
          pos : int;
          length : int;
          value : Expr.t
        }  (** For arrays of values. *)

  val let_binding :
    Binding.t ->
    Parsetree.expression ->
    Parsetree.expression ->
    Parsetree.expression

  val sequence : t -> t -> t

  val to_code : t -> Parsetree.expression
end

module Function : sig
  type t =
    { name : Name.t;
      params : Binding.t list;
      inline : Inline.t;
      body : Statement.t;
      return_ty : Ty.t;
      result : Expr.t;
      raises : Exn.t list;
          (** Exceptions that may escape a call. Callers must catch them. *)
      local_params : Name.t list;
      returns_local : bool
          (** Whether [result] is allocated on the stack of the caller. *)
    }

  val to_code : t -> Parsetree.structure_item
end
