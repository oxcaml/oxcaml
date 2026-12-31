(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Second intermediate language (machine independent) *)

[@@@ocaml.warning "+a-40-41-42"]

type int_width =
  | Int64
  | Int63
  | Int32
  | Int16
  | Int8

val string_of_int_width : int_width -> string

val bits_of_int_width : int_width -> int

type machtype_component = Cmx_format.machtype_component =
  | Val
  | Addr
  | Int
  | Static_block
  | Code_pointer
  | Out_of_heap_data_pointer
  | Float
  | Vec128
  | Vec256
  | Vec512
  | Mask
  | Float32
  | Valx2

(*=- [Val] denotes a valid OCaml value: either a pointer to the beginning
     of a heap block, an infix pointer if it is preceded by the correct
     infix header, or a 2n+1 encoded integer.
   - [Int] is for integers (not necessarily 2n+1 encoded).
   - [Static_block] is for pointers to well-formed OCaml values that, if
     registered in the GC roots table, may be scanned by the GC.
   - [Addr] denotes pointers that are neither [Val] nor [Int], i.e.
     pointers into the heap that point in the middle of a heap block.
     Such derived pointers are produced by e.g. array indexing.
   - [Code_pointer] is for off-heap pointers to code.
   - [Out_of_heap_data_pointer] is for pointers to data that cannot necessarily
     be scanned by the GC (and will not be in the GC roots table).
   - [Float] is for unboxed floating-point numbers.

The purpose of these types is twofold.  First, they guide register
allocation: type [Float] goes in FP registers, the other types go
into integer registers.  Second, they determine how local variables are
tracked by the GC:
   - Variables of type [Val] are GC roots.  If they are pointers, the
     GC will not deallocate the addressed heap block, and will update
     the local variable if the heap block moves.
   - Variables of type [Int], [Static_block], [Code_pointer],
     [Out_of_heap_data_pointer], and [Float] are ignored by the GC.
     The GC does not change their values.
   - Variables of type [Addr] must never be live across an allocation
     point or function call.  They cannot be given as roots to the GC
     because they don't point after a well-formed block header of the
     kind that the GC needs.  However, the GC may move the block pointed
     into, invalidating the value of the [Addr] variable.
*)

type machtype = machtype_component array

val equal_machtype : machtype -> machtype -> bool

val typ_void : machtype

val typ_val : machtype

val typ_addr : machtype

val typ_int : machtype

val typ_static_block : machtype

val typ_code_pointer : machtype

val typ_out_of_heap_data_pointer : machtype

val typ_float : machtype

val typ_float32 : machtype

val typ_vec128 : machtype

val typ_vec256 : machtype

val typ_vec512 : machtype

val typ_mask : machtype

val typ_int128 : machtype

(** Least upper bound of two [machtype_component]s. *)
val lub_component :
  machtype_component -> machtype_component -> machtype_component

(** Version of [lub_component] that returns [None] for incomparable components.
*)
val lub_component_opt :
  machtype_component -> machtype_component -> machtype_component option

(** Returns [true] iff the first supplied [machtype_component] is greater than
    or equal to the second under the relation used by [lub_component]. *)
val ge_component : machtype_component -> machtype_component -> bool

(** Version of [ge_component] that doesn't raise for incomparable components. *)
val ge_component_bool : machtype_component -> machtype_component -> bool

(** A variant of [machtype] used to describe arguments to external C functions.
    [XMask] and [XVec128/256/512] are not supported on Win64. *)
type exttype =
  | XInt  (**r OCaml value, word-sized integer *)
  | XInt8  (**r 8-bit integer *)
  | XInt16  (**r 16-bit integer *)
  | XInt32  (**r 32-bit integer *)
  | XInt64  (**r 64-bit integer *)
  | XMask  (**r mask passed as a 64-bit integer according to the C ABI *)
  | XFloat32  (**r single-precision FP number *)
  | XFloat  (**r double-precision FP number *)
  | XVec128  (**r 128-bit vector *)
  | XVec256  (**r 256-bit vector *)
  | XVec512  (**r 512-bit vector *)
  | XDummy_int  (**r uses up an int register, passes nothing *)
  | XDummy_float  (**r uses up a float register, passes nothing *)
  | XFat_pointer
      (**r A fat pointer, passed to C as a single raw pointer. Occupies one
         argument slot of the C calling convention but corresponds to two Cmm
         arguments: a [Val] base and an [Int] byte offset. The addition
         [base + offset] is performed when the call itself is emitted. *)

val is_dummy_exttype : exttype -> bool

val machtype_of_exttype : exttype -> machtype

val machtype_of_exttype_list : exttype list -> machtype

type stack_align =
  | Align_16
  | Align_32
  | Align_64

val equal_stack_align : stack_align -> stack_align -> bool

type integer_comparison = Scalar.Integer_comparison.t =
  | Ceq
  | Cne
  | Clt
  | Cgt
  | Cle
  | Cge
  | Cult
  | Cugt
  | Cule
  | Cuge

val negate_integer_comparison : integer_comparison -> integer_comparison

val swap_integer_comparison : integer_comparison -> integer_comparison

type val_comparison =
  | CVeq
  | CVneq

val negate_val_comparison : val_comparison -> val_comparison

type float_comparison = Scalar.Float_comparison.t =
  | CFeq
  | CFneq
  | CFlt
  | CFnlt
  | CFgt
  | CFngt
  | CFle
  | CFnle
  | CFge
  | CFnge

val negate_float_comparison : float_comparison -> float_comparison

val swap_float_comparison : float_comparison -> float_comparison

type label = Label.t

val new_label : unit -> label

val set_label : label -> unit

val cur_label : unit -> label

type exit_label =
  | Return_lbl
  | Lbl of Lambda.static_label

type prefetch_temporal_locality_hint =
  | Nonlocal
  | Low
  | Moderate
  | High

type atomic_op =
  | Fetch_and_add
  | Add
  | Sub
  | Land
  | Lor
  | Lxor
  | Exchange
  | Compare_set
  | Compare_exchange

val equal_atomic_op : atomic_op -> atomic_op -> bool

type atomic_bitwidth =
  | Thirtytwo
  | Sixtyfour
  | Word_int  (** An immediate word *)
  | Word_val  (** A word that can hold a pointer into the OCaml heap *)

val equal_atomic_bitwidth : atomic_bitwidth -> atomic_bitwidth -> bool

type effects =
  | No_effects
  | Arbitrary_effects

val equal_effects : effects -> effects -> bool

type coeffects =
  | No_coeffects
  | Has_coeffects

type is_global =
  | Global
  | Local

val equal_is_global : is_global -> is_global -> bool

(* Symbols are marked with whether they are local or global, at both definition
   and use sites.

   Symbols defined as [Local] may only be referenced within the same file, and
   all such references must also be [Local].

   Symbols defined as [Global] may be referenced from other files. References
   from other files must be [Global], but references from the same file may be
   [Local].

   (Marking symbols in this way speeds up linking, as many references can then
   be resolved early) *)
type symbol = private
  { sym_name : string;
    sym_global : is_global;
    sym_type : machtype
  }

val equal_symbol : symbol -> symbol -> bool

type phantom_defining_expr =
  (* CR-soon mshinwell: Convert this to [Targetint.OCaml.t] (or whatever the
     representation of "target-width OCaml integers of type [int]" becomes when
     merged). *)
  | Cphantom_const_int of Targetint.t
      (** The phantom-let-bound variable is a constant integer. The argument
          must be the tagged representation of an integer within the range of
          type [int] on the target. (Analogously to [Cconst_int].) *)
  | Cphantom_const_symbol of symbol
      (** The phantom-let-bound variable is an alias for a symbol. *)
  | Cphantom_var of Backend_var.t
      (** The phantom-let-bound variable is an alias for another variable. The
          aliased variable must not be a bound by a phantom let. *)
  | Cphantom_offset_var of
      { var : Backend_var.t;
        offset_in_words : int
      }
      (** The phantom-let-bound-variable's value is defined by adding the given
          number of words to the pointer contained in the given identifier. *)
  | Cphantom_read_field of
      { var : Backend_var.t;
        field : int
      }
      (** The phantom-let-bound-variable's value is found by adding the given
          number of words to the pointer contained in the given identifier, then
          dereferencing. *)
  | Cphantom_read_symbol_field of
      { sym : symbol;
        field : int
      }
      (** As for [Uphantom_read_var_field], but with the pointer specified by a
          symbol. *)
  | Cphantom_block of
      { tag : int;
        fields : Backend_var.t list
      }
      (** The phantom-let-bound variable points at a block with the given
          structure. *)

type trywith_shared_label = Lambda.static_label (* Same as Ccatch handlers *)

type trap_action =
  | Push of trywith_shared_label
      (** Add the corresponding handler to the trap stack. *)
  | Pop of trywith_shared_label
      (** Remove the last handler from the trap stack. *)

type bswap_bitwidth =
  | Sixteen
  | Thirtytwo
  | Sixtyfour

type initialization_or_assignment =
  | Initialization
  | Assignment

type float_width =
  | Float64
  | Float32

type vector_width =
  | Vec128
  | Vec256
  | Vec512

type vec128_type =
  | Int8x16
  | Int16x8
  | Int32x4
  | Int64x2
  | Float16x8
  | Float32x4
  | Float64x2

type vec256_type =
  | Int8x32
  | Int16x16
  | Int32x8
  | Int64x4
  | Float16x16
  | Float32x8
  | Float64x4

type vec512_type =
  | Int8x64
  | Int16x32
  | Int32x16
  | Int64x8
  | Float16x32
  | Float32x16
  | Float64x8

type memory_chunk =
  | Byte_unsigned
  | Byte_signed
  | Sixteen_unsigned
  | Sixteen_signed
  | Thirtytwo_unsigned
  | Thirtytwo_signed
  | Word_static_block (* pointer to a statically-allocated OCaml block *)
  | Word_code_pointer (* code pointer outside heap *)
  | Word_out_of_heap_data_pointer (* data pointer outside heap *)
  | Word_int (* integer *)
  | Word_mask (* integer-sized AVX512 mask *)
  | Word_val (* pointer inside heap or encoded int *)
  | Single of { reg : float_width }
    (* F32 on the heap, may be F32 or F64 in registers. *)
  | Double (* word-aligned 64-bit float see PR#10433 *)
  | Onetwentyeight_unaligned (* word-aligned 128-bit vector *)
  | Onetwentyeight_aligned (* 16-byte-aligned 128-bit vector *)
  | Twofiftysix_unaligned (* word-aligned 256-bit vector *)
  | Twofiftysix_aligned (* 32-byte-aligned 256-bit vector *)
  | Fivetwelve_unaligned (* word-aligned 512-bit vector *)
  | Fivetwelve_aligned (* 64-byte-aligned 512-bit vector *)

(** Size in bytes of a memory access for the given chunk type. *)
val size_of_memory_chunk : memory_chunk -> int

val machtype_of_memory_chunk : memory_chunk -> machtype

(* These casts compile to a single move instruction. If the operands are
   assigned the same physical register, the move will be omitted entirely. *)
type reinterpret_cast =
  | Int64_of_value
  | Int64_of_pointer
  | Value_of_int64
  | Float_of_float32
    (* Only writes the bottom 32 bits of the target float register. All other
       bits are unspecified. *)
  | Float32_of_float
  | Float_of_int64
  | Int64_of_float
  | Float32_of_int32
  | Int32_of_float32
  | Mask_of_int64
  | Int64_of_mask
  (* When reinterpreting a smaller vector as a larger vector, the upper bits are
     unspecified. *)
  | V128_of_vec of vector_width
  | V256_of_vec of vector_width
  | V512_of_vec of vector_width

(* Converts between naked integers. *)
type int_conv =
  { src : int_width;
    dst : int_width;
    signedness : Scalar.Signedness.t
  }

(* These casts may require a particular value-preserving operation, e.g.
   truncating a float to an int. *)
type static_cast =
  | Int_conv of int_conv
  | Tagged_int_of_int64
      (** Could be [Tagged_int_of_int63], but that would require the input to be
          sign-extended, resulting in worse codegen. When we accept garbage in
          the upper bits, we change the input to int63. *)
  | Int63_of_tagged_int
  | Float_of_int64 of float_width
  | Int64_of_float of float_width
  | Float_of_float32
  | Float32_of_float
  | V128_of_scalar of vec128_type
  | Scalar_of_v128 of vec128_type
  | V256_of_scalar of vec256_type
  | Scalar_of_v256 of vec256_type
  | V512_of_scalar of vec512_type
  | Scalar_of_v512 of vec512_type

(* Describes how to perform an [Int_conv] cast. This is separate from [int_conv]
   so the convention on upper bits of small ints is encapsulated in a single
   function: [class_of_int_conv]. *)
type int_conv_class =
  | Sign_extend of int_width
  | Zero_extend of int_width
  | Identity

val class_of_int_conv : int_conv -> int_conv_class

module Alloc_mode : sig
  type t =
    | Heap
    | Local

  val equal : t -> t -> bool

  val print : Format.formatter -> t -> unit

  val is_local : t -> bool

  val is_heap : t -> bool
end

type alloc_block_kind =
  | Alloc_block_kind_other
  | Alloc_block_kind_closure
  | Alloc_block_kind_float
  | Alloc_block_kind_float32
  | Alloc_block_kind_vec128
  | Alloc_block_kind_vec256
  | Alloc_block_kind_vec512
  | Alloc_block_kind_mask
  | Alloc_block_kind_boxed_int of Primitive.boxed_integer
  | Alloc_block_kind_float_array
  | Alloc_block_kind_float32_u_array
  | Alloc_block_kind_int_u_array
  | Alloc_block_kind_int8_u_array
  | Alloc_block_kind_int16_u_array
  | Alloc_block_kind_int32_u_array
  | Alloc_block_kind_int64_u_array
  | Alloc_block_kind_vec128_u_array
  | Alloc_block_kind_vec256_u_array
  | Alloc_block_kind_vec512_u_array
  | Alloc_block_kind_mask_u_array

val equal_alloc_block_kind : alloc_block_kind -> alloc_block_kind -> bool

(** Due to Comballoc, a single Ialloc instruction may combine several unrelated
    allocations. Their Debuginfo.t (which may differ) are stored as a list of
    alloc_dbginfo. This list is in order of increasing memory address, which is
    the reverse of the original allocation order. Later allocations are consed
    to the front of this list by Comballoc. *)
type alloc_dbginfo_item =
  { alloc_words : int;
    alloc_block_kind : alloc_block_kind;
    alloc_dbg : Debuginfo.t
  }

val equal_alloc_dbginfo_item : alloc_dbginfo_item -> alloc_dbginfo_item -> bool

type alloc_dbginfo = alloc_dbginfo_item list

val equal_alloc_dbginfo : alloc_dbginfo -> alloc_dbginfo -> bool

type operation =
  | Capply of
      { result_type : machtype;
        region : Lambda.region_close;
        callees : symbol list option;
            (* List of possible callees, or [None] if not known. The actual
               callee might be a re-optimized versions of one these callees. *)
        returns : bool; (* [true] is the conservative default. *)
        callsite_counter : Fdo_counter.t option
      }
  | Cextcall of
      { func : string;
        ty : machtype;
        ty_args : exttype list;
        alloc : bool;
        builtin : bool;
        returns : bool;
        effects : effects;
        coeffects : coeffects
      }
      (** The [machtype] is the machine type of the result. The [exttype list]
          describes the unboxing types of the arguments. An empty list means
          "all arguments are machine words [XInt]". The boolean indicates
          whether the function may allocate. *)
  | Cload of
      { memory_chunk : memory_chunk;
        mutability : Asttypes.mutable_flag;
        is_atomic : bool
      }
  | Calloc of Alloc_mode.t * alloc_block_kind
  | Cstore of memory_chunk * initialization_or_assignment
  | Caddi
  | Csubi
  | Cmuli
  | Cmulhi of { signed : bool }
  | Cdivi of { signed : bool }
  | Cmodi of { signed : bool }
  | Caddi128
  | Csubi128
  | Cmuli64 of { signed : bool }
  | Cand
  | Cor
  | Cxor
  | Cnot
  | Clsl
  | Clsr
  | Casr
  | Cbswap of { bitwidth : bswap_bitwidth }
  | Ccsel of machtype
  | Cclz
  | Cctz
  | Cpopcnt
  | Cprefetch of
      { is_write : bool;
        locality : prefetch_temporal_locality_hint
      }
  | Catomic of
      { op : atomic_op;
        size : atomic_bitwidth
      }
  | Ccmpi of integer_comparison
  | Ccmpv of val_comparison
  | Cget_tag_bit
  | Caddv (* pointer addition that produces a [Val] (well-formed Caml value) *)
  | Cadda (* pointer addition that produces a [Addr] (derived heap pointer) *)
  | Cadd_pointer
    (* pointer addition that produces an [Out_of_heap_data_pointer] *)
  | Cnegf of float_width
  | Cabsf of float_width
  | Caddf of float_width
  | Csubf of float_width
  | Cmulf of float_width
  | Cdivf of float_width
  | Cpackf32
  | Creinterpret_cast of reinterpret_cast
  | Cstatic_cast of static_cast
  | Ccmpf of float_width * float_comparison
  | Craise of Lambda.raise_kind
  | Cprobe of
      { name : string;
        handler_code_sym : string;
        enabled_at_init : bool
      }
  | Cprobe_is_enabled of
      { name : string;
        enabled_at_init : bool option
      }
  | Copaque of machtype (* Sys.opaque_identity *)
  | Cbeginregion
  | Cendregion
  | Ctuple_field of int * machtype array
    (* the [machtype array] refers to the whole tuple *)
  | Cdls_get
  | Ctls_get
  | Cdomain_index
  | Cthread_self_id
  | Cpoll
  | Cpause

(* SIMD vectors are untyped in the backend. This record holds the bitwise
   representation of a 128-bit value. [word0] is the least significant word. *)
type vec128_bits =
  { word0 : int64; (* Least significant *)
    word1 : int64
  }

type vec256_bits =
  { word0 : int64; (* Least significant *)
    word1 : int64;
    word2 : int64;
    word3 : int64
  }

type vec512_bits =
  { word0 : int64; (* Least significant *)
    word1 : int64;
    word2 : int64;
    word3 : int64;
    word4 : int64;
    word5 : int64;
    word6 : int64;
    word7 : int64
  }

val global_symbol : ty:machtype -> string -> symbol

val local_symbol : ty:machtype -> string -> symbol

type ccatch_flag =
  | Normal
  | Recursive
  | Exn_handler

(** Every basic block should have a corresponding [Debuginfo.t] for its
    beginning. *)
type static_handler =
  { label : Lambda.static_label;
    params : (Backend_var.With_provenance.t * machtype) list;
    body : expression;
    dbg : Debuginfo.t;
    is_cold : bool
  }

and expression =
  | Cconst_int of int * Debuginfo.t
  | Cconst_natint of nativeint * Debuginfo.t
  | Cconst_float32 of int32 * Debuginfo.t
  | Cconst_float of float * Debuginfo.t
  | Cconst_vec128 of vec128_bits * Debuginfo.t
  | Cconst_vec256 of vec256_bits * Debuginfo.t
  | Cconst_vec512 of vec512_bits * Debuginfo.t
  | Cconst_mask of int64 * Debuginfo.t
  | Cconst_symbol of symbol * Debuginfo.t
  | Cvar of Backend_var.t
  | Clet of Backend_var.With_provenance.t * expression * expression
  | Cphantom_let of
      Backend_var.With_provenance.t * phantom_defining_expr option * expression
  | Cname_for_debugger of Backend_var.With_provenance.t * expression
  | Ctuple of expression list
  | Cop of operation * expression list * Debuginfo.t
  | Csequence of expression * expression
  | Cifthenelse of
      expression
      * Debuginfo.t
      * Branch_annotations.t
      * expression
      * Debuginfo.t
      * Branch_annotations.t
      * expression
      * Debuginfo.t
  | Cswitch of
      expression
      * int array
      * (expression * Debuginfo.t * Branch_annotations.t) array
      * Debuginfo.t
  | Ccatch of ccatch_flag * static_handler list * expression
  | Cexit of exit_label * expression list * trap_action list
  | Cinvalid of
      { message : string;
        symbol : symbol
      }

type codegen_option =
  | Reduce_code_size
  | No_CSE
  | Use_linscan_regalloc
  | Use_regalloc of Clflags.Register_allocator.t
  | Use_regalloc_param of string list
  | Cold
  | Assume_zero_alloc of
      { strict : bool;
        never_returns_normally : bool;
        never_raises : bool;
        loc : Location.t
      }
  | Check_zero_alloc of
      { strict : bool;
        loc : Location.t;
        custom_error_msg : string option
      }

type fundecl =
  { fun_name : symbol;
    fun_args : (Backend_var.With_provenance.t * machtype) list;
    fun_body : expression;
    fun_codegen_options : codegen_option list;
    fun_poll : Lambda.poll_attribute;
    fun_dbg : Debuginfo.t;
    fun_fdo_entry_annotation : Fdo_annotation.Entry.t option;
    fun_ret_type : machtype
  }

(** When data items that are less than 64 bits wide occur in blocks, whose
    fields are 64-bits wide, the following rules apply:

    - For int32, the value is sign extended.
    - For float32, the value is zero extended. It is ok to rely on
      zero-initialization of the data section to achieve this. *)
type data_item =
  | Cdefine_symbol of symbol
  | Cint8 of int
  | Cint16 of int
  | Cint32 of nativeint
  | Cint of nativeint
  | Csingle of int32
  | Cdouble of float
  | Cvec128 of vec128_bits
  | Cvec256 of vec256_bits
  | Cvec512 of vec512_bits
  | Csymbol_address of symbol
  | Csymbol_offset of symbol * int
  | Cstring of string
  | Cskip of int
  | Calign of int

type phrase =
  | Cfunction of fundecl
  | Cdata of data_item list

val ccatch :
  Lambda.static_label
  * (Backend_var.With_provenance.t * machtype) list
  * expression
  * expression
  * Debuginfo.t
  * bool ->
  expression

val ctrywith :
  expression
  * trywith_shared_label
  * Backend_var.With_provenance.t
  * (Backend_var.With_provenance.t * machtype) list
  * expression
  * Debuginfo.t ->
  expression

val reset : unit -> unit

(** Either apply the callback to all immediate sub-expressions that can produce
    the final result for the expression and return [true], or do nothing and
    return [false]. Note that the notion of "tail" sub-expression used here does
    not match the one used to trigger tail calls; in particular, try...with
    handlers are considered to be in tail position (because their result become
    the final result for the expression). *)
val iter_shallow_tail : (expression -> unit) -> expression -> bool

(** Apply the transformation to those immediate sub-expressions of an expression
    that are in tail position, using the same definition of "tail" as
    [iter_shallow_tail] *)
val map_shallow_tail : (expression -> expression) -> expression -> expression

(** Apply the transformation to an expression, trying to push it to all inner
    sub-expressions that can produce the final result, by recursively applying
    map_shallow_tail *)
val map_tail : (expression -> expression) -> expression -> expression

(** Apply the callback to each immediate sub-expression. *)
val iter_shallow : (expression -> unit) -> expression -> unit

(** Whether an expression contains constructs that only arise from debugging
    information ([Cphantom_let] and [Cname_for_debugger]). *)
val contains_debug_only_constructs : expression -> bool

val compare_machtype_component : machtype_component -> machtype_component -> int

val equal_machtype_component : machtype_component -> machtype_component -> bool

val equal_exttype : exttype -> exttype -> bool

val equal_static_cast : static_cast -> static_cast -> bool

val equal_reinterpret_cast : reinterpret_cast -> reinterpret_cast -> bool

val equal_float_width : float_width -> float_width -> bool

val equal_float_comparison : float_comparison -> float_comparison -> bool

val equal_memory_chunk : memory_chunk -> memory_chunk -> bool

val equal_integer_comparison : integer_comparison -> integer_comparison -> bool

val caml_flambda2_invalid : string

val is_val : machtype_component -> bool

val is_int : machtype_component -> bool

val is_addr : machtype_component -> bool

val is_exn_handler : ccatch_flag -> bool

val equal_exit_label : exit_label -> exit_label -> bool
