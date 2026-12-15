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

(** A number of bits smaller than that of a machine word. *)
type narrow_int_width =
  | Int32
  | Int16
  | Int8

(** The number of low bits of a machine word that hold a naked integer. *)
type int_width =
  | Int64
  | Narrow of narrow_int_width

val bits_of_narrow_int_width : narrow_int_width -> int

val bits_of_int_width : int_width -> int

(** The type of one word (or one register, for floats and vectors) of a Cmm
    value. *)
type machtype_component =
  | Val of Scannable.Class.t
      (** A valid OCaml value, which is one of the given classes of word: a
          [2n + 1] integer, null, or a pointer to the first field of a block (an
          infix pointer, if it is preceded by an infix header). *)
  | Out_of_heap_data_pointer
      (** A pointer to data outside the OCaml heap that need not be a
          well-formed block, so the GC cannot scan it. A [Val] that the GC can
          ignore may also be used at this type. *)
  | Addr
      (** A pointer that may point into the middle of a heap block, as produced
          by e.g. array indexing. Any [Val] or [Out_of_heap_data_pointer] may
          also be used at this type. *)
  | Naked_int of int_width
      (** An integer that is not an OCaml value: it is not necessarily [2n + 1]
          encoded. It occupies a whole machine word, of which only the low bits
          given by the width are defined. An operation that reads the bits above
          them needs the integer extended to [Int64] first, with [Cextend_int].
          A wider [Naked_int] may be used at a narrower width. *)
  | Code_pointer  (** A pointer to code, outside the heap. *)
  | Float  (** An unboxed double-precision float. *)
  | Float32
  | Vec128
  | Vec256
  | Vec512
  | Mask

(*= These types determine how the word is treated when instruction selection
    assigns it a register (see [Reg_type.of_cmm_component]):
   - A [Val] that may be a heap block is a GC root.  If it is a pointer, the
     GC will not deallocate the addressed block, and will update the register
     if the block moves.
   - A [Val] that cannot be a heap block, an [Out_of_heap_data_pointer], a
     [Naked_int], a [Code_pointer] and the float and vector types are ignored
     by the GC.
   - An [Addr] must never be live across an allocation point or function call.
     It cannot be given as a root to the GC because it does not point after a
     well-formed block header of the kind that the GC needs.  However, the GC
     may move the block pointed into, invalidating the [Addr].
*)

type machtype = machtype_component array

val equal_machtype : machtype -> machtype -> bool

(** Every value: [Lambda.any_value_class]. *)
val any_value_class : Scannable.Class.t

(** Every value that the GC can ignore: [Lambda.gc_ignorable_or_null_class]. *)
val gc_ignorable_value_class : Scannable.Class.t

(** [Lambda.tagged_int_class] *)
val tagged_int_class : Scannable.Class.t

(** Null only. *)
val null_class : Scannable.Class.t

(** Pointers to well-formed blocks outside the heap, such as statically
    allocated ones. *)
val ooh_block_class : Scannable.Class.t

val typ_void : machtype

val machtype_of_scannable_class : Scannable.Class.t -> machtype

(** Whether [Cword_cast] can give a word this type: a whole-word [Naked_int], or
    a type of word that the GC ignores, which is a [Val] that cannot be a heap
    block, an [Out_of_heap_data_pointer] or a [Code_pointer]. *)
val is_cast_target : machtype_component -> bool

(** [machtype_of_scannable_class any_value_class] *)
val typ_val : machtype

val typ_tagged_int : machtype

(** A pointer to a statically allocated block. *)
val typ_static_block : machtype

val typ_addr : machtype

val typ_naked_int : machtype

val typ_code_pointer : machtype

val typ_out_of_heap_data_pointer : machtype

val typ_float : machtype

val typ_float32 : machtype

val typ_vec128 : machtype

val typ_vec256 : machtype

val typ_vec512 : machtype

val typ_mask : machtype

val typ_int128 : machtype

(** The machine word [2n + 1] that represents the OCaml integer [n]. *)
val encode_tagged_int : int -> nativeint

(** The least upper bound of two [machtype_component]s: the type of a word that
    may have come from either of two code paths. The order is

    {v
               Addr
              ^    ^
             /      \
      Val (may be   Out_of_heap_data_pointer
      heap block)     ^
             ^       /
              \     /
          Val (GC-ignorable)
    v}

    with [Val]s ordered by inclusion of their classes, and [Naked_int]s with the
    narrower above the wider. All other [machtype_component]s are comparable
    only with themselves.

    A join of a [Val] that may be a heap block with an
    [Out_of_heap_data_pointer] is an [Addr], which must not be live across a
    safepoint: the GC can neither ignore a heap pointer nor scan a pointer that
    does not follow a block header.

    [None] if the two have no upper bound. *)
val lub_component_opt :
  machtype_component -> machtype_component -> machtype_component option

(** [ge_component c1 c2] is whether [c1] is greater than or equal to [c2] under
    the order of [lub_component_opt]. *)
val ge_component : machtype_component -> machtype_component -> bool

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
         arguments: a [Val] base and a [Naked_int] byte offset. The addition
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
  | Thirtytwo  (** A 32-bit naked integer *)
  | Sixtyfour  (** A 64-bit naked integer *)
  | Word_val of Scannable.Class.t
      (** An OCaml value. The class describes the values that the atomic
          location can hold, and so the result of an [Exchange] or
          [Compare_exchange]. *)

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

(** For an integer chunk narrower than a word: the width of the integer that a
    load of the chunk returns, and how the chunk says to extend it to a word.
    [None] for every other chunk, including the single-precision float.

    The chunk does not define the bits of the result above that width: the
    [Cextend_int] that reads the result does. The signedness of the chunk is
    what [Cmm_helpers.load] gives that [Cextend_int] to begin with; the helpers
    that simplify an extension can change it, and instruction selection then
    gives the load the chunk of its extension. *)
val extension_of_memory_chunk :
  memory_chunk -> (narrow_int_width * Scalar.Signedness.t) option

(** The integer chunk of the given width that extends in the given way. It is
    the inverse of [extension_of_memory_chunk]. *)
val memory_chunk_of_extension :
  narrow_int_width -> Scalar.Signedness.t -> memory_chunk

(** The type of the result of a load, or of the value stored. For an integer
    chunk narrower than a word it is the [Naked_int] of that width, whether the
    chunk is signed or not: the result of the load is extended with
    [Cextend_int]. *)
val machtype_of_memory_chunk : memory_chunk -> machtype

(* These casts compile to a single move instruction. If the operands are
   assigned the same physical register, the move will be omitted entirely. *)
type reinterpret_cast =
  | Int64_of_value
  | Int64_of_pointer
  | Value_of_int64
    (* For the builtin [caml_native_pointer_to_value]. The result is a [Val] of
       every class, in a register that the GC scans: it can be a pointer to a
       block in a local region, for example. The argument is an integer, which
       the GC does not see, and the conversion can be evaluated later than where
       it is written. So the argument must be a word that the GC does not move.
       Unlike this operation, a [Cword_cast] never gives a type that the GC
       scans. *)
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

(* These casts may require a particular value-preserving operation, e.g.
   truncating a float to an int. *)
type static_cast =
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
        returns : bool (* [true] is the conservative default. *)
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
  | Caddv (* pointer addition that produces a [Val] (well-formed Caml value) *)
  | Cadda
    (* Pointer addition that does not produce a [Val]. The sum of an
       [Out_of_heap_data_pointer], or of a [Val] that the GC can ignore, and an
       offset is an [Out_of_heap_data_pointer]; any other sum is an [Addr]
       (derived heap pointer). *)
  | Cnegf of float_width
  | Cabsf of float_width
  | Caddf of float_width
  | Csubf of float_width
  | Cmulf of float_width
  | Cdivf of float_width
  | Cpackf32
  | Creinterpret_cast of reinterpret_cast
  | Cstatic_cast of static_cast
  | Cextend_int of
      { from : narrow_int_width;
        signedness : Scalar.Signedness.t
      }
      (** Extends a [Naked_int (Narrow from)] to a [Naked_int Int64], filling
          the bits above the width with the sign bit if [Signed] and with zeros
          if [Unsigned]. *)
  | Cword_cast of machtype_component
      (** Gives a word a different type, without changing its bits. The types
          that occupy a word of an integer register are [Val],
          [Out_of_heap_data_pointer], [Addr], [Code_pointer] and [Naked_int].
          Any of them can be cast to [Naked_int]. A [Naked_int] can be cast to
          those of them that the GC ignores (see [is_cast_target]): an
          [Out_of_heap_data_pointer], a [Code_pointer], and a [Val] that cannot
          be a heap block. Here [Naked_int] is [Naked_int Int64]: a [Naked_int]
          narrower than a word is neither the argument nor the result of a cast.
          It is extended, with [Cextend_int].

          No [Cword_cast] gives a word a type that may point into the heap. A
          [Val] that may be a heap block has that type from the operation that
          produces it, such as a load of a value, a call, an allocation or a
          [Creinterpret_cast Value_of_int64], and the GC tracks it from there;
          an [Addr] comes from the value that it is derived from. So a
          [Cword_cast] never decides from where the GC sees a word: like
          arithmetic, it can be evaluated later than where it is written, or
          more than once.

          If the result is in a register of its own, the register has the type
          that the cast gives it (see [Reg_type.of_cmm_component]), which is one
          that the GC ignores. The cast then takes a move if its argument is in
          a register of another type. Often it takes none: see
          [Select_utils.erase_word_types] for where an operation reads the
          argument of the cast, or writes its result into the register of the
          cast.

          The GC never updates a [Naked_int]. The cast of a heap pointer to a
          [Naked_int] does not say when the bits are read: an operation that
          only reads the result reads the pointer itself, which can be after a
          safepoint that follows the cast, and CSE can reuse an earlier load of
          the same immutable field. So if the GC can move the block, the result
          is good only for what a move preserves: whether the word is a tagged
          integer, and whether it is null. Two pointers are compared as
          pointers: [Ccmpi] takes two values, and not an integer and a pointer.
          A result that is bound to a variable must not be compared with the
          result of another such cast. This is as for a pointer that is loaded
          with [Word_int]. *)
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
  | Cconst_int of int * Debuginfo.t  (** A [Naked_int] *)
  | Cconst_natint of nativeint * Debuginfo.t  (** A [Naked_int] *)
  | Cconst_tagged_int of int * Debuginfo.t
      (** The OCaml integer [n], a [Val] represented as [2n + 1] *)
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

val string_of_machtype_component : machtype_component -> string

val equal_machtype_component : machtype_component -> machtype_component -> bool

val equal_exttype : exttype -> exttype -> bool

val equal_static_cast : static_cast -> static_cast -> bool

val equal_reinterpret_cast : reinterpret_cast -> reinterpret_cast -> bool

val equal_float_width : float_width -> float_width -> bool

val equal_float_comparison : float_comparison -> float_comparison -> bool

val equal_memory_chunk : memory_chunk -> memory_chunk -> bool

val equal_integer_comparison : integer_comparison -> integer_comparison -> bool

val caml_flambda2_invalid : string

val is_exn_handler : ccatch_flag -> bool

val equal_exit_label : exit_label -> exit_label -> bool
