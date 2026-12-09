[@@@ocaml.warning "+a-40-41-42"]

(** Types of pseudo-registers, as used from instruction selection onwards.

    These types guide register allocation (e.g. [Float] goes in a floating-point
    register) and determine how the GC treats a register that is live across a
    safepoint.

    Registers are marshaled into .cmir-cfg and .cmir-linear files, so the order
    of the constructors is part of those formats. *)

type t =
  | Gc_root
      (** A valid OCaml value that may point into the heap. It is a GC root: the
          GC keeps the addressed block alive and updates the register if the
          block moves. *)
  | Derived_heap_pointer
      (** A pointer into the middle of a heap block, as produced by e.g. array
          indexing. It must never be live across a safepoint: it cannot be given
          to the GC as a root, yet the GC may move the block it points into. *)
  | Bits64
      (** A word that never needs rooting and is never a pointer to a block: an
          integer, which may be an OCaml value, or null. *)
  | Out_of_heap_val
      (** A valid OCaml value that cannot point into the heap, but may point to
          a well-formed block outside it. It may also be an integer or null.
          Ignored by the GC. *)
  | Code_pointer  (** A pointer to code. Ignored by the GC. *)
  | Out_of_heap_data_pointer
      (** A pointer to data outside the heap that the GC cannot necessarily
          scan. Ignored by the GC. *)
  | Float
  | Vec128
  | Vec256
  | Vec512
  | Mask
  | Float32
  | Gc_rootx2
      (** Two [Gc_root]s held in one 128-bit register or stack slot. Only the
          vectorizer creates registers of this type. *)

(** The type of a register holding a Cmm value of the given type. A [Val] is a
    [Gc_root] if it may be a heap block, else an [Out_of_heap_val] if it may be
    a block outside the heap, else [Bits64].

    This preserves joins: [of_cmm_component (Cmm.lub_component c1 c2)] is
    [lub_component (of_cmm_component c1) (of_cmm_component c2)] whenever
    [Cmm.lub_component c1 c2] is defined. *)
val of_cmm_component : Cmm.type_component -> t

val of_cmm_typ : Cmm.typ -> t array

val equal : t -> t -> bool

val compare : t -> t -> int

val to_string : t -> string

val print : Format.formatter -> t -> unit

(** Least upper bound of the types of two registers that are joined into one,
    under this partial order:

    {v
            Derived_heap_pointer
               ^            ^
              /              \
         Gc_root        Out_of_heap_data_pointer
              ^              ^
               \            /
               Out_of_heap_val
                     ^
                     |
                   Bits64
    v}

    A join of [Gc_root] and [Out_of_heap_data_pointer] is a
    [Derived_heap_pointer]: the GC can neither ignore a heap pointer nor scan a
    pointer that does not follow a block header. All other types are comparable
    only with themselves, and joining two incomparable types is a fatal error,
    as is joining [Gc_rootx2] with anything. *)
val lub_component : t -> t -> t

val is_derived_heap_pointer : t -> bool
