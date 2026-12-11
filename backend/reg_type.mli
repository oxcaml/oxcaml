[@@@ocaml.warning "+a-40-41-42"]

(** Types of pseudo-registers, as used from instruction selection onwards.

    These types guide register allocation (e.g. [Float] goes in a floating-point
    register) and determine how the GC treats a register that is live across a
    safepoint.

    Registers are marshaled into .cmir-cfg and .cmir-linear files, so the order
    of the constructors is part of those formats. It matches the order of the
    corresponding constructors of [Cmm.machtype_component]. *)

type t =
  | Gc_root
      (** A valid OCaml value that may point into the heap. It is a GC root: the
          GC keeps the addressed block alive and updates the register if the
          block moves. *)
  | Derived_heap_pointer
      (** A pointer into the middle of a heap block, as produced by e.g. array
          indexing. It must never be live across a safepoint: it cannot be given
          to the GC as a root, yet the GC may move the block it points into. *)
  | Bits64  (** A word that never needs rooting, such as an integer. *)
  | Static_block
      (** A pointer to a well-formed OCaml block outside the heap. Ignored by
          the GC. *)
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

(** The type of a register holding a Cmm value of the given type. *)
val of_cmm_component : Cmm.machtype_component -> t

val of_cmm_machtype : Cmm.machtype -> t array

val equal : t -> t -> bool

val compare : t -> t -> int

val to_string : t -> string

val print : Format.formatter -> t -> unit

(** Least upper bound of the types of two registers that are joined into one,
    under this partial order:

    {v
       Derived_heap_pointer
            ^      ^
           /        \
      Gc_root      Out_of_heap_data_pointer
       ^   ^
      /     \
    Bits64  Static_block
    v}

    [Derived_heap_pointer] is above [Gc_root] so that a join of the two is
    treated as a derived pointer into the heap. All other types are comparable
    only with themselves. Joining two types with no common upper bound is a
    fatal error, as is joining [Gc_rootx2] with anything.

    [Bits64] is below [Gc_root] only for the joins that instruction selection
    makes between branches of well-typed Cmm code. There, a [Bits64] that is
    joined with a [Gc_root] holds an OCaml value that the GC can ignore, such as
    a tagged integer, and never an arbitrary integer. *)
val lub_component : t -> t -> t

val is_derived_heap_pointer : t -> bool
