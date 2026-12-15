[@@@ocaml.warning "+a-40-41-42"]

(** Types of registers ([Reg.t]), as used from instruction selection onward.

    These types guide register allocation (e.g. [Float] goes in a floating-point
    register) and determine how the GC treats a register that is live across a
    safepoint. *)

type t =
  | Gc_root
      (** A valid OCaml value that may point into the heap. It is a GC root: the
          GC keeps the addressed block alive and updates the register if the
          block moves. *)
  | Derived_heap_pointer
      (** A word that may be a pointer into the middle of a heap block, as
          produced by e.g. array indexing. It must never be live across a
          safepoint: it cannot be given to the GC as a root, yet the GC may move
          the block it points into. It is also the type of a join with an
          [Out_of_heap_data_pointer] (see [lub_component]), so the word need not
          point into the heap. *)
  | Bits64
      (** A 64-bit word that the GC ignores: the register is not recorded as a
          root. A pseudo-register of this type holds a word that the GC must not
          update: an integer, which may be an OCaml value, null, or the bits of
          a pointer after a cast to [Naked_int] (see [Cmm.Cword_cast]). Outside
          the LLVM backend, it is also the type of the register that
          [Proc.phys_reg] gives for a hardware integer register, for every type
          that such a register holds. That type says nothing about what the
          hardware register holds: it can hold a [Gc_root] argument or result of
          a call, so no safepoint may come between a call and the moves to or
          from those registers. *)
  | Out_of_heap_val
      (** A valid OCaml value that cannot point into the heap, but may point to
          a well-formed block outside it. It may also be an integer or null.
          Ignored by the GC. *)
  | Code_pointer  (** A pointer to code. Ignored by the GC. *)
  | Out_of_heap_data_pointer
      (** A pointer to data outside the heap that the GC cannot necessarily
          scan. Ignored by the GC. *)
  | Float  (** An unboxed float. Ignored by the GC. *)
  | Vec128  (** An unboxed 128-bit vector. Ignored by the GC. *)
  | Vec256  (** An unboxed 256-bit vector. Ignored by the GC. *)
  | Vec512  (** An unboxed 512-bit vector. Ignored by the GC. *)
  | Mask  (** An unboxed vector mask. Ignored by the GC. *)
  | Float32  (** An unboxed 32-bit float. Ignored by the GC. *)
  | Gc_rootx2
      (** Two [Gc_root]s held in one 128-bit register or stack slot. The
          vectorizer introduces this type when it packs two roots. *)

(** The type of a register holding a Cmm value of the given type. A [Val] is a
    [Gc_root] if it may be a heap block, else an [Out_of_heap_val] if it may be
    a block outside the heap, else [Bits64].

    This preserves joins: whenever [Cmm.lub_component_opt c1 c2] is [Some c],
    [of_cmm_component c] is
    [lub_component (of_cmm_component c1) (of_cmm_component c2)]. *)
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
    only with themselves. Joining two types with no common upper bound is a
    fatal error, as is joining [Gc_rootx2] with anything.

    A join can give a [Gc_root] from a [Bits64]. This is sound only under a
    precondition that [lub_component] cannot check: whenever a [Bits64] input
    contributes to a [Gc_root] result, the word it holds must be one that the GC
    can scan, that is, an OCaml value that is not a pointer into the heap, and
    never an arbitrary integer. Whoever produces the joined values guarantees
    this; for instruction selection, it is the code that generates the Cmm. *)
val lub_component : t -> t -> t

val is_derived_heap_pointer : t -> bool
