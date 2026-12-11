(******************************************************************************
 *                                  OxCaml                                    *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(** What an OCaml value may be at run time: null, a tagged integer or a pointer
    to a block.

    A {!Class.t} says only which of these a value may be. A {!t} also says which
    tagged integers it may be and what shape its blocks have. *)

(** The possible runtime inhabitants of an OCaml value.

    A [t] is a subset of four pairwise-disjoint classes of words:

    - [tagged_int]: a [2n + 1] integer;
    - [null]: [Val_null];
    - [ooh_block]: a pointer to a well-formed block outside the OCaml heap
      (static data, or an out-of-heap block whose header is not markable);
    - [heap_block]: a pointer to a block managed by the GC, on the heap or in a
      local region, including [Infix_tag] closure pointers.

    The subsets form a lattice ordered by inclusion. Every [t] describes only
    valid OCaml values: words that are not values, such as naked integers and
    raw out-of-heap addresses, have no [t]. *)
module Class : sig
  type t [@@immediate]

  val create :
    may_be_tagged_int:bool ->
    may_be_null:bool ->
    may_be_ooh_block:bool ->
    may_be_heap_block:bool ->
    t

  (** Every class, once each. *)
  val all : t list

  (** {2 Lattice operations} *)

  (** Least upper bound: a value of either class. *)
  val lub : t -> t -> t

  (** Greatest lower bound: a value of both classes. *)
  val glb : t -> t -> t

  (** [le t1 t2] holds if every value of class [t1] is of class [t2]. *)
  val le : t -> t -> bool

  (** {2 Predicates} *)

  val may_be_tagged_int : t -> bool

  val may_be_null : t -> bool

  val may_be_ooh_block : t -> bool

  val may_be_heap_block : t -> bool

  (** Every value of this class is a tagged integer. This holds of the empty
      class. *)
  val is_tagged_int : t -> bool

  (** The GC need not scan or root values of this class:
      [not (may_be_heap_block t)]. *)
  val is_gc_ignorable : t -> bool

  (** {2 Comparison and printing} *)

  val equal : t -> t -> bool

  val compare : t -> t -> int

  val hash : t -> int

  (** Prints the classes in [t] separated by [|], or [bottom] if there are none.
  *)
  val print : Format.formatter -> t -> unit
end

(** Where the blocks of a value may be. *)
module Block_location : sig
  type t =
    | Ooh
    | Heap
    | Ooh_or_heap
end

type 'ints tagged_ints =
  | No_tagged_ints
  | Tagged_ints of 'ints
      (** The ['ints] must describe at least one tagged integer; the empty set
          is [No_tagged_ints]. *)
  | Any_tagged_int

type 'shape blocks =
  | No_blocks
  | Blocks of
      { location : Block_location.t;
        shape : 'shape
      }

(** A class together with what is known about its tagged integers and about the
    shape of its blocks. ['ints] describes a set of tagged integers and ['shape]
    the shape of a block; each intermediate language chooses its own. A language
    in which the shape of a block may be unknown says so in ['shape], for
    example with an [option].

    The type has one field for null, one for tagged integers and one for blocks,
    so that a pattern can name exactly the values it handles. *)
type ('ints, 'shape) t =
  { null : bool;
    tagged_ints : 'ints tagged_ints;
    blocks : 'shape blocks
  }

(** The class, forgetting the integers and the shape. *)
val to_class : (_, _) t -> Class.t

(** The values of a class, with nothing more known about them. [any_block] is
    the shape that every block has. *)
val of_class : any_block:'shape -> Class.t -> (_, 'shape) t

(** The values of [t] that are of the given class. *)
val restrict : ('ints, 'shape) t -> Class.t -> ('ints, 'shape) t

val lub :
  lub_ints:('ints -> 'ints -> 'ints) ->
  lub_shape:('shape -> 'shape -> 'shape) ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t

(** [le t1 t2] holds if every value of [t1] is a value of [t2]. A known set of
    integers is below [Any_tagged_int]. *)
val le :
  le_ints:('ints -> 'ints -> bool) ->
  le_shape:('shape -> 'shape -> bool) ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t ->
  bool

val equal :
  equal_ints:('ints -> 'ints -> bool) ->
  equal_shape:('shape -> 'shape -> bool) ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t ->
  bool

(** The values of both [t1] and [t2]. [glb_ints] returns [None] if no tagged
    integer is in both of its arguments, and [glb_shape] returns [None] if no
    block has both shapes. *)
val glb :
  glb_ints:('ints -> 'ints -> 'ints option) ->
  glb_shape:('shape -> 'shape -> 'shape option) ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t

(** [ints] must map a set with at least one tagged integer to a set with at
    least one tagged integer. *)
val map :
  ints:('ints1 -> 'ints2) ->
  shape:('shape1 -> 'shape2) ->
  ('ints1, 'shape1) t ->
  ('ints2, 'shape2) t
