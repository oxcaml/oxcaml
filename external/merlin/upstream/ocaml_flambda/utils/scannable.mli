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

    The module is named after the layout [scannable]: it describes the values of
    the types of that layout, which are the words that the GC can scan.

    A {!Class.t} says only which of these a value may be. A {!t} also says which
    tagged integers it may be and what shape its blocks have. *)

(** The possible runtime inhabitants of an OCaml value.

    A [t] is a subset of four pairwise-disjoint sets of words:

    - the tagged integers: a [2n + 1] integer;
    - null: [Val_null];
    - the blocks that the GC does not manage: a pointer to a well-formed block
      such as static data or a block that foreign code allocated. A block in a
      local region is not one of these;
    - the blocks that the GC manages: a pointer to a block on the heap or in a
      local region, including [Infix_tag] closure pointers.

    [create] has one flag for each of the four sets, and [print] calls them
    [tagged_int], [null], [ooh_block] and [heap_block]. In every name of this
    module, [ooh] (short for "out of heap") means a block that the GC does not
    manage, and [heap] means a block that the GC manages.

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

  (** The class with no value: the least element of the lattice. *)
  val bottom : t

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

  (** The class has blocks that the GC does not manage. *)
  val may_be_ooh_block : t -> bool

  (** The class has blocks that the GC manages. A block in a local region is one
      of them, although it is not on the heap. *)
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

  (** Prints the names of the sets of words in [t] separated by [|], or [bottom]
      if [t] is empty. *)
  val print : Format.formatter -> t -> unit
end

(** Whether the GC manages the blocks of a value. *)
module Block_location : sig
  type t =
    | Ooh  (** Only blocks that the GC does not manage. *)
    | Heap
        (** Only blocks that the GC manages: on the heap or in a local region.
        *)
    | Ooh_or_heap
end

type 'ints tagged_ints =
  | No_tagged_ints
  | Tagged_ints of 'ints
      (** The ['ints] must describe at least one tagged integer; the empty set
          is [No_tagged_ints]. An ['ints] that describes every tagged integer is
          still below [Any_tagged_int]: see [le]. *)
  | Any_tagged_int

type 'shape blocks =
  | No_blocks
  | Blocks of
      { location : Block_location.t;
        shape : 'shape
      }
      (** The ['shape] must not be empty by its own constructors: a variant
          shape, for example, has at least one tag. No blocks is [No_blocks].
          What the fields of a block may hold is not looked at, so a ['shape]
          can still admit no block, and a description with [Blocks] can then
          have no value that is a block. *)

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

(** A description that has every value of [t1] and of [t2]. It can have other
    values too: the locations and the shapes of blocks are joined separately, so
    [Ooh] blocks of one shape and [Heap] blocks of another give [Ooh_or_heap]
    blocks of the joined shape.

    [lub_ints] must return a set that has every integer of its two arguments,
    and [lub_shape] a shape that every block of either shape has. If both return
    the least upper bound of their arguments in the orders of [le_ints] and
    [le_shape], the result is the least upper bound of [t1] and [t2] in the
    order of [le]. *)
val lub :
  lub_ints:('ints -> 'ints -> 'ints) ->
  lub_shape:('shape -> 'shape -> 'shape) ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t

(** A description that has every value that is in both [t1] and [t2].

    [glb_ints] must return [None] only if no tagged integer is in both of its
    arguments, and otherwise a set that has every integer that is in both.
    [glb_shape] must return [None] only if no block has both shapes, and
    otherwise a shape that every such block has. Where one of them returns
    [None], the result has no tagged integer, or no block.

    If both return the greatest lower bound of their arguments in the orders of
    [le_ints] and [le_shape], and [None] if nothing is below both, the result is
    the greatest lower bound of [t1] and [t2] in the order of [le]. *)
val glb :
  glb_ints:('ints -> 'ints -> 'ints option) ->
  glb_shape:('shape -> 'shape -> 'shape option) ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t ->
  ('ints, 'shape) t

(** The order on descriptions. It compares null, the tagged integers and the
    blocks separately: two [Tagged_ints] with [le_ints], and two [Blocks] by
    their locations and, with [le_shape], by their shapes.

    [le_ints i1 i2] must hold only if every integer of [i1] is in [i2], and
    [le_shape s1 s2] only if every block of shape [s1] has shape [s2]. Then
    every value of [t1] is a value of [t2] if [le t1 t2] holds.

    The converse need not hold. [le_ints] and [le_shape] may put two
    descriptions of the same values in a strict order. And whatever [le_ints]
    is, a [Tagged_ints] is strictly below [Any_tagged_int], also when its
    ['ints] describes every tagged integer. *)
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

(** [ints] must map a set with at least one tagged integer to a set with at
    least one tagged integer, and [shape] must map a shape that [Blocks] allows
    to a shape that [Blocks] allows. *)
val map :
  ints:('ints1 -> 'ints2) ->
  shape:('shape1 -> 'shape2) ->
  ('ints1, 'shape1) t ->
  ('ints2, 'shape2) t
