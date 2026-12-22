(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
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

(* Persistent vectors, which implement Lean's arrays.

   Lean updates an array in place when its reference count shows that nothing
   else refers to it, and copies it otherwise. There are no reference counts
   here, so there is no way to tell that an array will not be used again. An
   array is therefore never updated in place. Instead it is a tree, as in
   Clojure's persistent vectors. An update creates a new array that shares all
   of its blocks with the old one except those on the path from the root to the
   element. Reading or updating an element costs time proportional to the depth
   of the tree, which is the base-32 logarithm of the size.

   The elements are stored in leaves of [width] elements each, where [width] is
   [2^L.bits], except for the last elements, which are in the tail. The tail is
   a leaf of 1 to [width] elements, or of none if the array is empty. The full
   leaves hang from a tree of inner nodes with up to 32 children each, and are
   all at the same depth. Leaf number [n], counting from 0, contains the
   elements from index [n * width] onwards. It is found from the root by taking
   the bits of [n] five at a time, starting from the most significant.

   Every block has exactly the fields that it needs, and no block is written
   once it is part of an array that the program can use. An array therefore
   reaches its own elements and nothing else. An element that was replaced or
   removed is collected once the arrays that still contain it have been
   collected. Several domains may use an array at the same time, because no
   field is ever written. *)

(* An inner node, which is a [node array], or a leaf. The depth determines
   which. *)
type node : value mod non_float

type 'leaf t =
  { mark : Lean_mark.t; [@warning "-unused-field"]
        (* The first field, where [Lean_block.classify] looks for it. *)
    size : int;
    shift : int;
        (* Five times the depth of the tree below the root. If [shift] is 0, the
           children of the root are leaves. *)
    root : node array;
        (* The root of the tree that contains the leaves other than the tail. It
           has at least two children unless [shift] is 0, in which case it may
           have none. *)
    tail : 'leaf
  }

let[@inline] size t = t.size

(* An inner node has up to [node_width] children. The child on the path to a
   leaf is selected by [node_bits] bits of the number of the leaf. *)
let node_bits = 5

let node_width = 1 lsl node_bits

let node_mask = node_width - 1

external of_children : node array -> node @@ portable = "%identity"

external children : node -> node array @@ portable = "%identity"

module type Leaf = sig
  @@ portable

  type t

  type element

  val bits : int

  val mark : Lean_mark.t

  val empty : unit -> t

  val length : t -> int

  val unsafe_get : t -> int -> element

  val create : int -> t

  val make : int -> element -> t

  val sub : t -> int -> int -> t

  val snoc : t -> element -> t

  val unsafe_set : t -> int -> element -> unit

  val blit : t -> int -> t -> int -> int -> unit
end

module type S = sig
  @@ portable

  type leaf

  type element

  type nonrec t = leaf t

  val empty : unit -> t

  val make : int -> element -> t

  val init : int -> (int -> element) -> t

  val get : t -> int -> element

  val set : t -> int -> element -> t

  val swap : t -> int -> int -> t

  val push : t -> element -> t

  val pop : t -> t

  val truncate : t -> int -> t

  val of_buffer : leaf -> t

  val to_buffer : t -> leaf

  val sub : t -> pos:int -> len:int -> leaf

  val write : t -> pos:int -> leaf -> t

  val iter_leaves : t -> (leaf -> unit) -> unit

  val compare_leaves : t -> t -> (leaf -> leaf -> len:int -> int) -> int
end

module Make (L : Leaf) = struct
  type leaf = L.t

  type element = L.element

  type nonrec t = L.t t

  external of_leaf : L.t -> node @@ portable = "%identity"

  external to_leaf : node -> L.t @@ portable = "%identity"

  let width = 1 lsl L.bits

  let mask = width - 1

  let[@inline] vector ~size ~shift ~root ~tail : t =
    { mark = L.mark; size; shift; root; tail }

  let empty () = vector ~size:0 ~shift:0 ~root:[||] ~tail:(L.empty ())

  (* The index of the first element of the tail of an array of this size. *)
  let[@inline] tail_offset size =
    if size <= width then 0 else (size - 1) land lnot mask

  (* The leaf of the tree that contains the element at [index]. *)
  let[@inline] tree_leaf (t : t) index =
    let number = index lsr L.bits in
    let rec find node shift =
      let child = Array.unsafe_get node ((number lsr shift) land node_mask) in
      if shift = 0
      then to_leaf child
      else find (children child) (shift - node_bits)
    in
    find t.root t.shift

  (* The leaf that contains the element at [index], which must be less than the
     size. The element is at position [index land mask] in that leaf. This is
     also true of the tail, since the tail starts at a multiple of [width]. *)
  let[@inline] leaf_at (t : t) index =
    if index >= tail_offset t.size then t.tail else tree_leaf t index

  (* [index] must be at least 0 and less than the size. *)
  let[@inline] get (t : t) index =
    L.unsafe_get (leaf_at t index) (index land mask)

  (* A copy of [node], whose children are [shift / node_bits] levels above the
     leaves, with [leaf] as leaf number [number]. *)
  let rec with_leaf node shift number leaf =
    let slot = (number lsr shift) land node_mask in
    let child =
      if shift = 0
      then of_leaf leaf
      else
        of_children
          (with_leaf
             (children (Array.unsafe_get node slot))
             (shift - node_bits) number leaf)
    in
    let copy = Array.copy node in
    Array.unsafe_set copy slot child;
    copy

  (* [t] with [leaf] in place of the leaf that contains the element at
     [index]. *)
  let replace_leaf (t : t) index leaf =
    if index >= tail_offset t.size
    then vector ~size:t.size ~shift:t.shift ~root:t.root ~tail:leaf
    else
      vector ~size:t.size ~shift:t.shift
        ~root:(with_leaf t.root t.shift (index lsr L.bits) leaf)
        ~tail:t.tail

  (* A copy of the leaf that contains the element at [index], with that element
     replaced by [value]. *)
  let[@inline] updated_leaf (t : t) index value =
    let leaf = leaf_at t index in
    let copy = L.sub leaf 0 (L.length leaf) in
    L.unsafe_set copy (index land mask) value;
    copy

  (* [index] must be at least 0 and less than the size. *)
  let set (t : t) index value =
    replace_leaf t index (updated_leaf t index value)

  (* As [with_leaf], for two leaves with different numbers. The nodes above both
     leaves are copied only once. *)
  let rec with_two_leaves node shift number leaf number' leaf' =
    let slot = (number lsr shift) land node_mask in
    let slot' = (number' lsr shift) land node_mask in
    let copy = Array.copy node in
    if shift = 0
    then (
      Array.unsafe_set copy slot (of_leaf leaf);
      Array.unsafe_set copy slot' (of_leaf leaf'))
    else if slot = slot'
    then
      Array.unsafe_set copy slot
        (of_children
           (with_two_leaves
              (children (Array.unsafe_get node slot))
              (shift - node_bits) number leaf number' leaf'))
    else (
      Array.unsafe_set copy slot
        (of_children
           (with_leaf
              (children (Array.unsafe_get node slot))
              (shift - node_bits) number leaf));
      Array.unsafe_set copy slot'
        (of_children
           (with_leaf
              (children (Array.unsafe_get node slot'))
              (shift - node_bits) number' leaf')));
    copy

  (* [i] and [j] must be at least 0 and less than the size. *)
  let swap (t : t) i j =
    if i = j
    then t
    else
      let x = get t i and y = get t j in
      if i lsr L.bits = j lsr L.bits
      then (
        (* Both elements are in the same leaf. *)
        let leaf = updated_leaf t i y in
        L.unsafe_set leaf (j land mask) x;
        replace_leaf t i leaf)
      else if Int.max i j >= tail_offset t.size
      then
        (* One of the elements is in the tail, which has no nodes above it to
           copy. *)
        set (set t i y) j x
      else
        vector ~size:t.size ~shift:t.shift
          ~root:
            (with_two_leaves t.root t.shift (i lsr L.bits) (updated_leaf t i y)
               (j lsr L.bits) (updated_leaf t j x))
          ~tail:t.tail

  (* A node whose children are [shift / node_bits] levels above the leaves, and
     below which there is a single leaf. *)
  let rec path shift leaf =
    if shift = 0
    then [| of_leaf leaf |]
    else [| of_children (path (shift - node_bits) leaf) |]

  (* A copy of [node] with [leaf] added as leaf number [number]. [node] must
     contain every leaf before that one, and not that leaf itself. *)
  let rec with_new_leaf node shift number leaf =
    let slot = (number lsr shift) land node_mask in
    if shift = 0
    then Array.append node [| of_leaf leaf |]
    else if slot = Array.length node
    then Array.append node [| of_children (path (shift - node_bits) leaf) |]
    else
      let child =
        with_new_leaf
          (children (Array.unsafe_get node slot))
          (shift - node_bits) number leaf
      in
      let copy = Array.copy node in
      Array.unsafe_set copy slot (of_children child);
      copy

  (* The array of [size] elements consisting of the elements of [t] followed by
     those of [tail]. The tail of [t] must be full, and [tail] must not be
     empty. *)
  let with_new_tail (t : t) ~size tail =
    (* The number of leaves in the tree. *)
    let number = tail_offset t.size lsr L.bits in
    if number = node_width lsl t.shift
    then
      (* The tree is full: it becomes the first child of a new root. *)
      vector ~size ~shift:(t.shift + node_bits)
        ~root:[| of_children t.root; of_children (path t.shift t.tail) |]
        ~tail
    else
      vector ~size ~shift:t.shift
        ~root:(with_new_leaf t.root t.shift number t.tail)
        ~tail

  let push (t : t) value =
    let count = L.length t.tail in
    if count < width
    then
      vector ~size:(t.size + 1) ~shift:t.shift ~root:t.root
        ~tail:(L.snoc t.tail value)
    else with_new_tail t ~size:(t.size + 1) (L.make 1 value)

  (* A copy of [node] without its last leaf. An inner node that would be left
     with no children is removed. *)
  let rec without_last_leaf node shift =
    let last = Array.length node - 1 in
    if shift = 0
    then Array.sub node 0 last
    else
      let child =
        without_last_leaf
          (children (Array.unsafe_get node last))
          (shift - node_bits)
      in
      if Array.length child = 0
      then Array.sub node 0 last
      else
        let copy = Array.copy node in
        Array.unsafe_set copy last (of_children child);
        copy

  (* The array must not be empty. *)
  let pop (t : t) =
    let count = L.length t.tail in
    let size = t.size - 1 in
    if count > 1 || size = 0
    then
      vector ~size ~shift:t.shift ~root:t.root
        ~tail:(L.sub t.tail 0 (count - 1))
    else
      (* The last leaf of the tree becomes the tail. *)
      let tail = tree_leaf t (size - 1) in
      let root = without_last_leaf t.root t.shift in
      if t.shift > 0 && Array.length root = 1
      then
        vector ~size ~shift:(t.shift - node_bits)
          ~root:(children (Array.unsafe_get root 0))
          ~tail
      else vector ~size ~shift:t.shift ~root ~tail

  (* A copy of [node] that keeps only its first [leaves] leaves. [leaves] must
     be at least 1. *)
  let rec first_leaves node shift leaves =
    (* The number of children kept whole, and the number of leaves kept from the
       next child. *)
    let whole = leaves lsr shift in
    let rest = leaves land ((1 lsl shift) - 1) in
    if rest = 0
    then Array.sub node 0 whole
    else
      let copy = Array.sub node 0 (whole + 1) in
      Array.unsafe_set copy whole
        (of_children
           (first_leaves
              (children (Array.unsafe_get node whole))
              (shift - node_bits) rest));
      copy

  (* [size] must be between 0 and the size of [t] inclusive. *)
  let truncate (t : t) size =
    if size = t.size
    then t
    else
      let offset = tail_offset size in
      (* The leaf that contains the last element becomes the tail. *)
      let tail =
        if size = 0
        then L.empty ()
        else L.sub (leaf_at t (size - 1)) 0 (size - offset)
      in
      let leaves = offset lsr L.bits in
      if leaves = tail_offset t.size lsr L.bits
      then vector ~size ~shift:t.shift ~root:t.root ~tail
      else if leaves = 0
      then vector ~size ~shift:0 ~root:[||] ~tail
      else
        (* A root with only one child is replaced by that child. *)
        let rec lower root shift =
          if shift > 0 && Array.length root = 1
          then lower (children (Array.unsafe_get root 0)) (shift - node_bits)
          else vector ~size ~shift ~root ~tail
        in
        lower (first_leaves t.root t.shift leaves) t.shift

  (* The root of a tree over [nodes], which are [shift / node_bits] levels above
     the leaves, together with its shift. *)
  let rec root_over nodes shift =
    let count = Array.length nodes in
    if count <= node_width
    then nodes, shift
    else
      let parents =
        Array.init
          ((count + node_mask) / node_width)
          (fun n ->
            of_children
              (Array.sub nodes (node_width * n)
                 (Int.min node_width (count - (node_width * n)))))
      in
      root_over parents (shift + node_bits)

  (* The array of [size] elements whose leaves are created by [leaf], in order.
     [leaf ~pos ~len] returns the leaf for the [len] elements starting at
     [pos]. *)
  let build size ~leaf =
    let offset = tail_offset size in
    let leaves =
      Array.init (offset lsr L.bits) (fun n ->
          of_leaf (leaf ~pos:(n lsl L.bits) ~len:width))
    in
    let tail = leaf ~pos:offset ~len:(size - offset) in
    let root, shift = root_over leaves 0 in
    vector ~size ~shift ~root ~tail

  (* All the full leaves are the same block, which is harmless since leaves are
     never written. *)
  let make size value =
    let full = L.make (Int.min size width) value in
    build size ~leaf:(fun ~pos:_ ~len ->
        if len = L.length full then full else L.make len value)

  let init size f =
    build size ~leaf:(fun ~pos ~len ->
        if len = 0
        then L.empty ()
        else
          let leaf = L.make len (f pos) in
          for i = 1 to len - 1 do
            L.unsafe_set leaf i (f (pos + i))
          done;
          leaf)

  let of_buffer buffer =
    let size = L.length buffer in
    if size <= width
    then vector ~size ~shift:0 ~root:[||] ~tail:buffer
    else build size ~leaf:(fun ~pos ~len -> L.sub buffer pos len)

  let iter_leaves (t : t) f =
    let rec iter node shift =
      if shift = 0
      then Array.iter (fun child -> f (to_leaf child)) node
      else
        Array.iter (fun child -> iter (children child) (shift - node_bits)) node
    in
    iter t.root t.shift;
    f t.tail

  (* The leaves of two arrays start at the same indices. If one of two such
     leaves is shorter than the other, it is the tail of its array, so that
     array ends there. *)
  let compare_leaves (a : t) (b : t) compare =
    let common = Int.min a.size b.size in
    let rec from pos =
      if pos >= common
      then 0
      else
        let leaf = leaf_at a pos and leaf' = leaf_at b pos in
        let len = Int.min (L.length leaf) (L.length leaf') in
        let order = compare leaf leaf' ~len in
        if order <> 0 then order else from (pos + len)
    in
    from 0

  let to_buffer (t : t) =
    let buffer = L.create t.size in
    let pos = ref 0 in
    iter_leaves t (fun leaf ->
        let count = L.length leaf in
        L.blit leaf 0 buffer !pos count;
        pos := !pos + count);
    buffer

  let sub (t : t) ~pos ~len =
    let buffer = L.create len in
    let rec copy copied =
      if copied < len
      then (
        let index = pos + copied in
        let leaf = leaf_at t index in
        let start = index land mask in
        let count = Int.min (len - copied) (L.length leaf - start) in
        L.blit leaf start buffer copied count;
        copy (copied + count))
    in
    copy 0;
    buffer

  let write (t : t) ~pos buffer =
    let len = L.length buffer in
    (* [t] already contains the elements of the buffer before [written]. *)
    let rec write (t : t) written =
      if written = len
      then t
      else
        let index = pos + written in
        let left = len - written in
        if index < t.size
        then (
          let leaf = leaf_at t index in
          let start = index land mask in
          let count = Int.min left (L.length leaf - start) in
          let copy = L.sub leaf 0 (L.length leaf) in
          L.blit buffer written copy start count;
          write (replace_leaf t index copy) (written + count))
        else
          let held = L.length t.tail in
          if held < width
          then (
            let count = Int.min left (width - held) in
            let tail = L.create (held + count) in
            L.blit t.tail 0 tail 0 held;
            L.blit buffer written tail held count;
            write
              (vector ~size:(t.size + count) ~shift:t.shift ~root:t.root ~tail)
              (written + count))
          else
            let count = Int.min left width in
            write
              (with_new_tail t ~size:(t.size + count)
                 (L.sub buffer written count))
              (written + count)
    in
    write t 0
end
