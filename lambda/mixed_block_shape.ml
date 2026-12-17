(******************************************************************************
 *                                  OxCaml                                    *
 *                        Xavier Clerc, Jane Street                           *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

type path = int list

module Singleton_mixed_block_element = struct
  type 'a t =
    | Value of Lambda.value_kind
    | Float_boxed of 'a
    | Float64
    | Float32
    | Bits8
    | Bits16
    | Bits32
    | Bits64
    | Vec128
    | Vec256
    | Vec512
    | Mask
    | Word
    | Untagged_immediate

  let print print_locality ppf t =
    match t with
    | Value vk ->
      Format.fprintf ppf "@[<hov 1>(Value %a)@]" Printlambda.value_kind vk
    | Float_boxed locality ->
      Format.fprintf ppf "@[<hov 1>(Float_boxed %a)@]" print_locality locality
    | Float64 -> Format.fprintf ppf "Float64"
    | Float32 -> Format.fprintf ppf "Float32"
    | Bits8 -> Format.fprintf ppf "Bits8"
    | Bits16 -> Format.fprintf ppf "Bits16"
    | Bits32 -> Format.fprintf ppf "Bits32"
    | Bits64 -> Format.fprintf ppf "Bits64"
    | Vec128 -> Format.fprintf ppf "Vec128"
    | Vec256 -> Format.fprintf ppf "Vec256"
    | Vec512 -> Format.fprintf ppf "Vec512"
    | Mask -> Format.fprintf ppf "Mask"
    | Word -> Format.fprintf ppf "Word"
    | Untagged_immediate -> Format.fprintf ppf "Untagged_immediate"
end

type 'a shape_with_paths = ('a Singleton_mixed_block_element.t * path) array

type 'a tree =
  | Leaf of
      { element : 'a Singleton_mixed_block_element.t;
        flattened_index : int
      }
  | Node of { children : 'a tree array }

type 'a t =
  { flattened_shape : 'a shape_with_paths;
    forest : 'a tree array;
    print_locality : Format.formatter -> 'a -> unit
  }

let flattened_shape t = Array.map fst t.flattened_shape

let print_indentation ppf k =
  for _ = 1 to k do
    Format.fprintf ppf "  "
  done

let print_element print_locality ppf element flattened_index =
  Format.fprintf ppf "%a (flattened_index=%d)\n%!"
    (Singleton_mixed_block_element.print print_locality)
    element flattened_index

let rec print_tree print_locality ~indent ~index ppf tree =
  match tree with
  | Leaf { element; flattened_index } ->
    print_indentation ppf indent;
    Format.fprintf ppf "[%d] " index;
    print_element print_locality ppf element flattened_index
  | Node { children } ->
    print_indentation ppf indent;
    Format.fprintf ppf "[%d]\n%!" index;
    print_trees print_locality ~indent:(succ indent) ppf children

and print_trees print_locality ~indent ppf trees =
  Array.iteri
    (fun index tree -> print_tree print_locality ~indent ~index ppf tree)
    trees

let print ppf { forest; print_locality; _ } =
  Format.fprintf ppf "forest:\n%!";
  print_trees print_locality ~indent:0 ppf forest

let rec flatten_tree_array arr =
  Array.to_list arr
  |> List.concat_map (fun tree ->
      match tree with
      | Leaf { flattened_index; _ } -> [flattened_index]
      | Node { children } -> flatten_tree_array children)

let path_of_flattened_index t flattened_index =
  snd t.flattened_shape.(flattened_index)

let flattened_length t = Array.length t.flattened_shape

let size_in_words : _ Singleton_mixed_block_element.t -> int = function
  | Value _ | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32
  | Bits64 | Mask | Word | Untagged_immediate ->
    1
  | Vec128 -> 2
  | Vec256 -> 4
  | Vec512 -> 8

let is_value : _ Singleton_mixed_block_element.t -> bool = function
  | Value _ -> true
  | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
  | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate ->
    false

let unscannable_words t =
  Array.to_list t.flattened_shape
  |> List.concat_map (fun (element, _) ->
      List.init (size_in_words element) (fun _ -> not (is_value element)))
  |> Array.of_list

(* A scan mask can have a repeat of [n] (its final [n] bits describing, tiled,
   the words beyond it) iff the scannability of every word beyond the mask is
   the same as the word [n] before that word. This is the number of words such
   a mask must cover, for a block of [len] words whose word [i] is unscannable
   iff [unscannable i]. *)
let mask_words_for_repeat ~unscannable ~len n =
  let rec last_difference i =
    if i < n
    then -1
    else if Bool.equal (unscannable i) (unscannable (i - n))
    then last_difference (i - 1)
    else i
  in
  last_difference (len - 1) + 1

(* The inline (01) format: a 16-bit scan mask in the header (bit i = word i,
   1 = unscannable; bits beyond the block are 1), and a repeat. Only a block
   longer than the mask has a repeat: the smallest which describes it, so that
   a block with no scannable word has a repeat of 1, as
   [Reserved_unscannable_block] in mlvalues.h gives it.
   [None] if no repeat describes the block. *)
let inline_repeat ~unscannable ~wosize =
  let bits = Header_bits.scan_mask_bits in
  if wosize <= bits
  then Some 0
  else
    Seq.find
      (fun n -> mask_words_for_repeat ~unscannable ~len:wosize n <= bits)
      (Seq.init ((1 lsl Header_bits.repeat_bits) - 1) (fun n -> n + 1))

let needs_layout_word ~unscannable =
  Array.exists Fun.id unscannable
  && Option.is_none
       (inline_repeat ~unscannable:(Array.get unscannable)
          ~wosize:(Array.length unscannable))

(* A block with no unscannable word is not a mixed block: it has the legacy
   (00) format, whose reserved bits are zero. *)
let inline_reserved ~unscannable ~wosize =
  if not (Seq.exists unscannable (Seq.init wosize Fun.id))
  then 0
  else
    let repeat =
      match inline_repeat ~unscannable ~wosize with
      | Some repeat -> repeat
      | None ->
        Misc.fatal_errorf "Mixed block of %d words needs a layout block" wosize
    in
    let mask =
      Seq.fold_left
        (fun mask i ->
          if i >= wosize || unscannable i then mask lor (1 lsl i) else mask)
        0
        (Seq.init Header_bits.scan_mask_bits Fun.id)
    in
    Header_bits.format_inline
    lsl (Header_bits.format_shift - Header_bits.scan_mask_shift)
    lor (repeat lsl (Header_bits.repeat_shift - Header_bits.scan_mask_shift))
    lor mask

(* The extended (10) format: the header's scan mask (bit i = word i, 1 =
   unscannable) covers the first [Header_bits.scan_mask_bits] user words, and
   has no repeat. The layout word is a scan word, whose mask covers the next
   [Header_bits.scan_word_mask_bits] user words. Only a block with more user
   words than both masks has a repeat, in the scan word: the smallest which
   describes it. [None] if no repeat describes the block. *)
let extended_mask_bits =
  Header_bits.scan_mask_bits + Header_bits.scan_word_mask_bits

let extended_repeat ~unscannable =
  let len = Array.length unscannable in
  if len <= extended_mask_bits
  then Some 0
  else
    Seq.find
      (fun n ->
        mask_words_for_repeat ~unscannable:(Array.get unscannable) ~len n
        <= extended_mask_bits)
      (Seq.init Header_bits.scan_word_repeat_max (fun n -> n + 1))

let extended_reserved ~unscannable =
  let len = Array.length unscannable in
  if len <= Header_bits.scan_mask_bits
  then
    Misc.fatal_errorf "Mixed block of %d words does not need a layout word" len;
  let mask =
    Seq.fold_left
      (fun mask i -> if unscannable.(i) then mask lor (1 lsl i) else mask)
      0
      (Seq.init Header_bits.scan_mask_bits Fun.id)
  in
  Header_bits.format_extended
  lsl (Header_bits.format_shift - Header_bits.scan_mask_shift)
  lor mask

let extended_scan_word ~unscannable ~repeat =
  let len = Array.length unscannable in
  let mask =
    Seq.fold_left
      (fun mask b ->
        let i = Header_bits.scan_mask_bits + b in
        if i >= len || unscannable.(i)
        then Nativeint.logor mask (Nativeint.shift_left 1n b)
        else mask)
      0n
      (Seq.init Header_bits.scan_word_mask_bits Fun.id)
  in
  Nativeint.logor mask
    (Nativeint.shift_left (Nativeint.of_int repeat)
       Header_bits.scan_word_repeat_shift)

(* The external (11) format: no scan mask or repeat in the header. *)
let external_reserved =
  Header_bits.format_external
  lsl (Header_bits.format_shift - Header_bits.scan_mask_shift)

(* The scan words of a layout block, for a block whose user word [i] is
   unscannable iff [unscannable.(i)]. Each scan word has a mask for the next
   [Header_bits.scan_word_mask_bits] user words (1 = unscannable); the last
   may also have a repeat (see [mask_words_for_repeat]), describing the user
   words beyond the masks. The result is the canonical form
   which the runtime checks: as few scan words as possible; a repeat only if
   the masks don't reach the end of the block; and ones in any mask bits
   beyond the end of the block. *)
let layout_words ~unscannable =
  let len = Array.length unscannable in
  let bits = Header_bits.scan_word_mask_bits in
  let scan_word j ~repeat =
    let mask =
      Seq.fold_left
        (fun mask b ->
          let i = (j * bits) + b in
          if i >= len || unscannable.(i)
          then Nativeint.logor mask (Nativeint.shift_left 1n b)
          else mask)
        0n (Seq.init bits Fun.id)
    in
    Nativeint.logor mask
      (Nativeint.shift_left (Nativeint.of_int repeat)
         Header_bits.scan_word_repeat_shift)
  in
  (* The fewest scan words which can have a repeat of [n]: one backward scan
     of the block for each repeat. *)
  let words_for_repeat n =
    let mask_words =
      mask_words_for_repeat ~unscannable:(Array.get unscannable) ~len n
    in
    max 1 ((mask_words + bits - 1) / bits)
  in
  let k, n =
    List.init Header_bits.scan_word_repeat_max (fun i ->
        let n = i + 1 in
        words_for_repeat n, n)
    |> List.fold_left
         (fun ((best_k, _) as best) ((k, _) as candidate) ->
           if k < best_k then candidate else best)
         (max_int, 0)
  in
  let exact = ((len - 1) / bits) + 1 in
  if k < exact
  then List.init k (fun j -> scan_word j ~repeat:(if j = k - 1 then n else 0))
  else List.init exact (fun j -> scan_word j ~repeat:0)

type layout_word =
  | Scan_word of Nativeint.t
  | Layout_block of Nativeint.t list

(* The inline format if it describes the block, or else the extended format if
   that does, or else the external format. *)
let layout_word ~unscannable =
  if not (needs_layout_word ~unscannable)
  then None
  else
    match extended_repeat ~unscannable with
    | Some repeat -> Some (Scan_word (extended_scan_word ~unscannable ~repeat))
    | None -> Some (Layout_block (layout_words ~unscannable))

(* Only native code has layout words: in bytecode and JSIR, a block's fields
   start at its first word. *)
let has_layout_word t =
  Clflags.target_is_native ()
  && needs_layout_word ~unscannable:(unscannable_words t)

let words_before t flattened_index =
  let words = ref 0 in
  for i = 0 to flattened_index - 1 do
    words := !words + size_in_words (fst t.flattened_shape.(i))
  done;
  !words

let offset_in_words t flattened_index =
  (if has_layout_word t then 1 else 0) + words_before t flattened_index

module Field_for_printing = struct
  type 'a t =
    | Void
    | Unboxed_product
    | Singleton of
        { element : 'a Singleton_mixed_block_element.t;
          offset_in_words : int
        }

  let of_shape shape ~index =
    match shape.forest.(index) with
    | Node { children = [||] } -> Void
    | Node _ -> Unboxed_product
    | Leaf { element; flattened_index } ->
      Singleton
        { element; offset_in_words = words_before shape flattened_index }
end

let lookup_path ({ forest; _ } as t) path =
  let original_path = path in
  match path with
  | [] -> Misc.fatal_errorf "No path provided:@ %a" print t
  | index :: path ->
    let tree = forest.(index) in
    let rec lookup_path' path tree =
      match path, tree with
      | [], Leaf { flattened_index; _ } -> [flattened_index]
      | index :: path, Node { children; _ } ->
        lookup_path' path children.(index)
      | [], Node { children } -> flatten_tree_array children
      | _ :: _, Leaf _ ->
        Misc.fatal_errorf "Invalid path:@ %a@ shape: %a"
          (Format.pp_print_list Format.pp_print_int)
          original_path print t
    in
    lookup_path' path tree

let lookup_singleton_field t index =
  match lookup_path t [index] with
  | [flattened_index] -> flattened_index
  | _ ->
    Misc.fatal_errorf
      "lookup_singleton_field: expected exactly one flattened index for field \
       %d@ shape: %a"
      index print t

type ('a, 'b) singleton_or_product =
  | Singleton of 'a
  | Product of 'b

let singleton_or_product_of_mixed_block_element
    (elt : _ Lambda.mixed_block_element) :
    (_ Singleton_mixed_block_element.t, _) singleton_or_product =
  match elt with
  | Value vk -> Singleton (Value vk)
  | Float_boxed locality -> Singleton (Float_boxed locality)
  | Float64 -> Singleton Float64
  | Float32 -> Singleton Float32
  | Bits8 -> Singleton Bits8
  | Bits16 -> Singleton Bits16
  | Bits32 -> Singleton Bits32
  | Bits64 -> Singleton Bits64
  | Vec128 -> Singleton Vec128
  | Vec256 ->
    if Lambda.split_vectors
    then Product Lambda.[| Vec128; Vec128 |]
    else Singleton Vec256
  | Vec512 ->
    if Lambda.split_vectors
    then Product Lambda.[| Vec128; Vec128; Vec128; Vec128 |]
    else Singleton Vec512
  | Mask -> if Lambda.split_vectors then Singleton Bits64 else Singleton Mask
  | Word -> Singleton Word
  | Untagged_immediate -> Singleton Untagged_immediate
  | Void -> Product [||]
  | Product sub_elements -> Product sub_elements
  | Splice_variable _ ->
    Misc.fatal_error
      "singleton_or_product_of_mixed_block_element: Splice_variable"

(* CR-soon xclerc for xclerc: it is probably quite inefficient to map/concat
   repeatedly. *)
let rec flatten_one :
    int -> 'a Lambda.mixed_block_element -> 'a shape_with_paths =
 fun index element ->
  match singleton_or_product_of_mixed_block_element element with
  | Singleton element -> [| element, [index] |]
  | Product sub_elements ->
    flatten_list sub_elements
    |> Array.map (fun (sub_element, path) -> sub_element, index :: path)

and flatten_list : 'a Lambda.mixed_block_element array -> 'a shape_with_paths =
 fun sub_elements ->
  Array.mapi flatten_one sub_elements |> Misc.Stdlib.Array.concat_arrays

(* Builds the trees for [sub_elements], whose first flattened element has index
   [next]; returns them with the index after their last flattened element. *)
let rec build_tree_one : int -> 'a Lambda.mixed_block_element -> 'a tree * int =
 fun next element ->
  match singleton_or_product_of_mixed_block_element element with
  | Singleton element -> Leaf { element; flattened_index = next }, next + 1
  | Product sub_elements ->
    let children, next = build_tree_list next sub_elements in
    Node { children }, next

and build_tree_list :
    int -> 'a Lambda.mixed_block_element array -> 'a tree array * int =
 fun next sub_elements ->
  let next = ref next in
  let trees =
    Array.map
      (fun sub_element ->
        let tree, next' = build_tree_one !next sub_element in
        next := next';
        tree)
      sub_elements
  in
  trees, !next

let of_mixed_block_elements ~print_locality
    (original_shape : 'a Lambda.mixed_block_element array) : 'a t =
  let flattened_shape = flatten_list original_shape in
  let forest, _ = build_tree_list 0 original_shape in
  { flattened_shape; forest; print_locality }
