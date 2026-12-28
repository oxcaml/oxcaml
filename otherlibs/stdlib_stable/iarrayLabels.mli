(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*               Antal Spector-Zabusky, Jane Street, New York             *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*   Copyright 2023 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

@@ portable

open! Stdlib

(* NOTE:
   If this file is iarrayLabels.mli, run tools/sync_stdlib_docs after editing it
   to generate iarray.mli.

   If this file is iarray.mli, do not edit it directly -- edit
   iarrayLabels.mli instead.
 *)

(** Operations on immutable arrays.  This module mirrors the API of [Array], but
    omits functions that assume mutability; in addition to obviously mutating
    functions, it omits [copy] along with the functions [make], [create_float],
    and [make_matrix] that produce all-constant arrays.  The exception is the
    sorting functions, which are given a copying API to replace the in-place
    one. *)

type (+'a : any mod separable) t = 'a iarray
(** An alias for the type of immutable arrays. *)

external length : ('a : any mod separable). 'a iarray @ local -> int
  = "%array_length"
[@@layout_poly]
(** Return the length (number of elements) of the given immutable array. *)

external get :
  ('a : any mod separable). ('a iarray[@local_opt]) -> int -> ('a[@local_opt])
  = "%array_safe_get"
[@@layout_poly]
(** [get a n] returns the element number [n] of immutable array [a].
   The first element has number 0.
   The last element has number [length a - 1].
   You can also write [a.:(n)] instead of [get a n].

   @raise Invalid_argument
   if [n] is outside the range 0 to [(length a - 1)]. *)

external ( .:() ) :
  ('a : any mod separable). ('a iarray[@local_opt]) -> int -> ('a[@local_opt])
  = "%array_safe_get"
[@@layout_poly]
(** A synonym for [get]. *)

val init
  : ('a : value_or_null mod separable).
  int -> f:(int -> 'a) @ local -> 'a iarray
(** [init n ~f] returns a fresh immutable array of length [n],
   with element number [i] initialized to the result of [f i].
   In other terms, [init n ~f] tabulates the results of [f]
   applied to the integers [0] to [n-1].

   @raise Invalid_argument if [n < 0] or [n > Sys.max_array_length].
   If the return type of [f] is [float], then the maximum
   size is only [Sys.max_array_length / 2]. *)

val init_local
  : ('a : value_or_null mod separable).
  int -> f:(int -> 'a @ local) @ local -> 'a iarray @ local
(** The locally-allocating version of [init]. *)

val append
  : ('a : value_or_null mod separable).
  'a iarray -> 'a iarray -> 'a iarray
(** [append v1 v2] returns a fresh immutable array containing the
   concatenation of the immutable arrays [v1] and [v2].
   @raise Invalid_argument if
   [length v1 + length v2 > Sys.max_array_length]. *)

val append_local
  : ('a : value_or_null mod separable).
  'a iarray @ local -> 'a iarray @ local -> 'a iarray @ local
(** The locally-allocating version of [append]. *)

val concat : ('a : value_or_null mod separable). 'a iarray list -> 'a iarray
(** Same as {!append}, but concatenates a list of immutable arrays. *)

val concat_local
  : ('a : value_or_null mod separable).
  'a iarray list @ local -> 'a iarray @ local
(** The locally-allocating version of [concat]. *)

val sub
  : ('a : value_or_null mod separable).
  'a iarray -> pos:int -> len:int -> 'a iarray
(** [sub a ~pos ~len] returns a fresh immutable array of length [len],
   containing the elements number [pos] to [pos + len - 1]
   of immutable array [a].  This creates a copy of the selected
   portion of the immutable array.

   @raise Invalid_argument if [pos] and [len] do not
   designate a valid subarray of [a]; that is, if
   [pos < 0], or [len < 0], or [pos + len > length a]. *)

val sub_local
  : ('a : value_or_null mod separable).
  'a iarray @ local -> pos:int -> len:int -> 'a iarray @ local
(** The locally-allocating version of [sub]. *)

val to_list : ('a : value_or_null mod separable). 'a iarray -> 'a list
(** [to_list a] returns the list of all the elements of [a]. *)

val to_list_local
  : ('a : value_or_null mod separable).
  'a iarray @ local -> 'a list @ local
(** The locally-allocating version of []. *)

val of_list : ('a : value_or_null mod separable). 'a list -> 'a iarray
(** [of_list l] returns a fresh immutable array containing the elements
   of [l].

   @raise Invalid_argument if the length of [l] is greater than
   [Sys.max_array_length]. *)

val of_list_local
  : ('a : value_or_null mod separable).
  'a list @ local -> 'a iarray @ local
(** The locally-allocating version of [of_list]. *)

(** {1 Converting to and from mutable arrays} *)

val to_array : ('a : value_or_null mod separable). 'a iarray -> 'a array
(** [to_array a] returns a mutable copy of the immutable array [a]; that is, a
   fresh (mutable) array containing the same elements as [a] *)

val of_array : ('a : value_or_null mod separable). 'a array -> 'a iarray
(** [of_array ma] returns an immutable copy of the mutable array [ma]; that is,
   a fresh immutable array containing the same elements as [ma] *)

(** {1 Iterators} *)

val iter
  : ('a : value_or_null mod separable).
  f:('a -> unit) @ local -> 'a iarray -> unit
(** [iter ~f a] applies function [f] in turn to all
   the elements of [a].  It is equivalent to
   [f a.:(0); f a.:(1); ...; f a.:(length a - 1); ()]. *)

val iter_local
  : ('a : value_or_null mod separable).
  f:('a @ local -> unit) @ local -> 'a iarray @ local -> unit
(** The locally-scoped version of [iter]. *)

val iteri
  : ('a : value_or_null mod separable).
  f:(int -> 'a -> unit) @ local -> 'a iarray -> unit
(** Same as {!iter}, but the
   function is applied to the index of the element as first argument,
   and the element itself as second argument. *)

val iteri_local
  : ('a : value_or_null mod separable).
  f:(int -> 'a @ local -> unit) @ local -> 'a iarray @ local -> unit
(** The locally-scoped version of [iteri]. *)

val map
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a -> 'b) @ local -> 'a iarray -> 'b iarray
(** [map ~f a] applies function [f] to all the elements of [a],
   and builds an immutable array with the results returned by [f]:
   [[| f a.:(0); f a.:(1); ...; f a.:(length a - 1) |]]. *)

val map_local
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a @ local -> 'b @ local) @ local -> 'a iarray @ local -> 'b iarray @ local
(** The locally-scoped and locally-allocating version of [map]. *)

val map_local_input
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a @ local -> 'b) @ local -> 'a iarray @ local -> 'b iarray
(** The locally-constrained but globally-allocating version of [map]. *)

val map_local_output
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a -> 'b @ local) @ local -> 'a iarray -> 'b iarray @ local
(** The locally-allocating but global-input version of [map]. *)

val mapi
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:(int -> 'a -> 'b) @ local -> 'a iarray -> 'b iarray
(** Same as {!map}, but the
   function is applied to the index of the element as first argument,
   and the element itself as second argument. *)

val mapi_local
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:(int -> 'a @ local -> 'b @ local) @ local
  -> 'a iarray @ local
  -> 'b iarray @ local
(** The locally-scoped and locally-allocating version of [mapi]. *)

val mapi_local_input
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:(int -> 'a @ local -> 'b) @ local -> 'a iarray @ local -> 'b iarray
(** The locally-constrained but globally-allocating version of [mapi]. *)

val mapi_local_output
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:(int -> 'a -> 'b @ local) @ local -> 'a iarray -> 'b iarray @ local
(** The locally-allocating but global-input version of [mapi]. *)

val fold_left
  : ('a : value_or_null) ('b : value_or_null mod separable).
  f:('a -> 'b -> 'a) @ local -> init:'a -> 'b iarray -> 'a
(** [fold_left ~f ~init a] computes
   [f (... (f (f init a.:(0)) a.:(1)) ...) a.:(n-1)],
   where [n] is the length of the immutable array [a]. *)

val fold_left_local
  : ('a : value_or_null) ('b : value_or_null mod separable).
  f:('a @ local -> 'b @ local -> 'a @ local) @ local
  -> init: 'a @ local
  -> 'b iarray @ local
  -> 'a @ local
(** The locally-constrained and locally-allocating version of [fold_left].

   WARNING: This function consumes O(n) extra stack space, as every intermediate
   accumulator will be left on the local stack! *)

val fold_left_local_input
  : ('a : value_or_null) ('b : value_or_null mod separable).
  f:('a -> 'b @ local -> 'a) @ local -> init:'a -> 'b iarray @ local -> 'a
(** The locally-constrained but globally-allocating version of [fold_left]. *)

val fold_left_local_output
  : ('a : value_or_null) ('b : value_or_null mod separable).
  f:('a @ local -> 'b -> 'a @ local) @ local
  -> init: 'a @ local
  -> 'b iarray
  -> 'a @ local
(** The locally-allocating but global-input version of [fold_left].

   WARNING: This function consumes O(n) extra stack space, as every intermediate
   accumulator will be left on the local stack! *)

val fold_left_map
  : ('a : value_or_null) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a -> 'b -> 'a * 'c) @ local -> init:'a -> 'b iarray -> 'a * 'c iarray
(** [fold_left_map] is a combination of {!fold_left} and {!map} that threads an
    accumulator through calls to [f]. *)

val fold_left_map_local
  : ('a : value_or_null) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a @ local -> 'b @ local -> 'a * 'c @ local) @ local
  -> init: 'a @ local
  -> 'b iarray @ local
  -> 'a * 'c iarray @ local
(** The locally-constrained and locally-allocating version of [fold_left].

   WARNING: This function consumes O(n) extra stack space, as every intermediate
   accumulator will be left on the local stack! *)

val fold_left_map_local_input
  : ('a : value_or_null) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a -> 'b @ local -> 'a * 'c) @ local
  -> init:'a
  -> 'b iarray @ local
  -> 'a * 'c iarray
(** The locally-constrained but globally-allocating version of [fold_left]. *)

val fold_left_map_local_output
  : ('a : value_or_null) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a @ local -> 'b -> 'a * 'c @ local) @ local
  -> init: 'a @ local
  -> 'b iarray
  -> 'a * 'c iarray @ local
(** The locally-allocating but global-input version of [fold_left].

   WARNING: This function consumes O(n) extra stack space, as every intermediate
   accumulator will be left on the local stack! *)

val fold_right
  : ('a : value_or_null) ('b : value_or_null mod separable).
  f:('b -> 'a -> 'a) @ local -> 'b iarray -> init:'a -> 'a
(** [fold_right ~f a ~init] computes
   [f a.:(0) (f a.:(1) ( ... (f a.:(n-1) init) ...))],
   where [n] is the length of the immutable array [a]. *)

val fold_right_local
  : ('a : value_or_null) ('b : value_or_null mod separable).
  f:('b @ local -> 'a @ local -> 'a @ local) @ local
  -> 'b iarray @ local
  -> init: 'a @ local
  -> 'a @ local
(** The locally-constrained and locally-allocating version of [fold_right].

   WARNING: This function consumes O(n) extra stack space, as every intermediate
   accumulator will be left on the local stack! *)

val fold_right_local_input
  : ('a : value_or_null) ('b : value_or_null mod separable).
  f:('b @ local -> 'a -> 'a) @ local -> 'b iarray @ local -> init:'a -> 'a
(** The locally-constrained but globally-allocating version of [fold_right]. *)

val fold_right_local_output
  : ('a : value_or_null) ('b : value_or_null mod separable).
  f:('b -> 'a @ local -> 'a @ local) @ local
  -> 'b iarray
  -> init: 'a @ local
  -> 'a @ local
(** The locally-allocating but global-input version of [fold_right].

   WARNING: This function consumes O(n) extra stack space, as every intermediate
   accumulator will be left on the local stack! *)


(** {1 Iterators on two arrays} *)


val iter2
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a -> 'b -> unit) @ local -> 'a iarray -> 'b iarray -> unit
(** [iter2 ~f a b] applies function [f] to all the elements of [a]
   and [b].
   @raise Invalid_argument if the immutable arrays are not the same size.
   *)

val iter2_local
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a @ local -> 'b @ local -> unit) @ local
  -> 'a iarray @ local
  -> 'b iarray @ local
  -> unit
(** The locally-scoped version of [iter2]. *)

val iter2_local_first
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a @ local -> 'b -> unit) @ local -> 'a iarray @ local -> 'b iarray -> unit
(** The first-biased partly-locally-scoped version of [iter2]. *)

val iter2_local_second
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a -> 'b @ local -> unit) @ local -> 'a iarray -> 'b iarray @ local -> unit
(** The second-biased partly-locally-scoped version of [iter2]. *)

val map2
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a -> 'b -> 'c) @ local -> 'a iarray -> 'b iarray -> 'c iarray
(** [map2 ~f a b] applies function [f] to all the elements of [a]
   and [b], and builds an immutable array with the results returned by [f]:
   [[| f a.:(0) b.:(0); ...; f a.:(length a - 1) b.:(length b - 1)|]].
   @raise Invalid_argument if the immutable arrays are not the same size. *)

val map2_local
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a @ local -> 'b @ local -> 'c @ local) @ local
  -> 'a iarray @ local
  -> 'b iarray @ local
  -> 'c iarray @ local
(** The locally-scoped and locally-allocating version of [map2]. *)

val map2_local_inputs
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a @ local -> 'b @ local -> 'c) @ local
  -> 'a iarray @ local
  -> 'b iarray @ local
  -> 'c iarray
(** The locally-scoped but globally-allocating version of [map2]. *)

val map2_local_output
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a -> 'b -> 'c @ local) @ local
  -> 'a iarray
  -> 'b iarray
  -> 'c iarray @ local
(** The locally-allocating but global-inputs version of [map2]. *)

val map2_local_first_input
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a @ local -> 'b -> 'c) @ local
  -> 'a iarray @ local
  -> 'b iarray
  -> 'c iarray
(** The first-biased partly-locally-scoped but globally-allocating version of
    [map2]. *)

val map2_local_second_input
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a -> 'b @ local -> 'c) @ local
  -> 'a iarray
  -> 'b iarray @ local
  -> 'c iarray
(** The second-biased partly-locally-scoped but globally-allocating version of
    [map2]. *)

val map2_local_first_input_and_output
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a @ local -> 'b -> 'c @ local) @ local
  -> 'a iarray @ local
  -> 'b iarray
  -> 'c iarray @ local
(** The locally-allocating and first-biased partly-locally-scoped version of
    [map2]. *)

val map2_local_second_input_and_output
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable)
    ('c : value_or_null mod separable).
  f:('a -> 'b @ local -> 'c @ local) @ local
  -> 'a iarray
  -> 'b iarray @ local
  -> 'c iarray @ local
(** The locally-allocating and second-biased partly-locally-scoped version of
    [map2]. *)


(** {1 Array scanning} *)

val for_all
  : ('a : value_or_null mod separable).
  f:('a -> bool) @ local -> 'a iarray -> bool
(** [for_all ~f [|a1; ...; an|]] checks if all elements
   of the immutable array satisfy the predicate [f]. That is, it returns
   [(f a1) && (f a2) && ... && (f an)]. *)

val for_all_local
  : ('a : value_or_null mod separable).
  f:('a @ local -> bool) @ local -> 'a iarray @ local -> bool
(** The locally-scoped version of [for_all]. *)

val exists
  : ('a : value_or_null mod separable).
  f:('a -> bool) @ local -> 'a iarray -> bool
(** [exists ~f [|a1; ...; an|]] checks if at least one element of
    the immutable array satisfies the predicate [f]. That is, it returns
    [(f a1) || (f a2) || ... || (f an)]. *)

val exists_local
  : ('a : value_or_null mod separable).
  f:('a @ local -> bool) @ local -> 'a iarray @ local -> bool
(** The locally-scoped version of [exists]. *)

val for_all2
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a -> 'b -> bool) @ local -> 'a iarray -> 'b iarray -> bool
(** Same as {!for_all}, but for a two-argument predicate.
   @raise Invalid_argument if the two immutable arrays have different
   lengths. *)

val for_all2_local
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a @ local -> 'b @ local -> bool) @ local
  -> 'a iarray @ local
  -> 'b iarray @ local
  -> bool
(** The locally-scoped version of [for_all2]. *)

val for_all2_local_first
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a @ local -> 'b -> bool) @ local -> 'a iarray @ local -> 'b iarray -> bool
(** The first-biased partly-locally-scoped version of [for_all2]. *)

val for_all2_local_second
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a -> 'b @ local -> bool) @ local -> 'a iarray -> 'b iarray @ local -> bool
(** The second-biased partly-locally-scoped version of [for_all2]. *)

val exists2
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a -> 'b -> bool) @ local -> 'a iarray -> 'b iarray -> bool
(** Same as {!exists}, but for a two-argument predicate.
   @raise Invalid_argument if the two immutable arrays have different
   lengths. *)

val exists2_local
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a @ local -> 'b @ local -> bool) @ local
  -> 'a iarray @ local
  -> 'b iarray @ local
  -> bool
(** The locally-scoped version of [exists2]. *)

val exists2_local_first
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a @ local -> 'b -> bool) @ local -> 'a iarray @ local -> 'b iarray -> bool
(** The first-biased partly-locally-scoped version of [exists2]. *)

val exists2_local_second
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  f:('a -> 'b @ local -> bool) @ local -> 'a iarray -> 'b iarray @ local -> bool
(** The second-biased partly-locally-scoped version of [exists2]. *)

val mem
  : ('a : value_or_null mod separable).
  'a @ local -> set: 'a iarray @ local -> bool
(** [mem a ~set] is true if and only if [a] is structurally equal
    to an element of [l] (i.e. there is an [x] in [l] such that
    [compare a x = 0]). *)

val memq
  : ('a : value_or_null mod separable).
  'a @ local -> set: 'a iarray @ local -> bool
(** Same as {!mem}, but uses physical equality instead of structural equality
    to compare array elements. *)

val find_opt
  : ('a : value_or_null mod separable).
  f:('a -> bool) @ local -> 'a iarray -> 'a option
(** [find_opt ~f a] returns the first element of the immutable array [a] that
    satisfies the predicate [f], or [None] if there is no value that satisfies
    [f] in the array [a]. *)

val find_opt_local
  : ('a : value_or_null mod separable).
  f:('a @ local -> bool) @ local -> 'a iarray @ local -> 'a option @ local
(** The locally-constrained and locally-allocating version of []. *)

val find_map
  : ('a : value_or_null mod separable) ('b : value_or_null).
  f:('a -> 'b option) @ local -> 'a iarray -> 'b option
(** [find_map ~f a] applies [f] to the elements of [a] in order, and returns the
    first result of the form [Some v], or [None] if none exist. *)

val find_map_local
  : ('a : value_or_null mod separable) ('b : value_or_null).
  f:('a @ local -> 'b option @ local) @ local
  -> 'a iarray @ local
  -> 'b option @ local
(** The locally-constrained and locally-allocating version of [find_map]. *)

val find_map_local_input
  : ('a : value_or_null mod separable) ('b : value_or_null).
  f:('a @ local -> 'b option) @ local -> 'a iarray @ local -> 'b option
(** The locally-constrained but globally-allocating version of [find_map]. *)

val find_map_local_output
  : ('a : value_or_null mod separable) ('b : value_or_null).
  f:('a -> 'b option @ local) @ local -> 'a iarray -> 'b option @ local
(** The locally-allocating but global-input version of [find_map]. *)

(** {1 Arrays of pairs} *)

val split
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  ('a * 'b) iarray -> 'a iarray * 'b iarray
(** [split [:(a1,b1); ...; (an,bn):]] is
    [([:a1; ...; an:], [:b1; ...; bn:])]. *)

val split_local
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  ('a * 'b) iarray @ local -> 'a iarray * 'b iarray @ local
(** The locally-allocating version of [split]. *)

val combine
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  'a iarray -> 'b iarray -> ('a * 'b) iarray
(** [combine [:a1; ...; an:] [:b1; ...; bn:]] is [[:(a1,b1); ...; (an,bn):]].
    Raise [Invalid_argument] if the two immutable iarrays have different
    lengths. *)

val combine_local
  : ('a : value_or_null mod separable) ('b : value_or_null mod separable).
  'a iarray @ local -> 'b iarray @ local -> ('a * 'b) iarray @ local
(** The locally-allocating version of [combine]. *)

(** {1 Sorting} *)

(* CR-someday aspectorzabusky: The comparison functions could be [@ local] if we
   changed [Array] *)

val sort
  : ('a : value_or_null mod separable).
  cmp:('a -> 'a -> int) -> 'a iarray -> 'a iarray
(** Sort an immutable array in increasing order according to a comparison
   function.  The comparison function must return 0 if its arguments
   compare as equal, a positive integer if the first is greater,
   and a negative integer if the first is smaller (see below for a
   complete specification).  For example, {!Stdlib.compare} is
   a suitable comparison function. The result of calling [sort] is a fresh
   immutable array containing the same elements as the original sorted in
   increasing order. Other than this fresh array, [sort] is guaranteed to run in
   constant heap space and (at most) logarithmic stack space.

   The current implementation uses Heap Sort.  It runs in constant
   stack space.

   Specification of the comparison function:
   Let [a] be the immutable array and [cmp] the comparison function.  The
   following must be true for all [x], [y], [z] in [a] :
-   [cmp x y] > 0 if and only if [cmp y x] < 0
-   if [cmp x y] >= 0 and [cmp y z] >= 0 then [cmp x z] >= 0

   The result of [sort], which we'll call [a'], contains the same elements as
   [a], reordered in such a way that for all i and j valid indices of [a] (or
   equivalently, of [a']):
-   [cmp a'.:(i) a'.:(j)] >= 0 if and only if i >= j
*)

(* MISSING: Requires rewriting the sorting algorithms
val sort_local :
  cmp:('a @ local -> 'a @ local -> int) ->
  'a iarray @ local -> 'a iarray @ local
(** The locally-constrained and locally-allocating version of [sort]. *)
*)

val stable_sort
  : ('a : value_or_null mod separable).
  cmp:('a -> 'a -> int) -> 'a iarray -> 'a iarray
(** Same as {!sort}, but the sorting algorithm is stable (i.e.
   elements that compare equal are kept in their original order) and
   not guaranteed to run in constant heap space.

   The current implementation uses Merge Sort. It uses a temporary array of
   length [n/2], where [n] is the length of the immutable array.  It is usually
   faster than the current implementation of {!sort}.
*)

(* MISSING: Requires rewriting the sorting algorithms
val stable_sort_local :
  cmp:('a @ local -> 'a @ local -> int) ->
  'a iarray @ local -> 'a iarray @ local
(** The locally-constrained and locally-allocating version of [stable_sort]. *)
*)

val fast_sort
  : ('a : value_or_null mod separable).
  cmp:('a -> 'a -> int) -> 'a iarray -> 'a iarray
(** Same as {!sort} or {!stable_sort}, whichever is
    faster on typical input. *)

(* MISSING: Requires rewriting the sorting algorithms
val fast_sort_local :
  cmp:('a @ local -> 'a @ local -> int) ->
  'a iarray @ local -> 'a iarray @ local
(** The locally-constrained and locally-allocating version of [fast_sort]. *)
*)

(** {1 Iterators} *)

val to_seq : ('a : value_or_null mod separable). 'a iarray -> 'a Seq.t
(** Iterate on the immutable array, in increasing order. *)

(* MISSING: No meaningful local [Seq.t]s
val to_seq_local : 'a iarray @ local -> 'a Seq.t @ local
(** The locally-allocating version of [to_seq]. *)
*)

val to_seqi : ('a : value_or_null mod separable). 'a iarray -> (int * 'a) Seq.t
(** Iterate on the immutable array, in increasing order, yielding indices along
    elements. *)

(* MISSING: No meaningful local [Seq.t]s
val to_seqi_local : 'a iarray @ local -> (int * 'a) Seq.t @ local
(** The locally-allocating version of [to_seqi]. *)
*)

val of_seq : ('a : value_or_null mod separable). 'a Seq.t -> 'a iarray
(** Create an immutable array from the generator *)

(* MISSING: No meaningful local [Seq.t]s
val of_seq_local : 'a Seq.t @ local -> 'a iarray @ local
(** The locally-allocating version of [of_seq]. *)
*)

(**/**)

(** {1 Undocumented functions} *)

(* The following is for system use only. Do not call directly. *)

external unsafe_get :
  ('a : any mod separable). ('a iarray[@local_opt]) -> int -> ('a[@local_opt])
  = "%array_unsafe_get"
[@@layout_poly]
