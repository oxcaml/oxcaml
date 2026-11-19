(* TEST
   expect;
*)

(****************************************)
(* Basic typechecking of slice patterns *)

(* The rest of a slice pattern is a slice of the same type *)
let f = function [&| x; .. as r; y |] -> #(x, r, y) | _ -> assert false
let f_imm = function [&: x; .. as r; y :] -> #(x, r, y) | _ -> assert false
[%%expect{|
val f : 'a slice -> #('a * 'a slice * 'a) = <fun>
val f_imm : 'a slice_imm -> #('a * 'a slice_imm * 'a) = <fun>
|}]

(* [[&| ... |]] only matches mutable slices *)
let bad (s : int slice_imm) = match s with [&| _ |] -> () | _ -> ()
[%%expect{|
Line 1, characters 43-51:
1 | let bad (s : int slice_imm) = match s with [&| _ |] -> () | _ -> ()
                                               ^^^^^^^^
Error: This pattern matches values of type "'a slice"
       but a pattern was expected which matches values of type "int slice_imm"
|}]

(* The rest can be bound on both sides of an or-pattern, at different
   positions *)
let f = function [&| 0; .. as r |] | [&| .. as r; 0 |] -> r | _ -> assert false
[%%expect{|
val f : int slice -> int slice = <fun>
|}]

(* An unused variable bound by a rest is reported like an unused alias *)
let unused_rest (s : int slice) = match s with [&| x; .. as r |] -> x | _ -> 0
[%%expect{|
Line 1, characters 60-61:
1 | let unused_rest (s : int slice) = match s with [&| x; .. as r |] -> x | _ -> 0
                                                                ^
Warning 26 [unused-var]: unused variable "r".

val unused_rest : int slice -> int = <fun>
|}]

(***********)
(* Layouts *)

(* The elements of a slice must be representable *)
let bad : ('a : any). 'a slice -> unit = function [&| _ |] -> () | _ -> ()
[%%expect{|
Line 1, characters 41-74:
1 | let bad : ('a : any). 'a slice -> unit = function [&| _ |] -> () | _ -> ()
                                             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'b slice -> unit" which is less general than
         "('a : any). 'a slice -> unit"
       The layout of 'a is any
         because of the annotation on the universal variable 'a.
       But the layout of 'a must be representable
         because it's the type of an element
         in a slice pattern.
|}]

(* As for arrays, void elements aren't supported yet *)
let bad (s : unit# slice) = match s with [&| _ |] -> () | _ -> ()
[%%expect{|
Line 1, characters 41-49:
1 | let bad (s : unit# slice) = match s with [&| _ |] -> () | _ -> ()
                                             ^^^^^^^^
Error: Types whose layout contains [void] are not yet supported in arrays.
|}]

(*********)
(* Modes *)

let use_global : 'a -> unit = fun _ -> ()
let consume : 'a @ unique -> unit = fun _ -> ()
let consume_slice : 'a slice @ unique -> unit = fun _ -> ()
let consume_slice_imm : 'a slice_imm @ unique -> unit = fun _ -> ()
[%%expect{|
val use_global : 'a -> unit = <fun>
val consume : 'a @ unique -> unit = <fun>
val consume_slice : ('a : any). 'a slice @ unique -> unit = <fun>
val consume_slice_imm : ('a : any). 'a slice_imm @ unique -> unit = <fun>
|}]

(* Elements have the locality of the slice *)
let bad (s : string slice @ local) =
  match s with [&| x |] -> use_global x | _ -> ()
[%%expect{|
Line 2, characters 38-39:
2 |   match s with [&| x |] -> use_global x | _ -> ()
                                          ^
Error: This value is "local" to the parent region
         because it is an element of the slice at line 2, characters 15-23
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]

(* Elements of mutable slices are aliased, elements of immutable slices have
   the uniqueness of the slice *)
let bad (s : string slice @ unique) =
  match s with [&| x |] -> consume x | _ -> ()
[%%expect{|
Line 2, characters 35-36:
2 |   match s with [&| x |] -> consume x | _ -> ()
                                       ^
Error: This value is "aliased"
         because it is an element (with some modality) of the slice at line 2, characters 15-23.
       However, the highlighted expression is expected to be "unique".
|}]

let ok (s : string slice_imm @ unique) =
  match s with [&: x :] -> consume x | _ -> ()
[%%expect{|
val ok : string slice_imm @ unique -> unit = <fun>
|}]

(* The rest has the mode of the slice *)
let ok (s : string slice @ unique) =
  match s with [&| .. as r |] -> consume_slice r
[%%expect{|
val ok : string slice @ unique -> unit = <fun>
|}]

(* Reading the elements of a mutable slice requires [read] *)
let bad (s : int slice @ write) =
  match s with [&| _ |] -> () | _ -> ()
[%%expect{|
Line 2, characters 15-23:
2 |   match s with [&| _ |] -> () | _ -> ()
                   ^^^^^^^^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its elements is being read.
|}]

(************************)
(* Dereference patterns *)

(* Elements of slices are at addresses of the slice's mutability *)
let f = function [&| deref_ a |] -> a | _ -> assert false
let f_imm = function [&: deref_ a :] -> a | _ -> assert false
[%%expect{|
val f : 'a slice -> 'a addr = <fun>
val f_imm : 'a slice_imm -> 'a addr_imm = <fun>
|}]

(* Dereference patterns can be nested in unboxed elements *)
type ur = #{ i : int; s : string }
let f (s : ur slice) =
  match s with [&| #{ i = deref_ a; _ } |] -> a | _ -> assert false
[%%expect{|
type ur = #{ i : int; s : string; }
val f : ur slice -> int addr = <fun>
|}]

(**************)
(* Uniqueness *)

let use_addr : ('a : any). 'a addr -> unit = fun _ -> ()
let use_addr_imm : ('a : any). 'a addr_imm -> unit = fun _ -> ()
[%%expect{|
val use_addr : ('a : any). 'a addr -> unit = <fun>
val use_addr_imm : ('a : any). 'a addr_imm -> unit = <fun>
|}]

(* Elements of an immutable slice are part of it... *)
let bad_consume_then_use (s : string slice_imm @ unique) =
  match s with [&: x :] -> consume_slice_imm s; use_global x | _ -> ()
[%%expect{|
Line 2, characters 59-60:
2 |   match s with [&: x :] -> consume_slice_imm s; use_global x | _ -> ()
                                                               ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 45-46:
2 |   match s with [&: x :] -> consume_slice_imm s; use_global x | _ -> ()
                                                 ^

|}]

(* ...but matching them doesn't use the slice *)
let ok_consume (s : string slice_imm @ unique) =
  match s with [&: _x :] -> consume_slice_imm s | _ -> ()
[%%expect{|
val ok_consume : string slice_imm @ unique -> unit = <fun>
|}]

(* Elements of a mutable slice are part of it too, even though they are
   aliased, as for addresses *)
let bad_consume_then_use_mutable (s : string slice @ unique) =
  match s with [&| x |] -> consume_slice s; use_global x | _ -> ()
[%%expect{|
Line 2, characters 55-56:
2 |   match s with [&| x |] -> consume_slice s; use_global x | _ -> ()
                                                           ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 41-42:
2 |   match s with [&| x |] -> consume_slice s; use_global x | _ -> ()
                                             ^

|}]

(* The addresses of elements are part of the slice, of either mutability *)
let bad_consume_addr (s : string slice @ unique) =
  match s with [&| deref_ a |] -> consume_slice s; use_addr a | _ -> ()
[%%expect{|
Line 2, characters 60-61:
2 |   match s with [&| deref_ a |] -> consume_slice s; use_addr a | _ -> ()
                                                                ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 48-49:
2 |   match s with [&| deref_ a |] -> consume_slice s; use_addr a | _ -> ()
                                                    ^

|}]

let bad_consume_addr_imm (s : string slice_imm @ unique) =
  match s with
  | [&: deref_ a :] -> consume_slice_imm s; use_addr_imm a
  | _ -> ()
[%%expect{|
Line 3, characters 57-58:
3 |   | [&: deref_ a :] -> consume_slice_imm s; use_addr_imm a
                                                             ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 41-42:
3 |   | [&: deref_ a :] -> consume_slice_imm s; use_addr_imm a
                                             ^

|}]

(* All elements are treated as one, because they can overlap with a rest *)
let bad_consume_two (s : string slice_imm @ unique) =
  match s with [&: x; y :] -> consume x; consume y | _ -> ()
[%%expect{|
Line 2, characters 49-50:
2 |   match s with [&: x; y :] -> consume x; consume y | _ -> ()
                                                     ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 38-39:
2 |   match s with [&: x; y :] -> consume x; consume y | _ -> ()
                                          ^

|}]

(* Matching the length of a consumed slice is fine, matching its elements
   isn't *)
let ok_length_after_consume (s : string slice_imm @ unique) =
  consume_slice_imm s;
  match s with [&: :] -> () | _ -> ()
[%%expect{|
val ok_length_after_consume : string slice_imm @ unique -> unit = <fun>
|}]

let bad_element_after_consume (s : string slice_imm @ unique) =
  consume_slice_imm s;
  match s with [&: _ :] -> () | _ -> ()
[%%expect{|
Line 3, characters 15-23:
3 |   match s with [&: _ :] -> () | _ -> ()
                   ^^^^^^^^
Error: This value is read from here,
       but it has already been used as unique at:
Line 2, characters 20-21:
2 |   consume_slice_imm s;
                        ^

|}]

(* CR slice-patterns: The uniqueness analysis doesn't distinguish the elements
   and the rest of a slice yet. *)
let imprecise (s : string slice_imm @ unique) =
  match s with
  | [&: x; .. as r :] -> consume x; consume_slice_imm r
  | _ -> ()
[%%expect{|
Line 3, characters 54-55:
3 |   | [&: x; .. as r :] -> consume x; consume_slice_imm r
                                                          ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 33-34:
3 |   | [&: x; .. as r :] -> consume x; consume_slice_imm r
                                     ^

|}]
