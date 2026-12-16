(* TEST
   flags = "-extension slice_rest";
   include stdlib_stable;
   expect;
*)

(****************************************)
(* Basic typechecking of slice patterns *)

(* Slice patterns match slices, and bind elements of the slice *)
let f = function [&| x |] -> x | _ -> assert false
let f_imm = function [&: x :] -> x | _ -> assert false
[%%expect{|
val f : 'a slice -> 'a = <fun>
val f_imm : 'a slice_imm -> 'a = <fun>
|}]

(* The rest of a slice pattern is a slice of the same type *)
let f = function [&| x; .. as r; y |] -> #(x, r, y) | _ -> assert false
let f_imm = function [&: x; .. as r; y :] -> #(x, r, y) | _ -> assert false
[%%expect{|
val f : 'a slice -> #('a * 'a slice * 'a) = <fun>
val f_imm : 'a slice_imm -> #('a * 'a slice_imm * 'a) = <fun>
|}]

(* The type of the slice determines the type of the elements *)
type t = A | B
type s = A | C
let disambiguate (s : t slice) =
  match s with [&| A |] -> 0 | [&| B |] -> 1 | _ -> 2
let disambiguate_imm (s : t slice_imm) =
  match s with [&: A :] -> 0 | [&: B :] -> 1 | _ -> 2
[%%expect{|
type t = A | B
type s = A | C
val disambiguate : t slice -> int = <fun>
val disambiguate_imm : t slice_imm -> int = <fun>
|}]

(* [[&| ... |]] only matches mutable slices and [[&: ... :]] only matches
   immutable slices, even without elements *)
let bad (s : int slice_imm) = match s with [&| _ |] -> () | _ -> ()
[%%expect{|
Line 1, characters 43-51:
1 | let bad (s : int slice_imm) = match s with [&| _ |] -> () | _ -> ()
                                               ^^^^^^^^
Error: This pattern matches values of type "'a slice"
       but a pattern was expected which matches values of type "int slice_imm"
|}]

let bad = function [&| |] -> 0 | [&: :] -> 1 | _ -> 2
[%%expect{|
Line 1, characters 33-39:
1 | let bad = function [&| |] -> 0 | [&: :] -> 1 | _ -> 2
                                     ^^^^^^
Error: This pattern matches values of type "'a slice_imm"
       but a pattern was expected which matches values of type "'b slice"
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

(* Slice patterns can be annotated with a polymorphic type *)
let poly ([&| |] : 'a. 'a slice) = ()
[%%expect{|
val poly : ('a. 'a slice) -> unit = <fun>
|}]

(* Slices can't be matched with record patterns *)
let record (s : int slice) = match s with #{ ptr = _; len = _ } -> 0
[%%expect{|
Line 1, characters 42-63:
1 | let record (s : int slice) = match s with #{ ptr = _; len = _ } -> 0
                                              ^^^^^^^^^^^^^^^^^^^^^
Error: Slices cannot be matched with record patterns.
       Use a slice pattern instead.
|}]

let record_imm (s : int slice_imm) = match s with #{ ptr = _; len = _ } -> 0
[%%expect{|
Line 1, characters 50-71:
1 | let record_imm (s : int slice_imm) = match s with #{ ptr = _; len = _ } -> 0
                                                      ^^^^^^^^^^^^^^^^^^^^^
Error: Slices cannot be matched with record patterns.
       Use a slice pattern instead.
|}]

type 'a t = 'a slice = private #{ ptr : 'a ptr; len : nativeint_u }

let record_reexport (s : int t) = match s with #{ ptr = _; len = _ } -> 0
[%%expect{|
type 'a t = 'a slice = private #{ ptr : 'a ptr; len : nativeint_u; }
Line 3, characters 47-68:
3 | let record_reexport (s : int t) = match s with #{ ptr = _; len = _ } -> 0
                                                   ^^^^^^^^^^^^^^^^^^^^^
Error: Slices cannot be matched with record patterns.
       Use a slice pattern instead.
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

(* Slices of mixed products are fine, e.g. the slice of length 1 at an
   address *)
type mixed = { mutable m : #(string * float#) }
let mixed (r : mixed) =
  Stdlib_stable.Slice.of_addr (Stdlib_stable.Addr.of_idx r (.m))
[%%expect{|
type mixed = { mutable m : #(string * float#); }
val mixed : mixed -> #(string * float#) Stdlib_stable.Slice.t = <fun>
|}]

(* Slices of mixed products can't be matched *)
let bad (s : #(string * float#) slice) = match s with [&| |] -> () | _ -> ()
[%%expect{|
Line 1, characters 54-60:
1 | let bad (s : #(string * float#) slice) = match s with [&| |] -> () | _ -> ()
                                                          ^^^^^^
Error: An unboxed product array or slice element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this operation is performed for an array or slice whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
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
let use_many : 'a -> unit = fun _ -> ()
let consume : 'a @ unique -> unit = fun _ -> ()
let use_portable : 'a @ portable -> unit = fun _ -> ()
let use_uncontended : 'a -> unit = fun _ -> ()
let use_stateless : 'a @ stateless -> unit = fun _ -> ()
let use_read_write : 'a -> unit = fun _ -> ()
let consume_slice : 'a slice @ unique -> unit = fun _ -> ()
let consume_slice_imm : 'a slice_imm @ unique -> unit = fun _ -> ()
[%%expect{|
val use_global : 'a -> unit = <fun>
val use_many : 'a -> unit = <fun>
val consume : 'a @ unique -> unit = <fun>
val use_portable : 'a @ portable -> unit = <fun>
val use_uncontended : 'a -> unit = <fun>
val use_stateless : 'a @ stateless -> unit = <fun>
val use_read_write : 'a -> unit = <fun>
val consume_slice : ('a : any). 'a slice @ unique -> unit = <fun>
val consume_slice_imm : ('a : any). 'a slice_imm @ unique -> unit = <fun>
|}]

(* Elements have the locality of the slice *)
let ok_global (s : string slice @ global) =
  match s with [&| x |] -> use_global x | _ -> ()
[%%expect{|
val ok_global : string slice -> unit = <fun>
|}]

let ok_global_imm (s : string slice_imm @ global) =
  match s with [&: x :] -> use_global x | _ -> ()
[%%expect{|
val ok_global_imm : string slice_imm -> unit = <fun>
|}]

let bad_local (s : string slice @ local) =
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

let bad_local_imm (s : string slice_imm @ local) =
  match s with [&: x :] -> use_global x | _ -> ()
[%%expect{|
Line 2, characters 38-39:
2 |   match s with [&: x :] -> use_global x | _ -> ()
                                          ^
Error: This value is "local" to the parent region
         because it is an element of the slice at line 2, characters 15-23
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]

(* Elements have the linearity of the slice *)
let ok_many (s : (unit -> unit) slice @ many) =
  match s with [&| x |] -> use_many x | _ -> ()
[%%expect{|
val ok_many : (unit -> unit) slice -> unit = <fun>
|}]

let ok_many_imm (s : (unit -> unit) slice_imm @ many) =
  match s with [&: x :] -> use_many x | _ -> ()
[%%expect{|
val ok_many_imm : (unit -> unit) slice_imm -> unit = <fun>
|}]

let bad_once (s : (unit -> unit) slice @ once) =
  match s with [&| x |] -> use_many x | _ -> ()
[%%expect{|
Line 2, characters 36-37:
2 |   match s with [&| x |] -> use_many x | _ -> ()
                                        ^
Error: This value is "once"
         because it is an element of the slice at line 2, characters 15-23
         which is "once".
       However, the highlighted expression is expected to be "many".
|}]

let bad_once_imm (s : (unit -> unit) slice_imm @ once) =
  match s with [&: x :] -> use_many x | _ -> ()
[%%expect{|
Line 2, characters 36-37:
2 |   match s with [&: x :] -> use_many x | _ -> ()
                                        ^
Error: This value is "once"
         because it is an element of the slice at line 2, characters 15-23
         which is "once".
       However, the highlighted expression is expected to be "many".
|}]

(* Elements of mutable slices are aliased, elements of immutable slices have
   the uniqueness of the slice *)
let bad_unique (s : bytes slice @ unique) =
  match s with [&| x |] -> consume x | _ -> ()
[%%expect{|
Line 2, characters 35-36:
2 |   match s with [&| x |] -> consume x | _ -> ()
                                       ^
Error: This value is "aliased"
         because it is an element (with some modality) of the slice at line 2, characters 15-23.
       However, the highlighted expression is expected to be "unique".
|}]

let ok_unique_imm (s : bytes slice_imm @ unique) =
  match s with [&: x :] -> consume x | _ -> ()
[%%expect{|
val ok_unique_imm : bytes slice_imm @ unique -> unit = <fun>
|}]

let bad_aliased (s : bytes slice @ aliased) =
  match s with [&| x |] -> consume x | _ -> ()
[%%expect{|
Line 2, characters 35-36:
2 |   match s with [&| x |] -> consume x | _ -> ()
                                       ^
Error: This value is "aliased"
         because it is an element (with some modality) of the slice at line 2, characters 15-23.
       However, the highlighted expression is expected to be "unique".
|}]

let bad_aliased_imm (s : bytes slice_imm @ aliased) =
  match s with [&: x :] -> consume x | _ -> ()
[%%expect{|
Line 2, characters 35-36:
2 |   match s with [&: x :] -> consume x | _ -> ()
                                       ^
Error: This value is "aliased"
         because it is an element of the slice at line 2, characters 15-23
         which is "aliased".
       However, the highlighted expression is expected to be "unique".
|}]

(* The rest has the mode of the slice *)
let ok (s : string slice @ unique) =
  match s with [&| .. as r |] -> consume_slice r
[%%expect{|
val ok : string slice @ unique -> unit = <fun>
|}]

(* Elements have the portability of the slice *)
let ok_portable (s : (unit -> unit) slice @ portable) =
  match s with [&| x |] -> use_portable x | _ -> ()
[%%expect{|
val ok_portable : (unit -> unit) slice @ portable -> unit = <fun>
|}]

let ok_portable_imm (s : (unit -> unit) slice_imm @ portable) =
  match s with [&: x :] -> use_portable x | _ -> ()
[%%expect{|
val ok_portable_imm : (unit -> unit) slice_imm @ portable -> unit = <fun>
|}]

let bad_shareable (s : (unit -> unit) slice @ shareable) =
  match s with [&| x |] -> use_portable x | _ -> ()
[%%expect{|
Line 2, characters 40-41:
2 |   match s with [&| x |] -> use_portable x | _ -> ()
                                            ^
Error: This value is "shareable"
         because it is an element of the slice at line 2, characters 15-23
         which is "shareable".
       However, the highlighted expression is expected to be "portable".
|}]

let bad_shareable_imm (s : (unit -> unit) slice_imm @ shareable) =
  match s with [&: x :] -> use_portable x | _ -> ()
[%%expect{|
Line 2, characters 40-41:
2 |   match s with [&: x :] -> use_portable x | _ -> ()
                                            ^
Error: This value is "shareable"
         because it is an element of the slice at line 2, characters 15-23
         which is "shareable".
       However, the highlighted expression is expected to be "portable".
|}]

let bad_corruptible (s : (unit -> unit) slice @ corruptible) =
  match s with [&| x |] -> use_portable x | _ -> ()
[%%expect{|
Line 2, characters 40-41:
2 |   match s with [&| x |] -> use_portable x | _ -> ()
                                            ^
Error: This value is "corruptible"
         because it is an element of the slice at line 2, characters 15-23
         which is "corruptible".
       However, the highlighted expression is expected to be "portable".
|}]

let bad_corruptible_imm (s : (unit -> unit) slice_imm @ corruptible) =
  match s with [&: x :] -> use_portable x | _ -> ()
[%%expect{|
Line 2, characters 40-41:
2 |   match s with [&: x :] -> use_portable x | _ -> ()
                                            ^
Error: This value is "corruptible"
         because it is an element of the slice at line 2, characters 15-23
         which is "corruptible".
       However, the highlighted expression is expected to be "portable".
|}]

let bad_nonportable (s : (unit -> unit) slice @ nonportable) =
  match s with [&| x |] -> use_portable x | _ -> ()
[%%expect{|
Line 2, characters 40-41:
2 |   match s with [&| x |] -> use_portable x | _ -> ()
                                            ^
Error: This value is "nonportable"
         because it is an element of the slice at line 2, characters 15-23
         which is "nonportable".
       However, the highlighted expression is expected to be "portable".
|}]

let bad_nonportable_imm (s : (unit -> unit) slice_imm @ nonportable) =
  match s with [&: x :] -> use_portable x | _ -> ()
[%%expect{|
Line 2, characters 40-41:
2 |   match s with [&: x :] -> use_portable x | _ -> ()
                                            ^
Error: This value is "nonportable"
         because it is an element of the slice at line 2, characters 15-23
         which is "nonportable".
       However, the highlighted expression is expected to be "portable".
|}]

(* Elements have the contention of the slice. Reading the elements of a
   mutable slice requires [shared] or [uncontended]. *)
let ok_uncontended (s : int ref slice @ uncontended) =
  match s with [&| x |] -> use_uncontended x | _ -> ()
[%%expect{|
val ok_uncontended : int ref slice -> unit = <fun>
|}]

let ok_uncontended_imm (s : int ref slice_imm @ uncontended) =
  match s with [&: x :] -> use_uncontended x | _ -> ()
[%%expect{|
val ok_uncontended_imm : int ref slice_imm -> unit = <fun>
|}]

let bad_shared (s : int ref slice @ shared) =
  match s with [&| x |] -> use_uncontended x | _ -> ()
[%%expect{|
Line 2, characters 43-44:
2 |   match s with [&| x |] -> use_uncontended x | _ -> ()
                                               ^
Error: This value is "shared"
         because it is an element of the slice at line 2, characters 15-23
         which is "shared".
       However, the highlighted expression is expected to be "uncontended".
|}]

let bad_shared_imm (s : int ref slice_imm @ shared) =
  match s with [&: x :] -> use_uncontended x | _ -> ()
[%%expect{|
Line 2, characters 43-44:
2 |   match s with [&: x :] -> use_uncontended x | _ -> ()
                                               ^
Error: This value is "shared"
         because it is an element of the slice at line 2, characters 15-23
         which is "shared".
       However, the highlighted expression is expected to be "uncontended".
|}]

let bad_corrupted (s : int ref slice @ corrupted) =
  match s with [&| x |] -> use_uncontended x | _ -> ()
[%%expect{|
Line 2, characters 15-23:
2 |   match s with [&| x |] -> use_uncontended x | _ -> ()
                   ^^^^^^^^
Error: This value is "corrupted"
       but is expected to be "shared" or "uncontended"
         because its elements is being read.
|}]

let bad_corrupted_imm (s : int ref slice_imm @ corrupted) =
  match s with [&: x :] -> use_uncontended x | _ -> ()
[%%expect{|
Line 2, characters 43-44:
2 |   match s with [&: x :] -> use_uncontended x | _ -> ()
                                               ^
Error: This value is "corrupted"
         because it is an element of the slice at line 2, characters 15-23
         which is "corrupted".
       However, the highlighted expression is expected to be "uncontended".
|}]

let bad_contended (s : int ref slice @ contended) =
  match s with [&| x |] -> use_uncontended x | _ -> ()
[%%expect{|
Line 2, characters 15-23:
2 |   match s with [&| x |] -> use_uncontended x | _ -> ()
                   ^^^^^^^^
Error: This value is "contended"
       but is expected to be "shared" or "uncontended"
         because its elements is being read.
|}]

let bad_contended_imm (s : int ref slice_imm @ contended) =
  match s with [&: x :] -> use_uncontended x | _ -> ()
[%%expect{|
Line 2, characters 43-44:
2 |   match s with [&: x :] -> use_uncontended x | _ -> ()
                                               ^
Error: This value is "contended"
         because it is an element of the slice at line 2, characters 15-23
         which is "contended".
       However, the highlighted expression is expected to be "uncontended".
|}]

(* Elements have the statefulness of the slice *)
let ok_stateless (s : (unit -> unit) slice @ stateless) =
  match s with [&| x |] -> use_stateless x | _ -> ()
[%%expect{|
val ok_stateless : (unit -> unit) slice @ stateless -> unit = <fun>
|}]

let ok_stateless_imm (s : (unit -> unit) slice_imm @ stateless) =
  match s with [&: x :] -> use_stateless x | _ -> ()
[%%expect{|
val ok_stateless_imm : (unit -> unit) slice_imm @ stateless -> unit = <fun>
|}]

let bad_reading (s : (unit -> unit) slice @ reading) =
  match s with [&| x |] -> use_stateless x | _ -> ()
[%%expect{|
Line 2, characters 41-42:
2 |   match s with [&| x |] -> use_stateless x | _ -> ()
                                             ^
Error: This value is "reading"
         because it is an element of the slice at line 2, characters 15-23
         which is "reading".
       However, the highlighted expression is expected to be "stateless".
|}]

let bad_reading_imm (s : (unit -> unit) slice_imm @ reading) =
  match s with [&: x :] -> use_stateless x | _ -> ()
[%%expect{|
Line 2, characters 41-42:
2 |   match s with [&: x :] -> use_stateless x | _ -> ()
                                             ^
Error: This value is "reading"
         because it is an element of the slice at line 2, characters 15-23
         which is "reading".
       However, the highlighted expression is expected to be "stateless".
|}]

let bad_writing (s : (unit -> unit) slice @ writing) =
  match s with [&| x |] -> use_stateless x | _ -> ()
[%%expect{|
Line 2, characters 41-42:
2 |   match s with [&| x |] -> use_stateless x | _ -> ()
                                             ^
Error: This value is "writing"
         because it is an element of the slice at line 2, characters 15-23
         which is "writing".
       However, the highlighted expression is expected to be "stateless".
|}]

let bad_writing_imm (s : (unit -> unit) slice_imm @ writing) =
  match s with [&: x :] -> use_stateless x | _ -> ()
[%%expect{|
Line 2, characters 41-42:
2 |   match s with [&: x :] -> use_stateless x | _ -> ()
                                             ^
Error: This value is "writing"
         because it is an element of the slice at line 2, characters 15-23
         which is "writing".
       However, the highlighted expression is expected to be "stateless".
|}]

let bad_stateful (s : (unit -> unit) slice @ stateful) =
  match s with [&| x |] -> use_stateless x | _ -> ()
[%%expect{|
Line 2, characters 41-42:
2 |   match s with [&| x |] -> use_stateless x | _ -> ()
                                             ^
Error: This value is "stateful"
         because it is an element of the slice at line 2, characters 15-23
         which is "stateful".
       However, the highlighted expression is expected to be "stateless".
|}]

let bad_stateful_imm (s : (unit -> unit) slice_imm @ stateful) =
  match s with [&: x :] -> use_stateless x | _ -> ()
[%%expect{|
Line 2, characters 41-42:
2 |   match s with [&: x :] -> use_stateless x | _ -> ()
                                             ^
Error: This value is "stateful"
         because it is an element of the slice at line 2, characters 15-23
         which is "stateful".
       However, the highlighted expression is expected to be "stateless".
|}]

(* Elements have the visibility of the slice. Reading the elements of a
   mutable slice requires [read] or [read_write]. *)
let ok_read_write (s : int ref slice @ read_write) =
  match s with [&| x |] -> use_read_write x | _ -> ()
[%%expect{|
val ok_read_write : int ref slice -> unit = <fun>
|}]

let ok_read_write_imm (s : int ref slice_imm @ read_write) =
  match s with [&: x :] -> use_read_write x | _ -> ()
[%%expect{|
val ok_read_write_imm : int ref slice_imm -> unit = <fun>
|}]

let bad_read (s : int ref slice @ read) =
  match s with [&| x |] -> use_read_write x | _ -> ()
[%%expect{|
Line 2, characters 42-43:
2 |   match s with [&| x |] -> use_read_write x | _ -> ()
                                              ^
Error: This value is "read"
         because it is an element of the slice at line 2, characters 15-23
         which is "read".
       However, the highlighted expression is expected to be "read_write".
|}]

let bad_read_imm (s : int ref slice_imm @ read) =
  match s with [&: x :] -> use_read_write x | _ -> ()
[%%expect{|
Line 2, characters 42-43:
2 |   match s with [&: x :] -> use_read_write x | _ -> ()
                                              ^
Error: This value is "read"
         because it is an element of the slice at line 2, characters 15-23
         which is "read".
       However, the highlighted expression is expected to be "read_write".
|}]

let bad_write (s : int ref slice @ write) =
  match s with [&| x |] -> use_read_write x | _ -> ()
[%%expect{|
Line 2, characters 15-23:
2 |   match s with [&| x |] -> use_read_write x | _ -> ()
                   ^^^^^^^^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its elements is being read.
|}]

let bad_write_imm (s : int ref slice_imm @ write) =
  match s with [&: x :] -> use_read_write x | _ -> ()
[%%expect{|
Line 2, characters 42-43:
2 |   match s with [&: x :] -> use_read_write x | _ -> ()
                                              ^
Error: This value is "write"
         because it is an element of the slice at line 2, characters 15-23
         which is "write".
       However, the highlighted expression is expected to be "read_write".
|}]

let bad_immutable (s : int ref slice @ immutable) =
  match s with [&| x |] -> use_read_write x | _ -> ()
[%%expect{|
Line 2, characters 15-23:
2 |   match s with [&| x |] -> use_read_write x | _ -> ()
                   ^^^^^^^^
Error: This value is "immutable"
       but is expected to be "read" or "read_write"
         because its elements is being read.
|}]

let bad_immutable_imm (s : int ref slice_imm @ immutable) =
  match s with [&: x :] -> use_read_write x | _ -> ()
[%%expect{|
Line 2, characters 42-43:
2 |   match s with [&: x :] -> use_read_write x | _ -> ()
                                              ^
Error: This value is "immutable"
         because it is an element of the slice at line 2, characters 15-23
         which is "immutable".
       However, the highlighted expression is expected to be "read_write".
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

let use_global_addr : ('a : any). 'a addr @ global -> unit = fun _ -> ()
let use_unique_addr : ('a : any). 'a addr @ unique -> unit = fun _ -> ()
let use_uncontended_addr_imm : ('a : any). 'a addr_imm -> unit = fun _ -> ()
[%%expect{|
val use_global_addr : ('a : any). 'a addr -> unit = <fun>
val use_unique_addr : ('a : any). 'a addr @ unique -> unit = <fun>
val use_uncontended_addr_imm : ('a : any). 'a addr_imm -> unit = <fun>
|}]

(* The addresses of elements have the mode of the slice... *)
let bad_local (s : string slice @ local) =
  match s with [&| deref_ a |] -> use_global_addr a | _ -> ()
[%%expect{|
Line 2, characters 50-51:
2 |   match s with [&| deref_ a |] -> use_global_addr a | _ -> ()
                                                      ^
Error: This value is "local" to the parent region
         because it is an address derived from the value at line 2, characters 15-30
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]

let bad_contended_imm (s : int ref slice_imm @ contended) =
  match s with [&: deref_ a :] -> use_uncontended_addr_imm a | _ -> ()
[%%expect{|
Line 2, characters 59-60:
2 |   match s with [&: deref_ a :] -> use_uncontended_addr_imm a | _ -> ()
                                                               ^
Error: This value is "contended"
         because it is an address derived from the value at line 2, characters 15-30
         which is "contended".
       However, the highlighted expression is expected to be "uncontended".
|}]

(* ...not the mode of the elements, which are aliased here *)
let ok_unique (s : string slice @ unique) =
  match s with [&| deref_ a |] -> use_unique_addr a | _ -> ()
[%%expect{|
val ok_unique : string slice @ unique -> unit = <fun>
|}]

(* Binding the addresses of the elements of a mutable slice still requires
   reading the slice *)
let bad_write (s : int slice @ write) =
  match s with [&| deref_ _a |] -> () | _ -> ()
[%%expect{|
Line 2, characters 15-31:
2 |   match s with [&| deref_ _a |] -> () | _ -> ()
                   ^^^^^^^^^^^^^^^^
Error: This value is "write"
       but is expected to be "read" or "read_write"
         because its elements is being read.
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

(* The uniqueness analysis doesn't distinguish the elements and the rest of a
   slice. *)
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
