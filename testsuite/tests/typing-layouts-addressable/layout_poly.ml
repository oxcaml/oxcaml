(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* [@layout_poly] accepts variables bounded at [any addressable]: each use
   site gets the shared fresh sort, additionally constrained to be
   addressable. *)

external id_addressable : ('a : any addressable). 'a -> 'a = "%identity"
  [@@layout_poly]
[%%expect.type {|
external id_addressable : ('a : any addressable). 'a -> 'a = "%identity"
  [@@layout_poly]
|}]

type b8a : bits8 addressable

type b8 : bits8
[%%expect.type {|
type b8a : bits8 addressable
type b8 : bits8
|}]

(* Usable at addressable kinds *)
let f (x : string) = id_addressable x

let g (x : int64_u) = id_addressable x

let h (x : b8a) = id_addressable x

let i (x : #(int64_u * string)) = id_addressable x
[%%expect.type {|
val f : string -> string
val g : int64_u -> int64_u
val h : b8a -> b8a
val i : #(int64_u * string) -> #(int64_u * string)
|}]

(* Rejected at unaddressable kinds *)
let bad (x : b8) = id_addressable x
[%%expect.error {|
Line 1, characters 34-35:
1 | let bad (x : b8) = id_addressable x
                                      ^
Error: The value "x" has type "b8" but an expression was expected of type
         "('a : '_representable_layout_1 addressable)"
       The layout of b8 is bits8
         because of the definition of b8 at line 3, characters 0-15.
       But the layout of b8 must be addressable
         because we must know concretely how to return a function result.
|}]
[%%expect.principal {|
Line 1, characters 34-35:
1 | let bad (x : b8) = id_addressable x
                                      ^
Error: The value "x" has type "b8" but an expression was expected of type
         "('a : '_representable_layout_1 addressable)"
       The layout of b8 is bits8
         because of the definition of b8 at line 3, characters 0-15.
       But the layout of b8 must be addressable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
|}]

let bad (x : float#) = id_addressable x
[%%expect.error {|
Line 1, characters 38-39:
1 | let bad (x : float#) = id_addressable x
                                          ^
Error: The value "x" has type "float#" but an expression was expected of type
         "('a : '_representable_layout_2 addressable)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be addressable
         because we must know concretely how to return a function result.
|}]
[%%expect.principal {|
Line 1, characters 38-39:
1 | let bad (x : float#) = id_addressable x
                                          ^
Error: The value "x" has type "float#" but an expression was expected of type
         "('a : '_representable_layout_2 addressable)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be addressable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
|}]

(* ...including at an unboxed product with an unaddressable component *)
let bad (x : #(float# * string)) = id_addressable x
[%%expect.error {|
Line 1, characters 50-51:
1 | let bad (x : #(float# * string)) = id_addressable x
                                                      ^
Error: The value "x" has type "#(float# * string)"
       but an expression was expected of type
         "('a : '_representable_layout_3 addressable)"
       The layout of #(float# * string) is float64 & value non_float
         because it is an unboxed tuple.
       But the layout of #(float# * string) must be addressable
         because we must know concretely how to return a function result.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.principal {|
Line 1, characters 50-51:
1 | let bad (x : #(float# * string)) = id_addressable x
                                                      ^
Error: The value "x" has type "#(float# * string)"
       but an expression was expected of type
         "('a : '_representable_layout_3 addressable)"
       The layout of #(float# * string) is float64 & value non_float
         because it is an unboxed tuple.
       But the layout of #(float# * string) must be addressable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* We can constrain an unfilled variable to always be addressable *)
let ok64 x =
  let _ = id_addressable x in
  (x : int64_u)
[%%expect.type {|
val ok64 : int64_u -> int64_u
|}]

let bad x =
  let _ = id_addressable x in
  (x : float#)
[%%expect.error {|
Line 3, characters 3-4:
3 |   (x : float#)
       ^
Error: The value "x" has type "('a : '_representable_layout_4 addressable)"
       but an expression was expected of type "float#"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be addressable
         because it's the type of a variable bound by a `let`.
|}]

let nested (x : b8a) = id_addressable (id_addressable x)
[%%expect.type {|
val nested : b8a -> b8a
|}]

(* Variables at [any] and [any addressable] share the same sort, but only
   the latter is constrained to be addressable *)
external magic_to_addressable :
  ('a : any) ('b : any addressable). 'a -> 'b = "%identity"
  [@@layout_poly]
[%%expect.type {|
external magic_to_addressable : ('a : any) ('b : any addressable). 'a -> 'b
  = "%identity" [@@layout_poly]
|}]

let ok (x : int64_u) : int64_u = magic_to_addressable x
[%%expect.type {|
val ok : int64_u -> int64_u
|}]

(* The shared sort is [bits8]; [b8a]'s kind [bits8 addressable] satisfies the
   result's bound... *)
let ok8 (x : b8) : b8a = magic_to_addressable x
[%%expect.type {|
val ok8 : b8 -> b8a
|}]

(* ...but [b8]'s kind [bits8] does not *)
let bad (x : b8) : b8 = magic_to_addressable x
[%%expect.error {|
Line 1, characters 24-46:
1 | let bad (x : b8) : b8 = magic_to_addressable x
                            ^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "('a : bits8 addressable)"
       but an expression was expected of type "b8"
       The layout of b8 is bits8
         because of the definition of b8 at line 3, characters 0-15.
       But the layout of b8 must be a sublayout of bits8 addressable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
|}]

(* The sort really is shared between ['a] and ['b]: the argument sets it to
   [bits64], which does not unify with [b8a]'s [bits8 addressable] *)
let bad (x : int64_u) : b8a = magic_to_addressable x
[%%expect.error {|
Line 1, characters 51-52:
1 | let bad (x : int64_u) : b8a = magic_to_addressable x
                                                       ^
Error: The value "x" has type "int64_u" but an expression was expected of type
         "('a : bits8)"
       The layout of int64_u is bits64
         because it is the primitive type int64_u.
       But the layout of int64_u must be a sublayout of bits8
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
|}]
[%%expect.principal {|
Line 1, characters 30-52:
1 | let bad (x : int64_u) : b8a = magic_to_addressable x
                                  ^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "('a : bits64)"
       but an expression was expected of type "b8a"
       The layout of b8a is bits8 addressable
         because of the definition of b8a at line 1, characters 0-28.
       But the layout of b8a must be a sublayout of bits64
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
|}]

(* CR layouts: Meets for addressable are incomplete! See
   [Jkind.Layout.intersection].

   We should make these complete through "fixing the kind system." *)
let ok y =
  let _ : (_ : bits8 addressable) = magic_to_addressable y in
  (y : b8)
[%%expect.type {|
val ok : b8 -> b8
|}]

let bad y =
  let _ : (_ : bits8 addressable) = magic_to_addressable y in
  (y : b8a)
[%%expect.error {|
Line 3, characters 3-4:
3 |   (y : b8a)
       ^
Error: The value "y" has type "('a : bits8)"
       but an expression was expected of type "b8a"
       The layout of b8a is bits8 addressable
         because of the definition of b8a at line 1, characters 0-28.
       But the layout of b8a must be a sublayout of bits8
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
|}]

(* Constraining the kind through the expected result no longer works:
   propagating it into the application sets the shared sort first, which
   hits the same incompleteness. *)
let bad (y : b8a) =
  let _ : (_ : bits8 addressable) = magic_to_addressable y in
  (y : b8a)
[%%expect.error {|
Line 2, characters 57-58:
2 |   let _ : (_ : bits8 addressable) = magic_to_addressable y in
                                                             ^
Error: The value "y" has type "b8a" but an expression was expected of type
         "('a : bits8)"
       The layout of b8a is bits8 addressable
         because of the definition of b8a at line 1, characters 0-28.
       But the layout of b8a must be a sublayout of bits8
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
|}]
[%%expect.principal {|
val bad : b8a -> b8a
|}]

(* okay if we constrain the kind earlier *)
let bad (y : b8a) =
  let _ = (magic_to_addressable : (_ : bits8 addressable) -> _) y in
  (y : b8a)
[%%expect.type {|
val bad : b8a -> b8a
|}]

(* [@layout_poly] still requires a variable at layout [any] (possibly made
   addressable) *)
external bad_ext : ('a : value addressable). 'a -> 'a = "%identity"
  [@@layout_poly]
[%%expect.warn {|
Line 1, characters 31-42:
1 | external bad_ext : ('a : value addressable). 'a -> 'a = "%identity"
                                   ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value".
|}]
[%%expect.error {|
Line 1, characters 19-53:
1 | external bad_ext : ('a : value addressable). 'a -> 'a = "%identity"
                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: "[@layout_poly]" on this external declaration has no
       effect. Consider removing it or adding a type
       variable for it to operate on.
|}]

(* Regression test for an intermediary version of [addressable]: Intersecting
   [value & value] with [any addressable] wraps the internal representation of
   the kind redundantly (a product of values is already addressable); [f] must
   print and behave like [f_plain]. *)
type r = #{ a : string; b : string }

let f_plain (x : ('a : value & value)) = x

let g_plain (y : r) = f_plain y
[%%expect.type {|
type r = #{ a : string; b : string; }
val f_plain : ('a : value & value). 'a -> 'a
val g_plain : r -> r
|}]

let f (x : ('a : value & value)) = id_addressable x

let g (y : r) = f y
[%%expect.type {|
val f : ('a : value & value). 'a -> 'a
val g : r -> r
|}]

(* [any & any] also meets [any addressable], even though [any] itself is not
   addressable. *)
let f_any (x : ('a : any & any)) = id_addressable x

let g_any (y : r) = f_any y
[%%expect.type {|
val f_any : ('a : value_or_null & value_or_null). 'a -> 'a
val g_any : r -> r
|}]

(* Applying [id_addressable] to the record directly: the component sorts are
   not yet known addressable when the product is decomposed, and are
   constrained only when the fields are checked. *)
let d (y : r) = id_addressable y
[%%expect.type {|
val d : r -> r
|}]

(* Constraining types with product kinds to be addressable (in a way that
   exercises [Jkind.decompose_product] because the kind stored on the
   declaration of [mixed_pair] is approximate). *)

type ('a : any) mixed_pair = #{ a : 'a; b : string }

let ok (y : b8a mixed_pair) = id_addressable y
[%%expect.type {|
type ('a : any) mixed_pair = #{ a : 'a; b : string; }
val ok : b8a mixed_pair -> b8a mixed_pair
|}]

let bad (y : b8 mixed_pair) = id_addressable y
[%%expect.error {|
Line 1, characters 45-46:
1 | let bad (y : b8 mixed_pair) = id_addressable y
                                                 ^
Error: The value "y" has type "b8 mixed_pair"
       but an expression was expected of type
         "('a : ('_representable_layout_5 & value_or_null) addressable)"
       The layout of b8 mixed_pair is bits8 & value non_float
         because of the definition of mixed_pair at line 1, characters 0-52.
       But the layout of b8 mixed_pair must be addressable
         because we must know concretely how to return a function result.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.principal {|
Line 1, characters 45-46:
1 | let bad (y : b8 mixed_pair) = id_addressable y
                                                 ^
Error: The value "y" has type "b8 mixed_pair"
       but an expression was expected of type
         "('a : ('_representable_layout_5 & value_or_null) addressable)"
       The layout of b8 mixed_pair is bits8 & value non_float
         because of the definition of mixed_pair at line 1, characters 0-52.
       But the layout of b8 mixed_pair must be addressable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
