(* TEST
 expect;
*)

(* [inherit] fields are not made addressable *)

type ('a : any addressable) req
type ('a : bits8) req8
type ('a : bits8 addressable) req8a
[%%expect{|
type ('a : any addressable) req
type ('a : bits8) req8
type ('a : bits8 addressable) req8a
|}]

(**** The sole field of an unboxed record ****)

type t : bits8 = #{ inherit a : int8# }
[%%expect{|
type t = #{ inherit a : int8#; }
|}]

type t : bits8 addressable = #{ inherit a : int8# }
[%%expect{|
Line 1, characters 0-51:
1 | type t : bits8 addressable = #{ inherit a : int8# }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "t" is bits8
         because it is an unboxed record.
       But the layout of type "t" must be a sublayout of bits8 addressable
         because of the annotation on the declaration of the type t.
       Hint: Record fields marked "inherit" are not stored addressably.
|}]

(* No hint when removing [inherit] would not make the layouts agree *)
type t : bits16 addressable = #{ inherit a : int8# }
[%%expect{|
Line 1, characters 0-52:
1 | type t : bits16 addressable = #{ inherit a : int8# }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "t" is bits8
         because it is an unboxed record.
       But the layout of type "t" must be a sublayout of bits16 addressable
         because of the annotation on the declaration of the type t.
|}]

type t : bits16 = #{ inherit a : int8# }
[%%expect{|
Line 1, characters 0-40:
1 | type t : bits16 = #{ inherit a : int8# }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "t" is bits8
         because it is an unboxed record.
       But the layout of type "t" must be a sublayout of bits16
         because of the annotation on the declaration of the type t.
|}]

type t : void = #{ inherit u : unit# }
[%%expect{|
type t = #{ inherit u : unit#; }
|}]

(* On an addressable field, [inherit] changes nothing *)
type t : bits64 = #{ inherit i : int64_u }
type t : value = #{ inherit s : string }
type t : bits8 & bits16 = #{ inherit p : #(int8# * int16#) }
[%%expect{|
type t = #{ inherit i : int64_u; }
type t = #{ inherit s : string; }
type t = #{ inherit p : #(int8# * int16#); }
|}]
(* CR-someday layouts: Consider adding a warning for an [inherit] that has no
   effect, on a field or on a component of a product kind, like warning 183 for
   a redundant [addressable]. *)

type t = #{ inherit a : int8# @@ portable }
[%%expect{|
type t = #{ inherit a : int8# @@ portable; }
|}]

(* Fields of unknown kind *)
type ('a : any) t = #{ inherit a : 'a }
module M : sig
  type ('a : any) t : any
end = struct
  type ('a : any) t = #{ inherit a : 'a }
end
[%%expect{|
type ('a : any) t = #{ inherit a : 'a; }
module M : sig type ('a : any) t : any end
|}]

type ok = int8# t req8
[%%expect{|
type ok = int8# t req8
|}]

type bad = int8# t req8a
[%%expect{|
Line 1, characters 11-18:
1 | type bad = int8# t req8a
               ^^^^^^^
Error: This type "int8# t" should be an instance of type
         "('a : bits8 addressable)"
       The layout of int8# t is bits8
         because of the definition of t at line 1, characters 0-39.
       But the layout of int8# t must be a sublayout of bits8 addressable
         because of the definition of req8a at line 3, characters 0-35.
|}]

let f (x : 'a t) = (x : ('b : bits8))
[%%expect{|
val f : ('a : bits8). 'a t -> 'a t = <fun>
|}]

let f (x : 'a t) = (x : ('b : bits8 addressable))
[%%expect{|
val f : ('a : bits8 addressable). 'a t -> 'a t = <fun>
|}]

(* Expressions *)
type t = #{ inherit a : int8# }
let f (x : t) : ('b : bits8) = x
[%%expect{|
type t = #{ inherit a : int8#; }
val f : t -> t = <fun>
|}]

let f (x : t) : ('b : bits8 addressable) = x
[%%expect{|
Line 1, characters 43-44:
1 | let f (x : t) : ('b : bits8 addressable) = x
                                               ^
Error: The value "x" has type "t" but an expression was expected of type
         "('b : bits8 addressable)"
       The layout of t is bits8
         because of the definition of t at line 1, characters 0-31.
       But the layout of t must be a sublayout of bits8 addressable
         because of the annotation on the type variable 'b.
|}]
(* CR-someday layouts: The error just points to the definition of [t]. It
   could say a bit more, e.g., why it's not addressable *)

(* Nested *)
type u : bits8 = #{ inherit t : t }
type v : bits8 addressable = #{ t : t }
[%%expect{|
type u = #{ inherit t : t; }
type v = #{ t : t; }
|}]

(* [inherit] does not strip the addressability the field already has *)
type v = #{ a : int8# }
type w : bits8 = #{ inherit v : v }
[%%expect{|
type v = #{ a : int8#; }
Line 2, characters 0-35:
2 | type w : bits8 = #{ inherit v : v }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "w" is bits8 addressable
         because it is an unboxed record.
       But the layout of type "w" must be a sublayout of bits8
         because of the annotation on the declaration of the type w.
|}]

(**** [inherit] must agree between a signature and its implementation ****)

module M : sig
  type t = #{ inherit a : int8# }
end = struct
  type t = #{ a : int8# }
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = #{ a : int8# }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = #{ a : int8#; } end
       is not included in
         sig type t = #{ inherit a : int8#; } end
       Type declarations do not match:
         type t = #{ a : int8#; }
       is not included in
         type t = #{ inherit a : int8#; }
       Fields do not match:
         "a : int8#;"
       is not the same as:
         "inherit a : int8#;"
       The second is an inherit field and the first is not.
|}]

type t = #{ a : int8# }
type u = t = #{ inherit a : int8# }
[%%expect{|
type t = #{ a : int8#; }
Line 2, characters 0-35:
2 | type u = t = #{ inherit a : int8# }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "t"
       Fields do not match:
         "a : int8#;"
       is not the same as:
         "inherit a : int8#;"
       This is an inherit field and the original is not.
|}]

module M : sig
  type t = { inherit a : int8# }
end = struct
  type t = { a : int8# }
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { a : int8# }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { a : int8#; } end
       is not included in
         sig type t = { inherit a : int8#; } end
       Type declarations do not match:
         type t = { a : int8#; }
       is not included in
         type t = { inherit a : int8#; }
       Fields do not match:
         "a : int8#;"
       is not the same as:
         "inherit a : int8#;"
       The second is an inherit field and the first is not.
|}]

module M : sig
  type t = { a : int8# }
end = struct
  type t = { inherit a : int8# }
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { inherit a : int8# }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { inherit a : int8#; } end
       is not included in
         sig type t = { a : int8#; } end
       Type declarations do not match:
         type t = { inherit a : int8#; }
       is not included in
         type t = { a : int8#; }
       Fields do not match:
         "inherit a : int8#;"
       is not the same as:
         "a : int8#;"
       The first is an inherit field and the second is not.
|}]

module M : sig
  type t = { x : int; inherit a : int8# }
end = struct
  type t = { x : int; a : int8# }
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { x : int; a : int8# }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { x : int; a : int8#; } end
       is not included in
         sig type t = { x : int; inherit a : int8#; } end
       Type declarations do not match:
         type t = { x : int; a : int8#; }
       is not included in
         type t = { x : int; inherit a : int8#; }
       Fields do not match:
         "a : int8#;"
       is not the same as:
         "inherit a : int8#;"
       The second is an inherit field and the first is not.
|}]

module M : sig
  type t = { x : int; a : int8# }
end = struct
  type t = { x : int; inherit a : int8# }
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { x : int; inherit a : int8# }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { x : int; inherit a : int8#; } end
       is not included in
         sig type t = { x : int; a : int8#; } end
       Type declarations do not match:
         type t = { x : int; inherit a : int8#; }
       is not included in
         type t = { x : int; a : int8#; }
       Fields do not match:
         "inherit a : int8#;"
       is not the same as:
         "a : int8#;"
       The first is an inherit field and the second is not.
|}]

(* [inherit] must agree even when it has no effect *)
module M : sig
  type t = { inherit i : int }
end = struct
  type t = { i : int }
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { i : int }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { i : int; } end
       is not included in
         sig type t = { inherit i : int; } end
       Type declarations do not match:
         type t = { i : int; }
       is not included in
         type t = { inherit i : int; }
       Fields do not match:
         "i : int;"
       is not the same as:
         "inherit i : int;"
       The second is an inherit field and the first is not.
|}]

module M : sig
  type t = { i : int }
end = struct
  type t = { inherit i : int }
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { inherit i : int }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { inherit i : int; } end
       is not included in
         sig type t = { i : int; } end
       Type declarations do not match:
         type t = { inherit i : int; }
       is not included in
         type t = { i : int; }
       Fields do not match:
         "inherit i : int;"
       is not the same as:
         "i : int;"
       The first is an inherit field and the second is not.
|}]

(* The most precise kinds that these currently have. *)
(* CR box: Boxed records with an [inherit] field get kind [value_or_null], with
   no mode crossing. We should give them more precise (box) kinds. *)
type t : value_or_null (* non_pointer *) = { inherit a : int8# }
type u : bits8 = t#

type w : value_or_null (* non_pointer64 *) = { inherit w : int32_u }

[%%expect{|
type t = { inherit a : int8#; }
type u = t#
type w = { inherit w : int32_u; }
|}]

(* [inherit] on an addressable field is a no-op, so these get the same kinds as
   they would without [inherit]. *)
type t : immutable_data = { inherit i : int }
type ('a : value) tp : immutable_data with 'a = { inherit a : 'a list }

[%%expect{|
type t = { inherit i : int; }
type 'a tp = { inherit a : 'a list; }
|}]

(* [float] is already addressable, so [inherit] has no effect: this is still a
   flat float record, which has no unboxed version. *)
type tf : immutable_data = { inherit x : float }
type uf = tf#
[%%expect{|
type tf = { inherit x : float; }
Line 2, characters 10-13:
2 | type uf = tf#
              ^^^
Error: The type "tf" has no unboxed version.
Hint: Float records don't get unboxed versions.
|}]

(* Must be rejected *)
type t : value non_float = { inherit x : float# }
[%%expect{|
Line 1, characters 0-49:
1 | type t : value non_float = { inherit x : float# }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "t" is value_or_null
         because it's a boxed record type.
       But the layout of type "t" must be a sublayout of value non_float
         because of the annotation on the declaration of the type t.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* Also rejected within a recursive group, before the final kind is known *)
type ('a : value non_float) req_nf
type t = { inherit x : float# }
and u = t req_nf
[%%expect{|
type ('a : value non_float) req_nf
Line 2, characters 0-31:
2 | type t = { inherit x : float# }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error:
       The layout of t is value_or_null
         because it's a boxed record type.
       But the layout of t must be a sublayout of value non_float
         because of the definition of req_nf at line 1, characters 0-34.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

type ('a : any) tp : value_or_null (* any box *) = { inherit a : 'a }
type ('a : any) up : any with 'a = 'a tp#
[%%expect{|
type ('a : any) tp = { inherit a : 'a; }
type ('a : any) up = 'a tp#
|}]

(* CR box: This should succeed once we give refine the type of [tp] above,
   and we look through properly. *)
type ti : value non_pointer = int8# tp
[%%expect{|
Line 1, characters 0-38:
1 | type ti : value non_pointer = int8# tp
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "int8# tp" is value_or_null
         because of the definition of tp at line 1, characters 0-69.
       But the layout of type "int8# tp" must be a sublayout of
           value non_pointer
         because of the definition of ti at line 1, characters 0-38.
       Note: The layout of immediate is value non_pointer.
|}]

(* Boxed records with more than one field are still blocks *)
type t : immutable_data = { a : int; inherit b : int8# }
type u : immediate & bits8 inherit = t#

type tf : immutable_data = { a : float; inherit b : float# }
type uf : value & float64 inherit = tf#

type ('a : any) tp : immutable_data with 'a = { a : int; inherit b : 'a }
type ('a : any) up : immediate & any inherit with 'a = 'a tp#
[%%expect{|
type t = { a : int; inherit b : int8#; }
type u = t#
type tf = { a : float; inherit b : float#; }
type uf = tf#
type ('a : any) tp = { a : int; inherit b : 'a; }
type ('a : any) up = 'a tp#
|}]

type t : value & bits8 inherit = #{ a : int; inherit b : int8# }
[%%expect{|
type t = #{ a : int; inherit b : int8#; }
|}]


(**** [inherit] is only supported on the last field of a record ****)

type t = { inherit a : int8#; b : int }
[%%expect{|
Line 1, characters 11-29:
1 | type t = { inherit a : int8#; b : int }
               ^^^^^^^^^^^^^^^^^^
Error: "inherit" is only supported on the last field of a record
|}]

type t = #{ inherit a : int8#; b : int }
[%%expect{|
Line 1, characters 12-30:
1 | type t = #{ inherit a : int8#; b : int }
                ^^^^^^^^^^^^^^^^^^
Error: "inherit" is only supported on the last field of a record
|}]

(* A mutable field must be addressable *)
type t = #{ inherit mutable a : int8# }
[%%expect{|
Line 1, characters 12-37:
1 | type t = #{ inherit mutable a : int8# }
                ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: "inherit" fields cannot be mutable
|}]

(* An immutable [@atomic] field gets the atomic error, not the inherit one *)
type t = #{ inherit a : int8# [@atomic] }
[%%expect{|
Line 1, characters 12-39:
1 | type t = #{ inherit a : int8# [@atomic] }
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The label "a" must be mutable to be declared atomic.
|}]

(* [inherit] is not supported in [@@unboxed] records. *)

type t = { inherit a : int8# } [@@unboxed]
[%%expect{|
Line 1, characters 11-28:
1 | type t = { inherit a : int8# } [@@unboxed]
               ^^^^^^^^^^^^^^^^^
Error: "inherit" is not supported on "[@@unboxed]" records
|}]

type t = { inherit s : string } [@@unboxed]
[%%expect{|
Line 1, characters 11-29:
1 | type t = { inherit s : string } [@@unboxed]
               ^^^^^^^^^^^^^^^^^^
Error: "inherit" is not supported on "[@@unboxed]" records
|}]

type t = { inherit a : int8# } [@@ocaml.unboxed]
[%%expect{|
Line 1, characters 11-28:
1 | type t = { inherit a : int8# } [@@ocaml.unboxed]
               ^^^^^^^^^^^^^^^^^
Error: "inherit" is not supported on "[@@unboxed]" records
|}]

(* [inherit] is not supported in any constructors. *)

type t = A of { inherit a : int8# }
[%%expect{|
Line 1, characters 16-33:
1 | type t = A of { inherit a : int8# }
                    ^^^^^^^^^^^^^^^^^
Error: "inherit" is not supported on inlined records
|}]

type t = ..
type t += A of { inherit a : int8# }
[%%expect{|
type t = ..
Line 2, characters 17-34:
2 | type t += A of { inherit a : int8# }
                     ^^^^^^^^^^^^^^^^^
Error: "inherit" is not supported on inlined records
|}]

type t = A of { b : int; inherit a : int8# }
[%%expect{|
Line 1, characters 25-42:
1 | type t = A of { b : int; inherit a : int8# }
                             ^^^^^^^^^^^^^^^^^
Error: "inherit" is not supported on inlined records
|}]

type t = A of { inherit a : int8# } [@@unboxed]
[%%expect{|
Line 1, characters 16-33:
1 | type t = A of { inherit a : int8# } [@@unboxed]
                    ^^^^^^^^^^^^^^^^^
Error: "inherit" is not supported on inlined records
|}]

(**** [inherit] is not allowed with the flat float record attributes ****)

type t = { inherit a : float# } [@@represent_as_float_array]
[%%expect{|
Line 1, characters 11-29:
1 | type t = { inherit a : float# } [@@represent_as_float_array]
               ^^^^^^^^^^^^^^^^^^
Error: "inherit" fields are not allowed in records with "[@@represent_as_float_array]"
|}]

type t = { a : float#; inherit b : float# } [@@represent_as_float_array]
[%%expect{|
Line 1, characters 23-41:
1 | type t = { a : float#; inherit b : float# } [@@represent_as_float_array]
                           ^^^^^^^^^^^^^^^^^^
Error: "inherit" fields are not allowed in records with "[@@represent_as_float_array]"
|}]

(**** Block indices cannot go through [inherit] fields ****)

type t = { inherit a : int8# }
let bad () = (.a)
[%%expect{|
type t = { inherit a : int8#; }
Line 2, characters 15-16:
2 | let bad () = (.a)
                   ^
Error: Block indices cannot go through the "inherit" field "a".
|}]

type t = { b : int; inherit a : int8# }
let bad () = (.a)
[%%expect{|
type t = { b : int; inherit a : int8#; }
Line 2, characters 15-16:
2 | let bad () = (.a)
                   ^
Error: Block indices cannot go through the "inherit" field "a".
|}]

type a = #{ x : int; i : int8# }
type b = #{ y : int; inherit a : a }
type c = { z : int; b : b }
let bad () = (.b.#a.#i)
[%%expect{|
type a = #{ x : int; i : int8#; }
type b = #{ y : int; inherit a : a; }
type c = { z : int; b : b; }
Line 4, characters 18-19:
4 | let bad () = (.b.#a.#i)
                      ^
Error: Block indices cannot go through the "inherit" field "a".
|}]

(**** Recursive definitions ****)

(* Records with [inherit] fields are not pre-allocated *)
type boxed = { inherit f : float# }
type tagged = { inherit i : int8# }
let () =
  let rec get () = b, t
  and b = { f = #1.0 }
  and t = { i = #3s } in
  match get () with
  | { f = #1.0 }, { i = #3s } -> ()
  | _ -> assert false
[%%expect{|
type boxed = { inherit f : float#; }
type tagged = { inherit i : int8#; }
|}]

(* [inherit] is redundant here, so this is accepted...  *)
type t = { inherit i : int }
let rec f = fun () -> x
and x = { i = (let _ = f in 3) }
[%%expect{|
type t = { inherit i : int; }
val f : unit -> t = <fun>
val x : t = {i = 3}
|}]

(* ...but not when [inherit] is applied to something not addressable.
   This is conservative, since this might still be boxed as a block. *)
type t = { inherit i : float# }
let rec f = fun () -> x
and x = { i = (let _ = f in #3.0) }
[%%expect{|
type t = { inherit i : float#; }
Line 3, characters 8-35:
3 | and x = { i = (let _ = f in #3.0) }
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

(* A layout variable might be instantiated to a non-value, so we are
   conservative. *)
type ('a : any) t = { inherit x : 'a }
type r = R of r t
let rec x = { x = R x }
[%%expect{|
type ('a : any) t = { inherit x : 'a; }
type r = R of r t
Line 3, characters 12-23:
3 | let rec x = { x = R x }
                ^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
