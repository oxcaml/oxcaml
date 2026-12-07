(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module Unused : sig
end = struct
  type unused = int
end
;;
[%%expect.warn {|
Line 3, characters 2-19:
3 |   type unused = int
      ^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
module Unused : sig end
|}]

module Unused_nonrec : sig
end = struct
  type nonrec used = int
  type nonrec unused = used
end
;;
[%%expect.warn {|
Line 4, characters 2-27:
4 |   type nonrec unused = used
      ^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
module Unused_nonrec : sig end
|}]

module Unused_rec : sig
end = struct
  type unused = A of unused
end
;;
[%%expect.warn {|
Line 3, characters 2-27:
3 |   type unused = A of unused
      ^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".

Line 3, characters 16-27:
3 |   type unused = A of unused
                    ^^^^^^^^^^^
Warning 37 [unused-constructor]: unused constructor "A".
|}]
[%%expect.type {|
module Unused_rec : sig end
|}]

module Used_constructor : sig
  type t
  val t : t
end = struct
  type t = T
  let t = T
end
;;
[%%expect.type {|
module Used_constructor : sig type t val t : t end
|}]

module Unused_constructor : sig
  type t
end = struct
  type t = T
end
;;
[%%expect.warn {|
Line 4, characters 11-12:
4 |   type t = T
               ^
Warning 37 [unused-constructor]: unused constructor "T".
|}]
[%%expect.type {|
module Unused_constructor : sig type t end
|}]

module Unused_constructor_outside_patterns : sig
  type t
  val nothing : t -> unit
end = struct
  type t = T
  let nothing = function
    | T -> ()
end
;;
[%%expect.warn {|
Line 5, characters 11-12:
5 |   type t = T
               ^
Warning 37 [unused-constructor]: constructor "T" is never used to build values.
  (However, this constructor appears in patterns.)
|}]
[%%expect.type {|
module Unused_constructor_outside_patterns :
  sig type t val nothing : t -> unit end
|}]

module Unused_constructor_exported_private : sig
  type t = private T
end = struct
  type t = T
end
;;
[%%expect.warn {|
Line 4, characters 11-12:
4 |   type t = T
               ^
Warning 37 [unused-constructor]: constructor "T" is never used to build values.
  Its type is exported as a private type.
|}]
[%%expect.type {|
module Unused_constructor_exported_private : sig type t = private T end
|}]

module Used_private_constructor : sig
  type t
  val nothing : t -> unit
end = struct
  type t = private T
  let nothing = function
    | T -> ()
end
;;
[%%expect.type {|
module Used_private_constructor : sig type t val nothing : t -> unit end
|}]

module Unused_private_constructor : sig
  type t
end = struct
  type t = private T
end
;;
[%%expect.warn {|
Line 4, characters 19-20:
4 |   type t = private T
                       ^
Warning 37 [unused-constructor]: unused constructor "T".
|}]
[%%expect.type {|
module Unused_private_constructor : sig type t end
|}]

module Exported_private_constructor : sig
  type t = private T
end = struct
  type t = private T
end
;;
[%%expect.type {|
module Exported_private_constructor : sig type t = private T end
|}]

module Used_exception : sig
  val e : exn
end = struct
  exception Somebody_uses_me
  let e = Somebody_uses_me
end
;;
[%%expect.type {|
module Used_exception : sig val e : exn end
|}]

module Used_extension_constructor : sig
  type t
  val t : t
end = struct
  type t = ..
  type t += Somebody_uses_me
  let t = Somebody_uses_me
end
;;
[%%expect.type {|
module Used_extension_constructor : sig type t val t : t end
|}]

module Unused_exception : sig
end = struct
  exception Nobody_uses_me
end
;;
[%%expect.warn {|
Line 3, characters 2-26:
3 |   exception Nobody_uses_me
      ^^^^^^^^^^^^^^^^^^^^^^^^
Warning 38 [unused-extension]: unused exception "Nobody_uses_me"
|}]
[%%expect.type {|
module Unused_exception : sig end
|}]

module Unused_extension_constructor : sig
  type t = ..
end = struct
  type t = ..
  type t += Nobody_uses_me
end
;;
[%%expect.warn {|
Line 5, characters 12-26:
5 |   type t += Nobody_uses_me
                ^^^^^^^^^^^^^^
Warning 38 [unused-extension]: unused extension constructor "Nobody_uses_me"
|}]
[%%expect.type {|
module Unused_extension_constructor : sig type t = .. end
|}]

module Unused_extension_disabled_warning : sig
  type t = ..
end = struct
  type t = ..
  type t += Dont_warn_on_me [@warning "-unused-extension"] | Nobody_uses_me
end
;;
[%%expect.warn {|
Line 5, characters 59-75:
5 |   type t += Dont_warn_on_me [@warning "-unused-extension"] | Nobody_uses_me
                                                               ^^^^^^^^^^^^^^^^
Warning 38 [unused-extension]: unused extension constructor "Nobody_uses_me"
|}]
[%%expect.type {|
module Unused_extension_disabled_warning : sig type t = .. end
|}]

module Unused_exception_outside_patterns : sig
  val falsity : exn -> bool
end = struct
  exception Nobody_constructs_me
  let falsity = function
    | Nobody_constructs_me -> true
    | _ -> false
end
;;
[%%expect.warn {|
Line 4, characters 2-32:
4 |   exception Nobody_constructs_me
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 38 [unused-extension]: exception "Nobody_constructs_me" is never used
  to build values. (However, this constructor appears in patterns.)
|}]
[%%expect.type {|
module Unused_exception_outside_patterns : sig val falsity : exn -> bool end
|}]

module Unused_extension_outside_patterns : sig
  type t = ..
  val falsity : t -> bool
end = struct
  type t = ..
  type t += Noone_builds_me
  let falsity = function
    | Noone_builds_me -> true
    | _ -> false
end
;;
[%%expect.warn {|
Line 6, characters 12-27:
6 |   type t += Noone_builds_me
                ^^^^^^^^^^^^^^^
Warning 38 [unused-extension]: extension constructor "Noone_builds_me" is never used
  to build values. (However, this constructor appears in patterns.)
|}]
[%%expect.type {|
module Unused_extension_outside_patterns :
  sig type t = .. val falsity : t -> bool end
|}]

module Unused_exception_exported_private : sig
  type exn += private Private_exn
end = struct
  exception Private_exn
end
;;
[%%expect.warn {|
Line 4, characters 2-23:
4 |   exception Private_exn
      ^^^^^^^^^^^^^^^^^^^^^
Warning 38 [unused-extension]: exception "Private_exn" is never used to build
  values. It is exported or rebound as a private extension.
|}]
[%%expect.type {|
module Unused_exception_exported_private :
  sig type exn += private Private_exn end
|}]

module Unused_extension_exported_private : sig
  type t = ..
  type t += private Private_ext
end = struct
  type t = ..
  type t += Private_ext
end
;;
[%%expect.warn {|
Line 6, characters 12-23:
6 |   type t += Private_ext
                ^^^^^^^^^^^
Warning 38 [unused-extension]: extension constructor "Private_ext" is never used
  to build values. It is exported or rebound as a private extension.
|}]
[%%expect.type {|
module Unused_extension_exported_private :
  sig type t = .. type t += private Private_ext end
|}]

module Used_private_extension : sig
  type t
  val nothing : t -> unit
end = struct
  type t = ..
  type t += private Private_ext
  let nothing = function
    | Private_ext | _ -> ()
end
;;
[%%expect.type {|
module Used_private_extension : sig type t val nothing : t -> unit end
|}]

module Unused_private_extension : sig
  type t
end = struct
  type t = ..
  type t += private Private_ext
end
;;
[%%expect.warn {|
Line 5, characters 20-31:
5 |   type t += private Private_ext
                        ^^^^^^^^^^^
Warning 38 [unused-extension]: unused extension constructor "Private_ext"
|}]
[%%expect.type {|
module Unused_private_extension : sig type t end
|}]

module Exported_private_extension : sig
  type t = ..
  type t += private Private_ext
end = struct
  type t = ..
  type t += private Private_ext
end
;;
[%%expect.type {|
module Exported_private_extension :
  sig type t = .. type t += private Private_ext end
|}]


module Pr7438 : sig
end = struct
  module type S = sig type t = private [> `Foo] end
  module type X =
    sig type t = private [> `Foo | `Bar] include S with type t := t end
end;;
[%%expect.type {|
module Pr7438 : sig end
|}]

module Unused_type_disable_warning : sig
end = struct
  type t = A [@@warning "-34"]
end;;
[%%expect.warn {|
Line 3, characters 11-12:
3 |   type t = A [@@warning "-34"]
               ^
Warning 37 [unused-constructor]: unused constructor "A".
|}]
[%%expect.type {|
module Unused_type_disable_warning : sig end
|}]

module Unused_constructor_disable_warning : sig
end = struct
  type t = A [@@warning "-37"]
end;;
[%%expect.warn {|
Line 3, characters 2-30:
3 |   type t = A [@@warning "-37"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "t".
|}]
[%%expect.type {|
module Unused_constructor_disable_warning : sig end
|}]

module Unused_constructor_disable_one_warning : sig
end = struct
  type t = A [@warning "-37"] | B
end;;
[%%expect.warn {|
Line 3, characters 2-33:
3 |   type t = A [@warning "-37"] | B
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "t".

Line 3, characters 30-33:
3 |   type t = A [@warning "-37"] | B
                                  ^^^
Warning 37 [unused-constructor]: unused constructor "B".
|}]
[%%expect.type {|
module Unused_constructor_disable_one_warning : sig end
|}]

module Unused_record : sig end = struct
  type t = { a : int; b : int }
  let foo (x : t) = x
  let _ = foo
end;;
[%%expect.warn {|
Line 2, characters 13-21:
2 |   type t = { a : int; b : int }
                 ^^^^^^^^
Warning 69 [unused-field]: unused record field "a".

Line 2, characters 22-29:
2 |   type t = { a : int; b : int }
                          ^^^^^^^
Warning 69 [unused-field]: unused record field "b".
|}]
[%%expect.type {|
module Unused_record : sig end
|}]

module Unused_field : sig end = struct
  type t = { a : int }
  let foo () = { a = 0 }
  let _ = foo
end;;
[%%expect.warn {|
Line 2, characters 13-20:
2 |   type t = { a : int }
                 ^^^^^^^
Warning 69 [unused-field]: record field "a" is never read.
  (However, this field is used to build or mutate values.)

Lines 1-5, characters 0-3:
1 | module Unused_field : sig end = struct
2 |   type t = { a : int }
3 |   let foo () = { a = 0 }
4 |   let _ = foo
5 | end..
Warning 60 [unused-module]: unused module "Unused_field".
|}]
[%%expect.type {|
module Unused_field : sig end
|}]

module Unused_field : sig end = struct
  type t = { a : int; b : int; c : int }
  let foo () = { a = 0; b = 0; c = 0 }
  let bar x = x.a
  let baz { c; _ } = c
  let _ = foo, bar, baz
end;;
[%%expect.warn {|
Line 2, characters 22-30:
2 |   type t = { a : int; b : int; c : int }
                          ^^^^^^^^
Warning 69 [unused-field]: record field "b" is never read.
  (However, this field is used to build or mutate values.)
|}]
[%%expect.type {|
module Unused_field : sig end
|}]

module Unused_mutable_field : sig end = struct
  type t = { a : int; mutable b : int }
  let foo () = { a = 0; b = 0 }
  let bar x = x.a, x.b
  let _ = foo, bar
end;;
[%%expect.warn {|
Line 2, characters 22-37:
2 |   type t = { a : int; mutable b : int }
                          ^^^^^^^^^^^^^^^
Warning 69 [unused-field]: mutable record field "b" is never mutated.
|}]
[%%expect.type {|
module Unused_mutable_field : sig end
|}]

module Unused_field_exported_private : sig
  type t = private { a : int }
end = struct
  type t = { a : int }
end;;
[%%expect.warn {|
Line 2, characters 2-30:
2 |   type t = private { a : int }
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "t".

Lines 1-5, characters 0-3:
1 | module Unused_field_exported_private : sig
2 |   type t = private { a : int }
3 | end = struct
4 |   type t = { a : int }
5 | end..
Warning 60 [unused-module]: unused module "Unused_field_exported_private".
|}]
[%%expect.type {|
module Unused_field_exported_private : sig type t = private { a : int; } end
|}]

module Unused_field_exported_private : sig
  type t = private { a : int }
end = struct
  type t = { a : int }
  let foo x = x.a
  let _ = foo
end;;
[%%expect.type {|
module Unused_field_exported_private : sig type t = private { a : int; } end
|}]

module Unused_mutable_field_exported_private : sig
  type t = private { a : int; mutable b : int }
end = struct
  type t = { a : int; mutable b : int }
  let foo () = { a = 0; b = 0 }
  let _ = foo
end;;
[%%expect.warn {|
Line 4, characters 22-37:
4 |   type t = { a : int; mutable b : int }
                          ^^^^^^^^^^^^^^^
Warning 69 [unused-field]: mutable record field "b" is never mutated.
|}]
[%%expect.type {|
module Unused_mutable_field_exported_private :
  sig type t = private { a : int; mutable b : int; } end
|}]

module Unused_field_disable_warning : sig
end = struct
  type t = { a: int; b:int } [@@warning "-unused-field"]
end;;
[%%expect.warn {|
Line 3, characters 2-56:
3 |   type t = { a: int; b:int } [@@warning "-unused-field"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "t".
|}]
[%%expect.type {|
module Unused_field_disable_warning : sig end
|}]

module Unused_field_disable_one_warning : sig
end = struct
  type t = { a: int [@warning "-unused-field"]; b:int }
end;;
[%%expect.warn {|
Line 3, characters 2-55:
3 |   type t = { a: int [@warning "-unused-field"]; b:int }
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "t".

Line 3, characters 48-53:
3 |   type t = { a: int [@warning "-unused-field"]; b:int }
                                                    ^^^^^
Warning 69 [unused-field]: unused record field "b".
|}]
[%%expect.type {|
module Unused_field_disable_one_warning : sig end
|}]

(* Locally abstract types *)

let u (type unused) = ()
[%%expect.warn {|
Line 1, characters 4-5:
1 | let u (type unused) = ()
        ^
Warning 32 [unused-value-declaration]: unused value "u".

Line 1, characters 12-18:
1 | let u (type unused) = ()
                ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val u : unit
|}]

let u = fun (type unused) -> ()
[%%expect.warn {|
Line 1, characters 4-5:
1 | let u = fun (type unused) -> ()
        ^
Warning 32 [unused-value-declaration]: unused value "u".

Line 1, characters 18-24:
1 | let u = fun (type unused) -> ()
                      ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val u : unit
|}]

let u : type unused. unit = ()
[%%expect.warn {|
Line 1, characters 13-19:
1 | let u : type unused. unit = ()
                 ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val u : unit
|}]

let f (type unused) x = x
[%%expect.warn {|
Line 1, characters 4-5:
1 | let f (type unused) x = x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 12-18:
1 | let f (type unused) x = x
                ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f = fun (type unused) x -> x
[%%expect.warn {|
Line 1, characters 4-5:
1 | let f = fun (type unused) x -> x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 18-24:
1 | let f = fun (type unused) x -> x
                      ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f = fun (type unused) x -> x
[%%expect.warn {|
Line 1, characters 4-5:
1 | let f = fun (type unused) x -> x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 18-24:
1 | let f = fun (type unused) x -> x
                      ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f (type used unused) (x : used) = x
[%%expect.warn {|
Line 1, characters 4-5:
1 | let f (type used unused) (x : used) = x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 17-23:
1 | let f (type used unused) (x : used) = x
                     ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val f : 'used -> 'used
|}]

let f = fun (type used unused) (x : used) -> x

[%%expect.warn {|
Line 1, characters 4-5:
1 | let f = fun (type used unused) (x : used) -> x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 23-29:
1 | let f = fun (type used unused) (x : used) -> x
                           ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val f : 'used -> 'used
|}]

let f : type used unused. used -> used = fun x -> x

[%%expect.warn {|
Line 1, characters 4-5:
1 | let f : type used unused. used -> used = fun x -> x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 18-24:
1 | let f : type used unused. used -> used = fun x -> x
                      ^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused".
|}]
[%%expect.type {|
val f : 'used -> 'used
|}]

let f (type unused1 unused2) x = x
[%%expect.warn {|
Line 1, characters 4-5:
1 | let f (type unused1 unused2) x = x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 12-19:
1 | let f (type unused1 unused2) x = x
                ^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused1".

Line 1, characters 20-27:
1 | let f (type unused1 unused2) x = x
                        ^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused2".
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f = fun (type unused1 unused2) x -> x

[%%expect.warn {|
Line 1, characters 4-5:
1 | let f = fun (type unused1 unused2) x -> x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 18-25:
1 | let f = fun (type unused1 unused2) x -> x
                      ^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused1".

Line 1, characters 26-33:
1 | let f = fun (type unused1 unused2) x -> x
                              ^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused2".
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f : type unused1 unused2. 'a -> 'a = fun x -> x

[%%expect.warn {|
Line 1, characters 4-5:
1 | let f : type unused1 unused2. 'a -> 'a = fun x -> x
        ^
Warning 32 [unused-value-declaration]: unused value "f".

Line 1, characters 13-20:
1 | let f : type unused1 unused2. 'a -> 'a = fun x -> x
                 ^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused1".

Line 1, characters 21-28:
1 | let f : type unused1 unused2. 'a -> 'a = fun x -> x
                         ^^^^^^^
Warning 34 [unused-type-declaration]: unused type "unused2".
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f (x1 : int as 'unused1) (x2 : int as 'unused2)
      (x3 : int as 'used1) (x4 : 'used1) (x5 : 'used2) = (x1, x2, x3, x4, x5)

[%%expect.warn {|
Line 1, characters 20-27:
1 | let f (x1 : int as 'unused1) (x2 : int as 'unused2)
                        ^^^^^^^
Warning 34 [unused-type-declaration]: unused type alias "'unused1".

Line 1, characters 43-50:
1 | let f (x1 : int as 'unused1) (x2 : int as 'unused2)
                                               ^^^^^^^
Warning 34 [unused-type-declaration]: unused type alias "'unused2".
|}]
[%%expect.type {|
val f : int -> int -> int -> int -> 'used2 -> int * int * int * int * 'used2
|}]

type 'a t = [> `A] as 'a

[%%expect.type {|
type 'a t = 'a constraint 'a = [> `A ]
|}]
