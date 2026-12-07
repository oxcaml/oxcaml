(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)

module Unused : sig
end = struct
  type unused = int
end
;;
[%%expect.warn {|
File "_", line 2, characters 2-19:
Warning 34 [unused-type-declaration]: unused type unused.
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
File "_", line 3, characters 2-27:
Warning 34 [unused-type-declaration]: unused type unused.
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
File "_", line 2, characters 2-27:
Warning 34 [unused-type-declaration]: unused type unused.
File "_", line 2, characters 16-27:
Warning 37 [unused-constructor]: unused constructor A.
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
File "_", line 3, characters 11-12:
Warning 37 [unused-constructor]: unused constructor T.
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
File "_", line 4, characters 11-12:
Warning 37 [unused-constructor]: constructor T is never used to build values.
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
File "_", line 3, characters 11-12:
Warning 37 [unused-constructor]: constructor T is never used to build values.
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
File "_", line 3, characters 19-20:
Warning 37 [unused-constructor]: unused constructor T.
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
File "_", line 2, characters 2-26:
Warning 38 [unused-extension]: unused exception Nobody_uses_me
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
File "_", line 4, characters 12-26:
Warning 38 [unused-extension]: unused extension constructor Nobody_uses_me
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
File "_", line 4, characters 59-75:
Warning 38 [unused-extension]: unused extension constructor Nobody_uses_me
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
File "_", line 3, characters 2-32:
Warning 38 [unused-extension]: exception Nobody_constructs_me is never used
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
File "_", line 5, characters 12-27:
Warning 38 [unused-extension]: extension constructor Noone_builds_me is never used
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
File "_", line 3, characters 2-23:
Warning 38 [unused-extension]: exception Private_exn is never used to build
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
File "_", line 5, characters 12-23:
Warning 38 [unused-extension]: extension constructor Private_ext is never used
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
File "_", line 4, characters 20-31:
Warning 38 [unused-extension]: unused extension constructor Private_ext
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
File "_", line 2, characters 11-12:
Warning 37 [unused-constructor]: unused constructor A.
|}]
[%%expect.type {|
module Unused_type_disable_warning : sig end
|}]

module Unused_constructor_disable_warning : sig
end = struct
  type t = A [@@warning "-37"]
end;;
[%%expect.warn {|
File "_", line 2, characters 2-30:
Warning 34 [unused-type-declaration]: unused type t.
|}]
[%%expect.type {|
module Unused_constructor_disable_warning : sig end
|}]

module Unused_constructor_disable_one_warning : sig
end = struct
  type t = A [@warning "-37"] | B
end;;
[%%expect.warn {|
File "_", line 2, characters 2-33:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 2, characters 30-33:
Warning 37 [unused-constructor]: unused constructor B.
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
File "_", line 1, characters 13-21:
Warning 69 [unused-field]: unused record field a.
File "_", line 1, characters 22-29:
Warning 69 [unused-field]: unused record field b.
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
File "_", line 1, characters 13-20:
Warning 69 [unused-field]: record field a is never read.
  (However, this field is used to build or mutate values.)
File "_", lines 1-4, characters 0-3:
Warning 60 [unused-module]: unused module Unused_field.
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
File "_", line 1, characters 22-30:
Warning 69 [unused-field]: record field b is never read.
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
File "_", line 1, characters 22-37:
Warning 69 [unused-field]: mutable record field b is never mutated.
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
File "_", line 1, characters 2-30:
Warning 34 [unused-type-declaration]: unused type t.
File "_", lines 1-4, characters 0-3:
Warning 60 [unused-module]: unused module Unused_field_exported_private.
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
File "_", line 3, characters 22-37:
Warning 69 [unused-field]: mutable record field b is never mutated.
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
File "_", line 2, characters 2-56:
Warning 34 [unused-type-declaration]: unused type t.
|}]
[%%expect.type {|
module Unused_field_disable_warning : sig end
|}]

module Unused_field_disable_one_warning : sig
end = struct
  type t = { a: int [@warning "-unused-field"]; b:int }
end;;
[%%expect.warn {|
File "_", line 2, characters 2-55:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 2, characters 48-53:
Warning 69 [unused-field]: unused record field b.
|}]
[%%expect.type {|
module Unused_field_disable_one_warning : sig end
|}]

(* Locally abstract types *)

let u (type unused) = ()
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value u.
File "_", line 1, characters 12-18:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val u : unit
|}]

let u = fun (type unused) -> ()
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value u.
File "_", line 1, characters 18-24:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val u : unit
|}]

let u : type unused. unit = ()
[%%expect.warn {|
File "_", line 1, characters 13-19:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val u : unit
|}]

let f (type unused) x = x
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 12-18:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f = fun (type unused) x -> x
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 18-24:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f = fun (type unused) x -> x
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 18-24:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f (type used unused) (x : used) = x
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 17-23:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val f : 'used -> 'used
|}]

let f = fun (type used unused) (x : used) -> x

[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 23-29:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val f : 'used -> 'used
|}]

let f : type used unused. used -> used = fun x -> x

[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 18-24:
Warning 34 [unused-type-declaration]: unused type unused.
|}]
[%%expect.type {|
val f : 'used -> 'used
|}]

let f (type unused1 unused2) x = x
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 12-19:
Warning 34 [unused-type-declaration]: unused type unused1.
File "_", line 1, characters 20-27:
Warning 34 [unused-type-declaration]: unused type unused2.
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f = fun (type unused1 unused2) x -> x

[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 18-25:
Warning 34 [unused-type-declaration]: unused type unused1.
File "_", line 1, characters 26-33:
Warning 34 [unused-type-declaration]: unused type unused2.
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f : type unused1 unused2. 'a -> 'a = fun x -> x

[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 1, characters 13-20:
Warning 34 [unused-type-declaration]: unused type unused1.
File "_", line 1, characters 21-28:
Warning 34 [unused-type-declaration]: unused type unused2.
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

let f (x1 : int as 'unused1) (x2 : int as 'unused2)
      (x3 : int as 'used1) (x4 : 'used1) (x5 : 'used2) = (x1, x2, x3, x4, x5)

[%%expect.warn {|
File "_", line 1, characters 20-27:
Warning 34 [unused-type-declaration]: unused type alias 'unused1.
File "_", line 1, characters 43-50:
Warning 34 [unused-type-declaration]: unused type alias 'unused2.
|}]
[%%expect.type {|
val f : int -> int -> int -> int -> 'used2 -> int * int * int * int * 'used2
|}]

type 'a t = [> `A] as 'a

[%%expect.type {|
type 'a t = 'a constraint 'a = [> `A ]
|}]
