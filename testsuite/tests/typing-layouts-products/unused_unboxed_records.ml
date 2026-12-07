(* TEST
 flags = " -w +A -strict-sequence";
 oxpect;
*)

(* Adapted from [testsuite/tests/typing-warnings/unused_types.ml]. *)

module Unused_record : sig end = struct
  type t = #{ a : int; b : int }
  let foo (x : t) = x
  let _ = foo
end;;
[%%expect.warn {|
File "_", line 1, characters 14-22:
Warning 69 [unused-field]: unused unboxed record field a.
File "_", line 1, characters 23-30:
Warning 69 [unused-field]: unused unboxed record field b.
|}]
[%%expect.type {|
module Unused_record : sig end
|}]

module Unused_field : sig end = struct
  type t = #{ a : int }
  let foo () = #{ a = 0 }
  let _ = foo
end;;
[%%expect.warn {|
File "_", line 1, characters 14-21:
Warning 69 [unused-field]: unboxed record field a is never read.
  (However, this field is used to build or mutate values.)
File "_", lines 1-4, characters 0-3:
Warning 60 [unused-module]: unused module Unused_field.
|}]
[%%expect.type {|
module Unused_field : sig end
|}]

module Unused_field : sig end = struct
  type t = #{ a : int; b : int; c : int }
  let foo () = #{ a = 0; b = 0; c = 0 }
  let bar x = x.#a
  let baz #{ c; _ } = c
  let _ = foo, bar, baz
end;;
[%%expect.warn {|
File "_", line 1, characters 23-31:
Warning 69 [unused-field]: unboxed record field b is never read.
  (However, this field is used to build or mutate values.)
File "_", lines 1-6, characters 0-3:
Warning 60 [unused-module]: unused module Unused_field.
|}]
[%%expect.type {|
module Unused_field : sig end
|}]

module Unused_field_exported_private : sig
  type t = private #{ a : int }
end = struct
  type t = #{ a : int }
end;;
[%%expect.warn {|
File "_", line 1, characters 2-31:
Warning 34 [unused-type-declaration]: unused type t.
File "_", lines 1-4, characters 0-3:
Warning 60 [unused-module]: unused module Unused_field_exported_private.
|}]
[%%expect.type {|
module Unused_field_exported_private : sig type t = private #{ a : int; } end
|}]

module Unused_field_exported_private : sig
  type t = private #{ a : int }
end = struct
  type t = #{ a : int }
  let foo x = x.#a
  let _ = foo
end;;
[%%expect.warn {|
File "_", line 1, characters 2-31:
Warning 34 [unused-type-declaration]: unused type t.
File "_", lines 1-6, characters 0-3:
Warning 60 [unused-module]: unused module Unused_field_exported_private.
|}]
[%%expect.type {|
module Unused_field_exported_private : sig type t = private #{ a : int; } end
|}]

module Unused_field_disable_warning : sig
end = struct
  type t = #{ a: int; b:int } [@@warning "-unused-field"]
end;;
[%%expect.warn {|
File "_", line 2, characters 2-57:
Warning 34 [unused-type-declaration]: unused type t.
|}]
[%%expect.type {|
module Unused_field_disable_warning : sig end
|}]

module Unused_field_disable_one_warning : sig
end = struct
  type t = #{ a: int [@warning "-unused-field"]; b:int }
end;;
[%%expect.warn {|
File "_", line 2, characters 2-56:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 2, characters 49-54:
Warning 69 [unused-field]: unused unboxed record field b.
|}]
[%%expect.type {|
module Unused_field_disable_one_warning : sig end
|}]

(* No "never mutated" warning, as unboxed record fields can't be mutated *)
module Mutable_field_never_mutated : sig end = struct
  type t = #{ mutable a : int }
  let foo x = x.#a
  let _ = foo
end;;
[%%expect.warn {|
File "_", lines 1-4, characters 0-3:
Warning 60 [unused-module]: unused module Mutable_field_never_mutated.
|}]
[%%expect.type {|
module Mutable_field_never_mutated : sig end
|}]

(* Other unused field warnings still apply to [mutable] fields *)
module Mutable_field_unused : sig end = struct
  type t = #{ mutable a : int }
  let foo (x : t) = x
  let _ = foo
end;;
[%%expect.warn {|
File "_", line 1, characters 14-29:
Warning 69 [unused-field]: unused unboxed record field a.
|}]
[%%expect.type {|
module Mutable_field_unused : sig end
|}]

module Mutable_field_not_read : sig end = struct
  type t = #{ mutable a : int }
  let foo () = #{ a = 0 }
  let _ = foo
end;;
[%%expect.warn {|
File "_", line 1, characters 14-29:
Warning 69 [unused-field]: unboxed record field a is never read.
  (However, this field is used to build or mutate values.)
|}]
[%%expect.type {|
module Mutable_field_not_read : sig end
|}]

(****************************************************)
(* Using records via their implicit unboxed records *)

module Unused_field : sig end = struct
  type t = { a : int }
  let foo () = #{ a = 0 }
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
  let foo () = #{ a = 0; b = 0; c = 0 }
  let bar x = x.#a
  let baz #{ c; _ } = c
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

module Used_via_unboxed_export : sig
  type u = #{ a : int; b : int; c : int }
end = struct
  type t = { a : int; b : int; c : int }
  type u = t# = #{ a : int; b : int; c : int }

  let foo () = #{ a = 0; b = 0; c = 0 }
  let bar x = x.#a
  let baz #{ c; _ } = c
  let _ = foo, bar, baz
end;;
[%%expect.type {|
module Used_via_unboxed_export :
  sig type u = #{ a : int; b : int; c : int; } end
|}]

module Unused_field_exported_private : sig
  type t = private { a : int }
end = struct
  type t = { a : int }
  let foo x = x.#a
  let _ = foo
end;;
[%%expect.type {|
module Unused_field_exported_private : sig type t = private { a : int; } end
|}]

(* The boxed label still gets the "never mutated" warning *)
module Mutable_field_never_mutated : sig end = struct
  type t = { mutable a : int }
  let foo x = x.#a
  let _ = foo
end;;
[%%expect.warn {|
File "_", line 1, characters 13-28:
Warning 69 [unused-field]: mutable record field a is never mutated.
|}]
[%%expect.type {|
module Mutable_field_never_mutated : sig end
|}]
