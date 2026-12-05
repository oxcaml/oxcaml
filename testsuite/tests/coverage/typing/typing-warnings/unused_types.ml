(* TEST
 flags = " -w +A -strict-sequence ";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-warnings/unused_types.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module Unused_rec : sig
end = struct
  type unused = A of unused
end
[%%expect.warn {|
File "_", line 2, characters 2-27:
Warning 34 [unused-type-declaration]: unused type unused.
File "_", line 2, characters 16-27:
Warning 37 [unused-constructor]: unused constructor A.
|}]
[%%expect.type {|
module Unused_rec : sig end
|}]
;;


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
[%%expect.warn {|
File "_", line 5, characters 12-27:
Warning 38 [unused-extension]: extension constructor Noone_builds_me is never used
  to build values. (However, this constructor appears in patterns.)
|}]
[%%expect.type {|
module Unused_extension_outside_patterns :
  sig type t = .. val falsity : t -> bool end
|}]
;;


module Unused_exception_exported_private : sig
  type exn += private Private_exn
end = struct
  exception Private_exn
end
[%%expect.warn {|
File "_", line 3, characters 2-23:
Warning 38 [unused-extension]: exception Private_exn is never used to build
  values. It is exported or rebound as a private extension.
|}]
[%%expect.type {|
module Unused_exception_exported_private :
  sig type exn += private Private_exn end
|}]
;;


module Unused_private_extension : sig
  type t
end = struct
  type t = ..
  type t += private Private_ext
end
[%%expect.warn {|
File "_", line 4, characters 20-31:
Warning 38 [unused-extension]: unused extension constructor Private_ext
|}]
[%%expect.type {|
module Unused_private_extension : sig type t end
|}]
;;


module Pr7438 : sig
end = struct
  module type S = sig type t = private [> `Foo] end
  module type X =
    sig type t = private [> `Foo | `Bar] include S with type t := t end
end
[%%expect.type {|
module Pr7438 : sig end
|}]


module Unused_mutable_field : sig end = struct
  type t = { a : int; mutable b : int }
  let foo () = { a = 0; b = 0 }
  let bar x = x.a, x.b
  let _ = foo, bar
end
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
end
[%%expect.type {|
module Unused_field_exported_private : sig type t = private { a : int; } end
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



