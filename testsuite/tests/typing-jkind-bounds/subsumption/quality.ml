(* TEST
    flags = "-extension layouts_alpha -no-ikinds";
    oxpect;
*)

(* Test that not-best kinds are respected *)

module M : sig
  type 'a t : immutable_data with 'a
end = struct
  type 'a t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t end
       is not included in
         sig type 'a t : immutable_data with 'a end
       Type declarations do not match:
         type 'a t
       is not included in
         type 'a t : immutable_data with 'a
       The layout of the first is value
         because of the definition of t at file "<phrase_0>", line 3, characters 2-11.
       But the layout of the first must be a sublayout of value non_float
         because of the definition of t at file "<phrase_0>", line 1, characters 2-36.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
       File "<phrase_0>", line 1, characters 2-36: Expected declaration
       File "<phrase_0>", line 3, characters 2-11: Actual declaration
|}]
[%%expect.type {|
|}]

(* This appears sound to accept. But it isn't. See the following test. *)
module M : sig
  type a
  type t : value mod portable with a
end = struct
  type a
  type t
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type a type t end
       is not included in
         sig type a type t : value mod portable with a end
       Type declarations do not match:
         type t
       is not included in
         type t : value mod portable with a
       The kind of the first is value
         because of the definition of t at file "<phrase_1>", line 5, characters 2-8.
       But the kind of the first must be a subkind of 
           value mod portable with a
         because of the definition of t at file "<phrase_1>", line 2, characters 2-36.
       File "<phrase_1>", line 2, characters 2-36: Expected declaration
       File "<phrase_1>", line 5, characters 2-8: Actual declaration
|}]
[%%expect.type {|
|}]

(* This test demonstrates why the above shouldn't be accepted. We can learn more about
   a via gadt refinement *)
type ('a, 'b) eq = Eq : ('a, 'a) eq

module M : sig
  type a
  type t : value mod portable with a
  val a_is_int : (a, int) eq
end = struct
  type a = int
  type t : value mod portable with a
  let a_is_int : (a, int) eq = Eq
end

let f (x : M.t @ nonportable) : M.t @ portable =
  match M.a_is_int with
  | Eq -> x
[%%expect.type {|
|}]

type a
type b = a
type u
type t : value mod global with a = u
[%%expect.error {|
File "_", line 1, characters 0-36:
Error: The kind of type u is value
         because of the definition of u at file "<phrase_7>", line 1, characters 0-6.
       But the kind of type u must be a subkind of value mod global with a/2
         because of the definition of t at file "<phrase_8>", line 1, characters 0-36.
|}]
[%%expect.type {|
|}]

module F (M : sig type t end) = struct
  module type S = sig
    type t : value mod global with M.t
  end
  type t
  module type T = S with type t = t
end
[%%expect.error {|
File "_", line 5, characters 18-35:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = t
       is not included in
         type t : value mod global with M.t
       The kind of the first is value
         because of the definition of t at file "<phrase_9>", line 4, characters 2-8.
       But the kind of the first must be a subkind of 
           value mod global with M.t
         because of the definition of t at file "<phrase_9>", line 2, characters 4-38.
       File "<phrase_9>", line 2, characters 4-38: Expected declaration
       File "<phrase_9>", line 5, characters 25-35: Actual declaration
|}]
[%%expect.type {|
|}]

module type S = sig
  type t
end

type a
module M : S with type t = a = struct
  type t = a
end
[%%expect.error {|
File "_", lines 1-2, characters 0-3:
Error: Illegal shadowing of included module M/2 by M/3.
File "_", lines 1-8, characters 0-3:
  Module M/2 came from this include.
File "_", line 1, characters 4-5:
  The value f has no valid type if M/2 is shadowed.
|}]

module _ : sig
  type t : value mod portable contended with M.t
end = struct
  type t : value mod portable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t : value mod portable end
       is not included in
         sig type t : value mod portable contended with M.t end
       Type declarations do not match:
         type t : value mod portable
       is not included in
         type t : value mod portable contended with M.t
       The kind of the first is value mod portable
         because of the definition of t at file "<phrase_13>", line 3, characters 2-29.
       But the kind of the first must be a subkind of 
           value mod portable contended with M.t
         because of the definition of t at file "<phrase_13>", line 1, characters 2-48.
       File "<phrase_13>", line 1, characters 2-48: Expected declaration
       File "<phrase_13>", line 3, characters 2-29: Actual declaration
|}]
[%%expect.type {|
|}]

module type S = sig
  type t
  type u = t
end

type a
module M : S with type t := a = struct
  type t = a
  type u = a
end

module M : sig
  type t : value mod portable contended with M.u
end = struct
  type t : value mod portable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t : value mod portable end
       is not included in
         sig type t : value mod portable contended with M.u end
       Type declarations do not match:
         type t : value mod portable
       is not included in
         type t : value mod portable contended with M.u
       The kind of the first is value mod portable
         because of the definition of t at file "<phrase_17>", line 3, characters 2-29.
       But the kind of the first must be a subkind of 
           value mod portable contended with M.u
         because of the definition of t at file "<phrase_17>", line 1, characters 2-48.
       File "<phrase_17>", line 1, characters 2-48: Expected declaration
       File "<phrase_17>", line 3, characters 2-29: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type a = [`a of string | `b]
  type t : value mod global with a
end = struct
  type a = [`a of string | `b]
  type t
end
(* CR layouts v2.8: this is fine to accept. Internal ticket 4294. *)
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type a = [ `a of string | `b ] type t end
       is not included in
         sig
           type a = [ `a of string | `b ]
           type t : value mod forkable unyielding
         end
       Type declarations do not match:
         type t
       is not included in
         type t : value mod forkable unyielding
       The kind of the first is value
         because of the definition of t at file "<phrase_18>", line 5, characters 2-8.
       But the kind of the first must be a subkind of 
           value mod forkable unyielding
         because of the definition of t at file "<phrase_18>", line 2, characters 2-34.
       File "<phrase_18>", line 2, characters 2-34: Expected declaration
       File "<phrase_18>", line 5, characters 2-8: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a u = [< `a of string | `b] as 'a
  type 'a t : value mod global with 'a u
end = struct
  type 'a u = [< `a of string | `b] as 'a
  type 'a t constraint 'a = [< `a of string | `b]
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type 'a u = 'a constraint 'a = [< `a of string | `b ]
           type 'a t constraint 'a = [< `a of string | `b ]
         end
       is not included in
         sig
           type 'a u = 'a constraint 'a = [< `a of string | `b ]
           type 'a t : value mod global with [< `a of string | `b ] u
             constraint 'a = [< `a of string | `b ]
         end
       Type declarations do not match:
         type 'a t constraint 'a = [< `a of string | `b ]
       is not included in
         type 'a t : value mod global with [< `a of string | `b ] u
           constraint 'a = [< `a of string | `b ]
       The kind of the first is value
         because of the definition of t at file "<phrase_19>", line 5, characters 2-49.
       But the kind of the first must be a subkind of 
           value mod global with [< `a of string | `b ] u
         because of the definition of t at file "<phrase_19>", line 2, characters 2-40.
       File "<phrase_19>", line 2, characters 2-40: Expected declaration
       File "<phrase_19>", line 5, characters 2-49: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a u = [< `a of (int -> int) | `b] as 'a
  type 'a t : value mod portable with 'a u
end = struct
  type 'a u = [< `a of (int -> int) | `b] as 'a
  type 'a t constraint 'a = [< `a of (int -> int) | `b]
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type 'a u = 'a constraint 'a = [< `a of int -> int | `b ]
           type 'a t constraint 'a = [< `a of int -> int | `b ]
         end
       is not included in
         sig
           type 'a u = 'a constraint 'a = [< `a of int -> int | `b ]
           type 'a t : value mod portable with [< `a of int -> int | `b ] u
             constraint 'a = [< `a of int -> int | `b ]
         end
       Type declarations do not match:
         type 'a t constraint 'a = [< `a of int -> int | `b ]
       is not included in
         type 'a t : value mod portable with [< `a of int -> int | `b ] u
           constraint 'a = [< `a of int -> int | `b ]
       The kind of the first is value
         because of the definition of t at file "<phrase_20>", line 5, characters 2-55.
       But the kind of the first must be a subkind of 
           value mod portable with [< `a of int -> int | `b ] u
         because of the definition of t at file "<phrase_20>", line 2, characters 2-42.
       File "<phrase_20>", line 2, characters 2-42: Expected declaration
       File "<phrase_20>", line 5, characters 2-55: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a u = [> `a of string | `b] as 'a
  type 'a t : value mod portable with 'a u
end = struct
  type 'a u = [> `a of string | `b] as 'a
  type 'a t constraint 'a = [> `a of string | `b]
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type 'a u = 'a constraint 'a = [> `a of string | `b ]
           type 'a t constraint 'a = [> `a of string | `b ]
         end
       is not included in
         sig
           type 'a u = 'a constraint 'a = [> `a of string | `b ]
           type 'a t : value mod portable with [> `a of string | `b ] u
             constraint 'a = [> `a of string | `b ]
         end
       Type declarations do not match:
         type 'a t constraint 'a = [> `a of string | `b ]
       is not included in
         type 'a t : value mod portable with [> `a of string | `b ] u
           constraint 'a = [> `a of string | `b ]
       The kind of the first is value
         because of the definition of t at file "<phrase_21>", line 5, characters 2-49.
       But the kind of the first must be a subkind of 
           value mod portable with [> `a of string | `b ] u
         because of the definition of t at file "<phrase_21>", line 2, characters 2-42.
       File "<phrase_21>", line 2, characters 2-42: Expected declaration
       File "<phrase_21>", line 5, characters 2-49: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type a = < value : string >
  type t : value mod global with a
end = struct
  type a = < value : string >
  type t
end
(* CR layouts v2.8: this is fine to accept. Internal ticket 5125. *)
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type a = < value : string > type t end
       is not included in
         sig type a = < value : string > type t : value mod global with a end
       Type declarations do not match:
         type t
       is not included in
         type t : value mod global with a
       The kind of the first is value
         because of the definition of t at file "<phrase_22>", line 5, characters 2-8.
       But the kind of the first must be a subkind of value mod global with a
         because of the definition of t at file "<phrase_22>", line 2, characters 2-34.
       File "<phrase_22>", line 2, characters 2-34: Expected declaration
       File "<phrase_22>", line 5, characters 2-8: Actual declaration
|}]
[%%expect.type {|
|}]

type gadt = Foo : int -> gadt
module M : sig
  type t : value mod portable with gadt
end = struct
  type t : value mod portable
end
[%%expect.type {|
|}]

type gadt = Foo : int -> gadt
module M : sig
  type t : value mod global with gadt
end = struct
  type t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t end
       is not included in
         sig type t : value mod forkable unyielding end
       Type declarations do not match:
         type t
       is not included in
         type t : value mod forkable unyielding
       The kind of the first is value
         because of the definition of t at file "<phrase_26>", line 3, characters 2-8.
       But the kind of the first must be a subkind of 
           value mod forkable unyielding
         because of the definition of t at file "<phrase_26>", line 1, characters 2-37.
       File "<phrase_26>", line 1, characters 2-37: Expected declaration
       File "<phrase_26>", line 3, characters 2-8: Actual declaration
|}]
[%%expect.type {|
|}]

type gadt = Foo : int -> gadt [@@unboxed]
module M : sig
  type t : value mod portable with gadt
end = struct
  type t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t end
       is not included in
         sig type t : value mod portable end
       Type declarations do not match:
         type t
       is not included in
         type t : value mod portable
       The kind of the first is value
         because of the definition of t at file "<phrase_28>", line 3, characters 2-8.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at file "<phrase_28>", line 1, characters 2-39.
       File "<phrase_28>", line 1, characters 2-39: Expected declaration
       File "<phrase_28>", line 3, characters 2-8: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type a = int ref * int
  type t : value mod contended with a
end = struct
  type a = int ref * int
  type t
end
[%%expect.type {|
|}]

module M : sig
  type a = #(int ref * int)
  type t : value mod contended with a
end = struct
  type a = #(int ref * int)
  type t
end
[%%expect.type {|
|}]

module M : sig
  type a = int -> int
  type t : value mod portable with a
end = struct
  type a = int -> int
  type t
end
[%%expect.type {|
|}]

module M : sig
  type a = { foo : 'a. 'a ref } [@@unboxed]
  type t : value mod contended with a
end = struct
  type a = { foo : 'a. 'a ref } [@@unboxed]
  type t
end
[%%expect.type {|
|}]

module M : sig
  type a = { foo : ('a : value). 'a }
  type t : value mod contended with a
end = struct
  type a = { foo : ('a : value). 'a }
  type t
end
(* CR layouts v2.8: If we ever give univars min mod-bounds, this should get
   rejected. Internal ticket 5746. *)
[%%expect.type {|
|}]

module M : sig
  type a = { foo : ('a : value). 'a } [@@unboxed]
  type t : value mod contended with a
end = struct
  type a = { foo : ('a : value). 'a } [@@unboxed]
  type t
end
(* CR layouts v2.8: If we ever give univars min mod-bounds, this should get
   rejected. Internal ticket 5746. *)
[%%expect.type {|
|}]

module type S = sig
  val nonportable_f : int -> int
end
type s = (module S)
module M : sig
  type t : value mod portable with s
end = struct
  type t
end
(* CR layouts v2.8: this should be accepted because module types should be best
   (once we start giving them proper kinds). Internal ticket 5126 *)
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t end
       is not included in
         sig type t : value mod portable with s end
       Type declarations do not match:
         type t
       is not included in
         type t : value mod portable with s
       The kind of the first is value
         because of the definition of t at file "<phrase_37>", line 3, characters 2-8.
       But the kind of the first must be a subkind of 
           value mod portable with s
         because of the definition of t at file "<phrase_37>", line 1, characters 2-36.
       File "<phrase_37>", line 1, characters 2-36: Expected declaration
       File "<phrase_37>", line 3, characters 2-8: Actual declaration
|}]
[%%expect.type {|
|}]

type a : value = private int
module M : sig
  type t : value mod portable with a
end = struct
  type t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t end
       is not included in
         sig type t : value mod portable end
       Type declarations do not match:
         type t
       is not included in
         type t : value mod portable
       The kind of the first is value
         because of the definition of t at file "<phrase_39>", line 3, characters 2-8.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at file "<phrase_39>", line 1, characters 2-36.
       File "<phrase_39>", line 1, characters 2-36: Expected declaration
       File "<phrase_39>", line 3, characters 2-8: Actual declaration
|}]
[%%expect.type {|
|}]

type a : value mod many = private string
module M : sig
  type t : value mod many portable with a
end = struct
  type t : value mod many
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t : value mod many end
       is not included in
         sig type t : value mod many portable end
       Type declarations do not match:
         type t : value mod many
       is not included in
         type t : value mod many portable
       The kind of the first is value mod many
         because of the definition of t at file "<phrase_41>", line 3, characters 2-25.
       But the kind of the first must be a subkind of value mod many portable
         because of the definition of t at file "<phrase_41>", line 1, characters 2-41.
       File "<phrase_41>", line 1, characters 2-41: Expected declaration
       File "<phrase_41>", line 3, characters 2-25: Actual declaration
|}]
[%%expect.type {|
|}]

type a = { foo : int -> int }
module M : sig
  type t : value mod portable with a
end = struct
  type t
end
[%%expect.type {|
|}]

type a = Foo of (int -> int)
module M : sig
  type t : value mod portable with a
end = struct
  type t
end
[%%expect.type {|
|}]

type a = ..
module M : sig
  type t : value mod portable with a
end = struct
  type t
end
[%%expect.type {|
|}]
