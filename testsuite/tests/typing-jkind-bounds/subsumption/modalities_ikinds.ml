(* TEST
    flags = "-extension layouts_alpha -w -220";
    oxpect;
*)

(* Some tests below use deliberately redundant modifiers; silence the warning. *)
[@@@warning "-211"]
[%%expect.type {|
|}]

module M : sig
  type ('a, 'b) t : immutable_data with 'a
end = struct
  type ('a, 'b) t : immutable_data with 'a @@ portable
end
[%%expect.type {|
module M : sig type ('a, 'b) t : immutable_data with 'a end
|}]

module M : sig
  type ('a, 'b) t : immutable_data with 'a @@ portable
end = struct
  type ('a, 'b) t : immutable_data with 'a
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type ('a, 'b) t : immutable_data with 'a end
       is not included in
         sig type ('a, 'b) t : immutable_data with 'a @@ portable end
       Type declarations do not match:
         type ('a, 'b) t : immutable_data with 'a
       is not included in
         type ('a, 'b) t : immutable_data with 'a @@ portable
       The kind of the first is immutable_data with 'a
         because of the definition of t at file "<phrase_2>", line 3, characters 2-42.
       But the kind of the first must be a subkind of 
           immutable_data with 'a @@ portable
         because of the definition of t at file "<phrase_2>", line 1, characters 2-54.
       
       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
       File "<phrase_2>", line 1, characters 2-54: Expected declaration
       File "<phrase_2>", line 3, characters 2-42: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data with 'a
end = struct
  type 'a t : immutable_data with 'a @@ portable
end
[%%expect.type {|
module M : sig type 'a t : immutable_data with 'a end
|}]

module M : sig
  type 'a t : value mod portable
end = struct
  type 'a t : immutable_data with 'a @@ portable
end
[%%expect.type {|
module M : sig type 'a t : value mod portable end
|}]

module M : sig
  type 'a t : mutable_data with 'a @@ portable
end = struct
  type 'a t : mutable_data with 'a @@ portable
end
[%%expect.type {|
module M : sig type 'a t : mutable_data with 'a @@ portable end
|}]

type 'a u : immutable_data with 'a @@ contended
type 'a t : value mod portable = 'a u
[%%expect.type {|
type ('a : value mod portable) t = 'a u
|}]

module M : sig
  type 'a t : value mod global
end = struct
  type 'a t : immediate with 'a @@ global
end
[%%expect.type {|
module M : sig type 'a t : value mod global end
|}]

module M : sig
  type 'a t : value mod contended
end = struct
  type 'a t : immutable_data with 'a @@ contended
end
[%%expect.type {|
module M : sig type 'a t : value mod contended end
|}]

type 'a u : immutable_data with 'a @@ many
type 'a t : value mod many = 'a u
[%%expect.type {|
type 'a t = 'a u
|}]

module M : sig
  type 'a t : value mod aliased
end = struct
  type 'a t : immediate with 'a @@ aliased
end
[%%expect.type {|
module M : sig type 'a t : value mod aliased end
|}]

module M : sig
  type 'a t : value mod global many portable contended
end = struct
  type 'a t : immediate with 'a @@ aliased many contended global portable
end
[%%expect.type {|
module M : sig type 'a t : value mod global many portable contended end
|}]

module Direct_middle_bound_saturates_with_bound : sig
  type 'a t : value mod shared
end = struct
  type 'a t : value mod shared with 'a @@ shared
end
[%%expect.type {|
module Direct_middle_bound_saturates_with_bound :
  sig type 'a t : value mod shared end
|}]

module Incomparable_middle_bound_remains_relevant : sig
  type 'a t : value mod shared
end = struct
  type 'a t : value mod shared with 'a @@ corrupted
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : value mod shared with 'a end
       is not included in
         sig type 'a t : value mod shared end
       Type declarations do not match:
         type 'a t : value mod shared with 'a
       is not included in
         type 'a t : value mod shared
       The kind of the first is value mod shared with 'a
         because of the definition of t at file "<phrase_15>", line 3, characters 2-51.
       But the kind of the first must be a subkind of value mod shared
         because of the definition of t at file "<phrase_15>", line 1, characters 2-30.
       File "<phrase_15>", line 1, characters 2-30: Expected declaration
       File "<phrase_15>", line 3, characters 2-51: Actual declaration
|}]
[%%expect.type {|
|}]

module Incomparable_middle_bounds_with_constrained_parameter : sig
  type ('a : value mod shared) t : value mod contended
end = struct
  type ('a : value mod shared) t : value mod contended with 'a @@ corrupted
end
[%%expect.type {|
module Incomparable_middle_bounds_with_constrained_parameter :
  sig type ('a : value mod shared) t : value mod contended end
|}]

module External64_with_bound_is_middle : sig
  type ('a : value mod external64) t : value mod external_
end = struct
  type ('a : value mod external64) t : value mod external_
    with 'a @@ external64
end
[%%expect.error {|
File "_", lines 2-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type ('a : value mod external64) t
             : value mod external_ with 'a @@ external64
         end
       is not included in
         sig type ('a : value mod external64) t : value mod external_ end
       Type declarations do not match:
         type ('a : value mod external64) t
           : value mod external_ with 'a @@ external64
       is not included in
         type ('a : value mod external64) t : value mod external_
       The kind of the first is value mod external_ with 'a @@ external64
         because of the definition of t at file "<phrase_17>", lines 3-4, characters 2-25.
       But the kind of the first must be a subkind of value mod external_
         because of the definition of t at file "<phrase_17>", line 1, characters 2-58.
       
       The first mode-crosses less than the second along:
         externality: mod external_ with 'a @@ external64 ≰ mod external_
       File "<phrase_17>", line 1, characters 2-58: Expected declaration
       File "<phrase_17>", lines 3-4, characters 2-25: Actual declaration
|}]
[%%expect.type {|
|}]

module Type_parameter_bound_saturates_with_bound : sig
  type ('a : value mod external64) t : value mod external_
    with 'a @@ external64
end = struct
  type ('a : value mod external64) t : value mod external_ with 'a
end
[%%expect.type {|
module Type_parameter_bound_saturates_with_bound :
  sig
    type ('a : value mod external64) t
      : value mod external_ with 'a @@ external64
  end
|}]

module M : sig
  type ('a, 'b) t : value mod portable
end = struct
  type ('a, 'b) t : value mod portable with 'a @@ portable with 'b @@ portable
end
[%%expect.type {|
module M : sig type ('a, 'b) t : value mod portable end
|}]

type ('a, 'b) t : value mod portable with 'a @@ portable with 'b @@ contended

module type S = sig
  type ('a, 'b) t : value mod portable
end

module type T = S with type ('a, 'b) t = ('a, 'b) t
[%%expect.error {|
File "_", line 1, characters 16-51:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type ('a, 'b) t = ('a, 'b) t
       is not included in
         type ('a, 'b) t : value mod portable
       The kind of the first is value mod portable with 'b
         because of the definition of t at file "<phrase_20>", line 1, characters 0-77.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at file "<phrase_21>", line 1, characters 2-38.
       File "<phrase_21>", line 1, characters 2-38: Expected declaration
       File "<phrase_22>", line 1, characters 23-51: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a, 'b) t : value mod portable with 'b
end = struct
  type ('a, 'b) t : value mod portable with 'a @@ portable with 'b @@ contended
end
[%%expect.type {|
module M : sig type ('a, 'b) t : value mod portable with 'b end
|}]

module M : sig
  type ('a, 'b) t : value mod portable with 'a @@ portable with 'b @@ contended
end = struct
  type ('a, 'b) t : value mod portable with 'b
end
[%%expect.type {|
module M : sig type ('a, 'b) t : value mod portable with 'b end
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a @@ portable with 'a
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : immutable_data with 'a end
       is not included in
         sig type 'a t : immutable_data with 'a @@ portable end
       Type declarations do not match:
         type 'a t : immutable_data with 'a
       is not included in
         type 'a t : immutable_data with 'a @@ portable
       The kind of the first is immutable_data with 'a
         because of the definition of t at file "<phrase_25>", line 3, characters 2-56.
       But the kind of the first must be a subkind of 
           immutable_data with 'a @@ portable
         because of the definition of t at file "<phrase_25>", line 1, characters 2-48.
       
       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
       File "<phrase_25>", line 1, characters 2-48: Expected declaration
       File "<phrase_25>", line 3, characters 2-56: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a with 'a @@ portable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : immutable_data with 'a end
       is not included in
         sig type 'a t : immutable_data with 'a @@ portable end
       Type declarations do not match:
         type 'a t : immutable_data with 'a
       is not included in
         type 'a t : immutable_data with 'a @@ portable
       The kind of the first is immutable_data with 'a
         because of the definition of t at file "<phrase_26>", line 3, characters 2-56.
       But the kind of the first must be a subkind of 
           immutable_data with 'a @@ portable
         because of the definition of t at file "<phrase_26>", line 1, characters 2-48.
       
       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
       File "<phrase_26>", line 1, characters 2-48: Expected declaration
       File "<phrase_26>", line 3, characters 2-56: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data with 'a
end = struct
  type 'a t : immutable_data with 'a @@ portable with 'a
end
[%%expect.type {|
module M : sig type 'a t : immutable_data with 'a end
|}]

type 'a u : value mod contended with 'a @@ global
type 'a t : value mod global = 'a u
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: The kind of type 'a u is value mod contended with 'a
         because of the definition of u at file "<phrase_28>", line 1, characters 0-49.
       But the kind of type 'a u must be a subkind of value mod global
         because of the definition of t at file "<phrase_29>", line 1, characters 0-35.
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ contended portable
end = struct
  type 'a t : immutable_data with 'a @@ contended with 'a @@ portable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : immutable_data with 'a end
       is not included in
         sig type 'a t : immutable_data with 'a @@ portable contended end
       Type declarations do not match:
         type 'a t : immutable_data with 'a
       is not included in
         type 'a t : immutable_data with 'a @@ portable contended
       The kind of the first is immutable_data with 'a
         because of the definition of t at file "<phrase_30>", line 3, characters 2-69.
       But the kind of the first must be a subkind of 
           immutable_data with 'a @@ portable contended
         because of the definition of t at file "<phrase_30>", line 1, characters 2-58.
       
       The first mode-crosses less than the second along:
         contention: mod contended with 'a ≰ mod contended
         portability: mod portable with 'a ≰ mod portable
       File "<phrase_30>", line 1, characters 2-58: Expected declaration
       File "<phrase_30>", line 3, characters 2-69: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ contended with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a @@ contended portable
end
[%%expect.type {|
module M : sig type 'a t : immutable_data with 'a end
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a @@ contended portable with 'a @@ portable many
end
[%%expect.type {|
module M : sig type 'a t : immutable_data with 'a @@ portable end
|}]

type ('a, 'b) u : immutable_data with 'a @@ portable with 'b @@ contended
type ('a, 'b) t : immutable_data with 'a @@ portable with 'b @@ contended = ('a, 'b) u
[%%expect.type {|
type ('a, 'b) t = ('a, 'b) u
|}]

module M : sig
  type ('a, 'b) t : immutable_data with 'a @@ portable with 'b @@ contended
end = struct
  type ('a, 'b) t : immutable_data with 'a @@ contended with 'b @@ portable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type ('a, 'b) t
             : immutable_data with 'a @@ contended with 'b @@ portable
         end
       is not included in
         sig
           type ('a, 'b) t
             : immutable_data with 'a @@ portable with 'b @@ contended
         end
       Type declarations do not match:
         type ('a, 'b) t
           : immutable_data with 'a @@ contended with 'b @@ portable
       is not included in
         type ('a, 'b) t
           : immutable_data with 'a @@ portable with 'b @@ contended
       The kind of the first is 
           immutable_data with 'a @@ contended with 'b @@ portable
         because of the definition of t at file "<phrase_35>", line 3, characters 2-75.
       But the kind of the first must be a subkind of 
           immutable_data with 'a @@ portable with 'b @@ contended
         because of the definition of t at file "<phrase_35>", line 1, characters 2-75.
       
       The first mode-crosses less than the second along:
         contention: mod contended with 'b ≰ mod contended with 'a
         portability: mod portable with 'a ≰ mod portable with 'b
       File "<phrase_35>", line 1, characters 2-75: Expected declaration
       File "<phrase_35>", line 3, characters 2-75: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a @@ portable contended portable
end
[%%expect.type {|
module M : sig type 'a t : immutable_data with 'a @@ portable end
|}]

type t : immutable_data with int ref @@ immutable

module type S = sig
  type t : immutable_data
end

module type T = S with type t = t
[%%expect.type {|
module type T = sig type t = t end
|}]

(* Test case for bug where type abbreviations incorrectly satisfy modal kinds.
   Before the fix, this was incorrectly accepted even though refs cannot be mod contended. *)
module type X = sig
  type t : value mod contended with t
end

module Xm : X = struct
  type t = int ref
end
[%%expect.type {|
module Xm : X
|}]

type q : value mod contended = Xm.t
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: The kind of type Xm.t is value mod contended with Xm.t
         because of the definition of t at file "<phrase_40>", line 1, characters 2-37.
       But the kind of type Xm.t must be a subkind of value mod contended
         because of the definition of q at file "<phrase_42>", line 1, characters 0-35.
|}]
[%%expect.type {|
|}]


module type X = sig
  type t : value mod contended portable with t

  val create : int -> t
  val set : t -> int -> unit
  val get : t -> int
end
[%%expect.type {|
module type X =
  sig
    type t : value mod portable contended with t
    val create : int -> t
    val set : t -> int -> unit
    val get : t -> int
  end
|}]

module Xm : X = struct
  type t = int ref

  let create n = ref n
  let set r n = r := n
  let get r = !r
end
[%%expect.type {|
module Xm : X
|}]


let fork (f : (unit -> unit) @ portable) = failwith "not implemented";;
[%%expect.type {|
val fork : (unit -> unit) @ portable -> 'a
|}]

(* Data race previously allowed by the compiler! *)
let r = Xm.create 0;;
fork (fun () -> Xm.set r 1)
[%%expect.error {|
File "_", line 1, characters 23-24:
Error: The value r is nonportable
       but is expected to be portable
         because it is used inside the function at file "<phrase_47>", line 1, characters 5-27
         which is expected to be portable.
|}];;
Xm.get r;;
[%%expect.type {|
- : int
|}]


(* Also data race, but this was already a type error: r' is contended *)
let r' = ref 0;;
fork (fun () -> r' := 1)
[%%expect.error {|
File "_", line 1, characters 16-18:
Error: This value is contended
         because it is used inside the function at file "<phrase_50>", line 1, characters 5-24
         which is expected to be portable.
       However, the highlighted expression is expected to be uncontended.
|}];;
!r'
[%%expect.type {|
- : int
|}]
