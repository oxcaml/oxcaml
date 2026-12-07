(* TEST
    flags = "-extension layouts_alpha -no-ikinds -w -220";
    oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* Some tests below use deliberately redundant modifiers; silence the warning. *)
[@@@warning "-211"]

module M : sig
  type ('a, 'b) t : immutable_data with 'a
end = struct
  type ('a, 'b) t : immutable_data with 'a @@ portable
end

module M : sig
  type ('a, 'b) t : immutable_data with 'a @@ portable
end = struct
  type ('a, 'b) t : immutable_data with 'a
end
[%%expect.error {|
Lines 14-16, characters 6-3:
14 | ......struct
15 |   type ('a, 'b) t : immutable_data with 'a
16 | end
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
         because of the definition of t at line 15, characters 2-42.
       But the kind of the first must be a subkind of
           immutable_data with 'a @@ portable
         because of the definition of t at line 13, characters 2-54.

       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
|}]

module M : sig
  type 'a t : immutable_data with 'a
end = struct
  type 'a t : immutable_data with 'a @@ portable
end

module M : sig
  type 'a t : value mod portable
end = struct
  type 'a t : immutable_data with 'a @@ portable
end

module M : sig
  type 'a t : mutable_data with 'a @@ portable
end = struct
  type 'a t : mutable_data with 'a @@ portable
end

type 'a u : immutable_data with 'a @@ contended
type 'a t : value mod portable = 'a u
[%%expect.error {|
Line 20, characters 0-37:
20 | type 'a t : value mod portable = 'a u
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a u" is immutable_data with 'a @@ contended
         because of the definition of u at line 19, characters 0-47.
       But the kind of type "'a u" must be a subkind of value mod portable
         because of the definition of t at line 20, characters 0-37.

       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
|}]

module M : sig
  type 'a t : value mod global
end = struct
  type 'a t : immediate with 'a @@ global
end

module M : sig
  type 'a t : value mod contended
end = struct
  type 'a t : immutable_data with 'a @@ contended
end

type 'a u : immutable_data with 'a @@ many
type 'a t : value mod many = 'a u

module M : sig
  type 'a t : value mod aliased
end = struct
  type 'a t : immediate with 'a @@ aliased
end

module M : sig
  type 'a t : value mod global many portable contended
end = struct
  type 'a t : immediate with 'a @@ aliased many contended global portable
end

module M : sig
  type ('a, 'b) t : value mod portable
end = struct
  type ('a, 'b) t : value mod portable with 'a @@ portable with 'b @@ portable
end

type ('a, 'b) t : value mod portable with 'a @@ portable with 'b @@ contended

module type S = sig
  type ('a, 'b) t : value mod portable
end

module type T = S with type ('a, 'b) t = ('a, 'b) t
[%%expect.error {|
Line 40, characters 16-51:
40 | module type T = S with type ('a, 'b) t = ('a, 'b) t
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this "with" constraint, the new definition of "t"
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type ('a, 'b) t = ('a, 'b) t
       is not included in
         type ('a, 'b) t : value mod portable
       The kind of the first is value mod portable with 'b
         because of the definition of t at line 34, characters 0-77.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at line 37, characters 2-38.
|}]

module M : sig
  type ('a, 'b) t : value mod portable with 'b
end = struct
  type ('a, 'b) t : value mod portable with 'a @@ portable with 'b @@ contended
end

module M : sig
  type ('a, 'b) t : value mod portable with 'a @@ portable with 'b @@ contended
end = struct
  type ('a, 'b) t : value mod portable with 'b
end

module M : sig
  type 'a t : immutable_data with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a @@ portable with 'a
end
[%%expect.error {|
Lines 15-17, characters 6-3:
15 | ......struct
16 |   type 'a t : immutable_data with 'a @@ portable with 'a
17 | end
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
         because of the definition of t at line 16, characters 2-56.
       But the kind of the first must be a subkind of
           immutable_data with 'a @@ portable
         because of the definition of t at line 14, characters 2-48.

       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a with 'a @@ portable
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type 'a t : immutable_data with 'a with 'a @@ portable
5 | end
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
         because of the definition of t at line 4, characters 2-56.
       But the kind of the first must be a subkind of
           immutable_data with 'a @@ portable
         because of the definition of t at line 2, characters 2-48.

       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
|}]

module M : sig
  type 'a t : immutable_data with 'a
end = struct
  type 'a t : immutable_data with 'a @@ portable with 'a
end

type 'a u : value mod contended with 'a @@ global
type 'a t : value mod global = 'a u
[%%expect.error {|
Line 8, characters 0-35:
8 | type 'a t : value mod global = 'a u
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a u" is value mod contended with 'a
         because of the definition of u at line 7, characters 0-49.
       But the kind of type "'a u" must be a subkind of value mod global
         because of the definition of t at line 8, characters 0-35.
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ contended portable
end = struct
  type 'a t : immutable_data with 'a @@ contended with 'a @@ portable
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type 'a t : immutable_data with 'a @@ contended with 'a @@ portable
5 | end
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
         because of the definition of t at line 4, characters 2-69.
       But the kind of the first must be a subkind of
           immutable_data with 'a @@ portable contended
         because of the definition of t at line 2, characters 2-58.

       The first mode-crosses less than the second along:
         contention: mod contended with 'a ≰ mod contended
         portability: mod portable with 'a ≰ mod portable
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ contended with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a @@ contended portable
end

module M : sig
  type 'a t : immutable_data with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a @@ contended portable with 'a @@ portable many
end

type ('a, 'b) u : immutable_data with 'a @@ portable with 'b @@ contended
type ('a, 'b) t : immutable_data with 'a @@ portable with 'b @@ contended = ('a, 'b) u

module M : sig
  type ('a, 'b) t : immutable_data with 'a @@ portable with 'b @@ contended
end = struct
  type ('a, 'b) t : immutable_data with 'a @@ contended with 'b @@ portable
end
[%%expect.error {|
Lines 18-20, characters 6-3:
18 | ......struct
19 |   type ('a, 'b) t : immutable_data with 'a @@ contended with 'b @@ portable
20 | end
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
         because of the definition of t at line 19, characters 2-75.
       But the kind of the first must be a subkind of
           immutable_data with 'a @@ portable with 'b @@ contended
         because of the definition of t at line 17, characters 2-75.

       The first mode-crosses less than the second along:
         contention: mod contended with 'b ≰ mod contended with 'a
         portability: mod portable with 'a ≰ mod portable with 'b
|}]

module M : sig
  type 'a t : immutable_data with 'a @@ portable
end = struct
  type 'a t : immutable_data with 'a @@ portable contended portable
end

type t : immutable_data with int ref @@ immutable

module type S = sig
  type t : immutable_data
end

module type T = S with type t = t

(* Test case for bug where type abbreviations incorrectly satisfy modal kinds.
   Before the fix, this was incorrectly accepted even though refs cannot be mod contended. *)
module type X = sig
  type t : value mod contended with t
end

module Xm : X = struct
  type t = int ref
end

type q : value mod contended = Xm.t
[%%expect.error {|
Line 25, characters 0-35:
25 | type q : value mod contended = Xm.t
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "Xm.t" is value mod contended with Xm.t
         because of the definition of t at line 18, characters 2-37.
       But the kind of type "Xm.t" must be a subkind of value mod contended
         because of the definition of q at line 25, characters 0-35.
|}]


module type X = sig
  type t : value mod contended portable with t

  val create : int -> t
  val set : t -> int -> unit
  val get : t -> int
end

module Xm : X = struct
  type t = int ref

  let create n = ref n
  let set r n = r := n
  let get r = !r
end


let fork (f : (unit -> unit) @ portable) = failwith "not implemented";;

(* Data race previously allowed by the compiler! *)
let r = Xm.create 0;;
fork (fun () -> Xm.set r 1);;
Xm.get r;;
[%%expect.error {|
Line 22, characters 23-24:
22 | fork (fun () -> Xm.set r 1);;
                            ^
Error: The value "r" is "nonportable"
       but is expected to be "portable"
         because it is used inside the function at line 22, characters 5-27
         which is expected to be "portable".
|}]


(* Also data race, but this was already a type error: r' is contended *)
let r' = ref 0;;
fork (fun () -> r' := 1);;
!r'
[%%expect.error {|
Line 2, characters 16-18:
2 | fork (fun () -> r' := 1);;
                    ^^
Error: This value is "contended"
         because it is used inside the function at line 2, characters 5-24
         which is expected to be "portable".
       However, the highlighted expression is expected to be "uncontended".
|}]

module Direct_middle_bound_saturates_with_bound : sig
  type 'a t : value mod shared
end = struct
  type 'a t : value mod shared with 'a @@ shared
end

module Incomparable_middle_bound_remains_relevant : sig
  type 'a t : value mod shared
end = struct
  type 'a t : value mod shared with 'a @@ corrupted
end
[%%expect.error {|
Lines 9-11, characters 6-3:
 9 | ......struct
10 |   type 'a t : value mod shared with 'a @@ corrupted
11 | end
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
         because of the definition of t at line 10, characters 2-51.
       But the kind of the first must be a subkind of value mod shared
         because of the definition of t at line 8, characters 2-30.
|}]

module Incomparable_middle_bounds_with_constrained_parameter : sig
  type ('a : value mod shared) t : value mod contended
end = struct
  type ('a : value mod shared) t : value mod contended with 'a @@ corrupted
end

(* Non-modal axis: external_ in with-bounds *)

module External64_with_bound_is_middle : sig
  type ('a : value mod external64) t : value mod external_
end = struct
  type ('a : value mod external64) t : value mod external_
    with 'a @@ external64
end
[%%expect.error {|
Lines 11-14, characters 6-3:
11 | ......struct
12 |   type ('a : value mod external64) t : value mod external_
13 |     with 'a @@ external64
14 | end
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
         because of the definition of t at lines 12-13, characters 2-25.
       But the kind of the first must be a subkind of value mod external_
         because of the definition of t at line 10, characters 2-58.

       The first mode-crosses less than the second along:
         externality: mod external_ with 'a @@ external64 ≰ mod external_
|}]

module Type_parameter_bound_saturates_with_bound : sig
  type ('a : value mod external64) t : value mod external_
    with 'a @@ external64
end = struct
  type ('a : value mod external64) t : value mod external_ with 'a
end

(* [value mod portable external_ with 'a @@ external_]
  always crosses externality, but crosses [portable] with ['a] *)

module Crosses_portable_with_a : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t : value mod portable external_ with 'a @@ external_
end

module Doesn't_always_cross_portable : sig
  type 'a t : value mod portable
end = struct
  type 'a t : value mod portable external_ with 'a @@ external_
end
[%%expect.error {|
Lines 19-21, characters 6-3:
19 | ......struct
20 |   type 'a t : value mod portable external_ with 'a @@ external_
21 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           type 'a t : value mod portable external_ with 'a @@ external_
         end
       is not included in
         sig type 'a t : value mod portable end
       Type declarations do not match:
         type 'a t : value mod portable external_ with 'a @@ external_
       is not included in
         type 'a t : value mod portable
       The kind of the first is
           value mod portable external_ with 'a @@ external_
         because of the definition of t at line 20, characters 2-63.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at line 18, characters 2-32.

       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
|}]

module Always_crosses_external : sig
  type 'a t : value mod external_
end = struct
  type 'a t : value mod portable external_ with 'a @@ external_
end

(* with bound is ignored for external when it's with _ @@ external_ *)
module Check1 : sig
  type 'a t : value mod external_
end = struct
  type 'a t : value mod external_ with 'a @@ external_
end

module Check2 : sig
  type 'a t : value mod external_ with 'a @@ external_
end = struct
  type 'a t : value mod external_
end

(* [@@ internal] does nothing **)
module Check1 : sig
  type 'a t : value mod external_ with 'a
end = struct
  type 'a t : value mod external_ with 'a @@ internal
end

module Check2 : sig
  type 'a t : value mod external_ with 'a @@ internal
end = struct
  type 'a t : value mod external_ with 'a
end

(* [mod internal] does nothing *)

module Fails : sig
  type 'a t : value mod external_
end = struct
  type 'a t : value mod internal with 'a @@ external_
end
[%%expect.warn {|
Line 38, characters 24-32:
38 |   type 'a t : value mod internal with 'a @@ external_
                             ^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "internal" is the default bound on its axis, so it has no effect.
|}]
[%%expect.error {|
Lines 37-39, characters 6-3:
37 | ......struct
38 |   type 'a t : value mod internal with 'a @@ external_
39 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t end
       is not included in
         sig type 'a t : value mod external_ end
       Type declarations do not match:
         type 'a t
       is not included in
         type 'a t : value mod external_
       The kind of the first is value
         because of the definition of t at line 38, characters 2-53.
       But the kind of the first must be a subkind of value mod external_
         because of the definition of t at line 36, characters 2-33.
|}]

module Fails : sig
  type 'a t : value mod external_
end = struct
  type 'a t : value mod internal with 'a @@ internal
end
[%%expect.warn {|
Line 4, characters 24-32:
4 |   type 'a t : value mod internal with 'a @@ internal
                            ^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "internal" is the default bound on its axis, so it has no effect.
|}]
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type 'a t : value mod internal with 'a @@ internal
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t end
       is not included in
         sig type 'a t : value mod external_ end
       Type declarations do not match:
         type 'a t
       is not included in
         type 'a t : value mod external_
       The kind of the first is value
         because of the definition of t at line 4, characters 2-52.
       But the kind of the first must be a subkind of value mod external_
         because of the definition of t at line 2, characters 2-33.
|}]

(* Non-modal axes other than externality are not supported in with-bounds *)
type 'a t : value with 'a @@ non_null
[%%expect.error {|
Line 1, characters 29-37:
1 | type 'a t : value with 'a @@ non_null
                                 ^^^^^^^^
Error: Unrecognized modality non_null.
|}]

type 'a t : value with 'a @@ separable
[%%expect.error {|
Line 1, characters 29-38:
1 | type 'a t : value with 'a @@ separable
                                 ^^^^^^^^^
Error: Unrecognized modality separable.
|}]

(* singleton unboxed types *)

module M : sig
  type ('a : bits64) t : bits64 mod portable with 'a @@ external_
  (* CR layouts: the below type should also be [mod portable with 'a] *)
  type ('a : bits64) t2 : bits64 with 'a @@ external_
end = struct
  type ('a : bits64) t = { x : 'a } [@@unboxed]
  type ('a : bits64) t2 = #{ x : 'a t }
end

type 'a check_m_t_always_external : bits64 = 'a M.t
type 'a check_m_t2_always_external : bits64 = 'a M.t2

type 'a check_m_t_not_always_portable : any mod portable = 'a M.t
[%%expect.error {|
Line 13, characters 0-65:
13 | type 'a check_m_t_not_always_portable : any mod portable = 'a M.t
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a M.t" is bits64 mod portable with 'a
         because of the definition of t at line 2, characters 2-65.
       But the kind of type "'a M.t" must be a subkind of any mod portable
         because of the definition of check_m_t_not_always_portable at line 13, characters 0-65.
|}]

type 'a check_m_t2_not_always_portable : any mod portable = 'a M.t2
[%%expect.error {|
Line 1, characters 0-67:
1 | type 'a check_m_t2_not_always_portable : any mod portable = 'a M.t2
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a M.t2" is bits64
         because of the definition of t2 at line 4, characters 2-53.
       But the kind of type "'a M.t2" must be a subkind of any mod portable
         because of the definition of check_m_t2_not_always_portable at line 1, characters 0-67.
|}]

(* unboxed products *)

module M : sig
  type ('a : bits64) t : bits64 & bits64 mod portable with 'a @@ external_
end = struct
  type ('a : bits64) t = #('a * 'a)
end

type 'a check_m_t_always_external : bits64 & bits64 = 'a M.t

type 'a check_m_t_not_always_portable : any mod portable = 'a M.t
[%%expect.error {|
Line 9, characters 0-65:
9 | type 'a check_m_t_not_always_portable : any mod portable = 'a M.t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a M/2.t" is
           bits64 mod portable with 'a & bits64 mod portable with 'a
         because of the definition of t at line 2, characters 2-74.
       But the kind of type "'a M/2.t" must be a subkind of any mod portable
         because of the definition of check_m_t_not_always_portable at line 9, characters 0-65.
|}]


(* inheriting a with-bound from a field *)
type 'a t : value mod external_ portable with 'a @@ external_

type 'a check : value & void mod external_ portable with 'a @@ external_
  = #{ a : 'a t; u : unit# }
[%%expect.error {|
Line 1, characters 0-61:
1 | type 'a t : value mod external_ portable with 'a @@ external_
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/3".
Line 7, characters 0-49:
7 | type t : immutable_data with int ref @@ immutable
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 13, characters 0-33:
13 | module type T = S with type t = t
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  The module type "T" has no valid type if "t/2" is shadowed.
|}]

type 'a not_always_portable : any mod portable
  = #{ a : 'a t; u : unit# }
[%%expect.error {|
Lines 1-2, characters 0-28:
1 | type 'a not_always_portable : any mod portable
2 |   = #{ a : 'a t; u : unit# }
Error: The kind of type "not_always_portable" is
           value mod everything with 'a t & void mod everything with 'a t
         because it is an unboxed record.
       But the kind of type "not_always_portable" must be a subkind of
           any mod portable & any mod portable
         because of the annotation on the declaration of the type not_always_portable.
|}]

(* GADTs *)

type 'a t : value mod external_ portable with 'a @@ external_

type packed : value mod external_ = T : 'a t -> packed [@@unboxed]

type boxed_packed_not_external : value mod external_ = T : 'a t -> boxed_packed_not_external
[%%expect.error {|
Line 5, characters 0-92:
5 | type boxed_packed_not_external : value mod external_ = T : 'a t -> boxed_packed_not_external
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "boxed_packed_not_external" is
           immutable_data with (type : value) t/2
         because it's a boxed variant type.
       But the kind of type "boxed_packed_not_external" must be a subkind of
           value mod external_
         because of the annotation on the declaration of the type boxed_packed_not_external.
|}]

type packed_not_portable : value mod portable = T : 'a t -> packed_not_portable [@@unboxed]
[%%expect.error {|
Line 1, characters 0-91:
1 | type packed_not_portable : value mod portable = T : 'a t -> packed_not_portable [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "packed_not_portable" is
           value mod everything mod dynamic with (type : value) t/2
         because it's an @@unboxed variant type.
       But the kind of type "packed_not_portable" must be a subkind of
           value mod portable
         because of the annotation on the declaration of the type packed_not_portable.
|}]
