(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/substituted_type_functions_ikinds.ml, an expect test. *)

(* Destructively substituting a type function for a type in a signature
   substitutes it in the kinds of the other types of the signature: the kind of
   [u] depends on its parameter as the body of the type function does. *)

module type S = sig
  type 'a t
  type 'a u = U of 'a t * 'a t
end with type 'a t := 'a list
[%%expect.type {|
module type S = sig type 'a u = U of 'a list * 'a list end
|}]

module M : S = struct type 'a u = U of 'a list * 'a list end
[%%expect.type {|
module M : S
|}]


(* ['a list] is immutable data if ['a] is. *)
type ok : immutable_data = int M.u
[%%expect.type {|
type ok = int M.u
|}]


type bad : immutable_data = int ref M.u
[%%expect.error {|
File "_", line 1, characters 0-39:
Error: The kind of type int ref M.u is mutable_data
         because of the definition of u at file "<phrase_0>", line 2, characters 2-30.
       But the kind of type int ref M.u must be a subkind of immutable_data
         because of the definition of bad at file "<phrase_3>", line 1, characters 0-39.
|}]


(* The type function can ignore a parameter, and put another under a
   mutable type. *)
module type S2 = sig
  type ('a, 'b) t
  type 'a u = U of ('a, int) t
end with type ('a, 'b) t := 'b * 'a ref
[%%expect.type {|
module type S2 = sig type 'a u = U of (int * 'a ref) end
|}]

module M2 : S2 = struct type 'a u = U of (int * 'a ref) end
[%%expect.type {|
module M2 : S2
|}]


type ok2 : mutable_data = int M2.u
[%%expect.type {|
type ok2 = int M2.u
|}]


type bad2 : immutable_data = int M2.u
[%%expect.error {|
File "_", line 1, characters 0-37:
Error: The kind of type int M2.u is mutable_data
         because of the definition of u at file "<phrase_4>", line 2, characters 2-30.
       But the kind of type int M2.u must be a subkind of immutable_data
         because of the definition of bad2 at file "<phrase_7>", line 1, characters 0-37.
|}]

