(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-fstclassmod/package_constraints.ml, an expect test. *)

(* Packing a module checks the constraints of its package type, including
   those on types in submodules. *)
module type S = sig type t module N : sig type u end end
[%%expect.type {|
module type S = sig type t module N : sig type u end end
|}]
module M = struct type t = int module N = struct type u = int end end
[%%expect.type {|
module M : sig type t = int module N : sig type u = int end end
|}]
let p = (module M : S with type t = int and type N.u = int)
[%%expect.type {|
val p : (module S with type t = int and type N.u = int)
|}]


module type S2 = sig module N : sig module O : sig type u end end end
[%%expect.type {|
module type S2 = sig module N : sig module O : sig type u end end end
|}]
let q =
  (module struct module N = struct module O = struct type u = int end end end
    : S2 with type N.O.u = int)
[%%expect.type {|
val q : (module S2 with type N.O.u = int)
|}]


(* An unpacked module needs a known package type. *)
let f x = let module M = (val x) in ()
[%%expect.error {|
File "_", line 1, characters 25-32:
Error: The signature for this packaged module couldn't be inferred.
|}]


let f (x : int) = let module M = (val x) in ()
[%%expect.error {|
File "_", line 1, characters 33-40:
Error: This expression is not a packed module. It has type int
|}]


(* A module can only be unpacked from a package type whose constraints are
   closed. *)
module type T = sig type t end
[%%expect.type {|
module type T = sig type t end
|}]
let f (x : (module T with type t = 'a)) = let module M = (val x) in ()
[%%expect.error {|
File "_", line 1, characters 57-64:
Error: The type of this packed module contains variables:
       (module T with type t = 'a)
|}]


(* Packing a module whose type doesn't match the package type: a constrained
   type missing from the module, or with parameters. *)
module type U = sig type t end
[%%expect.type {|
module type U = sig type t end
|}]
module N = struct end
[%%expect.type {|
module N : sig end
|}]
let q = (module N : U with type t = int)
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: Signature mismatch:
       Modules do not match: sig end is not included in U
       The type t is required but not provided
       File "<phrase_9>", line 1, characters 20-26: Expected declaration
|}]


module P = struct type 'a t = 'a end
[%%expect.type {|
module P : sig type 'a t = 'a end
|}]
let r = (module P : U with type t = int)
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: Signature mismatch:
       Modules do not match: sig type 'a t = 'a end is not included in U
       Type declarations do not match:
         type 'a t = 'a
       is not included in
         type t
       They have different arities.
       File "<phrase_9>", line 1, characters 20-26: Expected declaration
       File "<phrase_12>", line 1, characters 18-32: Actual declaration
|}]

