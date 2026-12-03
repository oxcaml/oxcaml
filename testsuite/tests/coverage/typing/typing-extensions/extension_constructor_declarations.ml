(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-extensions/extension_constructor_declarations.ml, an expect test. *)

(* Rebinding an extension constructor gives it the type being extended. *)
type 'a ext = ..
[%%expect.type {|
type 'a ext = ..
|}]
type 'a ext += A of 'a
[%%expect.type {|
type 'a ext += A of 'a
|}]


(* An anonymous parameter can be used by the arguments of the rebound
   constructor: it is then named. *)
type _ ext += B = A
[%%expect.type {|
type 'a ext += B of 'a
|}]


(* An inline record argument is kept. *)
type 'a ext += C of { x : 'a }
[%%expect.type {|
type 'a ext += C of { x : 'a; }
|}]
type 'a ext += D = C
[%%expect.type {|
type 'a ext += D of { x : 'a; }
|}]


(* The constructor must belong to the extended type. *)
type u = ..
[%%expect.type {|
type u = ..
|}]
type u += E = A
[%%expect.error {|
File "_", line 1, characters 14-15:
Error: The constructor A has type 'a ext but was expected to be of type u
|}]


(* Unbound type variables are not allowed in extension constructors or
   exceptions. *)
type u += F of < .. >
[%%expect.error {|
File "_", line 1, characters 10-21:
Error: A type variable is unbound in this extension constructor.
       In type < .. > as 'a the variable 'a is unbound
|}]


exception G of < .. >
[%%expect.error {|
File "_", line 1, characters 0-21:
Error: A type variable is unbound in this extension constructor.
       In type < .. > as 'a the variable 'a is unbound
|}]


(* The declaration of the type of a rebound constructor must match the one
   of the extended type: here, the constructor's type only has parameters
   of kind [value]. *)
type ('a : any) any_ext = ..
[%%expect.type {|
type ('a : any) any_ext = ..
|}]
type 'a value_ext = 'a any_ext = ..
[%%expect.type {|
type 'a value_ext = 'a any_ext = ..
|}]
type 'a value_ext += H of 'a
[%%expect.type {|
type 'a value_ext += H of 'a
|}]
type ('a : any) any_ext += I = H
[%%expect.error {|
File "_", line 1, characters 31-32:
Error: The constructor H extends type value_ext
       whose declaration does not match the declaration of type any_ext
|}]

