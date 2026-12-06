(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/univars_escape_recursive.ml, an expect test. *)

(* Unifying recursive object types with polymorphic methods re-enters the
   same polymorphic method, which checks that the univars of the enclosing
   methods don't escape into the other side. *)

type t1 = < m : 'b. 'b * (< m : 'c. 'c * 'bar > as 'bar) >
[%%expect.type {|
type t1 = < m : 'b. 'b * (< m : 'c. 'c * 'a > as 'a) >
|}]
type t2 = < m : 'a. 'a * 'foo > as 'foo
[%%expect.type {|
type t2 = < m : 'a. 'a * 'b > as 'b
|}]
let f (x : t1) : t2 = x
[%%expect.type {|
val f : t1 -> t2
|}]


(* The other side contains the enclosing method itself. *)
type t3 = < m : 'b. 'b * < m : 'c. 'c * 't3 > > as 't3
[%%expect.type {|
type t3 = < m : 'b. 'b * < m : 'c. 'c * 'a > > as 'a
|}]
let f (x : t3) : t2 = x
[%%expect.type {|
val f : t3 -> t2
|}]


(* An enclosing univar may occur in a parameter that the type ignores. *)
type 'a ign = int
[%%expect.type {|
type 'a ign = int
|}]
type t4 = < m : 'b. 'b * int * (< m : 'c. 'c * 'b ign * 'bar > as 'bar) >
[%%expect.type {|
type t4 = < m : 'b. 'b * int * (< m : 'c. 'c * 'b ign * 'a > as 'a) >
|}]
type t5 = < m : 'a. 'a * int * 'foo > as 'foo
[%%expect.type {|
type t5 = < m : 'a. 'a * int * 'b > as 'b
|}]
let f (x : t4) : t5 = x
[%%expect.type {|
val f : t4 -> t5
|}]


(* An enclosing polymorphic method with no univar on one side. *)
type t6 = < n : 'z. t1 * 'z >
[%%expect.type {|
type t6 = < n : 'z. t1 * 'z >
|}]
type t7 = < n : t2 * int >
[%%expect.type {|
type t7 = < n : t2 * int >
|}]
let f (x : t6) : t7 = x
[%%expect.error {|
File "_", line 1, characters 22-23:
Error: The value x has type t6 = < n : 'z. t1 * 'z >
       but an expression was expected of type t7 = < n : t2 * int >
       The method n has type 'z. t1 * 'z, but the expected method type was
       t2 * int
|}]


(* The univar of the enclosing method escapes. *)
type t8 = < m : 'b. 'b * ('b * < m : 'c. 'c * 'bar > as 'bar) >
[%%expect.type {|
type t8 = < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) >
|}]
type t9 = < m : 'a. 'a * ('a * 'foo) > as 'foo
[%%expect.type {|
type t9 = < m : 'a. 'a * ('a * 'b) > as 'b
|}]
let f (x : t8) : t9 = x
[%%expect.error {|
File "_", line 1, characters 22-23:
Error: The value x has type t8 but an expression was expected of type t9
       The method m has type 'c. 'c * ('a * < m : 'c. 'b >) as 'b,
       but the expected method type was 'a. 'a * ('a * < m : 'a. 'd >) as 'd
       The universal variable 'a would escape its scope
|}]


module M : sig type t = t1 end = struct type t = t2 end
[%%expect.type {|
module M : sig type t = t1 end
|}]

module M : sig type t = t2 end = struct type t = t1 end
[%%expect.type {|
module M : sig type t = t2 end
|}]

