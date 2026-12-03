(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/let_rec_type_approximation.ml, an expect test. *)

(* The types of the definitions of a [let rec] are first approximated from
   their syntax (their function parameters and type annotations). These
   errors are found while approximating. *)

let rec f : ?x:int -> unit -> int = fun ?x () -> 1
[%%expect.type {|
val f : ?x:int -> unit -> int
|}]


let rec f = (fun ?x () -> 1 : ?x:('a. 'a) -> unit -> int)
[%%expect.error {|
File "_", line 1, characters 33-41:
Error: Optional parameters cannot be polymorphic
|}]


let rec f = fun ?(x : 'a. 'a -> 'a) () -> 1
[%%expect.error {|
File "_", line 1, characters 18-34:
Error: Optional parameters cannot be polymorphic
|}]


let rec f = ([] : (int, int) list)
[%%expect.error {|
File "_", line 1, characters 18-33:
Error: The type constructor list expects 1 argument(s),
       but is here applied to 2 argument(s)
|}]


let rec f : int -> int = fun (x : 'a. 'a -> 'a) -> 1
[%%expect.error {|
File "_", line 1, characters 30-46:
Error: This pattern matches values of type 'a. 'a -> 'a
       but a pattern was expected which matches values of type int
       Type 'a -> 'a is not compatible with type int
|}]


let rec f : int = (1 : string)
[%%expect.error {|
File "_", line 1, characters 18-30:
Error: This expression has type string but an expression was expected of type
         int
|}]


let rec f : int = ((assert false) :> string)
[%%expect.error {|
File "_", line 1, characters 18-44:
Error: This expression has type string but an expression was expected of type
         int
|}]


let rec f : int = fun x -> x
[%%expect.error {|
File "_", line 1, characters 18-28:
Error: This expression should not be a function, the expected type is int
|}]

