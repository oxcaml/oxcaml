(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-labeled-tuples/labeled_tuples.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Repeated labels *)
type t = x:int * bool * x:int
[%%expect.error {|
File "_", line 1, characters 9-29:
Error: This tuple type has two labels named x
|}]

let _ = 1, ~x:2, 3, ~x:4
[%%expect.error {|
File "_", line 1, characters 8-24:
Error: This tuple expression has two labels named x
|}]

let f (a, ~x, b, ~x:c) = ()
[%%expect.error {|
File "_", line 1, characters 6-22:
Error: This tuple pattern has two labels named x
|}]

(* Mutually-recursive definitions *)
let rec a = 1, ~lbl:b
and b = 2, ~lbl:a
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: The value a has type int * lbl:(int * lbl:'a)
       but an expression was expected of type 'a
       The type variable 'a occurs inside int * lbl:(int * lbl:'a)
|}]

(* Tuple containing labeled tuples *)
let tup = (~a:1, ~b:2), (~b:3, ~a:4), 5
[%%expect.type {|
val tup : (a:int * b:int) * (b:int * a:int) * int
|}]

module M : sig
  val f : (x:int * string) -> x:int * string
  val mk : unit -> x:bool * y:string
end = struct
  let f x = x
  let mk () = ~x:false, ~y:"hi"
end
[%%expect.type {|
module M :
  sig
    val f : (x:int * string) -> x:int * string
    val mk : unit -> x:bool * y:string
  end
|}]

(* Module inclusion failure *)
module X_int_int = struct
   type t = x:int * int
end
[%%expect.type {|
module X_int_int : sig type t = x:int * int end
|}]

module Y_int_int : sig
   type t = y:int * int
end = struct
   include X_int_int
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = x:int * int end
       is not included in
         sig type t = y:int * int end
       Type declarations do not match:
         type t = x:int * int
       is not included in
         type t = y:int * int
       The type x:int * int is not equal to the type y:int * int
       File "<phrase_7>", line 1, characters 3-23: Expected declaration
       File "<phrase_6>", line 1, characters 3-23: Actual declaration
|}]
