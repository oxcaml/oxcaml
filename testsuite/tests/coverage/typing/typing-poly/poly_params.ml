(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-poly/poly_params.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let poly1 (id : 'a. 'a -> 'a) = id 3, id "three"
[%%expect.type {|
val poly1 : ('a. 'a -> 'a) -> int * string
|}]
;;

let _ = poly1 (let r = ref None in fun x -> r := Some x; x)
[%%expect.error {|
File "_", line 1, characters 14-59:
Error: This argument has type 'b -> 'b which is less general than
         'a. 'a -> 'a
|}]
;;

let rec poly5 : bool -> ('a. 'a -> 'a) -> int * string =
  fun p id ->
    if p then poly5 false id else id 5, id "five"
[%%expect.type {|
val poly5 : bool -> ('a. 'a -> 'a) -> int * string
|}]
;;

(* These examples are similar to the above, but demonstrate we only issue
   principality warnings for types that are genuinely polymorphic. Because,
   e.g., explicit quantification over a phantom parameter doesn't rely on
   inference order. *)
type 'a phantom_int = int
[%%expect.type {|
type 'a phantom_int = int
|}]

let use_phantom_int (f : ('a. 'a phantom_int) -> int) = f 42
[%%expect.type {|
val use_phantom_int : (('a. int) -> int) -> int
|}]

let phantom_principal1 p f =
  if p then use_phantom_int f else f 42
[%%expect.type {|
val phantom_principal1 : bool -> (('a. int) -> int) -> int
|}]
;;

(* Following the existing behaviour for polymorphic methods, you can
   subtype from a polymorphic parameter to a monomorphic
   parameter. Elsewhere it still behaves as invariant. *)
type p1 = (bool -> bool) -> int
[%%expect.type {|
type p1 = (bool -> bool) -> int
|}]
type p2 = ('a. 'a -> 'a) -> int
[%%expect.type {|
type p2 = ('a. 'a -> 'a) -> int
|}]

let foo (x : p1) : p2 = x
[%%expect.error {|
File "_", line 1, characters 24-25:
Error: The value x has type p1 = (bool -> bool) -> int
       but an expression was expected of type ('a. 'a -> 'a) -> int
       Type bool is not compatible with type 'a
|}]
;;

let foo x = (x : p1 :> p2)
[%%expect.type {|
val foo : ((bool -> bool) -> int) -> p2
|}]
;;

(* The typing of functions involves an extra step when
   any parameter includes a GADT pattern. The below tests make sure
   that this extra step is compatible with polymorphic
   parameters. *)
type ('a, 'b) eq = Eq : ('a, 'a) eq
[%%expect.type {|
type ('a, 'b) eq = Eq : ('a, 'a) eq
|}]

;;

let test_gadt_expected_fail : type a. ?eq:(a, int -> int) eq -> ('b. 'b -> 'b) -> a =
  fun ?eq:(Eq : (a, int -> int) eq = assert false) id x -> id x
[%%expect.error {|
File "_", line 1, characters 2-63:
Error: The syntactic arity of the function doesn't match the type constraint:
       This function has 3 syntactic arguments, but its type is constrained to
         ?eq:(a, int -> int) eq -> ('b. 'b -> 'b) -> a.
        Hint: consider splitting the function definition into
          fun ... gadt_pat -> fun ...
          where gadt_pat is the pattern with the GADT constructor that
          introduces the local type equation on a.
|}]

;;
