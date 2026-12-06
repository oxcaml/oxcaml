(* TEST
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-poly/poly_params.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

;;

let with_id (f : ('a. 'a -> 'a) -> 'b) = f (fun x -> x)
[%%expect.type {|
val with_id : (('a. 'a -> 'a) -> 'b) -> 'b
|}]
;;

let non_principal1 p f =
  if p then with_id f
  else f (fun x -> x)
[%%expect.warn {|
File "_", line 2, characters 7-21:
Warning 18 [not-principal]: applying a higher-rank function here is not
  principal.
|}]
[%%expect.type {|
val non_principal1 : bool -> (('a. 'a -> 'a) -> 'b) -> 'b
|}]
;;

type poly = ('a. 'a -> 'a) -> int * string
[%%expect.type {|
type poly = ('a. 'a -> 'a) -> int * string
|}]
;;

let non_principal3 =
  [ (Some (fun x -> x 5, x "hello") : poly option);
    Some (fun y -> y 6, y "goodbye") ]
[%%expect.warn {|
File "_", line 2, characters 9-36:
Warning 18 [not-principal]: this higher-rank function is not principal.
|}]
[%%expect.type {|
val non_principal3 : poly option list
|}]
