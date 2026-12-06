(* TEST
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/let-syntax/let_syntax.ml (expect test), with -principal,
   as the expect tool also runs it: the items of it that reach code that no
   other test in stage 1 reaches, converted to oxpect. *)

let apply x f = f x
[%%expect.type {|
val apply : 'a -> ('a -> 'b) -> 'b
|}]

let pair x y = x, y
[%%expect.type {|
val pair : 'a -> 'b -> 'a * 'b
|}]
;;

(* Test principality using constructor disambiguation *)

module A = struct
  type t = A
end
[%%expect.type {|
module A : sig type t = A end
|}]
;;

module Let_not_principal = struct
  let ( let+ ) = apply
end
[%%expect.type {|
module Let_not_principal : sig val ( let+ ) : 'a -> ('a -> 'b) -> 'b end
|}]
;;

let let_not_principal =
  Let_not_principal.(
    let+ A = A.A in
    ()
  )
[%%expect.warn {|
File "_", line 2, characters 9-10:
Warning 18 [not-principal]: this type-based constructor disambiguation is not
  principal.
|}]
[%%expect.type {|
val let_not_principal : unit
|}]
;;

module GADT_ordering = struct
  type point = { x : int; y : int }
  type _ is_point =
    | Is_point : point is_point
  let (let+) = apply
  let (and+) = pair
end
[%%expect.type {|
module GADT_ordering :
  sig
    type point = { x : int; y : int; }
    type _ is_point = Is_point : point is_point
    val ( let+ ) : 'a -> ('a -> 'b) -> 'b
    val ( and+ ) : 'a -> 'b -> 'a * 'b
  end
|}]
;;

(* This example doesn't produce a good error location.  To fix this we need to handle the
   patterns directly rather than elaborating them to tuples. We'd like to do this in
   future but it is quite a bit of work, so for now we leave the location as it is. It
   should only appear in principal mode when using GADTs anyway. *)
let bad_location =
  GADT_ordering.(
    fun (type a) (is_point : a is_point) (a : a) ->
      let+ Is_point = is_point
      and+ { x; y } = a in
        x + y
  )
[%%expect.error {|
File "_", line 4, characters 11-19:
Error: This pattern matches values of type GADT_ordering.point
       but a pattern was expected which matches values of type
         a = GADT_ordering.point
       This instance of GADT_ordering.point is ambiguous:
       it would escape the scope of its equation
|}]
[%%expect.warn {|
File "_", line 3, characters 11-19:
Warning 18 [not-principal]: typing this pattern requires considering
  GADT_ordering.point and a as equal. But the knowledge of these types is not
  principal.
|}]
