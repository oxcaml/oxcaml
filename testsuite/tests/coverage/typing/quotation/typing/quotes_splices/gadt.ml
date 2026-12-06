(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* From testsuite/tests/quotation/typing/quotes_splices/gadt.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

#syntax quotations on

let sorry0 =
        fun (f : (_ Type.eq -> _ @ once)) -> f (Obj.magic Type.Equal) |> Obj.magic_many
[%%expect.type {|
val sorry0 : (('a, 'b) Type.eq -> 'c @ once) -> 'c
|}]
let sorry1 =
     <[ fun (f : (_ Type.eq -> _ @ once)) -> f (Obj.magic Type.Equal) |> Obj.magic_many ]>
[%%expect.type {|
val sorry1 : <[(($('a), $('b)) Type.eq -> $('c) @ once) -> $('c)]> expr
|}]
let sorry2 =
  <[ <[ fun (f : (_ Type.eq -> _ @ once)) -> f (Obj.magic Type.Equal) |> Obj.magic_many ]> ]>
[%%expect.type {|
val sorry2 :
  <[<[(($($('a)), $($('b))) Type.eq -> $($('c)) @ once) -> $($('c))]> expr]>
  expr
|}]

(** Sanity-check that we can use reasonable GADTs with staging **)

(* Basic typed language -- note variable stages are normalized *)
type _ t =
  | Int : int -> <[int]> t
  | Add : <[int]> t * <[int]> t -> <[int]> t
  | Is_zero : <[int]> t -> <[bool]> t
  | Bool : bool -> <[bool]> t
  | If : <[bool]> t * 'a t * 'a t -> 'a t
  | Pair : <['a]> t * <['b]> t -> <['a * 'b]> t
  | First : <['a * 'b]> t -> <['a]> t
  | Second : <[$('a) * $('b)]> t -> <[$('b)]> t
[%%expect.type {|
type _ t =
    Int : int -> <[int]> t
  | Add : <[int]> t * <[int]> t -> <[int]> t
  | Is_zero : <[int]> t -> <[bool]> t
  | Bool : bool -> <[bool]> t
  | If : <[bool]> t * 'a t * 'a t -> 'a t
  | Pair : 'a t * 'b t -> <[$('a) * $('b)]> t
  | First : <[$('a) * $('b)]> t -> 'a t
  | Second : <[$('a) * $('b)]> t -> 'b t
|}]

(* Compile tracking types under expressions *)
let rec compile : type a. a t -> a expr @ once = function
  | Int i -> Quote.Expr.int i
  | Add (e, e') -> <[ $(compile e) + $(compile e') ]>
  | Is_zero e -> <[ Int.equal $(compile e) 0 ]>
  | Bool b -> Quote.Expr.bool b
  | If (c, t, f) -> <[ if $(compile c) then $(compile t) else $(compile f) ]>
  | Pair (e, e') -> <[ $(compile e), $(compile e') ]>
  | First e -> <[ fst $(compile e) ]>
  | Second e -> <[ snd $(compile e) ]>
[%%expect.type {|
val compile : 'a t -> 'a expr @ once
|}]
;;

let _ = fun (type t) (x : t expr) -> <[
    (fun (Equal : ($t, int) Type.eq) ->
      let y = $x in (y : int) + 1)
    |> $sorry1 ]>
[%%expect.error {|
File "_", line 2, characters 21-22:
Error: The value y has type $(t) but an expression was expected of type int
|}]

let magic_with_time_travel_and_past_types (type a b) (x : a) : b =
  let result = ref (None : b option) in
  <[ fun (Equal : ($a, $b) Type.eq) ->
     $(result := Some x; <[()]>) ]> |> ignore;
  !result |> Option.get
[%%expect.error {|
File "_", line 3, characters 22-23:
Error: The value x has type a but an expression was expected of type b
|}]
