(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quotes_splices/gadt_stdlib_abstract.ml, an expect test. *)

#syntax quotations on

(** GADT equations between a quoted or spliced abstract type and another
    type. The abstract types are from the standard library, which is
    persistent, so that they can be used inside quotations; [Buffer.t] and
    [Mutex.t] are instantiable (abstract, without parameters).
    Each test checks that the equation holds after the match. **)

(* CR quoted-kinds: the kinds of quoted types are not checked yet, so some
   of these equate a quote-kinded type with a value-kinded one. *)

(* <[t]> ~ s  when t instantiable and s is not *)
let f (Type.Equal : (int -> int, <[Buffer.t]>) Type.eq) (x : <[Buffer.t]> expr)
  = (x : (int -> int) expr)
[%%expect.type {|
val f :
  (int -> int, <[Buffer.t]>) Type.eq ->
  (<[Buffer.t]> expr -> (int -> int) expr) @ local
|}]

let f (Type.Equal : (<[Buffer.t]>, int -> int) Type.eq) (x : (int -> int) expr)
  = (x : <[Buffer.t]> expr)
[%%expect.type {|
val f :
  (<[Buffer.t]>, int -> int) Type.eq ->
  ((int -> int) expr -> <[Buffer.t]> expr) @ local
|}]

(* The same at stage 1, where the other side is an abbreviation (of an arrow)
   rather than an arrow: *)
let f (Type.Equal : (<[ <[Buffer.t]> list ]>, <[ int Seq.t list ]>) Type.eq)
    (x : <[ <[Buffer.t]> ]> expr) = (x : <[ int Seq.t ]> expr)
[%%expect.type {|
val f :
  (<[<[Buffer.t]> list]>, <[int Seq.t list]>) Type.eq ->
  (<[<[Buffer.t]>]> expr -> <[int Seq.t]> expr) @ local
|}]


(* Both sides instantiable, at different stages: whichever side gets the
   equation, it holds in both directions. *)
let f (Type.Equal : (<[ <[Buffer.t]> list ]>, <[ $(Mutex.t) list ]>) Type.eq)
    (x : Mutex.t) (y : <[<[Buffer.t]>]>) = ((x : <[<[Buffer.t]>]>), (y : Mutex.t))
[%%expect.type {|
val f :
  (<[<[Buffer.t]> list]>, <[$(Mutex.t) list]>) Type.eq ->
  (Mutex.t -> <[<[Buffer.t]>]> -> <[<[Buffer.t]>]> * Mutex.t) @ local
|}]

let f (Type.Equal : (<[ $(Mutex.t) list ]>, <[ <[Buffer.t]> list ]>) Type.eq)
    (x : Mutex.t) (y : <[<[Buffer.t]>]>) = ((x : <[<[Buffer.t]>]>), (y : Mutex.t))
[%%expect.type {|
val f :
  (<[$(Mutex.t) list]>, <[<[Buffer.t]> list]>) Type.eq ->
  Mutex.t -> <[<[Buffer.t]>]> -> <[<[Buffer.t]>]> * Mutex.t
|}]

