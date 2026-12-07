(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* A bug in typecore leading to extra expansion led this to be rejected. *)

type (_, _) refl = Refl : ('a, 'a) refl

[%%expect.type {|
type (_, _) refl = Refl : ('a, 'a) refl
|}]

let apply (_ : unit -> 'a) : 'a = assert false
let go (type a) (Refl : (unit, a) refl) = apply (fun () : a -> ())

[%%expect.type {|
val apply : (unit -> 'a) -> 'a
val go : (unit, 'a) refl -> 'a
|}]

let apply (_ : x:unit -> unit -> 'a) : 'a = assert false
let go (type a) (Refl : (unit, a) refl) = apply (fun ~x:_ () : a -> ())

[%%expect.type {|
val apply : (x:unit -> unit -> 'a) -> 'a
val go : (unit, 'a) refl -> 'a
|}]

let apply (_ : ?x:unit -> unit -> 'a) : 'a = assert false
let go (type a) (Refl : (unit, a) refl) = apply (fun ?x:_ () : a -> ())

[%%expect.type {|
val apply : (?x:unit -> unit -> 'a) -> 'a
val go : (unit, 'a) refl -> 'a
|}]

let apply (_ : unit -> x:unit -> 'a) : 'a = assert false
let go (type a) (Refl : (unit, a) refl) = apply (fun () ~x:_ : a -> ())

[%%expect.type {|
val apply : (unit -> x:unit -> 'a) -> 'a
val go : (unit, 'a) refl -> 'a
|}]

let apply (_ : unit -> ?x:unit -> 'a) : 'a = assert false
let go (type a) (Refl : (unit, a) refl) = apply (fun () ?x:_ : a -> ())

[%%expect.warn {|
Line 2, characters 59-60:
2 | let go (type a) (Refl : (unit, a) refl) = apply (fun () ?x:_ : a -> ())
                                                               ^
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.type {|
val apply : (unit -> ?x:unit -> 'a) -> 'a
val go : (unit, 'a) refl -> 'a
|}]
