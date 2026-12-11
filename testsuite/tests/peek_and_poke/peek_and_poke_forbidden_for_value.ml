(* TEST
   expect;
*)

type ('a : any) t

external read : ('a : any mod external_). 'a t -> 'a = "%peek"
  [@@layout_poly]

external write : ('a : any mod external_). 'a t -> 'a -> unit = "%poke"
  [@@layout_poly]

[%%expect {|
type ('a : any) t
external read : ('a : any mod external_). 'a t -> 'a = "%peek"
  [@@layout_poly]
external write : ('a : any mod external_). 'a t -> 'a -> unit = "%poke"
  [@@layout_poly]
|}]

type v : value_or_null mod external_

(* Peek and poke are forbidden for external values that are not known to be
   immediate. *)

let bad_read p : v = read p
[%%expect {|
type v : value_or_null mod external_
Line 6, characters 21-27:
6 | let bad_read p : v = read p
                         ^^^^^^
Error: Unsupported layout for the peek primitive
|}]

let bad_write p (v : v) = write p v
[%%expect {|
Line 1, characters 26-35:
1 | let bad_write p (v : v) = write p v
                              ^^^^^^^^^
Error: Unsupported layout for the poke primitive
|}]
