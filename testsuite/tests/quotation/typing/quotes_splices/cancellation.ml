(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

#syntax quotations on


(** Quote-splice cancellation in [reduce_head] for [unify] **)

(* One cancellation *)

(* <[$A]> = A *)
let _ : <[$unit]> = ()
[%%expect.type {|
- : unit
|}]
(* $(<[A]>) = A *)
let _ : <[ $(<[unit]>) ]> expr = <[()]>
[%%expect.type {|
- : <[unit]> expr
|}]

(* Two cancellations *)

(* <[<[$$A]>]> = A *)
let _ : <[<[$($unit)]>]> = ()
[%%expect.type {|
- : unit
|}]
(* $$<[<[A]>]> = A *)
let _ : <[<[ $($(<[<[unit]>]>)) ]> expr]> expr = <[<[()]>]>
[%%expect.type {|
- : <[<[unit]> expr]> expr
|}]
(* $(<[$<[A]>]> = A *)
let _ : <[ $(<[$(<[unit]>)]>) ]> expr = <[()]>
[%%expect.type {|
- : <[unit]> expr
|}]
(* <[$<[$A]>]> = A *)
let _ : <[$(<[$unit]>)]> = ()
[%%expect.type {|
- : unit
|}]
(* $<[<[$A]>]> = A *)
let _ : <[ $(<[<[$unit]>]>) ]> expr = <[()]>
[%%expect.type {|
- : <[unit]> expr
|}]
(* <[<[$$A]>]> = A *)
let _ : <[ <[$($(<[unit]>))]> ]> expr = <[()]>
[%%expect.type {|
- : <[unit]> expr
|}]

(* Three cancellations *)

(* <[<[<[$$$A]>]>]> = A *)
let _ : <[<[<[$($($unit))]>]>]> = ()
[%%expect.type {|
- : unit
|}]
(* $$$<[<[<[A]>]>]> = A *)
let _ : <[<[<[ $($($(<[<[<[unit]>]>]>))) ]> expr]> expr]> expr = <[<[<[()]>]>]>
[%%expect.type {|
- : <[<[<[unit]> expr]> expr]> expr
|}]

(* Other cancellation examples *)

let _ : <[ <[$('a)]> -> $(<['a]>) ]> expr = <[ fun (x : 'a) -> (x : 'a) ]>
[%%expect.type {|
- : <[$('a) -> $('a)]> expr
|}]
let _ : <[<[$($('a))]>]> -> unit  = fun (x : 'a) -> ()
[%%expect.type {|
- : 'a -> unit
|}]
