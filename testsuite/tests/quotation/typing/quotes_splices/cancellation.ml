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



|}]
(* $(<[A]>) = A *)
let _ : <[ $(<[unit]>) ]> expr = <[()]>
[%%expect.type {|

|}]

(* Two cancellations *)

(* <[<[$$A]>]> = A *)
let _ : <[<[$($unit)]>]> = ()
[%%expect.type {|

|}]
(* $$<[<[A]>]> = A *)
let _ : <[<[ $($(<[<[unit]>]>)) ]> expr]> expr = <[<[()]>]>
[%%expect.type {|

|}]
(* $(<[$<[A]>]> = A *)
let _ : <[ $(<[$(<[unit]>)]>) ]> expr = <[()]>
[%%expect.type {|

|}]
(* <[$<[$A]>]> = A *)
let _ : <[$(<[$unit]>)]> = ()
[%%expect.type {|

|}]
(* $<[<[$A]>]> = A *)
let _ : <[ $(<[<[$unit]>]>) ]> expr = <[()]>
[%%expect.type {|

|}]
(* <[<[$$A]>]> = A *)
let _ : <[ <[$($(<[unit]>))]> ]> expr = <[()]>
[%%expect.type {|

|}]

(* Three cancellations *)

(* <[<[<[$$$A]>]>]> = A *)
let _ : <[<[<[$($($unit))]>]>]> = ()
[%%expect.type {|

|}]
(* $$$<[<[<[A]>]>]> = A *)
let _ : <[<[<[ $($($(<[<[<[unit]>]>]>))) ]> expr]> expr]> expr = <[<[<[()]>]>]>
[%%expect.type {|

|}]

(* Other cancellation examples *)

let _ : <[ <[$('a)]> -> $(<['a]>) ]> expr = <[ fun (x : 'a) -> (x : 'a) ]>
[%%expect.type {|

|}]
let _ : <[<[$($('a))]>]> -> unit  = fun (x : 'a) -> ()
[%%expect.type {|

|}]
