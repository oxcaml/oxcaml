(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

#syntax quotations on


(** Quote-splice cancellation in [reduce_head] for [unify] **)

(* One cancellation *)

(* <[$A]> = A *)
let _ : <[$unit]> = ()
[%%expect {|

|}]
(* $(<[A]>) = A *)
let _ : <[ $(<[unit]>) ]> expr = <[()]>
[%%expect {|

|}]

(* Two cancellations *)

(* <[<[$$A]>]> = A *)
let _ : <[<[$($unit)]>]> = ()
[%%expect {|

|}]
(* $$<[<[A]>]> = A *)
let _ : <[<[ $($(<[<[unit]>]>)) ]> expr]> expr = <[<[()]>]>
[%%expect {|

|}]
(* $(<[$<[A]>]> = A *)
let _ : <[ $(<[$(<[unit]>)]>) ]> expr = <[()]>
[%%expect {|

|}]
(* <[$<[$A]>]> = A *)
let _ : <[$(<[$unit]>)]> = ()
[%%expect {|

|}]
(* $<[<[$A]>]> = A *)
let _ : <[ $(<[<[$unit]>]>) ]> expr = <[()]>
[%%expect {|

|}]
(* <[<[$$A]>]> = A *)
let _ : <[ <[$($(<[unit]>))]> ]> expr = <[()]>
[%%expect {|

|}]

(* Three cancellations *)

(* <[<[<[$$$A]>]>]> = A *)
let _ : <[<[<[$($($unit))]>]>]> = ()
[%%expect {|

|}]
(* $$$<[<[<[A]>]>]> = A *)
let _ : <[<[<[ $($($(<[<[<[unit]>]>]>))) ]> expr]> expr]> expr = <[<[<[()]>]>]>
[%%expect {|

|}]

(* Other cancellation examples *)

let _ : <[ <[$('a)]> -> $(<['a]>) ]> expr = <[ fun (x : 'a) -> (x : 'a) ]>
[%%expect {|

|}]
let _ : <[<[$($('a))]>]> -> unit  = fun (x : 'a) -> ()
[%%expect {|

|}]
