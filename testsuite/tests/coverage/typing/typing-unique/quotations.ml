(* TEST
  flags = "-extension-universe alpha";
  oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/quotations.ml, an expect test. *)

#syntax quotations on

(* Splices within a quote are analysed together with the code around them:
   a variable of the quote used in a splice counts as a use. These quotes
   can't be run natively by the toplevel, so we only type-check them. *)

(* A variable used in a splice and outside it, in sequence, in parallel or in
   different branches, is used twice (or once in each branch). *)
module type S = module type of struct
  let f () = <[ fun y -> (y, $( <[ y ]> )) ]>
  let f () = <[ fun y -> ($( <[ y ]> ), y) ]>
  let f () = <[ fun y -> (y; $( <[ y ]> )) ]>
  let f () = <[ fun y -> ($( <[ y ]> ); y) ]>
  let f () = <[ fun c y -> if c then $( <[ y ]> ) else y ]>
  let f () = <[ fun c y -> if c then y else $( <[ y ]> ) ]>
  let f () = <[ fun y -> ($( <[ y ]> ), $( <[ y ]> )) ]>
  let f () = <[ fun y -> ($( <[ y ]> ); $( <[ y ]> )) ]>
  let f () = <[ fun c y -> if c then $( <[ y ]> ) else $( <[ y ]> ) ]>
end
[%%expect.warn {|
File "_", line 3, characters 26-27:
Warning 10 [non-unit-statement]: this expression should have type unit.
File "_", line 4, characters 26-38:
Warning 10 [non-unit-statement]: this expression should have type unit.
File "_", line 8, characters 26-38:
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
[%%expect.type {|
module type S =
  sig val f : unit -> <[bool -> $('a) -> $('a)]> expr @@ stateless end
|}]


(* So it can't also be used uniquely. *)
module type S = module type of struct
  let f () =
    <[ fun (y @ unique) -> let u (_ @ unique) = () in ($( <[ y ]> ), u y) ]>
end
[%%expect.error {|
File "_", line 2, characters 71-72:
Error: This value is used here as unique, but it is also being used at:
File "_", line 2, characters 61-62:
  
|}]


module type S = module type of struct
  let f () =
    <[ fun (y @ unique) -> let u (_ @ unique) = () in (u y, $( <[ y ]> )) ]>
end
[%%expect.error {|
File "_", line 2, characters 66-67:
Error: This value is used here, but it is also being used as unique at:
File "_", line 2, characters 57-58:
  
|}]


(* A use in a splice while the variable is borrowed is allowed, with a
   warning. *)
module type S = module type of struct
  let f () = <[ fun (y @ unique) -> let _ = borrow_ y in $( <[ y ]> ) ]>
end
[%%expect.warn {|
File "_", line 1, characters 63-64:
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.type {|
module type S =
  sig val f : unit -> <[$('a) @ unique -> $('a)]> expr @@ stateless end
|}]

