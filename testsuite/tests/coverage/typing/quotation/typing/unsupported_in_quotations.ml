(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/unsupported_in_quotations.ml, an expect test. *)

#syntax quotations on

(* Module types written as signatures and type constraint patterns aren't
   supported inside quotations. *)

let _ = <[ let module M : sig end = struct end in () ]>
[%%expect.error {|
File "_", line 1, characters 36-46:
Error: Module definition using struct..end
       is not supported inside quoted expressions,
       as seen at file "<phrase_0>", line 1, characters 36-46.
|}]


let _ = <[ let module M : sig end = List in () ]>
[%%expect.error {|
File "_", line 1, characters 26-33:
Error: Module type definition using sig..end
       is not supported inside quoted expressions,
       as seen at file "<phrase_1>", line 1, characters 26-33.
|}]


type v = [ `A | `B ]
[%%expect.type {|
type v = [ `A | `B ]
|}]


let _ = <[ fun (#v as x) -> x ]>
[%%expect.error {|
File "_", line 1, characters 16-18:
Error: Adding type constraint patterns (here #v)
       is not supported inside quoted expressions,
       as seen at file "<phrase_3>", line 1, characters 16-18.
|}]

