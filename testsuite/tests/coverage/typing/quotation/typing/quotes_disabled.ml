(* TEST
 flags = "-syntax-quotations";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quotes_disabled.ml, an expect test. *)

(* Quotes and splices, in expressions and in types, require the
   runtime_metaprogramming extension. *)

let _ = <[ 1 ]>
[%%expect.error {|
File "_", line 1, characters 8-15:
Error: The runtime_metaprogramming extension is disabled
       To enable it, pass the '-extension runtime_metaprogramming' flag
|}]


let f x = $x
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: The runtime_metaprogramming extension is disabled
       To enable it, pass the '-extension runtime_metaprogramming' flag
|}]


type t = <[ int ]>
[%%expect.error {|
File "_", line 1, characters 9-18:
Error: The runtime_metaprogramming extension is disabled
       To enable it, pass the '-extension runtime_metaprogramming' flag
|}]


type t = $int
[%%expect.error {|
File "_", line 1, characters 9-13:
Error: The runtime_metaprogramming extension is disabled
       To enable it, pass the '-extension runtime_metaprogramming' flag
|}]

