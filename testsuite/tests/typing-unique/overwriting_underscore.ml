(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* For backwards-compatibility, we want to keep the same error message when the extension
   is not enabled and an underscore is detected outside of a pattern. Note, however,
   that the new implementation errors in the type checker rather than the parser. *)

let underscore = _
[%%expect.error {|
Line 1, characters 17-18:
1 | let underscore = _
                     ^
Error: wildcard "_" not expected.
|}]
[%%expect.type {|
|}]

let overwriting t = overwrite_ t with (a, b)
[%%expect.error {|
Line 1, characters 20-44:
1 | let overwriting t = overwrite_ t with (a, b)
                        ^^^^^^^^^^^^^^^^^^^^^^^^
Error: The overwriting extension is disabled
       To enable it, pass the '-extension overwriting' flag
|}]
[%%expect.type {|
|}]
