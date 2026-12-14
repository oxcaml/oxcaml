(* TEST
 flags = " -w +222 ";
 expect;
*)

let f g = try g () with _ -> 0
[%%expect {|
Line 1, characters 24-25:
1 | let f g = try g () with _ -> 0
                            ^
Warning 222 [catch-all-exception-handler]: This exception handler catches every exception.

val f : (unit -> int) -> int = <fun>
|}]

let f g = try g () with e when e <> Exit -> 0
[%%expect {|
Line 1, characters 24-25:
1 | let f g = try g () with e when e <> Exit -> 0
                            ^
Warning 222 [catch-all-exception-handler]: This exception handler catches every exception.

val f : (unit -> int) -> int = <fun>
|}]

let f g = match g () with x -> x | exception (Not_found | _) -> 0
[%%expect {|
Line 1, characters 45-60:
1 | let f g = match g () with x -> x | exception (Not_found | _) -> 0
                                                 ^^^^^^^^^^^^^^^
Warning 222 [catch-all-exception-handler]: This exception handler catches every exception.

val f : (unit -> int) -> int = <fun>
|}]

let f g = try g () with Not_found -> 0
[%%expect {|
val f : (unit -> int) -> int = <fun>
|}]

let f g = try g () with (exn [@warning "-222"]) -> raise exn
[%%expect {|
val f : (unit -> 'a) -> 'a = <fun>
|}]
