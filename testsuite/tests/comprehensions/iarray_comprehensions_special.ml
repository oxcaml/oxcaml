(* TEST
 flags = "-extension comprehensions";
 oxpect;
*)
(* [Some (f ())], or [None] after printing the exception that [f ()]
   raises, as the toplevel would, so that the items after it run too *)
let catch f =
  match f () with
  | x -> Some x
  | exception e ->
     Printf.printf "Exception: %s.\n" (Printexc.to_string e);
     None
[%%expect.type {|
val catch : (unit -> 'a) -> 'a option
|}];;


(******************************************************************************
 *                        ******** ATTENTION! ********                        *
 *                                                                            *
 * This file should be kept in sync with the file                             *
 * "array_comprehensions_special.ml".  If you're adding a test to one, add it *
 * to the other as well; if the test output changes in one file and not the   *
 * other (except as documented in comments), this is a bug.                   *
 ******************************************************************************)

(* Tests for special array comprehension behavior that don't have a direct
   analog for lists.  For array comprehensions, we pre-allocate the resulting
   array if it has a statically-knowable size, which we can see by including 0
   in something that would otherwise run for close enough to forever.  However,
   even if one of the sequences being iterated through is empty, these optimized
   comprehensions will still fail if any individual [for]-[to] or [for]-[downto]
   iterator would overflow an [int]. *)

(* Zeros, even though we'd normally expect this to run for ~forever *)

[:i,j,k for i = 1 to 0
        and j = 0 to Int.max_int / 256
        and k = 1 to 2 :];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

[:i,j,k for i = 0 to Int.max_int / 256
        and j = 1 to 0
        and k = 1 to 2 :];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

[:i,j,k for i = 0 to Int.max_int / 256
        and j = 1 to 2
        and k = 1 to 0:];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

(* Zeros, even though we'd normally expect the array size to overflow *)

[:i,j,k for i = 1 to 0
        and j = 0 to Int.max_int - 1
        and k = 0 downto Int.min_int + 2:];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

[:i,j,k for i = 0 to Int.max_int - 1
        and j = 1 to 0
        and k = 0 downto Int.min_int + 2:];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

[:i,j,k for i = 0 to Int.max_int - 1
        and j = 0 downto Int.min_int + 2
        and k = 1 to 0:];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

(* Zeros, even though we'd normally expect the individual iterator sizes to
   overflow *)

[:i,j,k for i = 1 to 0
        and j = 0 to Int.max_int
        and k = 0 downto Int.min_int:];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

[:i,j,k for i = 0 to Int.max_int
        and j = 1 to 0
        and k = 0 downto Int.min_int:];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

[:i,j,k for i = 0 to Int.max_int
        and j = 0 downto Int.min_int
        and k = 1 to 0:];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;

(* Various kind of overflow *)

catch @@ fun () -> [:i for i = 0 to Int.max_int :];;
[%%expect.output {|
Exception: Invalid_argument("integer overflow when precomputing the size of an array comprehension").
|}]
[%%expect.type {|
- : int iarray option
|}];;

catch @@ fun () -> [:i for i = 0 downto Int.min_int :];;
[%%expect.output {|
Exception: Invalid_argument("integer overflow when precomputing the size of an array comprehension").
|}]
[%%expect.type {|
- : int iarray option
|}];;

catch @@ fun () -> [:i for i = 0 downto Int.min_int + 1 :];;
[%%expect.output {|
Exception: Invalid_argument("integer overflow when precomputing the size of an array comprehension").
|}]
[%%expect.type {|
- : int iarray option
|}];;

catch @@ fun () -> [:i,j for i = 0 to Int.max_int / 256
      and j = 0 to 1023 :];;
[%%expect.output {|
Exception: Invalid_argument("integer overflow when precomputing the size of an array comprehension").
|}]
[%%expect.type {|
- : (int * int) iarray option
|}];;

catch @@ fun () -> [:i,j for i = 0 to 1023
      and j = 0 to Int.max_int / 256 :];;
[%%expect.output {|
Exception: Invalid_argument("integer overflow when precomputing the size of an array comprehension").
|}]
[%%expect.type {|
- : (int * int) iarray option
|}];;

(* One case that works, whose output should be unremarkable *)

[:i,j,k for i = 0 to 3 and j = 0 to 3 and k = 0 to 3:];;
[%%expect.type {|
- : (int * int * int) iarray
|}];;
