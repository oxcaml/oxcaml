(* TEST
 oxpect;
*)

(** Test exhaustiveness.

    match clauses should continue to give warnings about inexhaustive
    value-matching clauses when there is an exception-matching clause
 *)

let test_match_exhaustiveness () =
    match None with
    | exception e -> ()
    | Some false -> ()
    | None -> ()
;;

[%%expect.warn {|
File "_", lines 1-4, characters 4-16:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Some true
|}]
[%%expect.type {|
val test_match_exhaustiveness : unit -> unit
|}]
;;

let test_match_exhaustiveness_nest1 () =
    match None with
    | Some false -> ()
    | None | exception _ -> ()
;;

[%%expect.warn {|
File "_", lines 1-3, characters 4-30:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Some true
|}]
[%%expect.type {|
val test_match_exhaustiveness_nest1 : unit -> unit
|}]
;;

let test_match_exhaustiveness_nest2 () =
    match None with
    | Some false | exception _ -> ()
    | None -> ()
;;

[%%expect.warn {|
File "_", lines 1-3, characters 4-16:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Some true
|}]
[%%expect.type {|
val test_match_exhaustiveness_nest2 : unit -> unit
|}]
;;

let test_match_exhaustiveness_full () =
    match None with
    | exception e -> ()
    | Some false | exception _ -> ()
    | None | exception _ -> ()
;;

[%%expect.warn {|
File "_", lines 1-4, characters 4-30:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Some true
File "_", line 3, characters 29-30:
Warning 11 [redundant-case]: this match case is unused.
File "_", line 4, characters 23-24:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val test_match_exhaustiveness_full : unit -> unit
|}]
;;
