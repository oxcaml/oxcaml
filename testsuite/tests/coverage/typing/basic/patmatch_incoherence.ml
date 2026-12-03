(* TEST
 oxpect;
*)

(* From testsuite/tests/basic/patmatch_incoherence.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t = { x: 'a. 'a }
[%%expect.type {|
type t = { x : 'a. 'a; }
|}]
;;

match { x = assert false } with
| { x = 3 } -> ()
| { x = "" } -> ()
[%%expect.output {|
Fatal error: exception Assert_failure("<phrase_1>", 0, 12)
[Process exit 2]
|}]
;;
;;

match { x = assert false } with
| { x = None } -> ()
| { x = "" } -> ()
[%%expect.warn {|
File "_", lines 1-2, characters 0-18:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: {x="*"}
|}]
;;
;;

match { x = assert false } with
| { x = None } -> ()
| { x = `X } -> ()
[%%expect.warn {|
File "_", lines 1-2, characters 0-18:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: {x=`AnyOtherTag}
|}]
;;
;;

