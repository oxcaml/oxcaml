(* TEST
 flags = " -w +A -strict-sequence ";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-warnings/exhaustiveness.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* inexhaustive however some guarded clause might match *)
let f = function
  | None -> ()
  | Some x when x > 0 -> ()
  | Some x when x <= 0 -> ()
[%%expect.warn {|
File "_", lines 1-3, characters 8-28:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    Some _
    (However, some guarded clause may match this value.)
|}]
[%%expect.type {|
val f : int option -> unit
|}]
;;
