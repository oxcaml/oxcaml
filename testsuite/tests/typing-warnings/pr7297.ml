(* TEST
 flags = " -w +A -strict-sequence ";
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


(* Ignore OCAMLRUNPARAM=b to be reproducible *)
Printexc.record_backtrace false;;
[%%expect.type {|
- : unit
|}]

let _ = catch @@ fun () -> raise Exit; () ;; (* warn *)
[%%expect.warn {|
Line 1, characters 27-37:
1 | let _ = catch @@ fun () -> raise Exit; () ;; (* warn *)
                               ^^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.output {|
Exception: Stdlib.Exit.
|}]
[%%expect.type {|
- : unit option
|}]
