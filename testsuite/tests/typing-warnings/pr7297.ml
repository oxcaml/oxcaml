(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)

(* Ignore OCAMLRUNPARAM=b to be reproducible *)
Printexc.record_backtrace false;;
[%%expect.type {|
- : unit
|}]

let () = raise Exit; () ;; (* warn *)
[%%expect.warn {|
Line 1, characters 9-19:
1 | let () = raise Exit; () ;; (* warn *)
             ^^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.output {|
Fatal error: exception Stdlib.Exit
[Process exit 2]
|}]
[%%expect.type {|
|}]
