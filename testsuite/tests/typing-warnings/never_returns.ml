(* TEST
 flags = " -w -a+21 ";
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


(** For now, we don't warn for non-terminating while loops, for backwards compatibility. *)
fun () -> while true do () done; 3;;

[%%expect.type {|
- : unit -> int
|}];;

(** For now, we don't warn for non-terminating while loops, for backwards compatibility. *)
fun () -> (if true then while true do () done else while true do () done); 3;;

[%%expect.type {|
- : unit -> int
|}];;

let _ = catch @@ fun () -> (let module L = List in raise Exit); () ;;
[%%expect.warn {|
Line 1, characters 51-61:
1 | let _ = catch @@ fun () -> (let module L = List in raise Exit); () ;;
                                                       ^^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.output {|
Exception: Stdlib.Exit.
|}]
[%%expect.type {|
- : unit option
|}]
let _ = catch @@ fun () -> (let exception E in raise Exit); ();;
[%%expect.output {|
Exception: Stdlib.Exit.
|}]
[%%expect.warn {|
Line 1, characters 47-57:
1 | let _ = catch @@ fun () -> (let exception E in raise Exit); ();;
                                                   ^^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.type {|
- : unit option
|}]
let _ = catch @@ fun () -> (raise Exit : _); ();;
[%%expect.output {|
Exception: Stdlib.Exit.
|}]
[%%expect.warn {|
Line 1, characters 28-38:
1 | let _ = catch @@ fun () -> (raise Exit : _); ();;
                                ^^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.type {|
- : unit option
|}]
let _ = catch @@ fun () -> (let open Stdlib in raise Exit); ();;
[%%expect.output {|
Exception: Stdlib.Exit.
|}]
[%%expect.warn {|
Line 1, characters 47-57:
1 | let _ = catch @@ fun () -> (let open Stdlib in raise Exit); ();;
                                                   ^^^^^^^^^^
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.type {|
- : unit option
|}]
