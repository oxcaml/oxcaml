(* TEST
 flags = " -w -a+21 ";
 oxpect;
*)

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

let () = (let module L = List in raise Exit); () ;;
[%%expect.output {|
Fatal error: exception Stdlib.Exit
[Process exit 2]
|}]
[%%expect.warn {|
File "_", line 1, characters 33-43:
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.type {|
|}]
let () = (let exception E in raise Exit); ();;
[%%expect.warn {|
File "_", line 1, characters 29-39:
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.type {|
|}]
let () = (raise Exit : _); ();;
[%%expect.warn {|
File "_", line 1, characters 10-20:
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.type {|
|}]
let () = (let open Stdlib in raise Exit); ();;
[%%expect.warn {|
File "_", line 1, characters 29-39:
Warning 21 [nonreturning-statement]: this statement never returns (or has an unsound type.)
|}]
[%%expect.type {|
|}]
