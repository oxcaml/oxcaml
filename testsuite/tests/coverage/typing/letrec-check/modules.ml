(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-check/modules.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let rec x = let module _ = struct let _ = x () end in fun () -> ()
[%%expect.error {|
File "_", line 1, characters 12-66:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

let rec x =
  let module M = struct
    module N = struct let y = x end
  end in M.N.y
[%%expect.error {|
File "_", lines 1-3, characters 2-14:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

module type T = sig end
[%%expect.type {|
module type T = sig end
|}]
let rec x = (module (val y : T) : T)
and y = let module M = struct let x = x end in (module M : T)
[%%expect.error {|
File "_", line 1, characters 12-36:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;
;;
