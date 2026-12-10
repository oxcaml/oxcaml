(* TEST
 oxpect;
*)

let rec x = let module M = struct let f = x end in ();;
[%%expect.type {|
val x : unit
|}];;

let rec x = let module M = struct let f = x let g = x () end in fun () -> ();;
[%%expect.error {|
File "_", line 1, characters 12-76:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = let module _ = struct let _ = x () end in fun () -> ();;
[%%expect.error {|
File "_", line 1, characters 12-66:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = let module M = struct let f = x () let g = x end in fun () -> ();;
[%%expect.error {|
File "_", line 1, characters 12-76:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x = (let module M = struct let f = y 0 let g = () end in fun () -> ())
    and y = succ;;
[%%expect.error {|
File "_", line 1, characters 12-78:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

let rec x =
  let module M = struct
    module N = struct let y = x end
  end in M.N.y;;
[%%expect.error {|
File "_", lines 1-3, characters 2-14:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

module type T = sig val y: int end

let rec x = let module M =
            struct
              module N =
              struct
                let y = x
              end
            end
  in fun () -> ignore (M.N.y ());;
[%%expect.type {|
val x : unit -> unit
|}];;

let rec x = let module M = struct let f = x () and g = x end in fun () -> ();;
[%%expect.error {|
File "_", line 1, characters 12-76:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

module type T = sig end
let rec x = (module (val y : T) : T)
and y = let module M = struct let x = x end in (module M : T)
;;
[%%expect.error {|
File "_", line 1, characters 12-36:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;

(* module constraints *)
module type S = sig               val y : float end;;
module type T = sig val x : float val y : float end;;
type t = T : (module S) -> t;;

let rec x = let module M = (val m) in T (module M)
and (m : (module T)) = (module (struct let x = 10.0 and y = 20.0 end) : T);;
[%%expect.error {|
File "_", line 1, characters 12-50:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
[%%expect.type {|
|}];;
