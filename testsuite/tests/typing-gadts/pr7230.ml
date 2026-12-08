(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type _ t = T : int t;;

(* Should raise Not_found *)
let _ = match (raise Not_found : float t) with _ -> .;;
[%%expect.type {|
type _ t = T : int t
- : 'a
|}];;
