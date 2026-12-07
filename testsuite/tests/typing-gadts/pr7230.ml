(* TEST
 oxpect;
*)

type _ t = T : int t;;

(* Should raise Not_found *)
let _ = match (raise Not_found : float t) with _ -> .;;

[%%expect.output {|
Fatal error: exception Not_found
[Process exit 2]
|}]
[%%expect.type {|
type _ t = T : int t
- : 'a
|}];;
