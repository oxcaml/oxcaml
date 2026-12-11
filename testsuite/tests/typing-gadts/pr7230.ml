(* TEST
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


type _ t = T : int t;;

(* Should raise Not_found *)
let _ = catch @@ fun () -> match (raise Not_found : float t) with _ -> .;;

[%%expect.output {|
Exception: Not_found.
|}]
[%%expect.type {|
type _ t = T : int t
- : 'a option
|}];;
