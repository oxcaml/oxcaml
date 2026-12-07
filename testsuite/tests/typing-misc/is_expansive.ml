(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"];;

match [] with x -> (fun x -> x);;
[%%expect.type {|
- : 'a -> 'a
|}];;

match [] with x -> (fun x -> x) | _ -> .;;
[%%expect.type {|
- : 'a -> 'a
|}];;
