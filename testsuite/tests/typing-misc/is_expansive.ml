(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"];;

match [] with x -> (fun x -> x);;
[%%expect.type {|


|}];;

match [] with x -> (fun x -> x) | _ -> .;;
[%%expect.type {|

|}];;
