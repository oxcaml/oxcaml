(* TEST
 oxpect;
*)

match [] with x -> (fun x -> x);;
[%%expect.type {|

|}];;

match [] with x -> (fun x -> x) | _ -> .;;
[%%expect.type {|

|}];;
