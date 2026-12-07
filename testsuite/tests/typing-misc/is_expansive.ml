(* TEST
 oxpect;
*)

match [] with x -> (fun x -> x)
[%%expect{|

|}];;

match [] with x -> (fun x -> x) | _ -> .
[%%expect{|

|}];;
