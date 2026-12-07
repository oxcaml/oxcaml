(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type (_,_) eql = Refl : ('a, 'a) eql;;
[%%expect.type {|

type (_, _) eql = Refl : ('a, 'a) eql
|}]

let f : type t. (int, t) eql * (t, string) eql -> unit = function _ -> . ;;
[%%expect.type {|
val f : (int, 't) eql * ('t, string) eql -> unit
|}]

let f : type t. ((int, t) eql * (t, string) eql) option -> unit =
  function None -> () ;;
[%%expect.type {|
val f : ((int, 't) eql * ('t, string) eql) option -> unit
|}]
