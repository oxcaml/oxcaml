(* TEST
 flags = "-extension proofs -dsource";
 expect;
*)

let f x = assume_safe_ x
[%%expect{|

let f x = assume_safe_ x;;
val f : 'a -> 'a = <fun>
|}]

(* [assume_safe_ x, y] is parsed as [assume_safe_ (x, y)]. *)
let pair x y = assume_safe_ x, y
[%%expect{|

let pair x y = assume_safe_ (x, y);;
val pair : 'a -> 'b -> 'a * 'b = <fun>
|}]

(* [assume_safe_ x; y] is parsed as [assume_safe_ (x; y)]. *)
let seq x y = assume_safe_ x; y
let seq_l x y = (assume_safe_ x); y
let seq_r x y = assume_safe_ (x; y)
[%%expect{|

let seq x y = assume_safe_ x; y;;
val seq : 'a -> 'b -> 'b = <fun>

let seq_l x y = (assume_safe_ x); y;;
val seq_l : 'a -> 'b -> 'b = <fun>

let seq_r x y = assume_safe_ x; y;;
val seq_r : 'a -> 'b -> 'b = <fun>
|}]
