(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]
let foo ?x = ()
[%%expect.warn {|
Line 2, characters 9-10:
2 | let foo ?x = ()
             ^
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.type {|

val foo : ('a : any). ?x:'a -> unit
|}]

let foo ?x ~y = ()
[%%expect.warn {|
Line 1, characters 9-10:
1 | let foo ?x ~y = ()
             ^
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.type {|
val foo : ('a : any) 'b. ?x:'a -> (y:'b -> unit) @ local
|}]

let foo ?x () = ()
[%%expect.type {|
val foo : ('a : any). ?x:'a -> (unit -> unit) @ local
|}]

let foo ?x ~y () = ()
[%%expect.type {|
val foo : ('a : any) 'b. ?x:'a -> y:'b -> unit -> unit
|}]

class bar ?x = object end
[%%expect.warn {|
Line 1, characters 11-12:
1 | class bar ?x = object end
               ^
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.type {|
class bar : ?x:'a -> object  end
|}]

class bar ?x ~y = object end
[%%expect.warn {|
Line 1, characters 11-12:
1 | class bar ?x ~y = object end
               ^
Warning 16 [unerasable-optional-argument]: this optional argument cannot be erased.
|}]
[%%expect.type {|
class bar : ?x:'a -> y:'b -> object  end
|}]

class bar ?x () = object end
[%%expect.type {|
class bar : ?x:'a -> unit -> object  end
|}]

class foo ?x ~y () = object end
[%%expect.type {|
class foo : ?x:'a -> y:'b -> unit -> object  end
|}]
