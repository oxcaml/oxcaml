(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* not really an application, since Obj.magic doesn't do anything *)
let f : 'a. 'a -> 'a = Obj.magic Fun.id
[%%expect.type {|
|}]


(* not a value, since it's actually an application *)
let g : 'a -> 'a = Obj.magic Fun.id Fun.id
[%%expect.error {|
Line 1, characters 4-5:
1 | let g : 'a -> 'a = Obj.magic Fun.id Fun.id
        ^
Error: The type of this expression, "'_a -> '_a",
       contains the non-generalizable type variable(s): "'_a".
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}]
