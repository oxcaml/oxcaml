(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type 'a t = [< `Foo | `Bar] as 'a;;
type 'a s = [< `Foo | `Bar | `Baz > `Bar] as 'a;;

type 'a first = First : 'a second -> ('b t as 'a) first
and 'a second = Second : ('b s as 'a) second;;

type aux = Aux : 'a t second * ('a -> int) -> aux;;

let it : 'a. [< `Bar | `Foo > `Bar ] as 'a = `Bar;;

let g (Aux(Second, f)) = f it;;

[%%expect.error {|
Line 1, characters 27-29:
1 | let g (Aux(Second, f)) = f it;;
                               ^^
Error: The value "it" has type "[< `Bar | `Foo > `Bar ]"
       but an expression was expected of type "[< `Bar | `Foo ]"
       The second variant type is bound to "$a",
       it may not allow the tag(s) "`Bar"
       Hint: "$a" is an existential type bound by the constructor "Aux".
|}]
[%%expect.type {|
|}];;
