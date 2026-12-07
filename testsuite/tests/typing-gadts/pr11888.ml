(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type z
type 'a s
type _ nat =
  | Nz : z -> z nat
  | Nss : 'd nat -> 'd s s nat
  | Ns : 'a nat -> 'a s nat
;;
[%%expect.error {|
Lines 5-8, characters 0-27:
5 | type _ nat =
6 |   | Nz : z -> z nat
7 |   | Nss : 'd nat -> 'd s s nat
8 |   | Ns : 'a nat -> 'a s nat
Error: In the GADT constructor
         "Nss : 'd nat -> 'd s s nat"
       the type variable "'d" cannot be deduced from the type parameters.
|}]
[%%expect.type {|

type z
type 'a s
|}];;

type z
type 'a s
type _ nat = ..
type _ nat += Nz : z -> z nat
type _ nat += Nss : 'd nat -> 'd s s nat
;;
[%%expect.error {|
Line 5, characters 0-40:
5 | type _ nat += Nss : 'd nat -> 'd s s nat
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the extension constructor
         type _ nat += Nss : 'd nat -> 'd s s nat
       the type variable "'d" cannot be deduced from the type parameters.
|}]
[%%expect.type {|
type z
type 'a s
type _ nat = ..
type _ nat += Nz : z -> z nat
|}];;

type 'any any = int
type _ t = ..
type 'b t += A: 'b -> 'b any t
[%%expect.error {|
Line 3, characters 0-30:
3 | type 'b t += A: 'b -> 'b any t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the extension constructor
         type 'b t += A : 'b -> 'b any t
       the type variable "'b" cannot be deduced from the type parameters.
|}]
[%%expect.type {|
type 'any any = int
type _ t = ..
|}]
