(* TEST
 oxpect;
*)

type z
type 'a s
type _ nat =
  | Nz : z -> z nat
  | Nss : 'd nat -> 'd s s nat
  | Ns : 'a nat -> 'a s nat
;;

[%%expect.error {|
File "_", lines 1-3, characters 0-27:
Error: In the GADT constructor
         Nss : 'd nat -> 'd s s nat
       the type variable 'd cannot be deduced from the type parameters.
|}]
[%%expect.type {|
|}];;

type z
type 'a s
type _ nat = ..
type _ nat += Nz : z -> z nat
type _ nat += Nss : 'd nat -> 'd s s nat
;;

[%%expect.error {|
File "_", line 1, characters 0-40:
Error: In the extension constructor
         type _ nat += Nss : 'd nat -> 'd s s nat
       the type variable 'd cannot be deduced from the type parameters.
|}]
[%%expect.type {|
|}];;

type 'any any = int
type _ t = ..
type 'b t += A: 'b -> 'b any t

[%%expect.error {|
File "_", line 1, characters 0-30:
Error: In the extension constructor
         type 'b t += A : 'b -> 'b any t
       the type variable 'b cannot be deduced from the type parameters.
|}]
[%%expect.type {|
|}]
