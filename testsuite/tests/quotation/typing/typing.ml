(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

#syntax quotations on

type t_int = <[int]>;;
[%%expect.type {|
|}];;

type t_char = <[char]>;;
[%%expect.type {|
|}];;

type t_string = <[string]>;;
[%%expect.type {|
|}];;

type t_bytes = <[bytes]>;;
[%%expect.type {|
|}];;

type t_float = <[float]>;;
[%%expect.type {|
|}];;

type t_float32 = <[float32]>;;
[%%expect.type {|
|}];;

type t_bool = <[bool]>;;
[%%expect.type {|
|}];;

type t_unit = <[unit]>;;
[%%expect.type {|
|}];;

type t_exn = <[exn]>;;
[%%expect.type {|
|}];;

type t_array = <[int array]>;;
[%%expect.type {|
|}];;

type t_iarray = <[int iarray]>;;
[%%expect.type {|
|}];;

type t_list = <[int list]>;;
[%%expect.type {|
|}];;

type t_option = <[int option]>;;
[%%expect.type {|
|}];;

type t_nativeint = <[nativeint]>;;
[%%expect.type {|
|}];;

type t_int32 = <[int32]>;;
[%%expect.type {|
|}];;

type t_int64 = <[int64]>;;
[%%expect.type {|
|}];;

type t_lazy_t = <[int lazy_t]>;;
[%%expect.type {|
|}];;

type t_extension_constructor = <[extension_constructor]>;;
[%%expect.type {|
|}];;

type t_floatarray = <[floatarray]>;;
[%%expect.type {|
|}];;

type t_lexing_position = <[lexing_position]>;;
[%%expect.type {|
|}];;

type t_expr = <[<[int]> expr]>;;
[%%expect.type {|
|}];;

type t_unboxed_float = <[float#]>;;
[%%expect.type {|
|}];;

type t_unboxed_nativeint = <[nativeint_u]>;;
[%%expect.type {|
|}];;

type t_unboxed_int32 = <[int32_u]>;;
[%%expect.type {|
|}];;

type t_unboxed_int64 = <[int64_u]>;;
[%%expect.type {|
|}];;

type t_int8x16 = <[int8x16]>;;
[%%expect.type {|
|}];;

type t_int16x8 = <[int16x8]>;;
[%%expect.type {|
|}];;

type t_int32x4 = <[int32x4]>;;
[%%expect.type {|
|}];;

type t_int64x2 = <[int64x2]>;;
[%%expect.type {|
|}];;

type t_float32x4 = <[float32x4]>;;
[%%expect.type {|
|}];;

type t_float64x2 = <[float64x2]>;;
[%%expect.type {|
|}];;

type s0 = <[int]>;;
[%%expect.type {|
|}];;

type s1 = <[string]>;;
[%%expect.type {|
|}];;

type 'a s2 = <[$'a -> int]> expr;;
[%%expect.type {|
|}];;

type ('a, 'b) s3 = <[$'a -> $'b -> $'a * $'b]> expr;;
[%%expect.type {|
|}];;

type ('a, 'b, 'c) s4 = <[$'a list -> $'b option -> $'c]> expr;;
[%%expect.type {|
|}];;

type ('a, 'b) s5 = <[$'a -> [`A of 'b]]> expr;;
[%%expect.error {|
Line 1, characters 35-37:
1 | type ('a, 'b) s5 = <[$'a -> [`A of 'b]]> expr;;
                                       ^^
Error: Type variable "'b" is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$'b".
|}]
[%%expect.type {|
|}];;

type s6 = <[string -> bool -> [`A | `B of string]]> expr;;
[%%expect.type {|
|}];;

type s7 = $(int -> int);;
[%%expect.error {|
Line 1, characters 10-23:
1 | type s7 = $(int -> int);;
              ^^^^^^^^^^^^^
Error: Splices ($) are not allowed in the initial stage,
       as encountered at line 1, characters 10-23.
       Did you forget to insert a quotation?
|}]
[%%expect.type {|
|}];;

type 'a t1 = 'a expr;;
[%%expect.type {|
|}];;

type 'a t2 = <['a]> expr;;
[%%expect.error {|
Line 1, characters 15-17:
1 | type 'a t2 = <['a]> expr;;
                   ^^
Error: Type variable "'a" is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$'a".
|}]
[%%expect.type {|
|}];;

type 'a t3 = $'a -> $'a -> 'a expr;;
[%%expect.error {|
Line 1, characters 13-16:
1 | type 'a t3 = $'a -> $'a -> 'a expr;;
                 ^^^
Error: Splices ($) are not allowed in the initial stage,
       as encountered at line 1, characters 13-16.
       Did you forget to insert a quotation?
|}]
[%%expect.type {|
|}];;

type 'a t4 = $'a -> $'a;;
[%%expect.error {|
Line 1, characters 13-16:
1 | type 'a t4 = $'a -> $'a;;
                 ^^^
Error: Splices ($) are not allowed in the initial stage,
       as encountered at line 1, characters 13-16.
       Did you forget to insert a quotation?
|}]
[%%expect.type {|
|}];;

let p x = <[x]>;;
[%%expect.error {|
Line 1, characters 12-13:
1 | let p x = <[x]>;;
                ^
Error: Identifier "x" is used at line 1, characters 12-13,
       inside a quotation (<[ ... ]>);
       it is introduced at line 1, characters 6-7, outside any quotations.
|}]
[%%expect.type {|
|}];;

let f (x : $'a) = x
[%%expect.error {|
Line 1, characters 11-14:
1 | let f (x : $'a) = x
               ^^^
Error: Splices ($) are not allowed in the initial stage,
       as encountered at line 1, characters 11-14.
       Did you forget to insert a quotation?
|}]
[%%expect.type {|
|}];;

let foo1 (x: 'a) = <[fun (y : $'a) -> 1]>;;
[%%expect.type {|
|}];;

let foo2 (x: 'a) = <[fun (y : 'a) -> 1]>;;
[%%expect.error {|
Line 1, characters 30-32:
1 | let foo2 (x: 'a) = <[fun (y : 'a) -> 1]>;;
                                  ^^
Error: Type variable "'a" is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$'a".
|}]
[%%expect.type {|
|}];;

let foo3 (x: 'a) = <[fun (y : <['a]>) -> 1]>;;
[%%expect.error {|
Line 1, characters 32-34:
1 | let foo3 (x: 'a) = <[fun (y : <['a]>) -> 1]>;;
                                    ^^
Error: Type variable "'a" is used inside 2 layers of quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$($'a)".
|}]
[%%expect.type {|
|}];;

let foo4 (x: <['a]> expr) = <[fun (y : 'b) -> ($x, y)]>;;
[%%expect.type {|
|}];;

let foo5 (x: <['a]> expr) = <[fun (y : 'a) -> ($x, y)]>;;
[%%expect.type {|
|}];;

let foo6 (type a) (type b) x = <[fun (y : a) -> y]>;;
[%%expect.error {|
Line 1, characters 42-43:
1 | let foo6 (type a) (type b) x = <[fun (y : a) -> y]>;;
                                              ^
Error: Identifier "a" is used at line 1, characters 42-43,
       inside a quotation (<[ ... ]>);
       it is introduced at line 1, characters 15-16, outside any quotations.
|}]
[%%expect.type {|
|}];;

let foo7 (type a) (type b) x = <[fun (y : $a) -> y]>;;
[%%expect.type {|
|}];;

let foo7' = (fun (type a) (type b) x -> <[fun (y : $a) -> y]>) 42;;
[%%expect.error {|
Line 1, characters 4-9:
1 | let foo7' = (fun (type a) (type b) x -> <[fun (y : $a) -> y]>) 42;;
        ^^^^^
Error: The type of this expression, "<[$('_a) -> $('_a)]> expr",
       contains the non-generalizable type variable(s): "'_a".
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}];;

let foo7'' () = (fun (type a) (type b) x -> <[fun (y : $a) -> y]>) 42;;
[%%expect.type {|
|}];;

let foo8 (type a) (type b) x = <[fun ((p, q) : $a * $b) -> ($x, (p, q))]> <["foo"]>;;
[%%expect.error {|
Line 1, characters 31-73:
1 | let foo8 (type a) (type b) x = <[fun ((p, q) : $a * $b) -> ($x, (p, q))]> <["foo"]>;;
                                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "<[$(a) * $(b) -> 'a * ($(a) * $(b))]> expr"
       This is not a function; it cannot be applied.
|}]
[%%expect.type {|
|}];;

(<[fun (y : 'a) -> 1]>, fun (x : 'a) -> ())
[%%expect.error {|
Line 1, characters 33-35:
1 | (<[fun (y : 'a) -> 1]>, fun (x : 'a) -> ())
                                     ^^
Error: Type variable "'a" is used outside any quotations,
       it already occurs inside a quotation (<[ ... ]>).
       Hint: Consider using "<['a]>".
|}]
[%%expect.type {|
|}];;

<[fun (type a) (type b) (x : a) (y : b) -> (x, y)]>;;
[%%expect.type {|
|}];;

type t4 = A | B;;

<[A]>;;
[%%expect.error {|
Line 1, characters 2-3:
1 | <[A]>;;
      ^
Error: Constructor "A" used at line 1, characters 2-3
       cannot be used in this context;
       "A" is not defined inside a quotation (<[ ... ]>).
Hint: Constructor "A" is defined outside any quotations.
|}]
[%%expect.type {|
|}];;

type t5 = int;;

type s = <[t5#]>;;
[%%expect.error {|
Line 1, characters 11-14:
1 | type s = <[t5#]>;;
               ^^^
Error: Identifier "t5" is used at line 1, characters 11-14,
       inside a quotation (<[ ... ]>);
       it is introduced at line 1, characters 0-13, outside any quotations.
|}]
[%%expect.type {|
|}];;

type 'a t_param_well_staged = A of 'a expr
[%%expect.type {|
|}];;

type 'a t_param_ill_staged = A of <['a]> expr
[%%expect.error {|
Line 1, characters 36-38:
1 | type 'a t_param_ill_staged = A of <['a]> expr
                                        ^^
Error: Type variable "'a" is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$'a".
|}]
[%%expect.type {|
|}];;

type _ t_param_well_staged_gadt =
  | A : 'a expr -> <[$('a) * $('a)]> t_param_well_staged_gadt
[%%expect.type {|
|}];;

type _ t_param_re_staged_gadt =
  | B : <['b]> expr -> <['b * 'b]> t_param_re_staged_gadt
[%%expect.type {|
|}];;

<[fun (x : 'a) (y : 'b) -> (x, y)]>;;
[%%expect.type {|
|}];;

<[fun (f : 'a. 'a -> 'a) (x : 'b) -> f x]>;;
[%%expect.type {|
|}];;

<[fun (f : 'a. 'a -> 'a) (x : 'a) -> f x]>;;
[%%expect.type {|
|}];;

<[fun (x : 'a) (f : 'a. 'a -> 'a) -> f x]>;;
[%%expect.type {|
|}];;

<[fun (f : 'a. 'a -> 'a) (g: 'b 'c. 'b list -> ('b -> 'c) -> 'c list) -> f g]>;;
[%%expect.type {|
|}];;

let bar (f : <[int -> int]>) = f 42;;
[%%expect.error {|
Line 1, characters 31-32:
1 | let bar (f : <[int -> int]>) = f 42;;
                                   ^
Error: This expression has type "<[int -> int]>"
       This is not a function; it cannot be applied.
|}]
[%%expect.type {|
|}];;

(* The mk_pair examples exist to test whether unification behaves well when
   splices and quotations are present. *)

let mk_pair x = <[$x, $x]>;;
[%%expect.type {|
|}];;

mk_pair <[123]>;;
[%%expect.type {|
|}];;

mk_pair <[[]]>;;
[%%expect.type {|
|}];;

mk_pair <[None]>;;
[%%expect.type {|
|}];;

mk_pair <[Some 123]>;;
[%%expect.type {|
|}];;

mk_pair <[fun () -> 42]>;;
[%%expect.type {|
|}];;

mk_pair <[fun x -> x]>;;
[%%expect.type {|
|}];;

(* Type algebra checks. *)

fun (x: 'a) -> (x: <[<[<[$($($'a))]>]>]>);;
[%%expect.type {|
|}];;

fun (x: <[<[<[$($($'a))]>]>]>) -> (x: 'a);;
[%%expect.type {|
|}];;

fun (x: <[<[<[$($'a)]>]>]>) -> (x: 'a);;
[%%expect.error {|
Line 1, characters 35-37:
1 | fun (x: <[<[<[$($'a)]>]>]>) -> (x: 'a);;
                                       ^^
Error: Type variable "'a" is used outside any quotations,
       it already occurs inside a quotation (<[ ... ]>).
       Hint: Consider using "<['a]>".
|}]
[%%expect.type {|
|}];;

(* Eta expansion of quotes/splices *)

let eta (type a) (x : a expr) : a expr = <[ $x ]>
[%%expect.type {|
|}]

let eta1 (type a) = <[ fun (x : $a expr) : $a expr -> <[ $x ]> ]>
[%%expect.type {|
|}]

let eta1' = <[ fun (type a) (x : a) : a -> $(<[ x ]>) ]>
[%%expect.type {|
|}]

(* Applicative *)

let app (type a b) (f : <[$a -> $b]> expr) (x : a expr) =
  <[ $f $x ]>
[%%expect.type {|
|}]

let both (type a b) (p : a expr * b expr) : <[$a * $b]> expr =
  let (x, y) = p in <[ $x, $y ]>
[%%expect.type {|
|}]

(* Non-value-kinded expressions *)

let x = <[ #42L ]>
[%%expect.type {|
|}]

let x = <[ #("abc", #42L) ]>
[%%expect.type {|
|}]
