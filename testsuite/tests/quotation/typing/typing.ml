(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

#syntax quotations on

type t_int = <[int]>;;;;

type t_char = <[char]>;;;;

type t_string = <[string]>;;;;

type t_bytes = <[bytes]>;;;;

type t_float = <[float]>;;;;

type t_float32 = <[float32]>;;;;

type t_bool = <[bool]>;;;;

type t_unit = <[unit]>;;;;

type t_exn = <[exn]>;;;;

type t_array = <[int array]>;;;;

type t_iarray = <[int iarray]>;;;;

type t_list = <[int list]>;;;;

type t_option = <[int option]>;;;;

type t_nativeint = <[nativeint]>;;;;

type t_int32 = <[int32]>;;;;

type t_int64 = <[int64]>;;;;

type t_lazy_t = <[int lazy_t]>;;;;

type t_extension_constructor = <[extension_constructor]>;;;;

type t_floatarray = <[floatarray]>;;;;

type t_lexing_position = <[lexing_position]>;;;;

type t_expr = <[<[int]> expr]>;;;;

type t_unboxed_float = <[float#]>;;;;

type t_unboxed_nativeint = <[nativeint_u]>;;;;

type t_unboxed_int32 = <[int32_u]>;;;;

type t_unboxed_int64 = <[int64_u]>;;;;

type t_int8x16 = <[int8x16]>;;;;

type t_int16x8 = <[int16x8]>;;;;

type t_int32x4 = <[int32x4]>;;;;

type t_int64x2 = <[int64x2]>;;;;

type t_float32x4 = <[float32x4]>;;;;

type t_float64x2 = <[float64x2]>;;;;

type s0 = <[int]>;;;;

type s1 = <[string]>;;;;

type 'a s2 = <[$'a -> int]> expr;;;;

type ('a, 'b) s3 = <[$'a -> $'b -> $'a * $'b]> expr;;;;

type ('a, 'b, 'c) s4 = <[$'a list -> $'b option -> $'c]> expr;;;;

type ('a, 'b) s5 = <[$'a -> [`A of 'b]]> expr;;
[%%expect.error {|
Line 77, characters 35-37:
77 | type ('a, 'b) s5 = <[$'a -> [`A of 'b]]> expr;;
                                        ^^
Error: Type variable "'b" is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$'b".
|}];;

type s6 = <[string -> bool -> [`A | `B of string]]> expr;;;;

type s7 = $(int -> int);;
[%%expect.error {|
Line 3, characters 10-23:
3 | type s7 = $(int -> int);;
              ^^^^^^^^^^^^^
Error: Splices ($) are not allowed in the initial stage,
       as encountered at line 3, characters 10-23.
       Did you forget to insert a quotation?
|}];;

type 'a t1 = 'a expr;;;;

type 'a t2 = <['a]> expr;;
[%%expect.error {|
Line 3, characters 15-17:
3 | type 'a t2 = <['a]> expr;;
                   ^^
Error: Type variable "'a" is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$'a".
|}];;

type 'a t3 = $'a -> $'a -> 'a expr;;
[%%expect.error {|
Line 1, characters 13-16:
1 | type 'a t3 = $'a -> $'a -> 'a expr;;
                 ^^^
Error: Splices ($) are not allowed in the initial stage,
       as encountered at line 1, characters 13-16.
       Did you forget to insert a quotation?
|}];;

type 'a t4 = $'a -> $'a;;
[%%expect.error {|
Line 1, characters 13-16:
1 | type 'a t4 = $'a -> $'a;;
                 ^^^
Error: Splices ($) are not allowed in the initial stage,
       as encountered at line 1, characters 13-16.
       Did you forget to insert a quotation?
|}];;

let p x = <[x]>;;
[%%expect.error {|
Line 1, characters 12-13:
1 | let p x = <[x]>;;
                ^
Error: Identifier "x" is used at line 1, characters 12-13,
       inside a quotation (<[ ... ]>);
       it is introduced at line 1, characters 6-7, outside any quotations.
|}];;

let f (x : $'a) = x
[%%expect.error {|
Line 1, characters 11-14:
1 | let f (x : $'a) = x
               ^^^
Error: Splices ($) are not allowed in the initial stage,
       as encountered at line 1, characters 11-14.
       Did you forget to insert a quotation?
|}];;

let foo1 (x: 'a) = <[fun (y : $'a) -> 1]>;;;;

let foo2 (x: 'a) = <[fun (y : 'a) -> 1]>;;
[%%expect.error {|
Line 3, characters 30-32:
3 | let foo2 (x: 'a) = <[fun (y : 'a) -> 1]>;;
                                  ^^
Error: Type variable "'a" is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$'a".
|}];;

let foo3 (x: 'a) = <[fun (y : <['a]>) -> 1]>;;
[%%expect.error {|
Line 1, characters 32-34:
1 | let foo3 (x: 'a) = <[fun (y : <['a]>) -> 1]>;;
                                    ^^
Error: Type variable "'a" is used inside 2 layers of quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$($'a)".
|}];;

let foo4 (x: <['a]> expr) = <[fun (y : 'b) -> ($x, y)]>;;;;

let foo5 (x: <['a]> expr) = <[fun (y : 'a) -> ($x, y)]>;;;;

let foo6 (type a) (type b) x = <[fun (y : a) -> y]>;;
[%%expect.error {|
Line 5, characters 42-43:
5 | let foo6 (type a) (type b) x = <[fun (y : a) -> y]>;;
                                              ^
Error: Identifier "a" is used at line 5, characters 42-43,
       inside a quotation (<[ ... ]>);
       it is introduced at line 5, characters 15-16, outside any quotations.
|}];;

let foo7 (type a) (type b) x = <[fun (y : $a) -> y]>;;;;

let foo7' = (fun (type a) (type b) x -> <[fun (y : $a) -> y]>) 42;;
[%%expect.error {|
Line 3, characters 4-9:
3 | let foo7' = (fun (type a) (type b) x -> <[fun (y : $a) -> y]>) 42;;
        ^^^^^
Error: The type of this expression, "<[$('_a) -> $('_a)]> expr",
       contains the non-generalizable type variable(s): "'_a".
       (see manual section 6.1.2)
|}];;

let foo7'' () = (fun (type a) (type b) x -> <[fun (y : $a) -> y]>) 42;;;;

let foo8 (type a) (type b) x = <[fun ((p, q) : $a * $b) -> ($x, (p, q))]> <["foo"]>;;
[%%expect.error {|
Line 3, characters 31-73:
3 | let foo8 (type a) (type b) x = <[fun ((p, q) : $a * $b) -> ($x, (p, q))]> <["foo"]>;;
                                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "<[$(a) * $(b) -> 'a * ($(a) * $(b))]> expr"
       This is not a function; it cannot be applied.
|}];;

(<[fun (y : 'a) -> 1]>, fun (x : 'a) -> ())
[%%expect.error {|
Line 1, characters 33-35:
1 | (<[fun (y : 'a) -> 1]>, fun (x : 'a) -> ())
                                     ^^
Error: Type variable "'a" is used outside any quotations,
       it already occurs inside a quotation (<[ ... ]>).
       Hint: Consider using "<['a]>".
|}];;

<[fun (type a) (type b) (x : a) (y : b) -> (x, y)]>;;;;

type t4 = A | B;;

<[A]>;;
[%%expect.error {|
Line 5, characters 2-3:
5 | <[A]>;;
      ^
Error: Constructor "A" used at line 5, characters 2-3
       cannot be used in this context;
       "A" is not defined inside a quotation (<[ ... ]>).
Hint: Constructor "A" is defined outside any quotations.
|}];;

type t5 = int;;

type s = <[t5#]>;;
[%%expect.error {|
Line 3, characters 11-14:
3 | type s = <[t5#]>;;
               ^^^
Error: Identifier "t5" is used at line 3, characters 11-14,
       inside a quotation (<[ ... ]>);
       it is introduced at line 1, characters 0-13, outside any quotations.
|}];;

type 'a t_param_well_staged = A of 'a expr;;

type 'a t_param_ill_staged = A of <['a]> expr
[%%expect.error {|
Line 3, characters 36-38:
3 | type 'a t_param_ill_staged = A of <['a]> expr
                                        ^^
Error: Type variable "'a" is used inside a quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using "$'a".
|}];;

type _ t_param_well_staged_gadt =
  | A : 'a expr -> <[$('a) * $('a)]> t_param_well_staged_gadt;;

type _ t_param_re_staged_gadt =
  | B : <['b]> expr -> <['b * 'b]> t_param_re_staged_gadt;;

<[fun (x : 'a) (y : 'b) -> (x, y)]>;;;;

<[fun (f : 'a. 'a -> 'a) (x : 'b) -> f x]>;;;;

<[fun (f : 'a. 'a -> 'a) (x : 'a) -> f x]>;;;;

<[fun (x : 'a) (f : 'a. 'a -> 'a) -> f x]>;;;;

<[fun (f : 'a. 'a -> 'a) (g: 'b 'c. 'b list -> ('b -> 'c) -> 'c list) -> f g]>;;;;

let bar (f : <[int -> int]>) = f 42;;
[%%expect.error {|
Line 17, characters 31-32:
17 | let bar (f : <[int -> int]>) = f 42;;
                                    ^
Error: This expression has type "<[int -> int]>"
       This is not a function; it cannot be applied.
|}];;

(* The mk_pair examples exist to test whether unification behaves well when
   splices and quotations are present. *)

let mk_pair x = <[$x, $x]>;;;;

mk_pair <[123]>;;;;

mk_pair <[[]]>;;;;

mk_pair <[None]>;;;;

mk_pair <[Some 123]>;;;;

mk_pair <[fun () -> 42]>;;;;

mk_pair <[fun x -> x]>;;;;

(* Type algebra checks. *)

fun (x: 'a) -> (x: <[<[<[$($($'a))]>]>]>);;;;

fun (x: <[<[<[$($($'a))]>]>]>) -> (x: 'a);;;;

fun (x: <[<[<[$($'a)]>]>]>) -> (x: 'a);;
[%%expect.error {|
Line 21, characters 35-37:
21 | fun (x: <[<[<[$($'a)]>]>]>) -> (x: 'a);;
                                        ^^
Error: Type variable "'a" is used outside any quotations,
       it already occurs inside a quotation (<[ ... ]>).
       Hint: Consider using "<['a]>".
|}];;

(* Eta expansion of quotes/splices *)

let eta (type a) (x : a expr) : a expr = <[ $x ]>

let eta1 (type a) = <[ fun (x : $a expr) : $a expr -> <[ $x ]> ]>

let eta1' = <[ fun (type a) (x : a) : a -> $(<[ x ]>) ]>

(* Applicative *)

let app (type a b) (f : <[$a -> $b]> expr) (x : a expr) =
  <[ $f $x ]>

let both (type a b) (p : a expr * b expr) : <[$a * $b]> expr =
  let (x, y) = p in <[ $x, $y ]>

(* Non-value-kinded expressions *)

let x = <[ #42L ]>

let x = <[ #("abc", #42L) ]>
