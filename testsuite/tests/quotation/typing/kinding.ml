(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

#syntax quotations on

(* CR-soon quoted-kinds jbachurski: Many kind annotations that appear
   in these tests should be quoted (e.g. <[value]> as opposed to value). *)

(** Expr kinding **)

type t : value = <[bytes]> expr
[%%expect.type {|
type t = <[bytes]> expr
|}]

type t : value = <[int]> expr
[%%expect.type {|
type t = <[int]> expr
|}]

type t : value = <[int64_u]> expr
[%%expect.type {|
type t = <[int64_u]> expr
|}]

type t : value = <[#(bytes * float#)]> expr
[%%expect.type {|
type t = <[#(bytes * float#)]> expr
|}]

(* CR quoted-kinds jbachurski: This should probably be ill-kinded. *)
type t : value = int expr
[%%expect.type {|
type t = int expr
|}]

(* CR quoted-kinds jbachurski: Likewise probably ill-kinded. *)
type t : value = <[<[int]>]> expr
[%%expect.type {|
type t = <[<[int]>]> expr
|}]

(** Quote kinding **)

type t : value = <[bytes]>
[%%expect.type {|
type t = <[bytes]>
|}]

type t : immediate = <[int]>
[%%expect.type {|
type t = <[int]>
|}]

type t : bits64 = <[int64_u]>
[%%expect.type {|
type t = <[int64_u]>
|}]

type t : value & float64 = <[#(bytes * float#)]>
[%%expect.type {|
type t = <[#(bytes * float#)]>
|}]

type t : value = <[int64_u]> (* should error! *)
[%%expect.error {|
Line 1, characters 0-28:
1 | type t : value = <[int64_u]> (* should error! *)
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "<[int64_u]>" is bits64
         because it is the primitive type int64_u.
       But the layout of type "<[int64_u]>" must be a value layout
         because of the definition of t at line 1, characters 0-28.
|}]
[%%expect.type {|
|}]

(** Splice kinding **)

type t : bits64 = <[$(int64_u)]>
[%%expect.type {|
type t = int64_u
|}]

type ('a : float64) t : value & float64 = <[#(bytes * $('a))]>
[%%expect.type {|
type ('a : float64) t = <[#(bytes * $('a))]>
|}]

type t : value = <[$(int64_u)]> (* should error! *)
[%%expect.error {|
Line 1, characters 0-31:
1 | type t : value = <[$(int64_u)]> (* should error! *)
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "int64_u" is bits64
         because it is the primitive type int64_u.
       But the layout of type "int64_u" must be a value layout
         because of the definition of t at line 1, characters 0-31.
|}]
[%%expect.type {|
|}]

(** Eval kinding **)

type i64 : bits64

type t : bits64 = i64 eval
[%%expect.type {|
type i64 : bits64
type t = i64 eval
|}]

type ('a : float64) t : float64 = 'a eval
[%%expect.type {|
type ('a : float64) t = 'a eval
|}]

type ('a : value & float64) t : value & float64 = 'a eval
[%%expect.type {|
type ('a : value & float64) t = 'a eval
|}]

type t : value = i64 eval (* should error! *)
[%%expect.error {|
Line 1, characters 0-25:
1 | type t : value = i64 eval (* should error! *)
    ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "i64 eval" is bits64
         because of the definition of i64 at line 3, characters 0-17.
       But the layout of type "i64 eval" must be a value layout
         because of the definition of t at line 1, characters 0-25.
|}]
[%%expect.type {|
|}]
