(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module Hidden_string : sig
  type t
  val hide : string -> t
end = struct
  type t = string
  let hide x = x
end

module Hidden_int : sig
  type t : immediate
  val hide : int -> t
end = struct
  type t = int
  let hide x = x
end

module Hidden_float_u : sig
  type t : float64 mod global many
  val hide : float# -> t
end = struct
  type t = float#
  let hide x = x
end

module Hidden_function : sig
  type (-'a, +'b) t
  val hide : ('a -> 'b) -> ('a, 'b) t
end = struct
  type ('a, 'b) t = 'a -> 'b
  let hide x = x
end

[%%expect.type {|
module Hidden_string : sig type t val hide : string -> t end
module Hidden_int : sig type t : immediate val hide : int -> t end
module Hidden_float_u :
  sig type t : float64 mod global many val hide : float# -> t end
module Hidden_function :
  sig type (-'a, +'b) t val hide : ('a -> 'b) -> ('a, 'b) t end
|}]

module Float_u : sig
  type ('a : float64, 'b : float64) pair
  val mk_pair :
    ('a : float64 mod global) ('b : float64 mod global).
    'a -> 'b -> ('a, 'b) pair
end = struct
  type ('a : float64, 'b : float64) pair = { fst : 'a; snd : 'b }
  let mk_pair fst snd = { fst; snd }
end

[%%expect.type {|
module Float_u :
  sig
    type ('a : float64, 'b : float64) pair
    val mk_pair :
      ('a : float64 mod global) ('b : float64 mod global).
        'a -> 'b -> ('a, 'b) pair
  end
|}]

type float_u_record = { x : float#; y : float# }

[%%expect.type {|
type float_u_record = { x : float#; y : float#; }
|}]

let string_escape : _ @ local -> string * string = fun x -> x, x

[%%expect.error {|
Line 1, characters 60-61:
1 | let string_escape : _ @ local -> string * string = fun x -> x, x
                                                                ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 1, characters 60-64
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

let int_escape : _ @ local -> int * int = fun x -> x, x

[%%expect.type {|
val int_escape : int @ local -> int * int
|}]

let string_list_escape : _ @ local -> string list * string list = fun x -> x, x

[%%expect.error {|
Line 1, characters 75-76:
1 | let string_list_escape : _ @ local -> string list * string list = fun x -> x, x
                                                                               ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 1, characters 75-79
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

let int_list_escape : _ @ local -> int list * int list = fun x -> x, x

[%%expect.error {|
Line 1, characters 66-67:
1 | let int_list_escape : _ @ local -> int list * int list = fun x -> x, x
                                                                      ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 1, characters 66-70
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

let hidden_string_escape : _ @ local -> Hidden_string.t * Hidden_string.t =
  fun x -> x, x

[%%expect.error {|
Line 2, characters 11-12:
2 |   fun x -> x, x
               ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 2, characters 11-15
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

let hidden_int_escape : _ @ local -> Hidden_int.t * Hidden_int.t =
  fun x -> x, x

[%%expect.type {|
val hidden_int_escape : Hidden_int.t @ local -> Hidden_int.t * Hidden_int.t
|}]

let float_escape : _ @ local -> float * float = fun x -> x, x

[%%expect.error {|
Line 1, characters 57-58:
1 | let float_escape : _ @ local -> float * float = fun x -> x, x
                                                             ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 1, characters 57-61
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

(* CR layouts v2.8: The following should pass, even in principal mode. Internal ticket 5111 *)
let float_u_escape : _ @ local -> (float#, float#) Float_u.pair =
  fun x -> Float_u.mk_pair x x [@nontail]

[%%expect.type {|
val float_u_escape : float# @ local -> (float#, float#) Float_u.pair
|}]

let hidden_float_u_escape :
  _ @ local -> (Hidden_float_u.t, Hidden_float_u.t) Float_u.pair =
  fun x -> Float_u.mk_pair x x [@nontail]

[%%expect.type {|
val hidden_float_u_escape :
  Hidden_float_u.t @ local ->
  (Hidden_float_u.t, Hidden_float_u.t) Float_u.pair
|}]

let float_u_record_escape : _ @ local -> float_u_record * float_u_record =
  fun x -> x, x

[%%expect.error {|
Line 2, characters 11-12:
2 |   fun x -> x, x
               ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 2, characters 11-15
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

let float_u_record_list_escape :
  _ @ local -> float_u_record list * float_u_record list =
  fun x -> x, x

[%%expect.error {|
Line 3, characters 11-12:
3 |   fun x -> x, x
               ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 3, characters 11-15
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

let function_escape : _ @ local -> (int -> int) * (int -> int) = fun x -> x, x

[%%expect.error {|
Line 1, characters 74-75:
1 | let function_escape : _ @ local -> (int -> int) * (int -> int) = fun x -> x, x
                                                                              ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 1, characters 74-78
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

let function_list_escape : _ @ local -> (int -> int) list * (int -> int) list =
  fun x -> x, x

[%%expect.error {|
Line 2, characters 11-12:
2 |   fun x -> x, x
               ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 2, characters 11-15
         which is expected to be "global".
|}]
[%%expect.type {|
|}]

type t_value
let value_duplicate : _ @ once -> t_value = fun x -> x

[%%expect.error {|
Line 2, characters 53-54:
2 | let value_duplicate : _ @ once -> t_value = fun x -> x
                                                         ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
type t_value
|}]

let int_duplicate : _ @ once -> int = fun x -> x

[%%expect.type {|
val int_duplicate : int @ once -> int
|}]

let value_list_duplicate : _ @ once -> t_value list = fun x -> x

[%%expect.error {|
Line 1, characters 63-64:
1 | let value_list_duplicate : _ @ once -> t_value list = fun x -> x
                                                                   ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let int_list_duplicate : _ @ once -> int list = fun x -> x

[%%expect.type {|
val int_list_duplicate : int list @ once -> int list
|}]

let hidden_string_duplicate : _ @ once -> Hidden_string.t =
  fun x -> x

[%%expect.error {|
Line 2, characters 11-12:
2 |   fun x -> x
               ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let hidden_int_duplicate : _ @ once -> Hidden_int.t =
  fun x -> x

[%%expect.type {|
val hidden_int_duplicate : Hidden_int.t @ once -> Hidden_int.t
|}]

let float_duplicate : _ @ once -> float = fun x -> x

[%%expect.type {|
val float_duplicate : float @ once -> float
|}]

let float_u_duplicate : _ @ once -> float# = fun x -> x

[%%expect.type {|
val float_u_duplicate : float# @ once -> float#
|}]

let hidden_float_u_duplicate : _ @ once -> Hidden_float_u.t = fun x -> x

[%%expect.type {|
val hidden_float_u_duplicate : Hidden_float_u.t @ once -> Hidden_float_u.t
|}]

let float_u_record_duplicate : _ @ once -> float_u_record =
  fun x -> x

[%%expect.type {|
val float_u_record_duplicate : float_u_record @ once -> float_u_record
|}]

let float_u_record_list_duplicate :
  _ @ once -> float_u_record list =
  fun x -> x

[%%expect.type {|
val float_u_record_list_duplicate :
  float_u_record list @ once -> float_u_record list
|}]

let function_duplicate : _ @ once -> (int -> int) = fun x -> x

[%%expect.error {|
Line 1, characters 61-62:
1 | let function_duplicate : _ @ once -> (int -> int) = fun x -> x
                                                                 ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let function_list_duplicate : _ @ once -> (int -> int) list =
  fun x -> x

[%%expect.error {|
Line 2, characters 11-12:
2 |   fun x -> x
               ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let string_unshare : _ -> string @ unique = fun x -> x

[%%expect.error {|
Line 1, characters 53-54:
1 | let string_unshare : _ -> string @ unique = fun x -> x
                                                         ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let int_unshare : _ -> int @ unique = fun x -> x

[%%expect.type {|
val int_unshare : int -> int @ unique
|}]

let string_list_unshare : _ -> string list @ unique = fun x -> x

[%%expect.error {|
Line 1, characters 63-64:
1 | let string_list_unshare : _ -> string list @ unique = fun x -> x
                                                                   ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let int_list_unshare : _ -> int list @ unique = fun x -> x

[%%expect.error {|
Line 1, characters 57-58:
1 | let int_list_unshare : _ -> int list @ unique = fun x -> x
                                                             ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let function_unshare : _ -> (int -> int) @ unique = fun x -> x

[%%expect.type {|
val function_unshare : (int -> int) -> (int -> int) @ unique
|}]

let hidden_string_unshare : _ -> Hidden_string.t @ unique =
  fun x -> x

[%%expect.error {|
Line 2, characters 11-12:
2 |   fun x -> x
               ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let hidden_int_unshare : _ -> Hidden_int.t @ unique =
  fun x -> x

[%%expect.type {|
val hidden_int_unshare : Hidden_int.t -> Hidden_int.t @ unique
|}]

let float_unshare : _ -> float @ unique = fun x -> x

[%%expect.error {|
Line 1, characters 51-52:
1 | let float_unshare : _ -> float @ unique = fun x -> x
                                                       ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let float_u_unshare : _ -> float# @ unique = fun x -> x

[%%expect.type {|
val float_u_unshare : float# -> float# @ unique
|}]

let hidden_float_u_unshare : _ -> Hidden_float_u.t @ unique = fun x -> x

[%%expect.type {|
val hidden_float_u_unshare : Hidden_float_u.t -> Hidden_float_u.t @ unique
|}]

let float_u_record_unshare : _ -> float_u_record @ unique =
  fun x -> x

[%%expect.error {|
Line 2, characters 11-12:
2 |   fun x -> x
               ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let float_u_record_list_unshare :
  _ -> float_u_record list @ unique =
  fun x -> x

[%%expect.error {|
Line 3, characters 11-12:
3 |   fun x -> x
               ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let hidden_function_unshare : _ -> (int, int) Hidden_function.t @ unique = fun x -> x

[%%expect.error {|
Line 1, characters 84-85:
1 | let hidden_function_unshare : _ -> (int, int) Hidden_function.t @ unique = fun x -> x
                                                                                        ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let function_list_unshare : _ -> (int -> int) list @ unique =
  fun x -> x

[%%expect.error {|
Line 2, characters 11-12:
2 |   fun x -> x
               ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]
