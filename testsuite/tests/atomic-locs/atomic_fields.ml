(* TEST
   oxpect;
*)

type t = {
  x : int;
  mutable y : int [@atomic];
}

let get_y (t : t) = t.y
let set_y (t : t) new_y = t.y <- new_y
[%%expect.type {|
type t = { x : int; mutable y : int [@atomic]; }
val get_y : t -> int
val set_y : t -> (int -> unit) @ local
|}]

let t : t = { x = 1; y = 2 }
[%%expect.type {|
val t : t
|}]

let () = Format.printf "%d@." (get_y t)
[%%expect.output {|
2
|}]
[%%expect.type {|
|}]

let () = set_y t 7
[%%expect.type {|
|}]

let () = Format.printf "%d@." (get_y t)
[%%expect.output {|
7
|}]
[%%expect.type {|
|}]

(* Test with non-immediates too *)

type u = {
  x : int;
  mutable y : string [@atomic];
}

let get_y (t : u) = t.y
let set_y (t : u) new_y = t.y <- new_y
[%%expect.type {|
type u = { x : int; mutable y : string [@atomic]; }
val get_y : u -> string
val set_y : u -> string -> unit
|}]

let t : u = { x = 1; y = "two" }
[%%expect.type {|
val t : u
|}]

let () = Format.printf "%s@." (get_y t)
[%%expect.output {|
two
|}]
[%%expect.type {|
|}]

let () = set_y t "seven"
[%%expect.type {|
|}]

let () = Format.printf "%s@." (get_y t)
[%%expect.output {|
seven
|}]
[%%expect.type {|
|}]

(* Test with floats *)

module Floats_some_atomic = struct
  type t =
    { x : float
    ; mutable y : float
    ; mutable z : float [@atomic]
    }
  [@@warning "-214"]

  let t : t = { x = 1.; y = 2.; z = 3.; }

  let () = Format.printf "after init, x = %f@." (t.x)
  let () = Format.printf "after init, y = %f@." (t.y)
  let () = Format.printf "after init, z = %f@." (t.z)

  let () =
    t.y <- 2.5;
    t.z <- 3.5


  let () = Format.printf "after set, x = %f@." (t.x)
  let () = Format.printf "after set, y = %f@." (t.y)
  let () = Format.printf "after set, z = %f@." (t.z)
end
[%%expect.output {|
after init, x = 1.000000
after init, y = 2.000000
after init, z = 3.000000
after set, x = 1.000000
after set, y = 2.500000
after set, z = 3.500000
|}]
[%%expect.type {|
module Floats_some_atomic :
  sig
    type t = { x : float; mutable y : float; mutable z : float [@atomic]; }
    val t : t
  end
|}]

(* Test with or_null *)

type string_or_null_atomic = { mutable s : string or_null [@atomic] }

let print t = match t.s with
  | Null -> Format.printf "Null@.";
  | This s -> Format.printf "This %s@." s;
;;
[%%expect.type {|
type string_or_null_atomic = { mutable s : string or_null [@atomic]; }
val print : string_or_null_atomic -> unit
|}]

let x : string_or_null_atomic = { s = Null } ;;
[%%expect.type {|
val x : string_or_null_atomic
|}]

let () = print x ;;
[%%expect.output {|
Null
|}]
[%%expect.type {|
|}]

let () = x.s <- This "Value" ;;
let () = print x ;;
[%%expect.output {|
This Value
|}]
[%%expect.type {|
|}]

let () = x.s <- Null ;;
let () = print x ;;
[%%expect.output {|
Null
|}]
[%%expect.type {|
|}]

(* Test atomic.loc construct *)

type atomic_record = {
  x : int;
  mutable atomic_field : string [@atomic];
  mutable regular_field : string;
}

let test_atomic_loc (r : atomic_record) = [%atomic.loc r.atomic_field]
[%%expect.type {|
type atomic_record = {
  x : int;
  mutable atomic_field : string [@atomic];
  mutable regular_field : string;
}
val test_atomic_loc : atomic_record -> string atomic_loc
|}]

(* Test Label_not_atomic error *)
let test_non_atomic_field (r : atomic_record) = [%atomic.loc r.regular_field]
[%%expect.error {|
Line 1, characters 48-77:
1 | let test_non_atomic_field (r : atomic_record) = [%atomic.loc r.regular_field]
                                                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The record field "regular_field" is not atomic
|}]
[%%expect.type {|
|}]

(* Test Label_not_atomic for an unusual record representation *)

type float_record = { mutable f : float } (* Record_float *)
let test_non_atomic_float_field (r : float_record) = [%atomic.loc r.f]
[%%expect.error {|
Line 2, characters 53-70:
2 | let test_non_atomic_float_field (r : float_record) = [%atomic.loc r.f]
                                                         ^^^^^^^^^^^^^^^^^
Error: The record field "f" is not atomic
|}]
[%%expect.type {|
type float_record = { mutable f : float; }
|}]

(* Test polymorphic atomic fields *)

type poly_record = { mutable poly_field : 'a. 'a option [@atomic] }

(* Reading the field instantiates it, which is fine. *)
let test_poly_read (r : poly_record) = (r.poly_field : int option)
[%%expect.type {|
type poly_record = { mutable poly_field : 'a. 'a option [@atomic]; }
val test_poly_read : poly_record -> int option
|}]

let test_poly_atomic_loc (r : poly_record) = [%atomic.loc r.poly_field]
[%%expect.error {|
Line 1, characters 45-71:
1 | let test_poly_atomic_loc (r : poly_record) = [%atomic.loc r.poly_field]
                                                 ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Use of "[%atomic.loc]" with polymorphic record fields
       (here "poly_field") is forbidden.
|}]
[%%expect.type {|
|}]

(* Test Invalid_atomic_loc_payload errors *)

(* Empty payload *)
let test_empty_payload = [%atomic.loc]
[%%expect.error {|
Line 1, characters 25-38:
1 | let test_empty_payload = [%atomic.loc]
                             ^^^^^^^^^^^^^
Error: Invalid "[%atomic.loc]" payload, a record field access is expected.
|}]
[%%expect.type {|
|}]

(* Non-field expression *)
let test_non_field = [%atomic.loc 42]
[%%expect.error {|
Line 1, characters 21-37:
1 | let test_non_field = [%atomic.loc 42]
                         ^^^^^^^^^^^^^^^^
Error: Invalid "[%atomic.loc]" payload, a record field access is expected.
|}]
[%%expect.type {|
|}]

(* Missing field access *)
let test_missing_field (r : atomic_record) = [%atomic.loc r]
[%%expect.error {|
Line 1, characters 45-60:
1 | let test_missing_field (r : atomic_record) = [%atomic.loc r]
                                                 ^^^^^^^^^^^^^^^
Error: Invalid "[%atomic.loc]" payload, a record field access is expected.
|}]
[%%expect.type {|
|}]

(* Test with function application result *)
let get_record () : atomic_record = { x = 1; atomic_field = "test"; regular_field = "test" }
let test_function_result = [%atomic.loc (get_record ()).atomic_field]
[%%expect.type {|
val get_record : unit -> atomic_record
val test_function_result : string atomic_loc
|}]
