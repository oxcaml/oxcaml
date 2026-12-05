(* TEST
  flags = "-extension-universe alpha";
  oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/untracked_values.ml, an expect test. *)

(* Only variables (and their fields) are tracked: using the result of an
   expression doesn't use any variable, whatever is done with it. *)

let unique_use (_x @ unique) = ()
[%%expect.type {|
val unique_use : 'a @ unique -> unit
|}]
type r = { a : string; b : string }
[%%expect.type {|
type r = { a : string; b : string; }
|}]
type 'a mr = { mutable m : 'a; n : 'a }
[%%expect.type {|
type 'a mr = { mutable m : 'a; n : 'a; }
|}]
type u = #{ u1 : string; u2 : string }
[%%expect.type {|
type u = #{ u1 : string; u2 : string; }
|}]
type t = A of string | B of string
[%%expect.type {|
type t = A of string | B of string
|}]
let mkr () = { a = "a"; b = "b" }
[%%expect.type {|
val mkr : unit -> r
|}]
let mkm () = { m = 1; n = 2 }
[%%expect.type {|
val mkm : unit -> int mr
|}]
let mku () = #{ u1 = "a"; u2 = "b" }
[%%expect.type {|
val mku : unit -> u
|}]
let mkt () : t @ unique = A "a"
[%%expect.type {|
val mkt : unit -> t @ unique
|}]


let f () = { (mkr ()) with a = "x" }
[%%expect.type {|
val f : unit -> r @@ stateless
|}]


let f () = #{ (mku ()) with u1 = "x" }
[%%expect.type {|
val f : unit -> u @@ stateless
|}]


let f () = (mkm ()).m <- 3
[%%expect.type {|
val f : unit -> unit @@ stateless
|}]


let f () = (mku ()).#u1
[%%expect.type {|
val f : unit -> string @@ stateless
|}]


(* Overwriting is not compiled yet, so we only type-check it. *)
module type S = module type of struct
  let f () = overwrite_ (mkt ()) with B "b"
end
[%%expect.type {|
module type S = sig val f : unit -> t @@ stateless end
|}]


(* The fields of a record that are copied by [{ r with ... }] are used. *)
let f (r @ unique) =
  let r' = { r with a = "x" } in
  unique_use r'.b;
  unique_use r.b
[%%expect.error {|
File "_", line 3, characters 13-16:
Error: This value is used here, but it has already been used as unique at:
File "_", line 1, characters 13-14:
  
|}]


(* A block index uses its index. *)
let f (i : (_, _) idx_imm) = (.idx_imm(i))
[%%expect.type {|
val f : ('a, 'b) idx_imm -> ('a, 'b) idx_imm
|}]

