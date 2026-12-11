(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]
(* Tests for universally quantified types *)

(******************************************)

(* Define some utilities for following tests *)

type 'a ignore_type = unit
let require_immutable_data (_ : (_ : immutable_data)) = ()

type ('a, 'b) eq = Eq : ('a, 'a) eq
module Abs : sig
  type t
  val eq : (t, unit) eq
end = struct
  type t = unit
  let eq = Eq
end
[%%expect.type {|
type 'a ignore_type = unit
val require_immutable_data : ('a : immutable_data). 'a -> unit
type ('a, 'b) eq = Eq : ('a, 'a) eq
module Abs : sig type t val eq : (t, unit) eq end
|}]

(******************************************)

(* This type used to cause an infinite loop between [Ctype.estimate_type_jkind]
   and [Jkind.normalize]. *)
type 'a t = { f : 'b. 'b t }
[%%expect.type {|
type 'a t = { f : 'b. 'b t; }
|}]

let rec v : 'a. 'a t = { f = v }
let () = require_immutable_data v
(* CR layouts v2.8: This should be accepted. *)
[%%expect.type {|
val v : 'a t
|}]

type 'a t' : immutable_data = { f : 'b. 'b t' }
[%%expect.error {|
|}]
[%%expect.type {|
type 'a t' = { f : 'b. 'b t'; }
|}]

(******************************************)

type t_3 : immutable_data = { foo : 'a. 'a ignore_type }

type t_5 = { foo : 'a. 'a ignore_type }
let f (t : t_5) = require_immutable_data t
[%%expect.type {|
type t_3 = { foo : 'a. unit; }
type t_5 = { foo : 'a. unit; }
val f : t_5 -> unit
|}]

(******************************************)

type t_6 : immutable_data with Abs.t = { foo : 'a. (Abs.t * 'a ignore_type) }

type t_7 = { foo : 'a. (Abs.t * 'a ignore_type) }
let f (t : t_7) =
  match Abs.eq with
  | Eq ->
    require_immutable_data t
(* CR layouts v2.8: This should be accepted in principal mode. *)
[%%expect.type {|
type t_6 = { foo : 'a. Abs.t * unit; }
type t_7 = { foo : 'a. Abs.t * unit; }
val f : t_7 -> unit
|}]

(******************************************)

type 'a u
type t'' : immutable_data with (type : value) u = { foo : 'a. 'a u }
[%%expect.type {|
type 'a u
type t'' = { foo : 'a. 'a u; }
|}]

(******************************************)

type 'a u = Foo of int [@@unboxed]
type t_4 : immutable_data = { foo : 'a. 'a u } [@@unboxed]
[%%expect.type {|
type 'a u = Foo of int [@@unboxed]
type t_4 = { foo : 'a. 'a u; } [@@unboxed]
|}]
