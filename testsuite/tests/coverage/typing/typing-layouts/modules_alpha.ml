(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/modules_alpha.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t_any   : any
[%%expect.type {|
type t_any : any
|}]
type t_value : value
[%%expect.type {|
type t_value
|}]
type t_imm   : immediate
[%%expect.type {|
type t_imm : immediate
|}]
type t_imm64 : immediate64
[%%expect.type {|
type t_imm64 : immediate64
|}]
type t_void  : void
[%%expect.type {|
type t_void : void
|}]

(*********************************************************)
(* Test 1: Simple with type constraints respect jkinds. *)
module type S1 = sig
  type ('a : void) t
  type s
end
[%%expect.type {|
module type S1 = sig type ('a : void) t type s end
|}]

type ('a : void) t1
[%%expect.type {|
type ('a : void) t1
|}]

module type S1' = S1 with type 'a t = t_void t1 and type s = t_void t1
[%%expect.type {|
module type S1' = sig type ('a : void) t = t_void t1 type s = t_void t1 end
|}]
;;

type ('a : value_or_null) value_list = 'a list
[%%expect.type {|
type ('a : value_or_null) value_list = 'a list
|}]

module type S1'' = S1 with type 'a t = 'a value_list
[%%expect.error {|
File "_", line 1, characters 32-34:
Error: The type constraints are not consistent.
       Type ('a : value) is not compatible with type ('a0 : void)
       The layout of 'a is void
         because of the definition of t at file "<phrase_5>", line 1, characters 2-20.
       But the layout of 'a must be a value layout
         because it instantiates an unannotated type parameter of t,
         chosen to have layout value.
|}]
;;

(************************************************************************)
(* Test 2: with type constraints for fixed types (the complicated case of
   Type_mod.merge_constraint) *)
module type S2 = sig
  type ('a : immediate) t
end
[%%expect.type {|
module type S2 = sig type ('a : immediate) t end
|}]

type ('a : immediate) r2 = R
[%%expect.type {|
type ('a : immediate) r2 = R
|}]
type ('a : immediate) s2 = private [> `A of 'a r2]
[%%expect.type {|
type (!'a : immediate) s2 = private [> `A of 'a r2 ]
|}]

module type T2 = S2 with type 'a t = 'a s2
[%%expect.type {|
module type T2 = sig type ('a : immediate) t = 'a s2 end
|}]

module F2 (X : T2) = struct
  let f () : 'a X.t = `A R
end
[%%expect.type {|
module F2 :
  functor (X : T2) -> sig val f : ('a : immediate). unit -> 'a X.t end
|}]

(******************************************************************)
(* Test 3: Recursive modules, with and without jkind annotations *)
module rec Foo3 : sig
  val create : Bar3.t -> unit
end = struct
  let create _ = ()
end

and Bar3 : sig
  type t
end = struct
  type t = unit
end
[%%expect.type {|
module rec Foo3 : sig val create : Bar3.t -> unit end
and Bar3 : sig type t end
|}]
;;

module rec Foo3 : sig
  type t : immediate = Bar3.t
end = struct
  type t = Bar3.t
end

and Bar3 : sig
  type t : immediate
end = struct
  type t = A
end
[%%expect.type {|
module rec Foo3 : sig type t = Bar3.t end
and Bar3 : sig type t : immediate end
|}]
;;
