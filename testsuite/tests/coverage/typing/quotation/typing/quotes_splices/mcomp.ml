(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* From testsuite/tests/quotation/typing/quotes_splices/mcomp.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

#syntax quotations on

#syntax quotations on
(** Compatibility checks for [mcomp] **)

(* Since [mcomp] is allowed to over-approximate, we need only test
   that things are allowed to pass. *)

(* [Inst*.t] is instantiable as it is an abstract data type with no parameters,
   while [_ NonInst*.t] is non-instantiable as it has a parameter.
   They are also not non-aliasable since they live inside submodules. *)
module Inst0 : sig
  type t
  type t'
end = struct
  type t  = int -> int
  type t' = int -> int
end
[%%expect.type {|
module Inst0 : sig type t type t' end
|}]
module NonInst0 : sig
  type 'a t
  type 'a t'
end = struct
  type 'a t  = int -> int
  type 'a t' = int -> int
end
[%%expect.type {|
module NonInst0 : sig type 'a t type 'a t' end
|}]
(* CR quoted-kinds jbachurski: Annotate these with quoted kinds *)
module Inst1 : sig
  type t
  type t'
end = struct
  type t  = <[int -> int]>
  type t' = <[int -> int]>
end
[%%expect.type {|
module Inst1 : sig type t type t' end
|}]
module NonInst1 : sig
  type 'a t
  type 'a t'
end = struct
  type 'a t  = <[int -> int]>
  type 'a t' = <[int -> int]>
end
[%%expect.type {|
module NonInst1 : sig type 'a t type 'a t' end
|}]
module Inst2 : sig
  type t
end = struct
  type t = <[int -> int]>
end
[%%expect.type {|
module Inst2 : sig type t end
|}]
module NonInst2 : sig
  type 'a t
end = struct
  type 'a t = <[int -> int]>
end
[%%expect.type {|
module NonInst2 : sig type 'a t end
|}]
(* We wrap some constructs in [A.t] so that they are checked
   in [mcomp], but not [unify]. *)
(* CR quoted-kinds jbachurski: We might need extra versions of A
   with 'a quoted-kinded. *)
module A = struct
  type _ t  = |
  type _ t' = |
end
[%%expect.type {|
module A : sig type _ t = | type _ t' = | end
|}]

let e = <[ fun (Equal : (int -> int, $(int NonInst1.t)) Type.eq) -> () ]>
[%%expect.type {|
val e : <[(int -> int, $(int NonInst1.t)) Type.eq -> unit]> expr
|}]
