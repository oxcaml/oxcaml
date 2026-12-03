(* TEST
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-addressable/abstract_kinds.ml (expect
   test, the variant with flags ""), with -principal, as the expect tool also
   runs it: the items of it that reach code that no other test in stage 1
   reaches, converted to oxpect. *)

(* Tests for the [addressable] kind operator applied to abstract kinds. The
   operator cannot be pushed into an unexpanded kind path, so it is recorded
   on the kind constructor and applied when the path is expanded or
   substituted. *)

kind_ k

type t : k addressable
[%%expect.type {|
type t : k addressable
|}]

module type T = sig
  kind_ k

  type t : k addressable
end
[%%expect.type {|
module type T = sig kind_ k type t : k addressable end
|}]

module Ok8 : T with kind_ k = bits8 = struct
  kind_ k = bits8

  type t : bits8 addressable
end
[%%expect.type {|
module Ok8 : sig kind_ k = bits8 type t : bits8 addressable end
|}]

(* Functor application *)

module type Sk = sig
  type t : k
end
[%%expect.type {|
module type Sk = sig type t : k end
|}]

module type Ska = sig
  type t : k addressable
end
[%%expect.type {|
module type Ska = sig type t : k addressable end
|}]

module F (_ : Sk) : Ska = struct
  type t : k addressable
end
[%%expect.type {|
module F : Sk -> Ska
|}]

module M0 = struct
  type t : k
end
[%%expect.type {|
module M0 : sig type t : k end
|}]

module M1 = F (M0)
[%%expect.type {|
module M1 : sig type t = F(M0).t end
|}]

(* F cannot be applied twice: its result's kind [k addressable] is not a
   subkind of the argument's [k]... *)
module Bad = F (M1)
[%%expect.error {|
File "_", line 1, characters 13-19:
Error: Modules do not match: sig type t = F(M0).t end is not included in 
       Sk
     Type declarations do not match:
       type t = F(M0).t
     is not included in
       type t : k
     The kind of the first is k addressable
       because of the definition of t at file "<phrase_5>", line 1, characters 2-24.
     But the kind of the first must be a subkind of k
       because of the definition of t at file "<phrase_4>", line 1, characters 2-12.
     File "<phrase_4>", line 1, characters 2-12: Expected declaration
     File "<phrase_5>", line 1, characters 2-24: Actual declaration
|}]

(* A functor that wraps its argument's kind in [addressable] can be
   iterated *)
module Wrap (M : sig
    kind_ k

    type t : k
  end) =
struct
  kind_ k = M.k addressable

  type t : k
end
[%%expect.type {|
module Wrap :
  functor (M : sig kind_ k type t : k end) ->
    sig kind_ k = M.k addressable type t : M.k addressable end
|}]

module M0 = struct
  kind_ k

  type t : k
end
[%%expect.type {|
module M0 : sig kind_ k type t : k end
|}]

module M1 = Wrap (M0)
[%%expect.type {|
module M1 : sig kind_ k = M0.k addressable type t = Wrap(M0).t end
|}]
module M2 = Wrap (M1)
[%%expect.type {|
module M2 : sig kind_ k = M1.k addressable type t = Wrap(M1).t end
|}]
