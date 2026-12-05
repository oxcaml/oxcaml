(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-abstract-kinds/with_constraints_ikinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(*********************)
(* Recursive modules *)

(* A legal substitution that looks through an alias. *)
module type S = sig
  module rec M1 : sig
    kind_ k = M2.k
  end
  and M2 : sig
    kind_ k = value
  end
end with kind_ M1.k = value
[%%expect.warn {|
File "_", line 5, characters 4-19:
Warning 191 [unused-kind-declaration]: unused kind k.
|}]
[%%expect.type {|
module type S =
  sig
    module rec M1 : sig kind_ k = value end
    and M2 : sig kind_ k = value end
  end
|}]

(* The above needs the correct kind. *)
module type S = sig
  module rec M1 : sig
    kind_ k = M2.k
  end
  and M2 : sig
    kind_ k = value
  end
end with kind_ M1.k = float64
[%%expect.warn {|
File "_", line 5, characters 4-19:
Warning 191 [unused-kind-declaration]: unused kind k.
|}]
[%%expect.error {|
File "_", lines 1-7, characters 16-29:
Error: In this with constraint, the new definition of M1.k
       does not match its original definition in the constrained signature:
       Kind declarations do not match:
         kind_ k = float64
       is not included in
         kind_ k = value
       Their definitions are not equal.
       File "<phrase_1>", line 2, characters 4-18: Expected declaration
       File "<phrase_1>", line 7, characters 9-29: Actual declaration
|}]

(* This next loopy example adapted from a comment on [check_well_founded] in
   typedecl. *)
module type K = sig kind_ k end
[%%expect.type {|
module type K = sig kind_ k end
|}]
module Fix(F:(K -> K)) = struct
  module rec Fixed : K with kind_ k = F(Fixed).k = F(Fixed)
end
[%%expect.type {|
module Fix :
  functor (F : K -> K) ->
    sig module rec Fixed : sig kind_ k = F(Fixed).k end end
|}]

module M = Fix(functor (M : K) -> struct kind_ k = M.k end)
[%%expect.error {|
File "_", line 1, characters 11-59:
Error: In the signature of this functor application:
       The kind Fixed.k is cyclic:
         Fixed.k = F(Fixed).k,
         F(Fixed).k = Fixed.k
|}]

(***************************)
(* Multiple substitutions. *)
module type S = sig
  module type S1 = sig
    kind_ k1
    type t1 : k1
  end
  module M1 : S1
  kind_ k2 = M1.k1
  type t2 : k2
  module M2 : S1
  kind_ k3 = M2.k1
  type t3 : k3
end
[%%expect.type {|
module type S =
  sig
    module type S1 = sig kind_ k1 type t1 : k1 end
    module M1 : S1
    kind_ k2 = M1.k1
    type t2 : M1.k1
    module M2 : S1
    kind_ k3 = M2.k1
    type t3 : M2.k1
  end
|}]

module type S' =
  S with kind_ M1.k1 = value & float64
            and type M1.t1 = #(int * float#)
            and type t2 = #(string * float#)
     and kind_ M2.k1 := bits64
            and type t3 = int64_u
[%%expect.type {|
module type S' =
  sig
    module type S1 = sig kind_ k1 type t1 : k1 end
    module M1 : sig kind_ k1 = value & float64 type t1 = #(int * float#) end
    kind_ k2 = M1.k1
    type t2 = #(string * float#)
    module M2 : sig type t1 : bits64 end
    kind_ k3 = bits64
    type t3 = int64_u
  end
|}]

(**********************************************)
(* Destructive substitution breaking functors *)

(* Test adapted from a similar one for types in [typing-sigsubst/sigsubst.ml] *)
module type S = sig
  module M : sig kind_ k1 kind_ k2 end
  module F(X : sig kind_ k1 end) : sig kind_ k1 end
  kind_ k = F(M).k1
end
[%%expect.type {|
module type S =
  sig
    module M : sig kind_ k1 kind_ k2 end
    module F : functor (X : sig kind_ k1 end) -> sig kind_ k1 end
    kind_ k = F(M).k1
  end
|}]

(* But this one is fine *)
module type S2 = S with kind_ M.k2 := float64
[%%expect.type {|
module type S2 =
  sig
    module M : sig kind_ k1 end
    module F : functor (X : sig kind_ k1 end) -> sig kind_ k1 end
    kind_ k = F(M).k1
  end
|}]

(************************)
(* Test: scannable axes *)
module type S = sig
  kind_ k
  type t : k
end
[%%expect.type {|
module type S = sig kind_ k type t : k end
|}]

module F1(X : S with kind_ k = value non_pointer) = struct
  type s : any non_pointer = X.t
end
[%%expect.type {|
module F1 :
  functor
    (X : sig kind_ k = value non_pointer type t : value non_pointer end) ->
    sig type s = X.t end
|}]

module F2(X : S with kind_ k := value non_pointer) = struct
  type s : any non_pointer = X.t
end
[%%expect.type {|
module F2 :
  functor (X : sig type t : value non_pointer end) -> sig type s = X.t end
|}]
