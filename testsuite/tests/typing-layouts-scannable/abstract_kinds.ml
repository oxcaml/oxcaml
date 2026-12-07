(* TEST
 flags = "-extension layouts_alpha -w -181";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type ('a : any non_pointer) require_non_pointer

type ('a : any non_null) require_non_null

(* [non_pointer] works on kind constructor when it's concrete *)
kind_ k = value
type t : k non_pointer
type check = t require_non_pointer

(* As well as abstract *)
kind_ k
type t : k non_pointer
type check = t require_non_pointer

(* [mod non_pointer] works the same *)
kind_ k2
type t2 : k2 mod non_pointer
type check2 = t2 require_non_pointer

(* [non_null] works on kind constructor when it's concrete *)
kind_ kn = value_or_null
type tn : kn non_null
type checkn = tn require_non_null

(* As well as abstract *)
kind_ kn
type tn : kn non_null
type checkn = tn require_non_null

(* [mod non_null] works the same *)
kind_ kn2
type tn2 : kn2 mod non_null
type checkn2 = tn2 require_non_null

(* Separate scannable axis and k constraints combine *)
module type S = sig
  kind_ k
  type (_ : any separable) a
  type (_ : k) b
  type ('a : any) ab = 'a a * 'a b
  val f : ('a : k mod separable). 'a a -> 'a b
end

(* Same as above, but the scannable axis constraint is less than
   the universally quantified kind
*)
module type Bad = sig
  kind_ k
  type (_ : any non_float) a
  type (_ : k) b
  val f : ('a : k mod separable). 'a a -> 'a b
end
[%%expect.error {|
Line 53, characters 10-46:
53 |   val f : ('a : k mod separable). 'a a -> 'a b
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was declared to have kind k separable.
       But it was inferred to have kind k non_float
         because of the definition of a at line 51, characters 2-28.
|}]

(* Substitution *)
module type S_float64 = S with kind_ k = float64

module type S_value = S with kind_ k = value

module type S_any = S with kind_ k = any

kind_ k2
module type S_k2 = S with kind_ k = k2

kind_ k2 = value non_float
module type S_k2 = S with kind_ k = k2

(* Destructive substitution *)
module type S_float64 = S with kind_ k := float64

module type S_value = S with kind_ k := value

module type S_any = S with kind_ k := any

kind_ k2
module type S_k2 = S with kind_ k := k2

kind_ k2 = value non_float
module type S_k2 = S with kind_ k := k2

(* Abstract kind has a lower scannable axis *)
module type S = sig
  kind_ k
  type (_ : any separable) a
  type (_ : k mod non_float non_null) b
  type ('a : any) ab = 'a a * 'a b
  val f : ('a : k mod non_float non_null). 'a a -> 'a b
end

(* [any] has a lower scannable axis *)
module type S = sig
  kind_ k
  type (_ : any non_float non_null) a
  type (_ : k mod separable) b
  type ('a : any) ab = 'a a * 'a b
  val f : ('a : k mod non_float non_null). 'a a -> 'a b
end

(* Scannable axes accumulate through a chain of kind aliases. *)
kind_ k
kind_ k2 = k mod separable
kind_ k3 = k2 mod non_null
[%%expect.error {|
Line 45, characters 0-7:
45 | kind_ k
     ^^^^^^^
Error: Illegal shadowing of included kind "k/2" by "k/3".
Line 13, characters 0-7:
13 | kind_ k
     ^^^^^^^
  Kind "k/2" came from this include.
Line 14, characters 0-22:
14 | type t : k non_pointer
     ^^^^^^^^^^^^^^^^^^^^^^
  The type "t" has no valid kind if "k/2" is shadowed.
|}]

(* Two Kconstrs with the same path but different sa are incomparable on an
   abstract kind: neither [k mod non_null] nor [k mod separable] refines the
   other. *)
kind_ k
module type Incompatible = sig
  type ('a : k mod non_null) a
  val f : ('a : k mod separable). 'a a -> 'a a
end
[%%expect.error {|
Line 4, characters 10-46:
4 |   val f : ('a : k mod separable). 'a a -> 'a a
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was declared to have kind k separable.
       But it was inferred to have kind k separable non_null
         because of the definition of a at line 3, characters 2-30.
|}]

(* Recursive jkind cycle reporting *)
module rec M : sig
  kind_ k = M.k separable
end = struct
  kind_ k = M.k separable
end
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module rec M : sig
2 |   kind_ k = M.k separable
3 | end = struct
4 |   kind_ k = M.k separable
5 | end
Error: The kind "M.k" is cyclic:
         "M.k" = "M.k separable"
|}]

module rec M : sig
  kind_ k = M.k separable mod global
end = struct
  kind_ k = M.k separable mod global
end
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module rec M : sig
2 |   kind_ k = M.k separable mod global
3 | end = struct
4 |   kind_ k = M.k separable mod global
5 | end
Error: The kind "M.k" is cyclic:
         "M.k" = "M.k separable mod global",
         "M.k separable mod global" contains "M.k"
|}]
