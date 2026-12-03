(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-modules/package_constraint.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* A type with kind value, used for the below tests *)
type t_value
[%%expect.type {|
type t_value
|}]

(* It should respect immediacy - [m1] should typecheck but not [m2]. *)
module type S = sig
  type t [@@immediate]
end
[%%expect.type {|
module type S = sig type t : immediate end
|}]

type m1 = (module S with type t = int)
[%%expect.type {|
type m1 = (module S with type t = int)
|}]
type m2 = (module S with type t = t_value)
[%%expect.error {|
File "_", line 1, characters 18-41:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = t_value
       is not included in
         type t : immediate
       The layout of the first is value
         because of the definition of t_value at file "<phrase_0>", line 1, characters 0-12.
       But the layout of the first must be a sublayout of value non_pointer
         because of the definition of t at file "<phrase_1>", line 1, characters 2-22.
       Note: The layout of immediate is value non_pointer.
       File "<phrase_1>", line 1, characters 2-22: Expected declaration
       File "<phrase_3>", line 1, characters 18-41: Actual declaration
|}]
;;

(* You may not constrain types with a manifest in a package *)
module type S = sig
  type t = int
end
[%%expect.type {|
module type S = sig type t = int end
|}]

type m = (module S with type t = t_value)
[%%expect.error {|
File "_", line 1, characters 17-40:
Error: In the constrained signature, type t is defined to be int.
       Package with constraints may only be used on abstract types.
|}]
;;

(* Though this sometimes fails if the check would require particularly clever
   inference around typedecl parameters. See also Test 41 in
   [tests/typing-layouts/basics.ml]. *)
(* It would be nice if this worked. *)
module type S = sig
  type t [@@immediate]
end
[%%expect.type {|
module type S = sig type t : immediate end
|}]

type t1 = (module S with type t = int t2)
and 'a t2 = 'a
[%%expect.error {|
File "_", line 1, characters 0-14:
Error: Layout mismatch in checking consistency of mutually recursive groups.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a t2 is value
           because it instantiates an unannotated type parameter of t2,
           chosen to have layout value.
         But the layout of 'a t2 must be a sublayout of value non_pointer
           because of the definition of t at file "<phrase_6>", line 1, characters 2-22.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
;;
