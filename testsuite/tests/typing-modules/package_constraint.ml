(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* A type with kind value, used for the below tests *)
type t_value
[%%expect.type {|
type t_value
|}]

(* You may constrain abstract types in packages. *)
module type S = sig
  type t
end

type m = (module S with type t = int);;
[%%expect.type {|
module type S = sig type t end
type m = (module S with type t = int)
|}];;

(* You may use variables in the current environment in the new definitions. *)
module type S = sig
  type t
end

type 'a m = (module S with type t = 'a);;
[%%expect.type {|
module type S = sig type t end
type 'a m = (module S with type t = 'a)
|}];;

(* It works with non-trivial paths. *)
module type S = sig
  module M : sig
    type t
  end
end

type m = (module S with type M.t = int)
[%%expect.type {|
module type S = sig module M : sig type t end end
type m = (module S with type M.t = int)
|}];;

(* It should respect immediacy - [m1] should typecheck but not [m2]. *)
module type S = sig
  type t [@@immediate]
end

type m1 = (module S with type t = int)
type m2 = (module S with type t = t_value);;
[%%expect.error {|
Line 6, characters 18-41:
6 | type m2 = (module S with type t = t_value);;
                      ^^^^^^^^^^^^^^^^^^^^^^^
Error: In this "with" constraint, the new definition of "t"
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = t_value
       is not included in
         type t : immediate
       The layout of the first is value
         because of the definition of t_value at line 1, characters 0-12.
       But the layout of the first must be a sublayout of value non_pointer
         because of the definition of t at line 2, characters 2-22.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
module type S = sig type t : immediate end
type m1 = (module S with type t = int)
|}];;

(* You may not constrain types with a manifest in a package *)
module type S = sig
  type t = int
end

type m = (module S with type t = t_value);;
[%%expect.error {|
Line 5, characters 17-40:
5 | type m = (module S with type t = t_value);;
                     ^^^^^^^^^^^^^^^^^^^^^^^
Error: In the constrained signature, type "t" is defined to be "int".
       Package "with" constraints may only be used on abstract types.
|}]
[%%expect.type {|
module type S = sig type t = int end
|}];;

(* Even if your constraint would be satisfied. *)
(* It would be nice if this worked. *)
module type S = sig
  type t = int
end

type m = (module S with type t = int);;
[%%expect.error {|
Line 5, characters 17-36:
5 | type m = (module S with type t = int);;
                     ^^^^^^^^^^^^^^^^^^^
Error: In the constrained signature, type "t" is defined to be "int".
       Package "with" constraints may only be used on abstract types.
|}]
[%%expect.type {|
module type S = sig type t = int end
|}];;

(* And even if the manifest is not obvious in the original definition. *)
module M = struct
  type t
end

module type S = sig
  module P = M
end

type m = (module S with type P.t = int);;
[%%expect.error {|
Line 9, characters 17-38:
9 | type m = (module S with type P.t = int);;
                     ^^^^^^^^^^^^^^^^^^^^^
Error: In the constrained signature, type "P.t" is defined to be "M.t".
       Package "with" constraints may only be used on abstract types.
|}]
[%%expect.type {|
module M : sig type t end
module type S = sig module P = M end
|}];;

(* If writing a package constraint in a mutually recursive group of type decls,
   checking that the constraint's immediacy may rely on the definitions of other
   elements of the mutually recursive group. *)
module type S = sig
  type t [@@immediate]
end

type t1 = int
and t2 = (module S with type t = t1);;
[%%expect.type {|
module type S = sig type t : immediate end
type t1 = int
and t2 = (module S with type t = t1)
|}];;

module type S = sig
  type t [@@immediate]
end

type t1 = (module S with type t = t2)
and t2 = t_value;;
[%%expect.error {|
Line 6, characters 0-16:
6 | and t2 = t_value;;
    ^^^^^^^^^^^^^^^^
Error:
       The layout of t2 is value
         because of the definition of t_value at line 1, characters 0-12.
       But the layout of t2 must be a sublayout of value non_pointer
         because of the definition of t at line 2, characters 2-22.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
module type S = sig type t : immediate end
|}];;

(* Though this sometimes fails if the check would require particularly clever
   inference around typedecl parameters. See also Test 41 in
   [tests/typing-layouts/basics.ml]. *)
(* It would be nice if this worked. *)
module type S = sig
  type t [@@immediate]
end

type t1 = (module S with type t = int t2)
and 'a t2 = 'a;;
[%%expect.error {|
Line 6, characters 0-14:
6 | and 'a t2 = 'a;;
    ^^^^^^^^^^^^^^
Error: Layout mismatch in checking consistency of mutually recursive groups.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a t2/2 is value
           because it instantiates an unannotated type parameter of t2,
           chosen to have layout value.
         But the layout of 'a t2/2 must be a sublayout of value non_pointer
           because of the definition of t at line 2, characters 2-22.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
[%%expect.type {|
module type S = sig type t : immediate end
|}];;

(* If the previous example ever starts checking, this one still should not. *)
module type S = sig
  type t [@@immediate]
end

type t1 = (module S with type t = t_value t2)
and 'a t2 = 'a;;
[%%expect.error {|
Line 6, characters 0-14:
6 | and 'a t2 = 'a;;
    ^^^^^^^^^^^^^^
Error: Layout mismatch in checking consistency of mutually recursive groups.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a t2/3 is value
           because it instantiates an unannotated type parameter of t2,
           chosen to have layout value.
         But the layout of 'a t2/3 must be a sublayout of value non_pointer
           because of the definition of t at line 2, characters 2-22.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
[%%expect.type {|
module type S = sig type t : immediate end
|}];;


(* When using a package with constraint to give an abstract type a definition
   that is immediate, that immediacy information should be usable after
   unpacking. *)
module type S = sig
  type t
end

type m = (module S with type t = int)

module F (X : sig val x : m end) = struct
  module M = (val X.x)
  type t = M.t [@@immediate]
end;;
[%%expect.type {|
module type S = sig type t end
type m = (module S with type t = int)
module F :
  functor (X : sig val x : m end) ->
    sig module M : sig type t = int end type t = M.t end
|}];;

(* Checking such a constraint may require expanding definitions from the module
   being updated. *)
module type S = sig
  module type S1 = sig
    type t
  end
  module M : S1
end

type t = (module S with type M.t = int)
[%%expect.type {|
module type S = sig module type S1 = sig type t end module M : S1 end
type t = (module S with type M.t = int)
|}];;

(* Ghosts haunted type definitions *)
module type Private_row = sig
  type a
  and t = private [< `A | `B ]
  and b
  and d = private [< `C ]
end

(* This is fine, the ghost type `t#row` is removed silently *)
module type Test = Private_row with type t = [ `A ]

(* This fails currently.  If we ever allow it, make sure the ghost type is
   removed as above. *)
type fail = (module Private_row with type t = [ `A ] )

[%%expect.error {|
Line 13, characters 20-52:
13 | type fail = (module Private_row with type t = [ `A ] )
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the constrained signature, type "t" is defined to be "[< `A | `B ]".
       Package "with" constraints may only be used on abstract types.
|}]
[%%expect.type {|
module type Private_row =
  sig type a and t = private [< `A | `B ] and b and d = private [< `C ] end
module type Test =
  sig type a and t = [ `A ] and b and d = private [< `C ] end
|}]

(* More row type examples to consider, if we ever start allowing package type
   constraints to replace compatible manifests. *)
module type Private_row = sig
  type t = private [< `A ]
end

type t1 = (module Private_row with type t = [ `A ])
[%%expect.error {|
Line 5, characters 18-50:
5 | type t1 = (module Private_row with type t = [ `A ])
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the constrained signature, type "t" is defined to be "[< `A ]".
       Package "with" constraints may only be used on abstract types.
|}]
[%%expect.type {|
module type Private_row = sig type t = private [< `A ] end
|}]

type t2 = (module Private_row with type t = [< `A ])
[%%expect.error {|
Line 1, characters 18-51:
1 | type t2 = (module Private_row with type t = [< `A ])
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the constrained signature, type "t" is defined to be "[< `A ]".
       Package "with" constraints may only be used on abstract types.
|}]
[%%expect.type {|
|}]

type 'a t3 = (module Private_row with type t = [< `A ]) as 'a
[%%expect.error {|
Line 1, characters 21-54:
1 | type 'a t3 = (module Private_row with type t = [< `A ]) as 'a
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the constrained signature, type "t" is defined to be "[< `A ]".
       Package "with" constraints may only be used on abstract types.
|}]
[%%expect.type {|
|}]

type 'a t4 = (module Private_row with type t = [< `A ] as 'a)
[%%expect.error {|
Line 1, characters 21-60:
1 | type 'a t4 = (module Private_row with type t = [< `A ] as 'a)
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the constrained signature, type "t" is defined to be "[< `A ]".
       Package "with" constraints may only be used on abstract types.
|}]
[%%expect.type {|
|}]

(* In cases where the package constraint involves a type variable from the
   current ty var env, it can affect inference.  t1 below should check but not
   t2. *)
module type S = sig
  type t : immediate
end

type 'a t = (module S with type t = 'a)

type t1 = int t
type t2 = t_value t
[%%expect.error {|
Line 8, characters 10-17:
8 | type t2 = t_value t
              ^^^^^^^
Error: This type "t_value" should be an instance of type "('a : immediate)"
       The layout of t_value is value
         because of the definition of t_value at line 1, characters 0-12.
       But the layout of t_value must be a sublayout of value non_pointer
         because of the definition of t at line 5, characters 0-39.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
module type S = sig type t : immediate end
type ('a : immediate) t = (module S with type t = 'a)
type t1 = int t
|}];;

(** Issue 13778: constraining a type should count as using it *)
module X: sig
  type t
end = struct
  module type S = sig type s end
  type t = (module S with type s = int)
end
[%%expect.type {|
module X : sig type t end
|}]
