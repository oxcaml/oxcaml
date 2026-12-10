(* TEST
 include stdlib_upstream_compatible;
 {
   oxpect;
 }{
   flags += " -extension layouts_beta";
   oxpect;
 }
*)

type t_value : value
type t_imm   : immediate
type t_imm64 : immediate64
type t_float64 : float64
type t_any   : any;;
[%%expect.type {|
|}];;

type t_void  : void;;
[%%expect.type {|
|}];;

(*********************************************************)
(* Test 1: Simple with type constraints respect jkinds. *)

(* CR layouts v5: parts of this test moved to [modules_alpha.ml] because they
   need void.  Bring back here when we have it. *)
module type S1 = sig
  type ('a : void) t
  type s
end;;
[%%expect.type {|
|}];;

module type S1f = sig
  type ('a : float64) t
  type s
end;;

type ('a : float64) t1;;

module type S1f' = S1f with type 'a t = t_float64 t1 and type s = t_float64 t1;;

[%%expect.type {|
|}];;

type ('a : value_or_null) value_list = 'a list

module type S1f'' = S1f with type 'a t = 'a value_list;;
[%%expect.error {|
File "_", line 1, characters 34-36:
Error: The type constraints are not consistent.
       Type ('a : value) is not compatible with type ('a0 : float64)
       The layout of 'a is float64
         because of the definition of t at file "<phrase_7>", line 1, characters 2-23.
       But the layout of 'a must be a value layout
         because it instantiates an unannotated type parameter of t,
         chosen to have layout value.
|}]
[%%expect.type {|
|}];;

module type S1f'' = S1f with type s = t_float64;;

[%%expect.error {|
File "_", line 1, characters 20-47:
Error: In this with constraint, the new definition of s
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type s = t_float64
       is not included in
         type s
       The layout of the first is float64
         because of the definition of t_float64 at file "<phrase_3>", line 1, characters 0-24.
       But the layout of the first must be a value layout
         because of the definition of s at file "<phrase_7>", line 2, characters 2-8.
       File "<phrase_7>", line 2, characters 2-8: Expected declaration
       File "<phrase_12>", line 1, characters 29-47: Actual declaration
|}]
[%%expect.type {|
|}]

module type S1_2 = sig
  type ('a : immediate) t
end

module type S1_2' = S1_2 with type 'a t = 'a list

module M1_2' : S1_2' = struct
  type ('a : immediate) t = 'a list
end;;
[%%expect.type {|
|}]

module M1_2'': S1_2' = struct
  type 'a t = 'a list
end;;
[%%expect.type {|
|}]

module M1_2''' : S1_2 = struct
  type 'a t = 'a list
end;;
[%%expect.type {|
|}]

(************************************************************************)
(* Test 2: with type constraints for fixed types (the complicated case of
   Type_mod.merge_constraint) *)
module type S2 = sig
  type ('a : immediate) t
end

type ('a : immediate) r2 = R
type ('a : immediate) s2 = private [> `A of 'a r2]

module type T2 = S2 with type 'a t = 'a s2

module F2 (X : T2) = struct
  let f () : 'a X.t = `A R
end;;
[%%expect.type {|
|}]

type ('a : immediate) s2' = private [> `B of 'a]
module type T2' = S2 with type 'a t = 'a s2'

module F2' (X : T2') = struct
  let f () : 'a X.t = `B "bad"
end
[%%expect.error {|
File "_", line 1, characters 25-30:
Error: This constant has type string but an expression was expected of type
         ('a : immediate)
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of t at file "<phrase_18>", line 1, characters 2-25.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

(******************************************************************)
(* Test 3: Recursive modules, with and without jkind annotations *)

(* CR layouts v5: Some parts of this test need void. *)

module rec Foo3 : sig
  val create : Bar3.t -> unit
end = struct
  let create _ = ()
end

and Bar3 : sig
  type t
end = struct
  type t = unit
end;;
[%%expect.type {|
|}];;

module rec Foo3 : sig
  val create : Bar3.t -> unit
end = struct
  let create _ = ()
end

and Bar3 : sig
  type t : void
end = struct
  type t : void
end;;
[%%expect.type {|
|}];;

module rec Foo3f : sig
  val create : Bar3f.t -> unit
end = struct
  let create _ = ()
end

and Bar3f : sig
  type t : float64
end = struct
  type t : float64
end;;
[%%expect.type {|
|}];;

module rec Foo3 : sig
  type t : immediate = Bar3.t
end = struct
  type t = Bar3.t
end

and Bar3 : sig
  type t : value
end = struct
  type t = A
end;;
[%%expect.error {|
File "_", line 1, characters 2-29:
Error: The layout of type Bar3.t is value
         because of the annotation on the declaration of the type t.
       But the layout of type Bar3.t must be a sublayout of value non_pointer
         because of the definition of t at file "<phrase_29>", line 1, characters 2-29.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}];;

module rec Foo3 : sig
  type t : immediate = Bar3.t
end = struct
  type t = Bar3.t
end

and Bar3 : sig
  type t : immediate
end = struct
  type t = A
end;;
[%%expect.type {|
|}];;

module rec Foo3f : sig
  type 'a t = 'a Bar3f.t * 'a value_list
end = struct
  type t = 'a Bar3f.t * 'a value_list
end

and Bar3f : sig
  type ('a : float64) t
end = struct
  type 'a t
end;;
[%%expect.error {|
File "_", line 1, characters 27-29:
Error: This type ('a : float64) should be an instance of type
         ('b : value_or_null)
       The layout of 'a is float64
         because of the annotation on 'a in the declaration of the type t.
       But the layout of 'a must be a value layout
         because of the definition of value_list at file "<phrase_10>", line 1, characters 0-46.
|}]
[%%expect.type {|
|}];;

type t3f : float64

module rec Foo3f : sig
  type t = t3f
end = struct
  type t = t3f
end

and Bar3f : sig
  type ('a : float64) t

  type s = Foo3f.t t
end = struct
  type ('a : float64) t
  type s = Foo3f.t t
end;;
[%%expect.error {|
File "_", line 9, characters 11-18:
Error: This type Foo3f.t should be an instance of type ('a : float64)
       The layout of Foo3f.t is value
         because an abstract type has the value layout by default.
       But the layout of Foo3f.t must be a sublayout of float64
         because of the definition of t at file "<phrase_33>", line 7, characters 2-23.
|}]
[%%expect.type {|
|}];;

(* Previous example works with annotation *)
module rec Foo3f : sig
  type t : float64 = t3f
end = struct
  type t = t3f
end

and Bar3 : sig
  type ('a : float64) t

  type s = Foo3f.t t
end = struct
  type ('a : float64) t
  type s = Foo3f.t t
end;;
[%%expect.type {|
|}];;

(*************************************************************************)
(* Test 4: Nondep typedecl jkind approximation in the Nondep_cannot_erase
   case. *)

(* CR layouts v5: Bring back the void part of this test. *)
module F4(X : sig type t end) = struct
  type s = Foo of X.t
end

module M4 = F4(struct type t = T end)

type ('a : value) t4_val

type t4 = M4.s t4_val;;
[%%expect.type {|
|}]

type ('a : float64) t4_float64
type t4f' = M4.s t4_float64;;
[%%expect.error {|
File "_", line 1, characters 12-16:
Error: This type M4.s should be an instance of type ('a : float64)
       The layout of M4.s is value non_float
         because of the definition of s at file "<phrase_35>", line 1, characters 2-21.
       But the layout of M4.s must be a sublayout of float64
         because of the definition of t4_float64 at file "<phrase_39>", line 1, characters 0-30.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

module F4'(X : sig type t : immediate end) = struct
  type s : immediate = Foo of X.t [@@unboxed]
end

module M4' = F4'(struct type t = T end)

type ('a : immediate) t4_imm

type t4 = M4'.s t4_imm;;
[%%expect.type {|
|}];;

type t4 = M4'.s t4_float64;;
[%%expect.error {|
File "_", line 1, characters 10-15:
Error: This type M4'.s should be an instance of type ('a : float64)
       The layout of M4'.s is value non_pointer
         because of the definition of s at file "<phrase_41>", line 1, characters 2-45.
       But the layout of M4'.s must be a sublayout of float64
         because of the definition of t4_float64 at file "<phrase_39>", line 1, characters 0-30.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}];;


(************************************)
(* Test 5: Destructive substitution *)
module type S3_1 = sig
  type ('a : immediate) t
  val f : 'a -> 'a t
end

module type S3_1' = S3_1 with type 'a t := 'a list

module M3_1 : S3_1' = struct
  let f x = [x]
end

let x3 = M3_1.f 42

let x3' = M3_1.f "test";;
[%%expect.error {|
File "_", line 1, characters 17-23:
Error: This constant has type string but an expression was expected of type
         ('a : immediate)
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of f at file "<phrase_46>", line 2, characters 2-20.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

module type S3_2 = sig
  type t : immediate
end

module type S3_2' = S3_2 with type t := string;;
[%%expect.error {|
File "_", line 1, characters 20-46:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = string
       is not included in
         type t : immediate
       The layout of the first is value non_float
         because it is the primitive type string.
       But the layout of the first must be a sublayout of value non_pointer
         because of the definition of t at file "<phrase_51>", line 1, characters 2-20.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
       File "<phrase_51>", line 1, characters 2-20: Expected declaration
       File "<phrase_52>", line 1, characters 30-46: Actual declaration
|}]
[%%expect.type {|
|}]

(*****************************************)
(* Test 6: With constraints on packages. *)

(* CR layouts v5: Bring over void versions of these tests from modules_alpha *)
module type S6_1 = sig
  type t : void
end
[%%expect.type {|
|}]

module type S6_1f = sig
  type t : float64
end

module type S6_2f = sig
  val m : (module S6_1f with type t = int)
end;;
[%%expect.error {|
File "_", line 1, characters 18-41:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = int
       is not included in
         type t : float64
       The layout of the first is value non_pointer
         because it is the primitive type int.
       But the layout of the first must be a sublayout of float64
         because of the definition of t at file "<phrase_54>", line 1, characters 2-18.
       Note: The layout of immediate is value non_pointer.
       File "<phrase_54>", line 1, characters 2-18: Expected declaration
       File "<phrase_55>", line 1, characters 18-41: Actual declaration
|}]
[%%expect.type {|
|}];;

module type S6_3 = sig
  type t : value
end

module type S6_4f = sig
  val m : (module S6_3 with type t = t_float64)
end;;
[%%expect.error {|
File "_", line 1, characters 18-46:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = t_float64
       is not included in
         type t
       The layout of the first is float64
         because of the definition of t_float64 at file "<phrase_3>", line 1, characters 0-24.
       But the layout of the first must be a value layout
         because of the definition of t at file "<phrase_56>", line 1, characters 2-16.
       File "<phrase_56>", line 1, characters 2-16: Expected declaration
       File "<phrase_57>", line 1, characters 18-46: Actual declaration
|}]
[%%expect.type {|
|}];;

module type S6_5 = sig
  type t : immediate
end

module type S6_6 = sig
  val m : (module S6_5 with type t = string)
end
[%%expect.error {|
File "_", line 1, characters 18-43:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = string
       is not included in
         type t : immediate
       The layout of the first is value non_float
         because it is the primitive type string.
       But the layout of the first must be a sublayout of value non_pointer
         because of the definition of t at file "<phrase_58>", line 1, characters 2-20.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
       File "<phrase_58>", line 1, characters 2-20: Expected declaration
       File "<phrase_59>", line 1, characters 18-43: Actual declaration
|}]
[%%expect.type {|
|}];;

module type S6_6' = sig
  type s
  val m : (module S6_5 with type t = s)
end
[%%expect.error {|
File "_", line 2, characters 18-38:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = s
       is not included in
         type t : immediate
       The layout of the first is value
         because of the definition of s at file "<phrase_60>", line 1, characters 2-8.
       But the layout of the first must be a sublayout of value non_pointer
         because of the definition of t at file "<phrase_58>", line 1, characters 2-20.
       Note: The layout of immediate is value non_pointer.
       File "<phrase_58>", line 1, characters 2-20: Expected declaration
       File "<phrase_60>", line 2, characters 18-38: Actual declaration
|}]
[%%expect.type {|
|}];;

module type S6_6'' = sig
  type s = int
  val m : (module S6_5 with type t = int)
end;;
[%%expect.type {|
|}];;

(*****************************************)
(* Test 7: "any" is allowed in Tstr_eval *)
module F (_ : sig end) = struct
  assert false
end;;
[%%expect.type {|
|}];;

(****************************************)
(* Test 8: [val]s may be unrepresentable *)

module type S = sig val x : t_any end

[%%expect.type {|
|}]

(****************************************************************)
(* Test 9: Non-values temporarily banned in recmod safety check *)
module type S = sig
  val f : ('a : float64). 'a -> 'a
end

module rec M : S = M

[%%expect.type {|
|}]

(*******************************)
(* Test 10: Specializing [any] *)

(* see also the test any_in_types.ml, which makes sure running code
   that looks like this produces the right result *)

module type S = sig
  type t : any

  val one : unit -> t
  val print : t -> unit
end

module Floaty : S with type t := float# = struct
  let one () = Stdlib_upstream_compatible.Float_u.of_float 1.  (* CR layouts: use literal syntax *)
  let print t = Printf.printf "%f" (Stdlib_upstream_compatible.Float_u.to_float t)
end
[%%expect.error {|
File "_", line 1, characters 15-41:
Error: Unbound module Stdlib_upstream_compatible
|}]

module Inty : S with type t := int = struct
  let one () = 1
  let print t = Printf.printf "%d" t
end

module Stringy : S with type t := string = struct
  let one () = "one"
  let print t = Printf.printf "%s" t
end

[%%expect.type {|
|}]

module F1 (X : S with type t := float#) : sig
  val print_one : unit -> unit
end = struct
  let print_one () = X.print (X.one ())
end

module F2 (X : S with type t := string) : sig
  val print_one : unit -> unit
end = struct
  let print_one () = X.print (X.one ())
end

[%%expect.type {|
|}]

module F_bad (X : S) : sig
  val print_one : unit -> unit
end = struct
  let print_one () = X.print (X.one ())
end

[%%expect.error {|
File "_", line 3, characters 29-39:
Error: Function arguments and returns must be representable.
       The layout of X.t is any
         because of the definition of t at file "<phrase_66>", line 1, characters 2-14.
       But the layout of X.t must be representable
         because we must know concretely how to pass a function argument.
|}]
[%%expect.type {|
|}]

(***********************************)
(* Test 11: [any] in package types *)

module type S = sig
  type t : any
end

module C : S = struct
  type t = float
end

let x = (module C : S with type t = 'a)

[%%expect.type {|
|}]

(*************************************************)
(* Test 12: equations on layout of packaged type *)

module Repr32 = Stdlib.Sys.Immediate64.Make (Int) (Int32)

module type S = sig
  type t = Repr32.t
end
[%%expect.error {|
File "_", lines 1-2, characters 0-3:
Error: Illegal shadowing of included module type S/2 by S/1.
File "_", lines 1-2, characters 0-3:
  Module type S/2 came from this include.
File "_", line 1, characters 4-5:
  The value x has no valid type if S/2 is shadowed.
|}]

module Choice1 = struct
  type t = int
end
module Choice2 = struct
  type t = int32
end

[%%expect.type {|
|}]

(* Failure: attempt to package without the needed
   equation.
*)

let m : (module S) = (module Choice2)

[%%expect.error {|
File "_", line 1, characters 29-36:
Error: Signature mismatch:
       Modules do not match: sig type t = int32 end is not included in S
       Type declarations do not match:
         type t = int32
       is not included in
         type t = Repr32.t
       The type int32 is not equal to the type
         Repr32.t = Sys.Immediate64.Make(Int)(Int32).t
       File "<phrase_77>", line 1, characters 2-19: Expected declaration
       File "<phrase_79>", line 1, characters 2-16: Actual declaration
|}]
[%%expect.type {|
|}]

(* Pass: package with needed equation. *)

let m : (module S) =
  match Repr32.repr with
  | Immediate -> (module Choice1)
  | Non_immediate -> (module Choice2)

[%%expect.type {|
|}]

(*********************************************)
(* Test 13: contravariance of type arguments *)

module M : sig
  type 'a t
end = struct
  type ('a : any) t
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t
end = struct
  type 'a t
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t end
       is not included in
         sig type ('a : any) t end
       Type declarations do not match:
         type 'a t
       is not included in
         type ('a : any) t
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_83>", line 1, characters 2-19.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_83>", line 3, characters 2-11.
       File "<phrase_83>", line 1, characters 2-19: Expected declaration
       File "<phrase_83>", line 3, characters 2-11: Actual declaration
|}]
[%%expect.type {|
|}]


module M : sig
  type 'a t
end = struct
  type ('a : any) t = 'a
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t
end = struct
  type 'a t = 'a
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a end
       is not included in
         sig type ('a : any) t end
       Type declarations do not match:
         type 'a t = 'a
       is not included in
         type ('a : any) t
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_85>", line 1, characters 2-19.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_85>", line 3, characters 2-16.
       File "<phrase_85>", line 1, characters 2-19: Expected declaration
       File "<phrase_85>", line 3, characters 2-16: Actual declaration
|}]
[%%expect.type {|
|}]


(* this should still fail, in order to remain upstream-compatible *)
module M : sig
  type 'a t constraint 'a = int
end = struct
  type 'a t
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t end
       is not included in
         sig type 'a t constraint 'a = int end
       Type declarations do not match:
         type 'a t
       is not included in
         type 'a t constraint 'a = int
       Their parameters differ:
       The type 'a is not equal to the type int
       File "<phrase_86>", line 1, characters 2-31: Expected declaration
       File "<phrase_86>", line 3, characters 2-11: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a : value) t = 'a
end = struct
  type ('a : any) t = 'a
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t = 'a
end = struct
  type ('a : value) t = 'a
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a end
       is not included in
         sig type ('a : any) t = 'a end
       Type declarations do not match:
         type 'a t = 'a
       is not included in
         type ('a : any) t = 'a
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_88>", line 1, characters 2-24.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_88>", line 3, characters 2-26.
       File "<phrase_88>", line 1, characters 2-24: Expected declaration
       File "<phrase_88>", line 3, characters 2-26: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a : value) t2
  type ('a : value) t = 'a t2
end = struct
  type ('a : any) t
  type ('a : any) t2 = 'a t
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t2
  type ('a : any) t = 'a t2
end = struct
  type ('a : value) t
  type ('a : value) t2 = 'a t
end

[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t type 'a t2 = 'a t end
       is not included in
         sig type ('a : any) t2 type ('a : any) t = 'a t2 end
       Type declarations do not match:
         type 'a t2 = 'a t
       is not included in
         type ('a : any) t2
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t2 at file "<phrase_90>", line 1, characters 2-20.
       But the layout of 'a must be a value layout
         because of the definition of t2 at file "<phrase_90>", line 5, characters 2-29.
       File "<phrase_90>", line 1, characters 2-20: Expected declaration
       File "<phrase_90>", line 5, characters 2-29: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a : value) t = Mk of ('a -> 'a)
end = struct
  type ('a : any) t = Mk of ('a -> 'a)
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t = Mk of ('a -> 'a)
end = struct
  type ('a : value) t = Mk of ('a -> 'a)
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = Mk of ('a -> 'a) end
       is not included in
         sig type ('a : any) t = Mk of ('a -> 'a) end
       Type declarations do not match:
         type 'a t = Mk of ('a -> 'a)
       is not included in
         type ('a : any) t = Mk of ('a -> 'a)
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_92>", line 1, characters 2-38.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_92>", line 3, characters 2-40.
       File "<phrase_92>", line 1, characters 2-38: Expected declaration
       File "<phrase_92>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a : value) t = { x : 'a -> 'a }
end = struct
  type ('a : any) t = { x : 'a -> 'a }
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t = { x : 'a -> 'a }
end = struct
  type ('a : value) t = { x : 'a -> 'a }
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = { x : 'a -> 'a; } end
       is not included in
         sig type ('a : any) t = { x : 'a -> 'a; } end
       Type declarations do not match:
         type 'a t = { x : 'a -> 'a; }
       is not included in
         type ('a : any) t = { x : 'a -> 'a; }
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_94>", line 1, characters 2-38.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_94>", line 3, characters 2-40.
       File "<phrase_94>", line 1, characters 2-38: Expected declaration
       File "<phrase_94>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a : value) t = Mk of { x : 'a -> 'a }
end = struct
  type ('a : any) t = Mk of { x : 'a -> 'a }
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t = Mk of { x : 'a -> 'a }
end = struct
  type ('a : value) t = Mk of { x : 'a -> 'a }
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = Mk of { x : 'a -> 'a; } end
       is not included in
         sig type ('a : any) t = Mk of { x : 'a -> 'a; } end
       Type declarations do not match:
         type 'a t = Mk of { x : 'a -> 'a; }
       is not included in
         type ('a : any) t = Mk of { x : 'a -> 'a; }
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_96>", line 1, characters 2-44.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_96>", line 3, characters 2-46.
       File "<phrase_96>", line 1, characters 2-44: Expected declaration
       File "<phrase_96>", line 3, characters 2-46: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type _ t = Mk : 'a. 'a -> 'a t
end = struct
  type (_ : any) t = Mk : 'a. 'a -> 'a t
end

[%%expect.type {|
|}]

module M : sig
  type (_ : any) t = Mk : 'a. 'a -> 'a t
end = struct
  type _ t = Mk : 'a. 'a -> 'a t
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type _ t = Mk : 'a -> 'a t end
       is not included in
         sig type (_ : any) t = Mk : 'a -> 'a t end
       Type declarations do not match:
         type _ t = Mk : 'a -> 'a t
       is not included in
         type (_ : any) t = Mk : 'a -> 'a t
       The problem is in the kinds of a parameter:
       The layout of _ is any
         because of the definition of t at file "<phrase_98>", line 1, characters 2-40.
       But the layout of _ must be a value layout
         because of the definition of t at file "<phrase_98>", line 3, characters 2-32.
       File "<phrase_98>", line 1, characters 2-40: Expected declaration
       File "<phrase_98>", line 3, characters 2-32: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type (_ : any) t = Mk : ('a : immediate). 'a -> 'a t
end = struct
  type (_ : any) t = Mk : ('a : value). 'a -> 'a t
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type (_ : any) t = Mk : 'a -> 'a t end
       is not included in
         sig type (_ : any) t = Mk : ('a : immediate). 'a -> 'a t end
       Type declarations do not match:
         type (_ : any) t = Mk : 'a -> 'a t
       is not included in
         type (_ : any) t = Mk : ('a : immediate). 'a -> 'a t
       Constructors do not match:
         Mk : 'a -> 'a t
       is not the same as:
         Mk : ('a : immediate). 'a -> 'a t
       The type 'a t is not equal to the type 'a0 t
       because the layouts of their variables are different.
       The layout of 'a is value
         because of the definition of t at file "<phrase_99>", line 3, characters 2-50.
       The layout of 'a0 is immediate
         because of the definition of t at file "<phrase_99>", line 1, characters 2-54.
       File "<phrase_99>", line 1, characters 2-54: Expected declaration
       File "<phrase_99>", line 3, characters 2-50: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type (_ : any) t = Mk : ('a : value). 'a -> 'a t
end = struct
  type (_ : any) t = Mk : ('a : immediate). 'a -> 'a t
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type (_ : any) t = Mk : ('a : immediate). 'a -> 'a t end
       is not included in
         sig type (_ : any) t = Mk : 'a -> 'a t end
       Type declarations do not match:
         type (_ : any) t = Mk : ('a : immediate). 'a -> 'a t
       is not included in
         type (_ : any) t = Mk : 'a -> 'a t
       Constructors do not match:
         Mk : ('a : immediate). 'a -> 'a t
       is not the same as:
         Mk : 'a -> 'a t
       The type 'a t is not equal to the type 'a0 t
       because the layouts of their variables are different.
       The layout of 'a is immediate
         because of the definition of t at file "<phrase_100>", line 3, characters 2-54.
       The layout of 'a0 is value
         because of the definition of t at file "<phrase_100>", line 1, characters 2-50.
       File "<phrase_100>", line 1, characters 2-50: Expected declaration
       File "<phrase_100>", line 3, characters 2-54: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type (_ : any) t = Mk : ('a : value). 'a -> 'a t
end = struct
  type (_ : any) t = Mk : ('a : value). 'a -> 'a t
end

[%%expect.type {|
|}]

module M : sig
  type (_ : any) t = Mk : ('a : immediate). 'a -> 'a t
end = struct
  type (_ : any) t = Mk : ('a : immediate). 'a -> 'a t
end

[%%expect.type {|
|}]

module M : sig
  type t = Mk : ('a : any). ('a -> 'a) -> t
end = struct
  type t = Mk : ('a : any). ('a -> 'a) -> t
end

[%%expect.type {|
|}]

module M : sig
  type t = Mk : ('a : value). ('a -> 'a) -> t
end = struct
  type t = Mk : ('a : any). ('a -> 'a) -> t
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Mk : ('a : any). ('a -> 'a) -> t end
       is not included in
         sig type t = Mk : ('a -> 'a) -> t end
       Type declarations do not match:
         type t = Mk : ('a : any). ('a -> 'a) -> t
       is not included in
         type t = Mk : ('a -> 'a) -> t
       Constructors do not match:
         Mk : ('a : any). ('a -> 'a) -> t
       is not the same as:
         Mk : ('a -> 'a) -> t
       The type 'a -> 'a is not equal to the type 'a0 -> 'a0
       because the layouts of their variables are different.
       The layout of 'a is any
         because of the definition of t at file "<phrase_104>", line 3, characters 2-43.
       The layout of 'a0 is value
         because of the definition of t at file "<phrase_104>", line 1, characters 2-45.
       File "<phrase_104>", line 1, characters 2-45: Expected declaration
       File "<phrase_104>", line 3, characters 2-43: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type t = Mk : ('a : any). ('a -> 'a) -> t
end = struct
  type t = Mk : ('a : value). ('a -> 'a) -> t
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Mk : ('a -> 'a) -> t end
       is not included in
         sig type t = Mk : ('a : any). ('a -> 'a) -> t end
       Type declarations do not match:
         type t = Mk : ('a -> 'a) -> t
       is not included in
         type t = Mk : ('a : any). ('a -> 'a) -> t
       Constructors do not match:
         Mk : ('a -> 'a) -> t
       is not the same as:
         Mk : ('a : any). ('a -> 'a) -> t
       The type 'a -> 'a is not equal to the type 'a0 -> 'a0
       because the layouts of their variables are different.
       The layout of 'a is value
         because of the definition of t at file "<phrase_105>", line 3, characters 2-45.
       The layout of 'a0 is any
         because of the definition of t at file "<phrase_105>", line 1, characters 2-43.
       File "<phrase_105>", line 1, characters 2-43: Expected declaration
       File "<phrase_105>", line 3, characters 2-45: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type t = Mk : ('a : value). ('a -> 'a) -> t
end = struct
  type t = Mk : ('a : value). ('a -> 'a) -> t
end

[%%expect.type {|
|}]

(* This would be safe to accept. *)
module M : sig
  type 'a t constraint 'a = ('b : immediate) -> ('c : immediate)
end = struct
  type 'a t constraint 'a = ('b : value) -> ('c : value)
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t constraint 'a = 'b -> 'c end
       is not included in
         sig type 'a t constraint 'a = 'b -> 'c end
       Type declarations do not match:
         type 'a t constraint 'a = 'b -> 'c
       is not included in
         type 'a t constraint 'a = 'b -> 'c
       Their parameters differ:
       The type 'b -> 'c is not equal to the type 'b0 -> 'c0
       because the layouts of their variables are different.
       The layout of 'b is value
         because of the definition of t at file "<phrase_107>", line 3, characters 2-56.
       The layout of 'b0 is immediate
         because of the definition of t at file "<phrase_107>", line 1, characters 2-64.
       File "<phrase_107>", line 1, characters 2-64: Expected declaration
       File "<phrase_107>", line 3, characters 2-56: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t constraint 'a = ('b : value) -> ('c : value)
end = struct
  type 'a t constraint 'a = ('b : immediate) -> ('c : immediate)
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t constraint 'a = 'b -> 'c end
       is not included in
         sig type 'a t constraint 'a = 'b -> 'c end
       Type declarations do not match:
         type 'a t constraint 'a = 'b -> 'c
       is not included in
         type 'a t constraint 'a = 'b -> 'c
       Their parameters differ:
       The type 'b -> 'c is not equal to the type 'b0 -> 'c0
       because the layouts of their variables are different.
       The layout of 'b is immediate
         because of the definition of t at file "<phrase_108>", line 3, characters 2-64.
       The layout of 'b0 is value
         because of the definition of t at file "<phrase_108>", line 1, characters 2-56.
       File "<phrase_108>", line 1, characters 2-56: Expected declaration
       File "<phrase_108>", line 3, characters 2-64: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a : value) t = private 'a
end = struct
  type ('a : any) t = 'a
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t = private 'a
end = struct
  type ('a : value) t = 'a
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a end
       is not included in
         sig type ('a : any) t = private 'a end
       Type declarations do not match:
         type 'a t = 'a
       is not included in
         type ('a : any) t = private 'a
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_110>", line 1, characters 2-32.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_110>", line 3, characters 2-26.
       File "<phrase_110>", line 1, characters 2-32: Expected declaration
       File "<phrase_110>", line 3, characters 2-26: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a : value) t = private 'a
end = struct
  type ('a : any) t = private 'a
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t = private 'a
end = struct
  type ('a : value) t = private 'a
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = private 'a end
       is not included in
         sig type ('a : any) t = private 'a end
       Type declarations do not match:
         type 'a t = private 'a
       is not included in
         type ('a : any) t = private 'a
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_112>", line 1, characters 2-32.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_112>", line 3, characters 2-34.
       File "<phrase_112>", line 1, characters 2-32: Expected declaration
       File "<phrase_112>", line 3, characters 2-34: Actual declaration
|}]
[%%expect.type {|
|}]

type ('a : any) iddy = private 'a

[%%expect.type {|
|}]

module M : sig
  type ('a : value) t = private 'a
end = struct
  type ('a : any) t = 'a iddy
end

[%%expect.type {|
|}]

module M : sig
  type ('a : any) t = private 'a
end = struct
  type ('a : value) t = 'a iddy
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a iddy end
       is not included in
         sig type ('a : any) t = private 'a end
       Type declarations do not match:
         type 'a t = 'a iddy
       is not included in
         type ('a : any) t = private 'a
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_115>", line 1, characters 2-32.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_115>", line 3, characters 2-31.
       File "<phrase_115>", line 1, characters 2-32: Expected declaration
       File "<phrase_115>", line 3, characters 2-31: Actual declaration
|}]
[%%expect.type {|
|}]
