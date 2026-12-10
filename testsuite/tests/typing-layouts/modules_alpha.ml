(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

type t_any   : any
type t_value : value
type t_imm   : immediate
type t_imm64 : immediate64
type t_void  : void;;

(*********************************************************)
(* Test 1: Simple with type constraints respect jkinds. *)
module type S1 = sig
  type ('a : void) t
  type s
end;;

type ('a : void) t1;;

module type S1' = S1 with type 'a t = t_void t1 and type s = t_void t1;;
[%%expect.type {|
module type S1' = sig type ('a : void) t = t_void t1 type s = t_void t1 end
|}];;

type ('a : value_or_null) value_list = 'a list

module type S1'' = S1 with type 'a t = 'a value_list;;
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
[%%expect.type {|
|}];;

module type S1'' = S1 with type s = t_void;;

[%%expect.error {|
File "_", line 1, characters 19-42:
Error: In this with constraint, the new definition of s
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type s = t_void
       is not included in
         type s
       The layout of the first is void
         because of the definition of t_void at file "<phrase_4>", line 1, characters 0-19.
       But the layout of the first must be a value layout
         because of the definition of s at file "<phrase_5>", line 2, characters 2-8.
       File "<phrase_5>", line 2, characters 2-8: Expected declaration
       File "<phrase_10>", line 1, characters 27-42: Actual declaration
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
module M1_2' : S1_2'
|}]

module M1_2'': S1_2' = struct
  type 'a t = 'a list
end;;
[%%expect.type {|
module M1_2'' : S1_2'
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
module F2 :
  functor (X : T2) -> sig val f : ('a : immediate). unit -> 'a X.t end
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
         because of the definition of t at file "<phrase_15>", line 1, characters 2-25.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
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
end;;
[%%expect.type {|
module rec Foo3 : sig val create : Bar3.t -> unit end
and Bar3 : sig type t end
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
module rec Foo3 : sig val create : Bar3.t -> unit end
and Bar3 : sig type t : void end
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
         because of the definition of t at file "<phrase_25>", line 1, characters 2-29.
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
module rec Foo3 : sig type t = Bar3.t end
and Bar3 : sig type t : immediate end
|}];;

module rec Foo3 : sig
  type 'a t = 'a Bar3.t * 'a value_list
end = struct
  type t = 'a Bar3.t * 'a value_list
end

and Bar3 : sig
  type ('a : void) t
end = struct
  type 'a t
end;;
[%%expect.error {|
File "_", line 1, characters 26-28:
Error: This type ('a : void) should be an instance of type
         ('b : value_or_null)
       The layout of 'a is void
         because of the annotation on 'a in the declaration of the type t.
       But the layout of 'a must be a value layout
         because of the definition of value_list at file "<phrase_8>", line 1, characters 0-46.
|}]
[%%expect.type {|
|}];;

(* One downside of the current approach - this could be allowed, but isn't.  You
   need to annotate types declared in recursive modules if they need to have
   jkinds other than value, even if it's obvious from the manifest *)
type t3 : void

module rec Foo3 : sig
  type t = t3
end = struct
  type t = t3
end

and Bar3 : sig
  type ('a : void) t

  type s = Foo3.t t
end = struct
  type ('a : void) t
  type s = Foo3.t t
end;;
[%%expect.error {|
File "_", line 9, characters 11-17:
Error: This type Foo3.t should be an instance of type ('a : void)
       The layout of Foo3.t is value
         because an abstract type has the value layout by default.
       But the layout of Foo3.t must be a sublayout of void
         because of the definition of t at file "<phrase_29>", line 7, characters 2-20.
|}]
[%%expect.type {|
|}];;

(* Previous example works with annotation *)
module rec Foo3 : sig
  type t : void = t3
end = struct
  type t = t3
end

and Bar3 : sig
  type ('a : void) t

  type s = Foo3.t t
end = struct
  type ('a : void) t
  type s = Foo3.t t
end;;
[%%expect.type {|
module rec Foo3 : sig type t = t3 end
and Bar3 : sig type ('a : void) t type s = Foo3.t t end
|}];;

(*************************************************************************)
(* Test 4: Nondep typedecl jkind approximation in the Nondep_cannot_erase
   case. *)
module F4(X : sig type t end) = struct
  type s = Foo of X.t
end

module M4 = F4(struct type t = T end)

type ('a : value) t4_val
type ('a : void) t4_void

type t4 = M4.s t4_val;;
[%%expect.type {|
type t4 = M4.s t4_val
|}]

type t4' = M4.s t4_void;;
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: This type M4.s should be an instance of type ('a : void)
       The layout of M4.s is value non_float
         because of the definition of s at file "<phrase_31>", line 1, characters 2-21.
       But the layout of M4.s must be a sublayout of void
         because of the definition of t4_void at file "<phrase_34>", line 1, characters 0-24.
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
type t4 = M4'.s t4_imm
|}];;

type t4 = M4'.s t4_void;;
[%%expect.error {|
File "_", line 1, characters 10-15:
Error: This type M4'.s should be an instance of type ('a : void)
       The layout of M4'.s is value non_pointer
         because of the definition of s at file "<phrase_37>", line 1, characters 2-45.
       But the layout of M4'.s must be a sublayout of void
         because of the definition of t4_void at file "<phrase_34>", line 1, characters 0-24.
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
         because of the definition of f at file "<phrase_42>", line 2, characters 2-20.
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
         because of the definition of t at file "<phrase_47>", line 1, characters 2-20.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
       File "<phrase_47>", line 1, characters 2-20: Expected declaration
       File "<phrase_48>", line 1, characters 30-46: Actual declaration
|}]
[%%expect.type {|
|}]

(*****************************************)
(* Test 6: With constraints on packages. *)
module type S6_1 = sig
  type t : void
end

module type S6_2 = sig
  val m : (module S6_1 with type t = int)
end;;
[%%expect.error {|
File "_", line 1, characters 18-40:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = int
       is not included in
         type t : void
       The layout of the first is value non_pointer
         because it is the primitive type int.
       But the layout of the first must be a sublayout of void
         because of the definition of t at file "<phrase_49>", line 1, characters 2-15.
       Note: The layout of immediate is value non_pointer.
       File "<phrase_49>", line 1, characters 2-15: Expected declaration
       File "<phrase_50>", line 1, characters 18-40: Actual declaration
|}]
[%%expect.type {|
|}];;

module type S6_3 = sig
  type t : value
end

module type S6_4 = sig
  val m : (module S6_3 with type t = t_void)
end;;
[%%expect.error {|
File "_", line 1, characters 18-43:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = t_void
       is not included in
         type t
       The layout of the first is void
         because of the definition of t_void at file "<phrase_4>", line 1, characters 0-19.
       But the layout of the first must be a value layout
         because of the definition of t at file "<phrase_51>", line 1, characters 2-16.
       File "<phrase_51>", line 1, characters 2-16: Expected declaration
       File "<phrase_52>", line 1, characters 18-43: Actual declaration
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
         because of the definition of t at file "<phrase_53>", line 1, characters 2-20.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
       File "<phrase_53>", line 1, characters 2-20: Expected declaration
       File "<phrase_54>", line 1, characters 18-43: Actual declaration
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
         because of the definition of s at file "<phrase_55>", line 1, characters 2-8.
       But the layout of the first must be a sublayout of value non_pointer
         because of the definition of t at file "<phrase_53>", line 1, characters 2-20.
       Note: The layout of immediate is value non_pointer.
       File "<phrase_53>", line 1, characters 2-20: Expected declaration
       File "<phrase_55>", line 2, characters 18-38: Actual declaration
|}]
[%%expect.type {|
|}];;

module type S6_6'' = sig
  type s = int
  val m : (module S6_5 with type t = int)
end;;
[%%expect.type {|
module type S6_6'' =
  sig type s = int val m : (module S6_5 with type t = int) end
|}];;

(*****************************************)
(* Test 7: "any" is allowed in Tstr_eval *)
module F (_ : sig end) = struct
  assert false
end;;
[%%expect.type {|
module F : sig end -> sig end
|}];;

(****************************************)
(* Test 8: [val]s may be unrepresentable *)

module type S = sig val x : t_any end

[%%expect.type {|
module type S = sig val x : t_any end
|}]

(****************************************************************)
(* Test 9: Non-values temporarily banned in recmod safety check *)
module type S = sig
  val f : ('a : float64). 'a -> 'a
end

module rec M : S = M

[%%expect.error {|
File "_", line 1, characters 19-20:
Error: Cannot safely evaluate the definition of the following cycle
       of recursively-defined modules: M -> M.
       There are no safe modules in this cycle (see manual section 12.2).
File "_", line 1, characters 2-34:
  Module M defines a function whose first argument is not a value, f .
|}]
[%%expect.type {|
module rec M : S
|}]

(*******************************)
(* Test 10: Specializing [any] *)

(* in modules.ml only *)
