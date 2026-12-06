(* TEST
   flags = "-w +198";
   flags += " -w -53";
   oxpect;
*)

(* From testsuite/tests/typing-zero-alloc/signatures.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type S_payloads_assume = sig
  val[@zero_alloc assume] f : int -> int
end
[%%expect.error {|
File "_", line 1, characters 2-40:
Error: zero_alloc assume attributes are not supported in signatures
|}]

(*********************************)
(* Test 3: disallowed inclusions *)
module type S_bad_inc_base = sig
  val[@zero_alloc] f : 'a -> 'a
end
[%%expect.type {|
module type S_bad_inc_base = sig val f : 'a -> 'a [@@zero_alloc] end
|}]

module M_opt : S_bad_inc_base = struct
  let[@zero_alloc opt] f x = x
end
[%%expect.error {|
File "_", lines 1-2, characters 32-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a [@@zero_alloc opt] end
       is not included in
         S_bad_inc_base
       Values do not match:
         val f : 'a -> 'a [@@zero_alloc opt]
       is not included in
         val f : 'a -> 'a [@@zero_alloc]
       The former provides a weaker "zero_alloc" guarantee than the latter.
       File "<phrase_1>", line 1, characters 2-31: Expected declaration
       File "<phrase_2>", line 1, characters 23-24: Actual declaration
|}]

(*************************************************************************)
(* Test 4: Requires valid arity, inferred or provided, without expansion *)
module type S_non_func_int = sig
  val[@zero_alloc] x : int
end
[%%expect.error {|
File "_", line 1, characters 2-26:
Error: In signatures, zero_alloc is only supported on function declarations.
       Found no arrows in this declaration's type.
       Hint: You can write [@zero_alloc arity n] to specify the arity
       of an alias (for n > 0).
|}]

module type S_arity_0 = sig
  val[@zero_alloc arity 0] f : int -> int
end
[%%expect.error {|
File "_", line 1, characters 2-41:
Error: Invalid zero_alloc attribute: arity must be greater than 0.
|}]

(**********************************************)
(* Test 11: inference from signatures, basics *)

(* As mentioned above, we aren't testing here that the functions whose need to
   be checked for zero_alloc is inferred actually get checked.  That is done in
   the backend tests.  Here we are just showing that type system's view of the
   zero_allocness of a function is inferrable.
*)

(* Should work by setting zero_alloc variables in f and g. *)
module M_infer1 : sig
  val[@zero_alloc] f : int -> int
  val g : int -> int
end = struct
  let f x = x
  let g x = x
end
[%%expect.type {|
module M_infer1 :
  sig val f : int -> int [@@zero_alloc] val g : int -> int end
|}]

(* Should be rejected because the signature we have for M_infer1 doesn't have
   vars in it (and its zero_alloc values are too weak). *)
module M_infer1' : sig
  val[@zero_alloc] f : int -> int
  val[@zero_alloc] g : int -> int
end = M_infer1
[%%expect.error {|
File "_", line 3, characters 6-14:
Error: Signature mismatch:
       Modules do not match:
         sig val f : int -> int [@@zero_alloc] val g : int -> int end
       is not included in
         sig
           val f : int -> int [@@zero_alloc]
           val g : int -> int [@@zero_alloc]
         end
       Values do not match:
         val g : int -> int
       is not included in
         val g : int -> int [@@zero_alloc]
       The former provides a weaker "zero_alloc" guarantee than the latter.
       Hint: Add a "zero_alloc" attribute to the implementation.
       File "<phrase_6>", line 2, characters 2-33: Expected declaration
       File "<phrase_5>", line 2, characters 2-20: Actual declaration
|}]

module M_infer2 = struct
  let f x = x
  let g x = x
end
[%%expect.type {|
module M_infer2 :
  sig
    val f : 'a -> 'a [@@zero_alloc strict]
    val g : 'a -> 'a [@@zero_alloc]
  end
|}]

(* Should work by updating the variables. *)
module M_infer2' : sig
  val[@zero_alloc opt] f : int -> int
  val[@zero_alloc] g : int -> int
end = M_infer2
[%%expect.type {|
module M_infer2' :
  sig
    val f : int -> int [@@zero_alloc opt]
    val g : int -> int [@@zero_alloc]
  end
|}]

(* Should work by zero-alloc subtyping. *)
module M_infer2'' : sig
  val[@zero_alloc opt] f : int -> int
  val[@zero_alloc opt] g : int -> int
end = M_infer2
[%%expect.type {|
module M_infer2'' :
  sig
    val f : int -> int [@@zero_alloc opt]
    val g : int -> int [@@zero_alloc opt]
  end
|}]

(* Should work by updating the variables again. *)
module M_infer2''' : sig
  val[@zero_alloc] f : int -> int
  val[@zero_alloc] g : int -> int
end = M_infer2
[%%expect.type {|
module M_infer2''' :
  sig val f : int -> int [@@zero_alloc] val g : int -> int [@@zero_alloc] end
|}]

(* Here we update the variable on [f] but [g] works by subtyping. *)
module M_infer2'''' : sig
  val[@zero_alloc strict] f : int -> int
  val[@zero_alloc opt] g : int -> int
end = M_infer2
[%%expect.type {|
module M_infer2'''' :
  sig
    val f : int -> int [@@zero_alloc strict]
    val g : int -> int [@@zero_alloc opt]
  end
|}]

(******************************************)
(* Test 15: destructive type substitution *)
module M_outer = struct
  module M_inner = struct
    type t
    let f () = () (* this has a zero_alloc variable (and a modality variable) *)
  end
end
[%%expect.type {|
module M_outer : sig module M_inner : sig type t val f : unit -> unit end end
|}]

(* In [M_outer_strong], the type of [M_inner] will be
   [Mty_alias M_outer.M_inner] *)
module type M_outer_strong = sig
  module M_inner = M_outer.M_inner
end
[%%expect.type {|
module type M_outer_strong = sig module M_inner = M_outer.M_inner end
|}]

(* As a result of the destructive substition, we'll eliminate the alias.  When
   this happens, we shouldn't keep the zero_alloc variables on [f] *)
module type M_outer_subst = M_outer_strong
  with type M_inner.t := M_outer.M_inner.t
[%%expect.type {|
module type M_outer_subst =
  sig module M_inner : sig val f : unit -> unit end end
|}]

(* If we had kept the zero_alloc or modality variables, this would give an
   error. *)
module M : M_outer_subst = struct
  module M_inner = struct
    let f () = ()
  end
end
[%%expect.type {|
module M : M_outer_subst
|}]

(**********************************************************)
(* Test 18: Interaction of all with function type aliases *)

(* Aliases for use below. *)
module M_aliases = struct
  type t_one_arg = int -> int
  type t_two_args = int -> t_one_arg
end
[%%expect.type {|
module M_aliases :
  sig type t_one_arg = int -> int type t_two_args = int -> t_one_arg end
|}]

(* zero_alloc all *)
module type S_all = sig
  [@@@zero_alloc all]

  (* No warning - these are syntactically functions. The second has a possibly
     surprising arity, but any mismatch would be an error at the time of
     comparing against the module. *)
  val f_no_warn_1 : M_aliases.t_one_arg -> int
  val f_no_warn_2 : int -> M_aliases.t_one_arg

  (* These should warn - they aren't syntactically function types so would
     get no attribute, but are function types after expanding. *)
  val f_warn_one_arg : M_aliases.t_one_arg
  val f_warn_two_args : M_aliases.t_two_args

  (* These should not warn - they are resolved by having an explicit
     attribute. (The arity doesn't have to match, that's handled by the module
     inclusion check, we just want to check they aren't silently getting the
     default no check. *)
  val[@zero_alloc ignore] f_no_warn_3 : M_aliases.t_one_arg
  val[@zero_alloc arity 1] f_no_warn_4 : M_aliases.t_one_arg
  val[@zero_alloc arity 2] f_no_warn_5 : M_aliases.t_two_args
  val[@zero_alloc arity 45] f_no_warn_5 : M_aliases.t_two_args
end
[%%expect.warn {|
File "_", line 11, characters 2-42:
Warning 198 [zero-alloc-all-hidden-arrow]: The type of this item is an
  alias of a function type, but the [@@@zero_alloc all] attribute for
  this signature does not apply to it
  because its type is not syntactically a function type.
  If it should be checked, use an explicit zero_alloc attribute
  with an arity. If not, use an explicit zero_alloc ignore attribute.
File "_", line 12, characters 2-44:
Warning 198 [zero-alloc-all-hidden-arrow]: The type of this item is an
  alias of a function type, but the [@@@zero_alloc all] attribute for
  this signature does not apply to it
  because its type is not syntactically a function type.
  If it should be checked, use an explicit zero_alloc attribute
  with an arity. If not, use an explicit zero_alloc ignore attribute.
|}]
[%%expect.type {|
module type S_all =
  sig
    val f_no_warn_1 : M_aliases.t_one_arg -> int [@@zero_alloc]
    val f_no_warn_2 : int -> M_aliases.t_one_arg [@@zero_alloc]
    val f_warn_one_arg : M_aliases.t_one_arg
    val f_warn_two_args : M_aliases.t_two_args
    val f_no_warn_3 : M_aliases.t_one_arg
    val f_no_warn_4 : M_aliases.t_one_arg [@@zero_alloc arity 1]
    val f_no_warn_5 : M_aliases.t_two_args [@@zero_alloc arity 45]
  end
|}]

(* zero_alloc all_opt - should work the same as "all" (modulo the name in the
   warning) *)
module type S_all = sig
  [@@@zero_alloc all_opt]

  (* No warning - these are syntactically functions. The second has a possibly
     surprising arity, but any mismatch would be an error at the time of
     comparing against the module. *)
  val f_no_warn_1 : M_aliases.t_one_arg -> int
  val f_no_warn_2 : int -> M_aliases.t_one_arg

  (* These should warn - they aren't syntactically function types so would
     get no attribute, but are function types after expanding. *)
  val f_warn_one_arg : M_aliases.t_one_arg
  val f_warn_two_args : M_aliases.t_two_args

  (* These should not warn - they are resolved by having an explicit
     attribute. (The arity doesn't have to match, that's handled by the module
     inclusion check, we just want to check they aren't silently getting the
     default no check. *)
  val[@zero_alloc ignore] f_no_warn_3 : M_aliases.t_one_arg
  val[@zero_alloc arity 1] f_no_warn_4 : M_aliases.t_one_arg
  val[@zero_alloc arity 2] f_no_warn_5 : M_aliases.t_two_args
  val[@zero_alloc arity 45] f_no_warn_5 : M_aliases.t_two_args
end
[%%expect.warn {|
File "_", line 11, characters 2-42:
Warning 198 [zero-alloc-all-hidden-arrow]: The type of this item is an
  alias of a function type, but the [@@@zero_alloc all_opt] attribute for
  this signature does not apply to it
  because its type is not syntactically a function type.
  If it should be checked, use an explicit zero_alloc attribute
  with an arity. If not, use an explicit zero_alloc ignore attribute.
File "_", line 12, characters 2-44:
Warning 198 [zero-alloc-all-hidden-arrow]: The type of this item is an
  alias of a function type, but the [@@@zero_alloc all_opt] attribute for
  this signature does not apply to it
  because its type is not syntactically a function type.
  If it should be checked, use an explicit zero_alloc attribute
  with an arity. If not, use an explicit zero_alloc ignore attribute.
|}]
[%%expect.type {|
module type S_all =
  sig
    val f_no_warn_1 : M_aliases.t_one_arg -> int [@@zero_alloc opt]
    val f_no_warn_2 : int -> M_aliases.t_one_arg [@@zero_alloc opt]
    val f_warn_one_arg : M_aliases.t_one_arg
    val f_warn_two_args : M_aliases.t_two_args
    val f_no_warn_3 : M_aliases.t_one_arg
    val f_no_warn_4 : M_aliases.t_one_arg [@@zero_alloc arity 1]
    val f_no_warn_5 : M_aliases.t_two_args [@@zero_alloc arity 45]
  end
|}]

(* [@@@zero_alloc all] and [@@@zero_alloc all_opt] in signatures that only declare
   non-function values: module inclusion check *)
module type S_all = sig
  [@@@zero_alloc all]
  type t
  val f : t
end
[%%expect.type {|
module type S_all = sig type t val f : t end
|}]

module type S_all_opt = sig
  [@@@zero_alloc all_opt]
  type t
  val f : t
end
[%%expect.type {|
module type S_all_opt = sig type t val f : t end
|}]

module type S = sig
  [@@@zero_alloc all]
  type t
  val f : t
end
[%%expect.type {|
module type S = sig type t val f : t end
|}]

(* This should be accepted: [@@@zero_alloc ..] attributes are not explicitly considered by
   [include_mod] for modules that declare only non-function values and therefore both examples
   below are accepted. *)
module F (X : S_all) : S = X
[%%expect.type {|
module F : functor (X : S_all) -> S
|}]

(* [@zero_alloc custom_error_message "string"] in signatures: module inclusion
   results in concatenated messages. *)
module T1 = struct
  module type S1 = sig
    val f : 'a -> ('a * 'a) [@@zero_alloc custom_error_message "foo"]
  end

  module type S2 = sig
    val f : 'a -> ('a * 'a) [@@zero_alloc custom_error_message "bar"]
  end

  module M1 = struct
    let f x = (x,x)
  end

  module M' : S1 = M1

  module M'' : S2 = M1
end
[%%expect.error {|
File "_", line 10, characters 10-19:
Error: Annotation check for zero_alloc failed on function Program.T1.M1.f (camlProgram__f_7_15_code).
File "_", line 10, characters 14-19:
Error: allocation of 24 bytes
|}]
[%%expect.type {|
module T1 :
  sig
    module type S1 =
      sig val f : 'a -> 'a * 'a [@@zero_alloc custom_error_message "foo"] end
    module type S2 =
      sig val f : 'a -> 'a * 'a [@@zero_alloc custom_error_message "bar"] end
    module M1 : sig val f : 'a -> 'a * 'a [@@zero_alloc] end
    module M' : S1
    module M'' : S2
  end
|}]
