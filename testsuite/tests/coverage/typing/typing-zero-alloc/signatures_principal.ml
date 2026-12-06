(* TEST
   flags = "-w +198";
   flags += " -w -53";
   flags += " -principal";
   oxpect;
*)

(* From testsuite/tests/typing-zero-alloc/signatures.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(********************************************)
(* Test 16: destructive module substitution *)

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
