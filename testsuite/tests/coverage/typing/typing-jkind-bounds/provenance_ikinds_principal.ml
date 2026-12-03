(* TEST
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/provenance_ikinds.ml, with -principal, as
   the expect tool also runs it: the items of it that reach code that no other
   test in stage 1 reaches, converted to oxpect. *)

(* The universal variable of a polymorphic field stands for any type of its
   kind (here [value]), which is not mod [stateless]. In principal mode, the
   instance of the polymorphic field is not principal, so no cause is given. *)
(* CR-someday lwhite: the cause names the instance of ['a] "(type : value)"
   rather than ['a]. *)
type 'b t : immutable_data = C : { f : 'a. 'a ref list } -> int t
[%%expect.error {|
File "_", line 1, characters 0-65:
Error: The kind of type t is value non_float mod forkable unyielding many
         because it's a boxed variant type.
       But the kind of type t must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]
