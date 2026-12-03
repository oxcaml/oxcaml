(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/provenance_ikinds.ml, an expect test. *)

(* The causes that errors give for a type definition not satisfying its kind
   annotation. *)

(* Objects and first-class modules are named by what they are. *)
type t : value mod portable = { x : < m : int > }
[%%expect.error {|
File "_", line 1, characters 0-49:
Error: This type definition does not satisfy its kind annotation
         value mod portable,
       because objects are not mod portable.
|}]


type t : value mod portable = { f : (module Set.OrderedType) }
[%%expect.error {|
File "_", line 1, characters 0-62:
Error: This type definition does not satisfy its kind annotation
         value mod portable,
       because first-class modules are not mod portable.
|}]


(* An existential type variable is a cause once, however often it occurs. *)
type t : immutable_data = C : 'a * 'a -> t
[%%expect.error {|
File "_", line 1, characters 0-42:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because 'a is not mod forkable unyielding many stateless immutable.
|}]


(* A modality on a field lifts the requirement on its axes ([many] here), so
   that the requirement on ['a] is the union of those of its occurrences. *)
type t : immutable_data = C : { a : 'a @@ many } -> t
[%%expect.error {|
File "_", line 1, characters 0-53:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because 'a is not mod forkable unyielding stateless immutable.
|}]


type t : immutable_data = C : { a : 'a @@ many; b : 'a list @@ stateless } -> t
[%%expect.error {|
File "_", line 1, characters 0-79:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because 'a is not mod forkable unyielding many stateless immutable.
|}]


(* The universal variable of a polymorphic field stands for any type of its
   kind (here [value]), which is not mod [stateless]. In principal mode, the
   instance of the polymorphic field is not principal, so no cause is given. *)
(* CR-someday lwhite: the cause names the instance of ['a] "(type : value)"
   rather than ['a]. *)
type 'b t : immutable_data = C : { f : 'a. 'a ref list } -> int t
[%%expect.error {|
File "_", line 1, characters 0-65:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because
       - ref is not mod immutable
       - (type : value) is not mod stateless
|}]

