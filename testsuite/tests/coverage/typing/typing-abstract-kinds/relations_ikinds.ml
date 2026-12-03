(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds/relations_ikinds.ml, an expect test. *)

(* Subkinding and intersection of abstract kinds and their aliases, with
   ikinds (see relations.ml for the same without). *)

kind_ k
kind_ k_alias = k
kind_ ka2 = k_alias


(* k non_float <= k *)
type a : k non_float
[%%expect.type {|
type a : k non_float
|}]
type b : k = a
[%%expect.type {|
type b = a
|}]


(* k <= k non_float *)
type a : k
[%%expect.type {|
type a : k
|}]
type b : k non_float = a
[%%expect.error {|
File "_", line 1, characters 0-24:
Error: The kind of type a is k
         because of the definition of a at file "<phrase_5>", line 1, characters 0-10.
       But the kind of type a must be a subkind of k non_float
         because of the definition of b at file "<phrase_6>", line 1, characters 0-24.
|}]


(* The error names the kind that the chain of aliases [ka2 = k_alias = k]
   stands for. *)
type ('a : ka2) p
[%%expect.type {|
type ('a : ka2) p
|}]
type t = int p
[%%expect.error {|
File "_", line 1, characters 9-12:
Error: This type int should be an instance of type ('a : ka2)
       The kind of int is immediate
         because it is the primitive type int.
       But the kind of int must be a subkind of k
         because of the definition of p at file "<phrase_7>", line 1, characters 0-17.
|}]


type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq
[%%expect.type {|
type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq
|}]


(* [k addressable] and [any addressable] may intersect ([k] could be
   [any]), so the case can't be refuted. *)
module F (M : sig type t1 : k addressable type t2 : any addressable end) =
struct
  let f (x : (M.t1, M.t2) eq) = match x with _ -> .
end
[%%expect.error {|
File "_", line 2, characters 45-46:
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: Refl
|}]


(* [value] and [float64] don't intersect, so the match is empty. *)
module F (M : sig type t1 : value type t2 : float64 end) = struct
  let f (x : (M.t1, M.t2) eq) = match x with _ -> .
end
[%%expect.type {|
module F :
  functor (M : sig type t1 type t2 : float64 end) ->
    sig val f : (M.t1, M.t2) eq -> 'a end
|}]

