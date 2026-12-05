(* TEST
   flags += " -w -53";
   oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/records_ikinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t : sync_data = { mutable x : int ref [@atomic] }
[%%expect.error {|
File "_", line 1, characters 0-54:
Error: This type definition does not satisfy its kind annotation sync_data,
       because ref is not mod contended.
|}]

(* Single-label unboxed records are looked through when checking a kind, which
   can refine the declared layout. But no contents could make [ref_hash] cross
   contention, so a requirement to cross contention fails without checking the
   contents. *)
type 'a ref_hash = #{ mutable contents : 'a }
[%%expect.type {|
type 'a ref_hash = #{ mutable contents : 'a; }
|}]
let f (x : int ref_hash) : (_ : value non_pointer) = x
[%%expect.type {|
val f : int ref_hash -> int ref_hash
|}]

let f (x : int ref_hash) : (_ : immediate) = x
[%%expect.error {|
File "_", line 1, characters 45-46:
Error: The value x has type int ref_hash
       but an expression was expected of type ('a : immediate)
       The kind of int ref_hash is 
           mutable_data non_pointer mod global dynamic unforkable yielding
         because of the definition of ref_hash at file "<phrase_1>", line 1, characters 0-45.
       But the kind of int ref_hash must be a subkind of immediate
         because of the annotation on the wildcard _ at file "<phrase_3>", line 1, characters 27-42.
|}]

(* A mutable label contributes to the kind of an unboxed record declaration,
   so it can violate the declaration's kind annotation *)
type t : immutable_data = #{ mutable x : int }
[%%expect.error {|
File "_", line 1, characters 0-46:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because mutable fields are not mod immutable.
|}]
