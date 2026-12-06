(* TEST
    flags = "-no-ikinds";
    oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/gadt.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a cell : mutable_data with 'a =
  | Nil
  | Cons : ('b : value mod portable). { value : 'b; mutable next : 'b cell } -> 'b cell
[%%expect.error {|
File "_", lines 1-2, characters 0-87:
Error: The kind of type cell is 
           mutable_data
             with ('a @@ portable)
             with ('a @@ portable) cell @@ forkable unyielding many
         because it's a boxed variant type.
       But the kind of type cell must be a subkind of mutable_data with 'a
         because of the annotation on the declaration of the type cell.
       
       The first mode-crosses less than the second along:
         portability:
           mod portable with ('a @@ portable) with ('a @@ portable) cell ≰
           mod portable with 'a
         statefulness:
           mod stateless with ('a @@ portable) with ('a @@ portable) cell ≰
           mod stateless with 'a
       Note: I gave up trying to find the simplest kind for the first,
       as it is very large or deeply recursive.
|}]


type 'a t =
  | A : ('a : value mod portable contended). 'a -> 'a t
  | B : ('a : value mod portable global). 'a -> 'a t
[%%expect.type {|
type 'a t =
    A : ('a : value mod portable contended). 'a -> 'a t
  | B : ('a : value mod global portable). 'a -> 'a t
|}]


type ('a, 'b) t =
  | T : ('a : value mod portable) ('b : value mod contended). 'a * 'b -> ('a, 'b) t
[%%expect.type {|
type ('a, 'b) t =
    T : ('a : value mod portable) ('b : value mod contended). 'a *
      'b -> ('a, 'b) t
|}]


