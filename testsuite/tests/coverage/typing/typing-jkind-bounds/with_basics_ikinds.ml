(* TEST
    oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/with_basics_ikinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* The same offending type occurs twice. *)
type t : value mod contended = {
  a : int ref;
  b : int ref;
}
[%%expect.error {|
File "_", lines 1-3, characters 0-1:
Error: This type definition does not satisfy its kind annotation
         value mod contended,
       because ref is not mod contended.
|}]

type t : value mod contended
[%%expect.type {|
type t : value mod contended
|}]
type 'a b = Foo of t * 'a
[%%expect.type {|
type 'a b = Foo of t * 'a
|}]
type 'a c : value mod portable contended = { direct : 'a; nested : 'a b }
[%%expect.error {|
File "_", line 1, characters 0-73:
Error: This type definition does not satisfy its kind annotation
         value mod portable contended,
       because
       - 'a is not mod portable contended
       - b is not mod portable
|}]

type t : value mod contended
[%%expect.type {|
type t : value mod contended
|}]
type 'a b = Foo of t * 'a
[%%expect.type {|
type 'a b = Foo of t * 'a
|}]
type 'a c : value mod portable contended = { x : ('a ref * int) b }
[%%expect.error {|
File "_", line 1, characters 0-67:
Error: This type definition does not satisfy its kind annotation
         value mod portable contended,
       because
       - b is not mod portable
       - ref is not mod contended
|}]

(* A self-recursive declaration does not list itself as a cause; only
   the genuine carrier is reported. *)
type t : value mod portable = Leaf of (int -> int) | Node of t
[%%expect.error {|
File "_", line 1, characters 0-62:
Error: This type definition does not satisfy its kind annotation
         value mod portable,
       because functions are not mod portable.
|}]

(* Chain-3 entailment where the enclosing subject does not report the
   axis at all: the nested [external64] requirement must survive. *)
type ('a : value) outer2 : value mod external64 with 'a
[%%expect.type {|
type 'a outer2 : value mod external64 with 'a
|}]
type bad2 : value
[%%expect.type {|
type bad2
|}]
type t2 : value mod portable external64 = { x : bad2 outer2 }
[%%expect.error {|
File "_", line 1, characters 0-61:
Error: This type definition does not satisfy its kind annotation
         value mod portable external64,
       because
       - boxed records are not mod external64
       - outer2 is not mod portable
       - bad2 is not mod external64
|}]
