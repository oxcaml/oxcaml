(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-layouts-gadt-sort-var/function_arg_gadt_any.ml (expect
   test): the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

type ('a : any) t = V : 'a t | B : ('a : bits64) t
[%%expect.type {|
type ('a : any) t = V : 'a t | B : ('a : bits64). 'a t
|}]

(* The result sort is part of the calling convention for the same reason. *)
let f_ret : type (a : any). a t -> unit -> a = fun V () -> assert false
[%%expect.error {|
File "_", line 1, characters 53-71:
Error: This function's result has type a,
       whose layout is known only from the GADT pattern match at file "<phrase_1>", line 1, characters 51-52.
       That match is not exhaustive, so a caller could reach this result at a different layout.
       Function arguments and results must be representable independently of any non-exhaustive match.
|}]
[%%expect.warn {|
File "_", line 1, characters 51-52:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]

(* The pattern on the optional argument covers its payload, but a caller can
   omit the argument entirely. [g_opt #2L] used to segfault. *)
type ('a : any) opt = YesO : (int -> int) opt
[%%expect.type {|
type ('a : any) opt = YesO : (int -> int) opt
|}]

let g_opt : type (a : any). ?x:(a opt) -> a -> unit -> (int -> int) =
  fun ?x:(YesO = assert false) y () -> y
[%%expect.error {|
File "_", line 1, characters 31-32:
Error: This function's argument has type a,
       whose layout is known only from the GADT pattern match at file "<phrase_3>", line 1, characters 10-14.
       That pattern matches an optional argument that a caller could omit, so a caller could reach this argument at a different layout.
       Function arguments and results must be representable independently of the patterns of optional arguments.
|}]
