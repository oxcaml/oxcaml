(* TEST
 oxpect;
*)

type (_, _) t =
 A : ('a, 'a) t
| B : string -> ('a, 'b) t
;;

module M (A : sig module type T end) (B : sig module type T end) =
struct
 let f : ((module A.T), (module B.T)) t -> string = function
   | B s -> s
end;;
[%%expect.warn {|
Lines 3-4, characters 52-13:
3 | ....................................................function
4 |    | B s -> s
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "A"
|}];;

module A = struct module type T = sig end end;;

module N = M(A)(A);;

let x = N.f A;;
[%%expect.output {|
Fatal error: exception Match_failure("", 3, 52)
[Process exit 2]
|}]
[%%expect.type {|
val x : string
|}];;
