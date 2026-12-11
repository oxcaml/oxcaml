(* TEST
 oxpect;
*)
(* [Some (f ())], or [None] after printing the exception that [f ()]
   raises, as the toplevel would, so that the items after it run too *)
let catch f =
  match f () with
  | x -> Some x
  | exception e ->
     Printf.printf "Exception: %s.\n" (Printexc.to_string e);
     None
[%%expect.type {|
val catch : (unit -> 'a) -> 'a option
|}];;


type (_, _) t =
 A : ('a, 'a) t
| B : string -> ('a, 'b) t
;;

module M (A : sig module type T end) (B : sig module type T end) =
struct
 let f : ((module A.T), (module B.T)) t -> string = function
   | B s -> s
end;;

module A = struct module type T = sig end end;;

module N = M(A)(A);;

let _ = catch @@ fun () -> N.f A;;

[%%expect.warn {|
Lines 8-9, characters 52-13:
8 | ....................................................function
9 |    | B s -> s
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "A"
|}]
[%%expect.output {|
Exception: File "", line 8, characters 52-57: Pattern matching failed.
|}]
[%%expect.type {|
type (_, _) t = A : ('a, 'a) t | B : string -> ('a, 'b) t
module M :
  functor (A : sig module type T end) (B : sig module type T end) ->
    sig val f : ((module A.T), (module B.T)) t -> string end
module A : sig module type T = sig end end
module N : sig val f : ((module A.T), (module A.T)) t -> string end
- : string option
|}];;
