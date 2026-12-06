(* TEST
 flags = "-extension layout_poly_alpha";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/layout_poly/functors.ml (expect test), with -principal,
   as the expect tool also runs it: the items of it that reach code that no
   other test in stage 1 reaches, converted to oxpect. *)

module type Id = sig
  val id : layout_ l. ('a : l). 'a -> 'a
end
[%%expect.type {|
module type Id = sig val poly_ id : 'a -> 'a end
|}]

module type IdF = functor (M : Id @ static) -> Id @ static
[%%expect.type {|
module type IdF = functor (M : Id @ static) -> Id @ static
|}]

(* Template functor [IdF] only available dynamically as an argument of [G]. *)
module G (H : IdF) = H (struct let poly_ id x = x end)
[%%expect.error {|
File "_", line 1, characters 21-22:
Error: The functor is dynamic
       but is expected to be static
         because it is a template functor instantiated here.
|}]

(* Two static parameters. *)
let x12 =
 let module Recursive = struct
    module rec F12 : (functor (X : Id @ static) -> Id @ static) @ static =
      functor (X : Id @ static) -> struct
        let poly_ id x = M12.id x
      end
    and M12 : Id @ static = struct
      module Y = F12 (M12)
      let poly_ id x = Y.id x
    end
  end in
  Recursive.M12.id 7
[%%expect.error {|
File "_", line 2, characters 15-18:
Error: The module is dynamic because recursive modules are always dynamic.
       However, the module highlighted is expected to be static.
|}]

(* Recursive first-class functor *)
module type F =
  functor (X : sig end @ static) -> sig
      val f : unit -> int
    end
[%%expect.type {|
module type F = functor (X : sig end @ static) -> sig val f : unit -> int end
|}]

let rec p13 =
  (module functor (X : sig end @ static) -> struct
    let f () = ignore p13; 1
  end : F)
[%%expect.error {|
File "_", lines 1-3, characters 2-10:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
