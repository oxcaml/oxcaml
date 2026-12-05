(* TEST
 flags = "-extension layout_poly_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/unique_local_module_coercions.ml, an expect test. *)

(* The uniqueness analysis goes through the coercions of a local module (see
   [unique_local_module_uses.ml]), including those that instantiate
   layout-polymorphic values. *)

module Fst = struct
  let poly_ fst x y = x
end
[%%expect.type {|
module Fst : sig val poly_ fst : 'a -> 'b -> 'a end
|}]
let unique_id (x @ unique) = ignore x
[%%expect.type {|
val unique_id : 'a @ unique -> unit
|}]
let f () =
  let x = "foo" in
  unique_id x;
  let module M = struct
    module M1 : sig
      val poly_ fst : ('a : float64). 'a -> 'b -> 'a
    end = Fst
    let y = x
  end in
  ()
[%%expect.error {|
File "_", line 7, characters 12-13:
Error: This value is used here, but it has already been used as unique at:
File "_", line 2, characters 12-13:
  
|}]

