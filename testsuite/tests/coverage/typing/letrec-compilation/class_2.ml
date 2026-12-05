(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-compilation/class_2.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, converted to
   oxpect. *)

(* class expressions may also contain local recursive bindings *)
class test =
  let rec f = print_endline "f"; fun x -> g x
      and g = print_endline "g"; fun x -> f x in
object
  method f : 'a 'b. 'a -> 'b = f
  method g : 'a 'b. 'a -> 'b = g
end
[%%expect.output {|
f
g
|}]
