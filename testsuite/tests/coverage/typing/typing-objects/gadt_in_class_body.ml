(* TEST
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/gadt_in_class_body.ml, an expect test. *)

(* While a class is being typed, its abbreviation [c] stands for the class
   type under construction, which is not yet generalized. A GADT declared
   inside the class body may still mention [c] in a constructor argument:
   computing the kind of [t] then looks for free variables through [c]'s
   expansion, and must not mistake [c] for a variable. *)
class c = object
  method m =
    let module M = struct
      type _ t = A : c -> int t
    end in
    ()
end
[%%expect.type {|
class c : object method m : unit end
|}]

