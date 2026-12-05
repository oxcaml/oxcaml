(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/absent_tags_in_abbreviations.ml, an expect test. *)

(* Instantiating the parameter of [u] below with the closed type [ `A ]
   leaves the tag [`B] absent in the expansion of [[`A] u]. The phrases are
   in modules, as printing a type removes absent tags from it. *)

(* The pattern [#u] stands for the present tags only. *)
module M = struct
  type 'a t = 'a constraint 'a = [ `A ]
  type 'a u = ([< `A | `B ] as 'a) t
  let f = function #u -> ()
end
[%%expect.type {|
module M :
  sig
    type 'a t = 'a constraint 'a = [ `A ]
    type 'a u = 'a t constraint 'a = [ `A ]
    val f : [< [ `A ] u ] -> unit
  end
|}]


(* CR-someday: inheriting [u] in a variant type with a list of present tags
   makes the type checker fail on an assertion, on the absent tag, which
   should be ignored. This is not tested here, as the output would show the
   line of the assertion in typing/typetexp.ml:

   module N = struct
     type 'a t = 'a constraint 'a = [ `A ]
     type 'a u = ([< `A | `B ] as 'a) t
     type 'b w = [< 'a u > `A ] as 'b
   end
*)
