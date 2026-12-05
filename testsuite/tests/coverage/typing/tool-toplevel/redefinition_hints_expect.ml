(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-toplevel/redefinition_hints_expect.ml, an expect test.
   Derived from testsuite/tests/tool-toplevel/redefinition_hints.ml. *)

(* The hints of [redefinition_hints.ml], which only the interactive toplevel
   gives, about definitions it locates in the toplevel session. The line
   directive below locates the definitions that follow it there. *)

# 1 "//toplevel//"
module Empty = struct end
type u = A
type v = B
module type S = sig end
let m = (module Empty:S)
module M = struct
  type 'a t = X of 'a
end
let x = M.X (A,B,m)


module type S = sig end
let m = (module Empty:S)
type u = A
type v = B
module M = struct
  type 'a t = X of 'a
end
[%%expect.error {|
File "_", lines 1-2, characters 0-3:
Error: Illegal shadowing of included module M/2 by M/1.
File "_", lines 1-2, characters 0-3:
  Module M/2 came from this include.
File "_", line 1, characters 4-5:
  The value x has no valid type if M/2 is shadowed.
|}]
let y = M.X (A,B,m)


let _ = x = y
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: The value y has type (u/1 * v/1 * (module S/1)) M/1.t
       but an expression was expected of type
         (u/2 * v/2 * (module S/2)) M/2.t
       File "<phrase_9>", line 1, characters 0-10:
         Definition of type u/1
       File "<phrase_1>", line 1, characters 0-10:
         Definition of type u/2
       File "<phrase_10>", line 1, characters 0-10:
         Definition of type v/1
       File "<phrase_2>", line 1, characters 0-10:
         Definition of type v/2
       File "<phrase_11>", lines 1-2, characters 0-3:
         Definition of module M/1
       File "<phrase_5>", lines 1-2, characters 0-3:
         Definition of module M/2
       File "<phrase_7>", line 1, characters 0-23:
         Definition of module type S/1
       File "<phrase_3>", line 1, characters 0-23:
         Definition of module type S/2
|}]

