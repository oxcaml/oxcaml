(* TEST
 flags = "-w +37+38+69";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/unused_declarations_in_hidden_module_types.ml, an expect test. *)

(* Constructors, fields and extension constructors declared in a module
   type aren't reported as unused, even when the module type itself isn't
   exported (so that nothing marks them as used). *)

module M : sig end = struct
  module type S = sig
    type t = A
    type r = { x : int }
    type e = ..
    type e += B
  end
end
[%%expect.type {|
module M : sig end
|}]


(* The same declarations in a structure are reported. *)
module M : sig end = struct
  type t = A
  type r = { x : int }
  type e = ..
  type e += B
end
[%%expect.warn {|
File "_", line 1, characters 11-12:
Warning 37 [unused-constructor]: unused constructor A.
File "_", line 2, characters 13-20:
Warning 69 [unused-field]: unused record field x.
File "_", line 4, characters 12-13:
Warning 38 [unused-extension]: unused extension constructor B
|}]
[%%expect.type {|
module M : sig end
|}]

