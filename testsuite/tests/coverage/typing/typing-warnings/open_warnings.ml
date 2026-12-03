(* TEST
 flags = " -w +A-41-42-18";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-warnings/open_warnings.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)
module T3 : sig end = struct
  type t0 = A  (* unused type and constructor *)
  module M = struct type t = A end
  open M (* used by line below; shadow constructor A *)
  let _ = A (* A belongs to several types *)
end
[%%expect.warn {|
File "_", line 3, characters 2-8:
Warning 45 [open-shadow-label-constructor]: this open statement shadows the
  constructor A (which is later used)
File "_", line 1, characters 2-13:
Warning 34 [unused-type-declaration]: unused type t0.
File "_", line 1, characters 12-13:
Warning 37 [unused-constructor]: unused constructor A.
|}]
[%%expect.type {|
module T3 : sig end
|}]


