(* TEST
 flags = " -w +A -strict-sequence ";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-warnings/records.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module Shadow2 = struct
  type t = {x: int}
  module M = struct
    type s = {x: string}
  end
  open M  (* this open shadows label 'x' *)
  let y = {x = ""}
end
[%%expect.warn {|
File "_", line 5, characters 2-8:
Warning 45 [open-shadow-label-constructor]: this open statement shadows the
  label x (which is later used)
File "_", line 6, characters 10-18:
Warning 41 [ambiguous-name]: these field labels belong to several types:
    M.s t.
  The first one was selected. Please disambiguate if this is wrong.
|}]
[%%expect.type {|
module Shadow2 :
  sig
    type t = { x : int; }
    module M : sig type s = { x : string; } end
    val y : M.s
  end
|}]
