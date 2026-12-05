(* TEST
 oxpect;
*)

(* From testsuite/tests/basic/includestruct.ml: the items of it that reach
   code in typing/ that no other coverage test reaches, converted to oxpect.
   *)

module Mod = struct
  exception Foo

  include struct exception Bar end

  open struct exception Baz end
  exception Baz = Baz
end
