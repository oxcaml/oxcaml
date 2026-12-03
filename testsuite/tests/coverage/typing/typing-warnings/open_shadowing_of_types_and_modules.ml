(* TEST
 flags = " -w +A ";
 flags += " -w -70";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/open_shadowing_of_types_and_modules.ml, an expect test. *)

(* Opening a module (other than at the toplevel) that defines names that
   are already bound shadows them: types, modules, module types, classes and
   class types. With [open!], there are no warnings. *)

module M = struct
  type t = int
  module X = struct end
  module type S = sig end
  class c = object end
  class type ct = object end
end
[%%expect.type {|
module M :
  sig
    type t = int
    module X : sig end
    module type S = sig end
    class c : object  end
    class type ct = object  end
  end
|}]


module N = struct
  type t = int
  module X = struct end
  module type S = sig end
  class c = object end
  class type ct = object end
  open M
  type u = t
  module Y = X
  module type T = S
  class d = c
  class type dt = ct
end
[%%expect.warn {|
File "_", line 6, characters 2-8:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  type identifier t (which is later used)
File "_", line 6, characters 2-8:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  module identifier X (which is later used)
File "_", line 6, characters 2-8:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  module type identifier S (which is later used)
File "_", line 6, characters 2-8:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  class identifier c (which is later used)
File "_", line 6, characters 2-8:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  class type identifier ct (which is later used)
File "_", line 1, characters 2-14:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 2, characters 2-23:
Warning 60 [unused-module]: unused module X.
File "_", line 4, characters 2-22:
Warning 34 [unused-type-declaration]: unused type c.
File "_", line 5, characters 2-28:
Warning 34 [unused-type-declaration]: unused type ct.
File "_", line 7, characters 2-12:
Warning 34 [unused-type-declaration]: unused type u.
File "_", line 8, characters 2-14:
Warning 60 [unused-module]: unused module Y.
File "_", line 10, characters 2-13:
Warning 34 [unused-type-declaration]: unused type d.
File "_", line 11, characters 2-20:
Warning 34 [unused-type-declaration]: unused type dt.
File "_", lines 1-12, characters 0-3:
Warning 60 [unused-module]: unused module N.
|}]
[%%expect.type {|
module N :
  sig
    type t = int
    module X : sig end
    module type S = sig end
    class c : object  end
    class type ct = object  end
    type u = M.t
    module Y = M.X
    module type T = M.S
    class d : M.c
    class type dt = M.ct
  end
|}]


module N = struct
  type t = int
  open! M
  type u = t
end
[%%expect.type {|
module N : sig type t = int type u = M.t end
|}]


(* In the signature of a recursive module, opening a module can shadow the
   recursive module itself. *)
module rec X : sig open M module Y : module type of X end = struct
  module Y = struct end
end
[%%expect.warn {|
File "_", line 1, characters 19-25:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  module identifier X (which is later used)
|}]
[%%expect.type {|
module rec X : sig module Y : sig end end
|}]

