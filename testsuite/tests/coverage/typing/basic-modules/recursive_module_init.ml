(* TEST
 oxpect;
*)

(* From testsuite/tests/basic-modules/recursive_module_init.ml: the items of
   it that reach code in typing/ that no other coverage test reaches,
   converted to oxpect. *)

module rec Foo : sig
  class cls : object
    method go : unit
  end
  module M : sig
    val foo : unit -> cls
    val bar : cls Lazy.t
  end
end = struct
  class cls = object
    method go = print_endline "go"
  end
  module M = struct
    let foo () = new Foo.cls
    let bar = lazy (foo ())
  end
end
