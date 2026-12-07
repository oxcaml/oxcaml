(* TEST
 flags = "-dtypedtree -dno-locations";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module X = struct end
[%%expect.dump {|
[
  structure_item
    Tstr_module (Present)
    X/316
      module_expr
        Tmod_structure
        []
]
|}]
[%%expect.type {|
module X : sig end
|}]

module X = struct end [@foo]
[%%expect.dump {|
[
  structure_item
    Tstr_module (Present)
    X/318
      module_expr
        attribute "foo"
          []
        Tmod_structure
        []
]
|}]
[%%expect.type {|
module X : sig end
|}]

module Y = X
[%%expect.dump {|
[
  structure_item
    Tstr_module (Absent)
    Y/320
      module_expr
        Tmod_ident "X/319"
]
|}]
[%%expect.type {|
module Y = X
|}]

module type T = sig module Y = X end
[%%expect.dump {|
[
  structure_item
    Tstr_modtype "T/323"
      module_type
        Tmty_signature
        [
          signature_item
            Tsig_module (Absent)
            Y/322
              module_type
                Tmty_alias "X/319"
        ]
        join_const(unique,uncontended,read_write,static);meet_const(local,once,nonportable,unforkable,yielding,stateful)
        []
]
|}]
[%%expect.type {|
module type T = sig module Y = X end
|}]
