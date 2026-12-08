(* TEST
 flags = "-dtypedtree -dno-unique-ids -dno-locations";
 oxpect;
*)

type t = A | B
[%%expect.dump {|
[
  structure_item
    Tstr_type Rec
    [
      type_declaration t
        ptype_params =
          []
        ptype_cstrs =
          []
        ptype_kind =
          Ttype_variant
            [

                A
                []
                None

                B
                []
                None
            ]
        ptype_private = Public
        ptype_manifest =
          None
    ]
]
|}]
