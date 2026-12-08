(* TEST
 flags = "-dparsetree -dsource -dlambda -dno-locations";
 oxpect;
*)

(* The dumps that the test asks for are printed for each item, into
   [%%expect.dump], and -dlambda into [%%expect.lambda]. *)

let x = 1 + 2
[%%expect.dump {|
Ptop_def
  [
    structure_item
      Pstr_value Nonrec
      [
        <def>
          pattern
            Ppat_var "x"
          expression
            Pexp_apply
            expression
              Pexp_ident "+"
            [
              <arg>
              Nolabel
                expression
                  Pexp_constant
                  constant
                    PConst_int (1,None)
              <arg>
              Nolabel
                expression
                  Pexp_constant
                  constant
                    PConst_int (2,None)
            ]
      ]
  ]

let x = 1 + 2;;
|}]
[%%expect.lambda {|
x = (%int_add 1 2)
|}]

type t = A | B of int
[%%expect.dump {|
Ptop_def
  [
    structure_item
      Pstr_type Rec
      [
        type_declaration "t"
          ptype_params =
            []
          ptype_cstrs =
            []
          ptype_kind =
            Ptype_variant
              [

                  "A"
                  []
                  None

                  "B"
                  [

                      core_type
                        Ptyp_constr "int"
                        []
                  ]
                  None
              ]
          ptype_private = Public
          ptype_manifest =
            None
          ptype_jkind_annotation =
            None
      ]
  ]

type t =
  | A
  | B of int ;;
|}]
