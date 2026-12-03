(* [Oprint]'s printers of outcome trees, on trees that the compiler doesn't
   build but other users of [Outcometree] (such as the toplevel's printers)
   can: each line shows a tree and how it is printed. *)

open Outcometree

let id s = Oide_ident { printed_name = s }

let int = Otyp_constr (id "int", [])

let show name printer x =
  Format.printf "%s: %a@." name (Format_doc.compat !printer) x

let show_value name v = Format.printf "%s: %a@." name !Oprint.out_value v

let () =
  show "stuff" Oprint.out_type (Otyp_stuff "<hidden>");
  (* A [repr_] quantification over no sort variables prints just its body. *)
  show "repr with no variables" Oprint.out_type (Otyp_repr ([], int));
  (* An empty list of modalities prints just the type. *)
  show "type with no modalities" Oprint.out_type
    (Otyp_constr (id "list", [Otyp_mod (int, [])]));
  show "unboxed record as argument" Oprint.out_type
    (Otyp_constr
       ( id "list",
         [ Otyp_record_unboxed_product
             [ { olab_name = "x";
                 olab_mut = Om_immutable;
                 olab_type = int;
                 olab_modalities = []
               } ] ] ));
  show "mutable with a mode" Oprint.out_label
    { olab_name = "x";
      olab_mut = Om_mutable (Some "portable", Nonatomic);
      olab_type = int;
      olab_modalities = []
    };
  show "default kind" Oprint.out_jkind (Ojkind_const Ojkind_const_default);
  show "constant product kind" Oprint.out_jkind
    (Ojkind_const
       (Ojkind_const_product
          [ Ojkind_const_abbreviation ("value", []);
            Ojkind_const_abbreviation ("float64", []) ]));
  show "boxed kind" Oprint.out_jkind
    (Ojkind_box (Ojkind_var ("k", []), ["non_float"]));
  (* The compiler never builds empty unboxed tuples. *)
  show "empty unboxed tuple" Oprint.out_type (Otyp_unboxed_tuple []);
  (* Nor [kind_of_] kinds, which [Oprint] doesn't implement yet. *)
  match
    show "kind_of" Oprint.out_jkind
      (Ojkind_const (Ojkind_const_kind_of int))
  with
  | () -> ()
  | exception Failure msg -> Format.printf "@.kind_of: Failure %S@." msg

let () =
  show_value "printer" (Oval_printer (fun ppf -> Format_doc.fprintf ppf "P"));
  (* An ellipsis stands for the rest of a record. *)
  show_value "record with an ellipsis"
    (Oval_record [id "a", Oval_int 1; id "b", Oval_ellipsis]);
  show_value "unboxed tuple"
    (Oval_unboxed_tuple [Some "a", Oval_int 1; None, Oval_int 2])

(* The toplevel's printer of phrases. *)
let show_phrase name p = Format.printf "%s:@.%a" name !Oprint.out_phrase p

let ext name status =
  Osig_typext
    ( { oext_name = name;
        oext_type_name = "t";
        oext_type_params = [];
        oext_args = [];
        oext_ret_type = None;
        oext_private = Asttypes.Public
      },
      status )

let () =
  show_phrase "interruption" (Ophr_exception (Sys.Break, Oval_stuff ""));
  (* A phrase that defines nothing prints nothing. *)
  show_phrase "empty signature" (Ophr_signature []);
  (* Constructors added to an extensible type are printed together. *)
  show_phrase "extension and value"
    (Ophr_signature
       [ (ext "A" Oext_first, None);
         (ext "B" Oext_next, None);
         ( Osig_value
             { oval_name = "x";
               oval_type = int;
               oval_poly = false;
               oval_modalities = [];
               oval_prims = [];
               oval_attributes = []
             },
           Some (Oval_int 1) ) ]);
  (* An abstract module type prints as nothing, as in [module type S]. *)
  show "abstract module type" Oprint.out_module_type Omty_abstract

(* Types that only make sense in type declarations print as nothing. *)
let () =
  show "abstract as argument" Oprint.out_type
    (Otyp_constr (id "list", [Otyp_abstract]))
