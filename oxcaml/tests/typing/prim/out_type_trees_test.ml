(* [Out_type]'s printers, through its interface, on inputs that the compiler
   doesn't produce but other users of [Out_type] (ocamldoc, Merlin, debugging
   printers) can: names that are not disambiguated, instance names, ill-formed
   or debugging-only types and declarations, attributes that the parser can't
   produce. *)

let () = ignore Printtyp.type_expr

let typecheck ?(env = Lazy.force Env.initial) src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, sg, _, _, _, env = Typemod.type_structure env str in
  sg, env

let print_type name ty =
  Format.printf "%s: %a@." name
    (Format_doc.compat !Oprint.out_type)
    (Out_type.tree_of_typexp ~base:Mode.With_locality.Const.legacy Type ty)

let print_item name item =
  Format.printf "%s: %a@." name (Format_doc.compat !Oprint.out_sig_item) item

let print_ident name p =
  Format.printf "%s: %a@." name (Format_doc.compat !Oprint.out_ident) p

let stdlib_t = Path.Pdot (Path.Pident (Ident.create_persistent "Stdlib"), "t")

(* Without contextual names, as ocamldoc prints, a pervasive type is printed
   with its short name until another type of the same name is printed. *)
let () =
  let open Out_type in
  let pervasive () = namespaced_tree_of_path Type stdlib_t in
  let local = Ident.create_local "t" in
  Ident_names.reset ();
  Ident_names.enable false;
  print_ident "pervasive" (pervasive ());
  print_ident "pervasive again" (pervasive ());
  Ident_names.enable true;
  print_ident "local, after the pervasive"
    (Oide_ident (ident_name (Some Type) local));
  Ident_names.reset ();
  print_ident "local" (Oide_ident (ident_name (Some Type) local));
  Ident_names.enable false;
  print_ident "pervasive, after the local" (pervasive ());
  print_ident "pervasive, after the local, again" (pervasive ());
  Ident_names.enable true;
  Ident_names.reset ()

(* Values and unboxed labels have their own namespaces for disambiguation. *)
let () =
  let open Out_type in
  Ident_conflicts.reset ();
  let name namespace id = Out_name.print (ident_name (Some namespace) id) in
  let v1 = Ident.create_local "v" and v2 = Ident.create_local "v" in
  Format.printf "values: %s, %s@." (name Value v1) (name Value v2);
  let l1 = Ident.create_local "l" and l2 = Ident.create_local "l" in
  Format.printf "unboxed labels: %s, %s@." (name Unboxed_label l1)
    (name Unboxed_label l2);
  Format.printf "explanations: %d@."
    (List.length (Ident_conflicts.list_explanations ()));
  Ident_conflicts.reset ();
  Ident_names.reset ()

let () =
  let arg : Global_module.Name.argument =
    { param = Global_module.Parameter_name.of_string "P";
      value =
        Global_module.Name.create_exn "Q"
          [ { param = Global_module.Parameter_name.of_string "R";
              value = Global_module.Name.create_no_args "S"
            } ]
    }
  in
  print_ident "instance"
    (Out_type.tree_of_path (Pident (Ident.create_instance "M" [arg])));
  print_ident "extension constructor type"
    (Out_type.tree_of_path
       (Pextra_ty (Pident (Ident.create_local "e"), Pext_ty)));
  (* Outside of a printing environment, paths are printed as they are. *)
  print_ident "type path" (Out_type.tree_of_type_path stdlib_t)

let () =
  let _, env =
    typecheck
      "module Foo__Bar = struct end\n\
       module Foo = struct module Bar = Foo__Bar end\n\
       module Baz__Qux = struct end\n\
       module Baz = struct module Qux = struct end end"
  in
  let rewrite name =
    Format.printf "rewrite %s: %s@." name
      (String.concat "."
         (Longident.flatten
            (Out_type.rewrite_double_underscore_longidents env
               (Longident.Lident name))))
  in
  rewrite "Foo__Bar";
  rewrite "Baz__Qux";
  rewrite "Nowhere__Else";
  (* An alias of a module that can't be found. *)
  Clflags.no_alias_deps := true;
  let _, env =
    typecheck ~env
      "module Quux__Corge = struct end\n\
       module Quux = struct module Corge = Missing end"
  in
  Clflags.no_alias_deps := false;
  Format.printf "rewrite Quux__Corge: %s@."
    (String.concat "."
       (Longident.flatten
          (Out_type.rewrite_double_underscore_longidents env
             (Longident.Lident "Quux__Corge"))))

(* Ill-formed rows: an open row with an absent field. *)
let () =
  let row =
    Types.create_row
      ~fields:["A", Types.rf_absent]
      ~more:(Btype.newgenty Tnil) ~closed:false ~fixed:None ~name:None
  in
  let repr = Out_type.tree_of_typvariant_repr row in
  List.iter
    (fun (l, c, tys) ->
      Format.printf "absent field %s: %b, %d@." l c (List.length tys))
    repr.fields

let src =
  {|
type r = { f : 'a. 'a -> 'a }
kind_ k
type r2 = { g : ('b : k). 'b -> unit }
type 'a d = D of 'a
type 'a e = ..
type 'a e += C
let v x = x
let o ?x () = ()
module M = struct type t end
class ['a] c = object end
|}

let () =
  let sg, env = typecheck src in
  let find_type name =
    snd (Env.find_type_by_name (Longident.Lident name) env)
  in
  let value_type name =
    (snd (Env.find_value_by_name (Longident.Lident name) env)).val_type
  in
  let newty = Btype.newgenty in
  let int = Predef.type_int in
  Out_type.wrap_printing_env ~error:false env (fun () ->
      let poly, univar =
        match (find_type "r").type_kind with
        | Type_record ([{ ld_type; _ }], _, _) -> (
          match Types.get_desc ld_type with
          | Tpoly (_, [u]) -> ld_type, u
          | _ -> assert false)
        | _ -> assert false
      in
      let body =
        match Types.get_desc poly with Tpoly (b, _) -> b | _ -> assert false
      in
      let sort_var = { Jkind_types.Sort.name = Some "s" } in
      print_type "substitution" (newty (Tsubst (int, None)));
      print_type "nested quantifications" (newty (Tpoly (poly, [univar])));
      print_type "repr of a non-quantified type"
        (newty (Trepr (body, [sort_var])));
      print_type "repr with too many sort variables"
        (newty (Trepr (poly, [sort_var; sort_var])));
      print_type "repr of a value variable" (newty (Trepr (poly, [sort_var])));
      (match (find_type "r2").type_kind with
      | Type_record ([{ ld_type; _ }], _, _) ->
        print_type "repr of a variable of an abstract kind"
          (newty (Trepr (ld_type, [sort_var])))
      | _ -> assert false);
      print_type "repr of a non-variable"
        (newty (Trepr (newty (Tpoly (body, [int])), [sort_var])));
      let optional_not_option =
        match Types.get_desc (value_type "o") with
        | Tarrow (l, _, r, c) ->
          newty (Tarrow (l, newty (Tpoly (int, [])), r, c))
        | _ -> assert false
      in
      print_type "optional argument that is not an option" optional_not_option;
      (* Declarations whose parameters are not variables (a fresh [int], since
         naming the parameters names the type nodes). *)
      let int = newty (Tconstr (Predef.path_int, [], ref Types.Mnil)) in
      let id = Ident.create_local "d" in
      print_item "type with a non-variable parameter"
        (Out_type.tree_of_type_declaration id
           { (find_type "d") with type_params = [int] }
           Trec_not);
      List.iter
        (fun (item : Types.signature_item) ->
          match item with
          | Sig_typext (id, ext, es, _) ->
            print_item "extension with a non-variable parameter"
              (Out_type.tree_of_extension_constructor id
                 { ext with ext_type_params = [int] }
                 es)
          | Sig_class (id, cd, rs, _) ->
            print_item "class with a non-variable parameter"
              (Out_type.tree_of_class_declaration id
                 { cd with cty_params = [int] }
                 rs);
            let arrow l = Types.Cty_arrow (l, int, cd.cty_type) in
            let print_class name cty =
              Format.printf "%s: %a@." name
                (Format_doc.compat !Oprint.out_class_type)
                (Out_type.tree_of_class_type Type cty)
            in
            print_class "class with an optional non-option argument"
              (arrow (Optional "x"));
            Out_type.with_labels false (fun () ->
                print_class "class with a label, without labels"
                  (arrow (Labelled "y")))
          | Sig_module (id, pres, md, rs, vis, ment) ->
            let ellipsis =
              { Parsetree.attr_name = Location.mknoloc "...";
                attr_payload = PStr [];
                attr_loc = Location.none
              }
            in
            List.iter
              (print_item "module with an ellipsis attribute")
              (Out_type.tree_of_signature
                 [ Sig_module
                     ( id,
                       pres,
                       { md with md_attributes = [ellipsis] },
                       rs,
                       vis,
                       ment ) ])
          | _ -> ())
        sg;
      (* Value descriptions never have [Assume] annotations: signatures use
         [Check]. *)
      let v = snd (Env.find_value_by_name (Longident.Lident "v") env) in
      let assume ~strict ~never_returns_normally ~partial ~arity =
        print_item "assume"
          (Out_type.tree_of_value_description (Ident.create_local "v")
             { v with
               val_zero_alloc =
                 Zero_alloc.create_const
                   (Assume
                      { strict;
                        never_returns_normally;
                        never_raises = false;
                        arity;
                        partial;
                        loc = Location.none
                      })
             })
      in
      assume ~strict:false ~never_returns_normally:false ~partial:false ~arity:1;
      assume ~strict:true ~never_returns_normally:true ~partial:true ~arity:2)

(* With -short-paths, types are compared after normalizing their paths. *)
let () =
  let _, env =
    typecheck "type ('a, 'b) v = 'b\ntype ('a, 'b, 'c) s = ('c, 'a) v\ntype x"
  in
  let path name = fst (Env.find_type_by_name (Longident.Lident name) env) in
  let s args = Btype.newgenty (Tconstr (path "s", args, ref Types.Mnil)) in
  let int = Predef.type_int and string = Predef.type_string in
  Clflags.real_paths := false;
  Out_type.wrap_printing_env ~error:false env (fun () ->
      Format.printf "same path, dropped parameters: %b@."
        (Out_type.same_path (s [int; string; int]) (s [int; int; string]));
      print_type "extension constructor type under -short-paths"
        (Btype.newgenty
           (Tconstr (Pextra_ty (path "x", Pext_ty), [], ref Types.Mnil))));
  Clflags.real_paths := true
