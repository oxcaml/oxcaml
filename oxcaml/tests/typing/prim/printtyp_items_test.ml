(* [Printtyp]'s printers of signature items, which tools use but the compiler
   doesn't: each prints the item as it would appear in a signature. And
   [Printtyp.string_of_label], which the compiler only uses on labels. *)

let src =
  {|
type t = A | B of int
type ext = ..
type ext += C of t
external f : int -> int = "f"
module type S = sig type u end
|}

let () =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, sg, _, _, _, _ = Typemod.type_structure (Lazy.force Env.initial) str in
  let print label pp x = Format.printf "%s: @[%a@]@." label pp x in
  List.iter
    (fun (item : Types.signature_item) ->
      match item with
      | Sig_type (id, decl, _, _) ->
        print "type_declaration" (Printtyp.type_declaration id) decl;
        print "string_of_path" Format.pp_print_string
          (Printtyp.string_of_path (Pident id))
      | Sig_typext (id, ext, _, _) ->
        print "extension_constructor" (Printtyp.extension_constructor id) ext
      | Sig_value (id, vd, _) ->
        print "value_description" (Printtyp.value_description id) vd
      | Sig_modtype (id, mtd, _) ->
        print "modtype_declaration" (Printtyp.modtype_declaration id) mtd
      | _ -> ())
    sg;
  print "signature" Printtyp.signature sg

let () =
  List.iter
    (fun l ->
      Printf.printf "string_of_label: %S\n" (Printtyp.string_of_label l))
    Types.[Nolabel; Labelled "l"; Optional "o"; Position "p"]

(* [Printtyp.modality] prints a modality on an axis, or what [id] prints for the
   identity modality (by default, nothing). *)
let () =
  let ax : _ Mode.Modality.Axis.t = Comonadic Portability in
  let pr name ?id m =
    Format.printf "modality, %s: [%a]@." name (Printtyp.modality ?id ax)
      (Mode.Modality.Comonadic.Atom.Meet_const m)
  in
  pr "portable" Mode.Portability.Const.Portable;
  pr "identity" Mode.Portability.Const.Nonportable;
  pr "identity with id" Mode.Portability.Const.Nonportable ~id:(fun ppf () ->
      Format.pp_print_string ppf "id")
