(* Helpers shared by the jkind unit tests. *)

(* Link the printers that [Jkind] calls through references. *)
let () = ignore Printtyp.type_expr

(* Type-check [src], returning the extended environment. *)
let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  env

(* The kind of the annotation [annot] on a type variable, in [env]. *)
let annot env annot : Types.jkind_lr =
  let lexbuf = Lexing.from_string ("type t : " ^ annot) in
  match Parse.implementation lexbuf with
  | [{ pstr_desc = Pstr_type (_, [decl]); _ }] ->
    Jkind.of_annotation ~context:(Type_variable "a") env
      (Option.get decl.ptype_jkind_annotation)
  | _ -> assert false

(* A context that knows no types. *)
let context : Jkind.jkind_context =
  { jkind_of_type = (fun _ -> None);
    is_abstract = (fun _ -> false);
    lookup_type = (fun _ -> None)
  }

let type_equal = Types.eq_type

(* Print on one line. *)
let to_string pp x =
  let b = Buffer.create 80 in
  let ppf = Format.formatter_of_buffer b in
  Format.pp_set_margin ppf 1000;
  Format.fprintf ppf "%a@?" (Format_doc.compat pp) x;
  (* Some printers break lines regardless of the margin. *)
  String.map (function '\n' -> ' ' | c -> c) (Buffer.contents b)

(* Print as an error message would be: in a vertical box, with a margin of
   78. *)
let to_lines pp x =
  let b = Buffer.create 80 in
  let ppf = Format.formatter_of_buffer b in
  Format.pp_set_margin ppf 78;
  Format.fprintf ppf "@[<v>%a@]@?" (Format_doc.compat pp) x;
  Buffer.contents b

let format env jk = to_string (Jkind.format env) jk

let report env v = to_lines (Jkind.Violation.report_with_name ~name:"t" env) v

let result f = function Ok x -> f x | Error () -> "error"

let option f = function Some x -> f x | None -> "none"

let section name = Printf.printf "== %s\n" name
