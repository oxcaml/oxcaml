(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2016 OCamlPro SAS                                    *)
(*   Copyright 2014--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-9-30-40-41-42"]

module CU = Compilation_unit

type t = {
  compilation_unit : Compilation_unit.Found.t;
  linkage_name : Linkage_name.t;
  hash : int;
}

include Identifiable.Make (struct
  type nonrec t = t

  let compare t1 t2 =
    if t1 == t2 then 0
    else
      let c = compare t1.hash t2.hash in
      if c <> 0 then c
      else
        (* Linkage names are unique across a whole project, so just comparing
           those is sufficient. *)
        Linkage_name.compare t1.linkage_name t2.linkage_name

  let equal t1 t2 = compare t1 t2 = 0
  let output chan t = Linkage_name.output chan t.linkage_name
  let hash { hash; } = hash

  (* CR mshinwell: maybe print all fields *)
  let print ppf t = Linkage_name.print ppf t.linkage_name
end)

let caml_symbol_prefix = "caml"

(* NB OCaml 5.4 uses [.] as a separator only on Linux and uses $ on other
      systems. The mangling convention in OxCaml has not yet been changed
      to match *)
let upstream_symbol_separator =
  match Config.ccomp_type with
  | "msvc" -> '$' (* MASM does not allow for dots in symbol names *)
  | _ -> '.'

let separator () =
  (* CR Keryan : There are some hardcoded symbols expecting OCaml 4
     separators *)
  if false then
    Printf.sprintf "%c" upstream_symbol_separator
  else
    "__"

let pack_separator = separator
let member_separator = separator

let linkage_name t = t.linkage_name

let linkage_name_for_ocamlobjinfo t =
  (* For legacy compatibility, even though displaying "Foo.Bar" is nicer
     than "Foo__Bar" *)
  let linkage_name = linkage_name t |> Linkage_name.to_string in
  assert (Misc.Stdlib.String.begins_with linkage_name
            ~prefix:caml_symbol_prefix);
  let prefix_len = String.length caml_symbol_prefix in
  String.sub linkage_name prefix_len (String.length linkage_name - prefix_len)

let compilation_unit t = CU.Found.unit t.compilation_unit

let found_compilation_unit t = t.compilation_unit

let with_found_compilation_unit t compilation_unit =
  { t with compilation_unit }

let linkage_name_for_compilation_unit comp_unit =
  caml_symbol_prefix ^ CU.mangle_for_linkage_name ~pack_separator comp_unit
  |> Linkage_name.of_string

let create compilation_unit linkage_name =
  { compilation_unit = CU.Found.without_cmx_path compilation_unit;
    linkage_name;
    hash = Hashtbl.hash linkage_name;
  }

let for_predef_ident id =
  assert (Ident.is_predef id);
  let linkage_name = "caml_exn_" ^ Ident.name id |> Linkage_name.of_string in
  create CU.predef_exn linkage_name

let unsafe_create compilation_unit linkage_name =
  create compilation_unit linkage_name

let for_name compilation_unit name =
  let prefix =
    linkage_name_for_compilation_unit compilation_unit |> Linkage_name.to_string
  in
  let linkage_name =
    prefix ^ (member_separator ()) ^ name |> Linkage_name.of_string
  in
  create compilation_unit linkage_name

let for_structured_mangling_path ~compilation_unit ~path =
  let name = Structured_mangling.mangle_ident compilation_unit path in
  let linkage_name = Linkage_name.of_string name in
  create compilation_unit linkage_name

let for_compilation_unit compilation_unit =
  create compilation_unit (linkage_name_for_compilation_unit compilation_unit)

let is_predef_exn t =
  CU.equal (compilation_unit t) CU.predef_exn

let strip_prefix prefix name =
  if not (String.starts_with ~prefix name) then None
  else
    Some (
      String.sub name
        (String.length prefix)
        (String.length name - String.length prefix))

let as_compilation_unit_and_name ({ linkage_name; _ } as t) =
  let compilation_unit = compilation_unit t in
  let name = Linkage_name.to_string linkage_name in
  if CU.equal compilation_unit CU.predef_exn
  then
    match strip_prefix "caml_exn_" name with
    | None -> None
    | Some name -> Some (CU.predef_exn, name)
  else
    let cunit_linkage_name =
      linkage_name_for_compilation_unit compilation_unit
    in
    if Linkage_name.equal cunit_linkage_name linkage_name
    then None
    else
      match
        strip_prefix
          (Linkage_name.to_string cunit_linkage_name ^ member_separator ())
          name
      with
      | None -> None
      | Some name -> Some (compilation_unit, name)
