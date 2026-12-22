(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

type error =
  | Runtime_not_found
  | Interface_of_import_not_found of string
  | Import_is_not_a_unit of string

exception Error of Location.t * error

let error ~source_file error =
  raise (Error (Location.in_file source_file, error))

let runtime = "Lean_runtime"

let runtime_field ~source_file =
  let env = Lazy.force Env.initial in
  (match Env.find_module_by_name_lazy (Lident runtime) env with
  | exception Not_found -> error ~source_file Runtime_not_found
  | (_ : Path.t * Subst.Lazy.module_declaration) -> ());
  fun name ->
    let lid : Longident.t =
      Ldot (Location.mknoloc (Longident.Lident runtime), Location.mknoloc name)
    in
    match Env.find_value_by_name lid env with
    | exception Not_found -> None
    | ( _,
        {
          val_kind =
            Val_prim _ | Val_mut _ | Val_ivar _ | Val_self _ | Val_anc _;
          _;
        } ) ->
        None
    | path, { val_kind = Val_reg _; _ } -> (
        match Env.find_value_address ~loc:Location.none path env with
        | Adot (Aunit _, _, field) -> Some field
        | Adot ((Alocal _ | Adot _), _, _) | Aunit _ | Alocal _ -> None)

let imported_unit ~source_file ~importer name =
  if not (Compilation_unit.is_packed importer) then
    Compilation_unit.create Compilation_unit.Prefix.empty
      (Compilation_unit.Name.of_string name)
  else
    (* The module may refer to a unit that it does not import, through code
       that Lean inlined from another module. The interface of the unit is
       therefore also looked up in the directories of -H, which are searched
       for a name bound with [Env.bind_unit]. *)
    let env =
      Env.bind_unit name
        (Compilation_unit.Name.of_string name)
        (Lazy.force Env.initial)
    in
    match Env.find_module_by_name_lazy (Lident name) env with
    | exception Not_found ->
        error ~source_file (Interface_of_import_not_found name)
    | path, (_ : Subst.Lazy.module_declaration) -> (
        match Env.find_module_address ~loc:Location.none path env with
        | Aunit (unit, _) -> unit
        | Alocal _ | Adot _ -> error ~source_file (Import_is_not_a_unit name))

let report_error ppf error =
  let open Format_doc in
  match error with
  | Runtime_not_found ->
      fprintf ppf
        "Cannot find the Lean runtime (lean_runtime.cmi): add -I \
         +lean_runtime, or reinstall the runtime of this compiler"
  | Interface_of_import_not_found name ->
      fprintf ppf
        "Cannot find the interface of the imported unit %s (%s.cmi), which \
         records whether the unit is in a pack"
        name name
  | Import_is_not_a_unit name ->
      fprintf ppf "The imported unit %s is not a compilation unit" name

let () =
  Location.register_error_of_exn (function
    | Error (loc, error) ->
        Some (Location.error_of_printer ~loc report_error error)
    | _ -> None)
