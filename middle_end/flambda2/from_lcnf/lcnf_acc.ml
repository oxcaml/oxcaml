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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

module String_map = Misc.Stdlib.String.Map
module String_set = Misc.Stdlib.String.Set

type t =
  { compilation_unit : Compilation_unit.t;
    erased_ids : Lcnf_globals.function_identifiers;
    mutable erased_used : bool;
    mutable strings : Symbol.t String_map.t;
        (* The symbols of the string literals, by contents. *)
    mutable string_count : int;
    mutable code_ids : Code_id.Set.t;
    mutable runtime_used : bool;
    mutable unsupported : (Location.t option * string) list;
        (* Most recent first, without duplicate reasons. *)
    mutable unsupported_set : String_set.t
  }

let create compilation_unit =
  let name = "lean_erased" in
  { compilation_unit;
    erased_ids =
      Lcnf_globals.create_function_identifiers
        ~code_id:
          (Code_id.create ~name ~slot_stamp:None ~debug:Debuginfo.none
             compilation_unit)
        ~function_slot:
          (Function_slot.create compilation_unit ~name
             ~size:
               (Function_slot.size_from_arity ~num_complex_params:1
                  ~is_tupled:false))
        ~closure_symbol:(Lcnf_names.erased_symbol compilation_unit);
    erased_used = false;
    strings = String_map.empty;
    string_count = 0;
    code_ids = Code_id.Set.empty;
    runtime_used = false;
    unsupported = [];
    unsupported_set = String_set.empty
  }

let erased t =
  t.erased_used <- true;
  Simple.symbol (Lcnf_globals.closure_symbol t.erased_ids)

let erased_used t = t.erased_used

let erased_ids t = t.erased_ids

let string_symbol t contents =
  match String_map.find_opt contents t.strings with
  | Some symbol -> symbol
  | None ->
    let symbol = Lcnf_names.string_symbol t.compilation_unit t.string_count in
    t.string_count <- t.string_count + 1;
    t.strings <- String_map.add contents symbol t.strings;
    symbol

let strings t = String_map.bindings t.strings

let record_code t code_id = t.code_ids <- Code_id.Set.add code_id t.code_ids

let code_slot_offsets t =
  Code_id.Set.fold
    (fun code_id offsets -> Code_id.Map.add code_id Slot_offsets.empty offsets)
    t.code_ids Code_id.Map.empty

let record_runtime_use t = t.runtime_used <- true

let runtime_used t = t.runtime_used

let record_unsupported t ~loc reason =
  if not (String_set.mem reason t.unsupported_set)
  then (
    t.unsupported_set <- String_set.add reason t.unsupported_set;
    t.unsupported <- (loc, reason) :: t.unsupported)

let unsupported t = List.rev t.unsupported

(* Lean only compiles a module if everything that its code refers to has code or
   is an external function. A declaration without code is therefore treated as
   an error, like the other problems. *)
let report_problems t ~stub_missing_externs (program : Lcnf.t) =
  let missing =
    List.map
      (fun name ->
        None, Lcnf.Name.display name ^ ", for which Lean provided no code")
      program.missing
  in
  match missing @ unsupported t with
  | [] -> ()
  | _ :: _ as problems ->
    let in_file = Location.in_file program.file in
    if stub_missing_externs
    then
      List.iter
        (fun (loc, reason) ->
          Location.prerr_warning
            (Option.value loc ~default:in_file)
            (Warnings.Lean_unsupported
               (Printf.sprintf
                  "Lean module %s: unsupported; the program fails if it \
                   reaches this code: %s"
                  program.module_name reason)))
        problems
    else
      Lcnf_error.error ~loc:in_file
        (Unsupported_code
           { module_name = program.module_name;
             reasons = List.map snd problems
           })
