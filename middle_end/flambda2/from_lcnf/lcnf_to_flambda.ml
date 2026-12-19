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

module L = Lcnf
module G = Lcnf_globals
module E = Lcnf_env
module B = Lcnf_build
module K = Flambda_kind
module RE = Flambda2_simplify.Rebuilt_expr

type result =
  { unit : Flambda_unit.t;
    code_slot_offsets : Slot_offsets.t Code_id.Map.t;
    module_block_size : int;
    exported_symbols : Symbol.t list;
    required_globals : Compilation_unit.t list
  }

let check_unit_name compilation_unit (program : L.t) =
  let expected = Lcnf_names.unit_name_of_module program.module_name in
  let actual = Compilation_unit.name_as_string compilation_unit in
  if not (String.equal expected actual)
  then
    L.error
      "This file holds the Lean module %s, which must be compiled as the unit \
       %s (%s.cmx), not %s"
      program.module_name expected expected actual

let convert ~machine_width ~compilation_unit (program : L.t) : result =
  L.report_errors ~file:program.file @@ fun () ->
  check_unit_name compilation_unit program;
  Lcnf_runtime.check_is_available ();
  let t = G.create ~machine_width ~compilation_unit program in
  let return_continuation =
    Continuation.create ~sort:Toplevel_return ~name:"ret" ()
  in
  let exn_handler = Continuation.create ~name:"exn" () in
  let toplevel_my_alloc_region =
    Variable.create "toplevel_alloc_region" K.region
  in
  (* Nothing returns to the return continuation of this environment, since
     [Lcnf_unit] creates a separate return continuation for the code of each
     constant. *)
  let env =
    E.create ~return_continuation ~return_ty:Tobject ~exn_handler
      ~alloc_region:toplevel_my_alloc_region ~recursive_group:None ~decl:None
      ~dbg:Debuginfo.none
  in
  let module_symbol =
    Flambda2_import.Symbol.for_compilation_unit compilation_unit
    |> Symbol.create_wrapped
  in
  let translated =
    Lcnf_unit.create t env program ~module_symbol ~return_continuation
      ~function_code:(Lcnf_expr.function_code t) ~code:(Lcnf_expr.code t)
      ~erased_code:(fun () -> Lcnf_expr.erased_code t)
  in
  Lcnf_unit.report_problems t program;
  let unit =
    Flambda_unit.create ~return_continuation ~exn_continuation:exn_handler
      ~toplevel_my_alloc_region
      ~body:(RE.to_expr (Lcnf_unit.body translated) B.are_rebuilding)
      ~module_symbol
  in
  { unit;
    code_slot_offsets = Lcnf_unit.code_slot_offsets t;
    module_block_size = Lcnf_unit.module_block_size translated;
    exported_symbols = Lcnf_unit.exported_symbols translated;
    required_globals = Lcnf_unit.required_globals t
  }

let unit result = result.unit

let code_slot_offsets result = result.code_slot_offsets

let module_block_size result = result.module_block_size

let exported_symbols result = result.exported_symbols

let required_globals result = result.required_globals
