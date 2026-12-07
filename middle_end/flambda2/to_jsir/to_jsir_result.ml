(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

open! Jsoo_imports.Import

(** Blocks with the continuation potentially not yet defined.

    For efficiency reasons, [body] will be inserted head-first, so the
    instructions are in reverse. [end_block_with_last_exn] will therefore
    reverse this before archiving. *)
type partial_block =
  { params : Jsir.Var.t list;
    body : Jsir.instr list;
    addr : Jsir.Addr.t
  }

type t =
  { complete_blocks : Jsir.block Jsir.Addr.Map.t;
    current_blocks : partial_block list;
    next_addr : Jsir.Addr.t;
    reserved_addrs : Jsir.Addr.Set.t;
    imported_compilation_units : Compilation_unit.Set.t;
    entry_prelude : Jsir.instr list;
        (** Instructions to put at the start of the entry block, in reverse
            order. Used for the fetching of external symbols. *)
    external_symbols : Jsir.Var.t Symbol.Map.t;
        (** The variables bound in [entry_prelude] to symbols from other
            compilation units. *)
    symbol_exports : (Symbol.t * Jsir.Var.t) list;
        (** The symbols of this unit that other compilation units may refer to,
            with the variables holding their values (before the resolution of
            [var_aliases]), most recent first. *)
    codes : code Code_id.Map.t;
        (** Code variables declared so far; external ones are bound to
            [External_code] in [entry_prelude]. *)
    undefined_codes : Code_id.Set.t;
        (** Code IDs of this unit declared in [codes] but not yet defined. *)
    exported_codes : Code_id.Set.t;
    invalid_codes : ((int * int) * Jsir.Var.t) list;
        (** Code variables for code that fails when called, bound in
            [entry_prelude], by arity and number of results (see
            [invalid_code_var]). *)
    var_aliases : Jsir.Var.t Jsir.Var.Map.t;
        (** A mapping of variables created ahead of their definition to their
            materialised variables. *)
    call_events : call_events option;
        (** The events to put around the calls added by [add_call_exn], set by
            [with_debuginfo_exn]. *)
    reachable_names : Name_occurrences.t
        (** The names of this unit that other compilation units may refer to.
            Only these symbols need to be in the global symbol table. *)
  }

and call_events =
  { start : Parse_info.t;
    end_ : Parse_info.t option
  }

and code =
  { code_var : Jsir.Var.t;
    arity : int;
    results : int;
    loc : Parse_info.t option
  }

let create ~reachable_names =
  { complete_blocks = Jsir.Addr.Map.empty;
    current_blocks = [];
    next_addr = Jsir.Addr.zero;
    reserved_addrs = Jsir.Addr.Set.empty;
    imported_compilation_units = Compilation_unit.Set.empty;
    entry_prelude = [];
    external_symbols = Symbol.Map.empty;
    symbol_exports = [];
    codes = Code_id.Map.empty;
    undefined_codes = Code_id.Set.empty;
    exported_codes = Code_id.Set.empty;
    invalid_codes = [];
    var_aliases = Jsir.Var.Map.empty;
    call_events = None;
    reachable_names
  }

let map_top_current_block_exn t ~f =
  let top_current_block, rest_current_blocks =
    match t.current_blocks with
    | [] -> Misc.fatal_error "To_jsir_result: expected nonempty current_blocks"
    | hd :: tl -> hd, tl
  in
  let top_current_block =
    { top_current_block with body = f top_current_block.body }
  in
  { t with current_blocks = top_current_block :: rest_current_blocks }

let add_instr_exn t instr =
  map_top_current_block_exn t ~f:(fun body -> instr :: body)

(* An event supersedes an event immediately preceding it, so that there are
   never two consecutive events (which JSOO rejects). *)
let push_event parse_info (body : Jsir.instr list) : Jsir.instr list =
  match body with
  | Event _ :: body -> Event parse_info :: body
  | (Let _ | Assign _ | Set_field _ | Offset_ref _ | Array_set _ | Let_multi _)
    :: _
  | [] ->
    Event parse_info :: body

let inlined_frames dbg ~file =
  if not !Clflags.jsir_inlined_frames
  then ""
  else
    match List.rev (Debuginfo.to_items dbg) with
    | [] | [_] -> ""
    | _ :: call_sites ->
      String.concat ""
        (List.map
           (fun (call_site : Debuginfo.item) ->
             Printf.sprintf "<-%s:%d:%d" (file call_site) call_site.dinfo_line
               call_site.dinfo_char_start)
           call_sites)

(* The locations of a unit repeat a few file names, which are only stored once
   in its JSIR file if they are physically equal. *)
let shared_file_names : (string, string) Hashtbl.t = Hashtbl.create 16

let share_file_name file =
  match Hashtbl.find_opt shared_file_names file with
  | Some file -> file
  | None ->
    Hashtbl.add shared_file_names file file;
    file

let parse_info_of_debuginfo dbg ~pos =
  if not (Flambda_features.debug ())
  then None
  else
    let loc = Debuginfo.to_location dbg in
    if Location.is_none loc
    then None
    else
      let (pos : Lexing.position) =
        match pos with `Start -> loc.loc_start | `End -> loc.loc_end
      in
      let name =
        share_file_name
          (pos.pos_fname
          ^ inlined_frames dbg ~file:(fun (item : Debuginfo.item) ->
              item.dinfo_file))
      in
      let src =
        Option.map
          (fun file ->
            share_file_name
              (file ^ inlined_frames dbg ~file:Debuginfo.item_file_path))
          (Debuginfo.to_file_path dbg)
      in
      Some { (Parse_info.t_of_pos { pos with pos_fname = name }) with src }

let add_event_at_exn t parse_info =
  map_top_current_block_exn t ~f:(push_event parse_info)

let add_event_exn t dbg ~pos =
  match parse_info_of_debuginfo dbg ~pos with
  | None -> t
  | Some parse_info -> add_event_at_exn t parse_info

let add_call_exn t instr =
  match t.call_events with
  | None -> add_instr_exn t instr
  | Some { start; end_ } ->
    map_top_current_block_exn t ~f:(fun body ->
        let body = instr :: push_event start body in
        match end_ with None -> body | Some end_ -> push_event end_ body)

let with_debuginfo_exn t dbg ~event_after ~f =
  let call_events =
    match parse_info_of_debuginfo dbg ~pos:`Start with
    | None -> None
    | Some start ->
      let end_ =
        if event_after then parse_info_of_debuginfo dbg ~pos:`End else None
      in
      Some { start; end_ }
  in
  let outer_call_events = t.call_events in
  let x, t = f { t with call_events } in
  x, { t with call_events = outer_call_events }

let new_block t ~params =
  let new_block = { params; body = []; addr = t.next_addr } in
  ( { t with
      current_blocks = new_block :: t.current_blocks;
      next_addr = Jsir.Addr.succ t.next_addr
    },
    t.next_addr )

let reserve_address t =
  ( { t with
      next_addr = Jsir.Addr.succ t.next_addr;
      reserved_addrs = Jsir.Addr.Set.add t.next_addr t.reserved_addrs
    },
    t.next_addr )

let new_block_with_addr_exn t ~params ~addr =
  if not (Jsir.Addr.Set.mem addr t.reserved_addrs)
  then
    Misc.fatal_errorf
      "To_jsir_result.new_block_with_addr_exn: expected provided address %d to \
       be reserved"
      addr;
  let new_block = { params; body = []; addr } in
  { t with
    current_blocks = new_block :: t.current_blocks;
    reserved_addrs = Jsir.Addr.Set.remove addr t.reserved_addrs
  }

let end_block_with_last_exn t last =
  let { params; body; addr }, rest_current_blocks =
    match t.current_blocks with
    | [] ->
      Misc.fatal_error
        "To_jsir_result.end_block_with_last_exn: expected nonempty \
         current_blocks"
    | hd :: tl -> hd, tl
  in
  let new_block : Jsir.block =
    { params; body = List.rev body; branch = last }
  in
  let complete_blocks = Jsir.Addr.Map.add addr new_block t.complete_blocks in
  { t with complete_blocks; current_blocks = rest_current_blocks }

let new_invalid_switch_block t =
  let t, addr = new_block t ~params:[] in
  let var = Jsir.Var.fresh () in
  let t =
    add_instr_exn t
      (Let (var, Prim (Extern ("caml_invalid_switch_arm", None), [])))
  in
  (* [caml_invalid_switch_arm] raises. We do not end the block with [Stop],
     which wasm_of_ocaml translates as returning unit, which is ill-typed in
     functions whose results it unboxes. *)
  let t = end_block_with_last_exn t (Raise (var, `Normal)) in
  t, addr

let get_public_method t ~obj ~field =
  let f = Jsir.Var.fresh () in
  (* As for [GETDYNMET] in bytecode: the runtimes take no method cache, and
     wasm_of_ocaml checks the number of arguments when linking. *)
  let t =
    add_instr_exn t
      (Let
         (f, Prim (Extern ("caml_get_public_method", None), [Pv obj; Pv field])))
  in
  t, f

let import_compilation_unit t compilation_unit =
  match Compilation_unit.equal compilation_unit Compilation_unit.predef_exn with
  | true ->
    (* We shouldn't add this to our linking information, because JSOO adds these
       to global data by default *)
    t
  | false ->
    { t with
      imported_compilation_units =
        Compilation_unit.Set.add compilation_unit t.imported_compilation_units
    }

let add_var_alias_exn t ~bound_var ~defining_var =
  if Jsir.Var.Map.mem bound_var t.var_aliases
  then
    Misc.fatal_errorf
      "JSIR variable %a is bound twice. This usually means that a function or \
       value slot appears in more than one set of closures, which the JSIR \
       translation does not support."
      Jsir.Var.print bound_var;
  { t with var_aliases = Jsir.Var.Map.add bound_var defining_var t.var_aliases }

type var_binding =
  { bound_var : Jsir.Var.t;
    defining_var : Jsir.Var.t
  }

let add_var_aliases_exn t bindings =
  List.fold_left
    (fun t { bound_var; defining_var } ->
      add_var_alias_exn t ~bound_var ~defining_var)
    t bindings

(* Follow the chain of aliases to find the variable that defines an alias. *)
let resolve_var_aliases var_aliases =
  let rec resolve ~visiting resolved var =
    match Jsir.Var.Map.find_opt var resolved with
    | Some defining_var -> resolved, defining_var
    | None -> (
      match Jsir.Var.Map.find_opt var var_aliases with
      | None -> resolved, var
      | Some defining_var ->
        if Jsir.Var.Set.mem var visiting
        then
          Misc.fatal_errorf "Cycle of JSIR variable aliases through %a"
            Jsir.Var.print var;
        let resolved, defining_var =
          resolve
            ~visiting:(Jsir.Var.Set.add var visiting)
            resolved defining_var
        in
        Jsir.Var.Map.add var defining_var resolved, defining_var)
  in
  Jsir.Var.Map.fold
    (fun var _ resolved ->
      resolve ~visiting:Jsir.Var.Set.empty resolved var |> fst)
    var_aliases Jsir.Var.Map.empty

let add_entry_prelude_instr t instr =
  { t with entry_prelude = instr :: t.entry_prelude }

let compilation_unit_name = Compilation_unit.full_path_as_string

let symbol_to_name_constants symbol : Jsir.constant * Jsir.constant =
  ( Symbol.compilation_unit symbol
    |> compilation_unit_name |> To_jsir_target.name_constant,
    Symbol.linkage_name_as_string symbol |> To_jsir_target.name_constant )

let symbol_is_for_compilation_unit symbol =
  let compilation_unit = Symbol.compilation_unit symbol in
  Symbol.equal (Symbol.for_compilation_unit compilation_unit) symbol

let register_symbol t ?loc symbol var =
  if symbol_is_for_compilation_unit symbol
  then
    (* We don't need to add this symbol to our symbol table, because it is
       registered with [caml_register_global] and fetched with [caml_get_global]
       instead (see [external_symbol_lookup]). The linker still needs to know
       which variable holds the module block. *)
    { t with symbol_exports = (symbol, var) :: t.symbol_exports }
  else if not (Name_occurrences.mem_symbol t.reachable_names symbol)
  then
    (* No other compilation unit can refer to this symbol, as it is not
       exported *)
    t
  else
    let compilation_unit_name, symbol_name = symbol_to_name_constants symbol in
    let t = { t with symbol_exports = (symbol, var) :: t.symbol_exports } in
    let t = match loc with None -> t | Some loc -> add_event_at_exn t loc in
    add_instr_exn t
      (Let
         ( Jsir.Var.fresh (),
           Prim
             ( Extern ("caml_register_symbol", None),
               [Pc compilation_unit_name; Pc symbol_name; Pv var] ) ))

let predef_exception_lookup symbol : Jsir.expr =
  let symbol_name = Symbol.linkage_name_as_string symbol in
  (* Chop off caml_exn_ *)
  let caml_exn_ = "caml_exn_" in
  if not (String.starts_with ~prefix:caml_exn_ symbol_name)
  then
    Misc.fatal_errorf
      "Predefined exception symbol %a doesn't start with \"caml_exn_\""
      Symbol.print symbol;
  let symbol_name =
    String.sub symbol_name (String.length caml_exn_)
      (String.length symbol_name - String.length caml_exn_)
  in
  (* js_of_ocaml registers these with [caml_register_global_predef] *)
  Prim
    ( Extern ("caml_get_global_predef", None),
      [Pc (To_jsir_target.name_constant symbol_name)] )

let external_symbol_lookup t symbol : t * Jsir.expr =
  match Symbol.is_predefined_exception symbol with
  | true -> t, predef_exception_lookup symbol
  | false -> (
    match symbol_is_for_compilation_unit symbol with
    | true ->
      let compilation_unit = Symbol.compilation_unit symbol in
      let t = import_compilation_unit t compilation_unit in
      let compilation_unit_name = compilation_unit_name compilation_unit in
      ( t,
        Prim
          ( Extern ("caml_get_global", None),
            [Pc (To_jsir_target.name_constant compilation_unit_name)] ) )
    | false ->
      (* The unit defining the symbol must be linked (and initialised) before
         this one, so record it as an import too. *)
      let t = import_compilation_unit t (Symbol.compilation_unit symbol) in
      let compilation_unit_name, symbol_name =
        symbol_to_name_constants symbol
      in
      ( t,
        Prim
          ( Extern ("caml_get_symbol", None),
            [Pc compilation_unit_name; Pc symbol_name] ) ))

(* Symbols from other compilation units are fetched once at the start of the
   entry block. *)
let external_symbol_var t symbol =
  match Symbol.Map.find_opt symbol t.external_symbols with
  | Some var -> t, var
  | None ->
    let t, expr = external_symbol_lookup t symbol in
    let var = Jsir.Var.fresh () in
    let t = add_entry_prelude_instr t (Let (var, expr)) in
    ( { t with external_symbols = Symbol.Map.add symbol var t.external_symbols },
      var )

let code_name code_id = Linkage_name.to_string (Code_id.linkage_name code_id)

let is_code_reachable t code_id =
  Name_occurrences.mem_code_id t.reachable_names code_id

let export_code t code_id =
  if
    Current_unit.is_current (Code_id.get_compilation_unit code_id)
    && is_code_reachable t code_id
  then { t with exported_codes = Code_id.Set.add code_id t.exported_codes }
  else t

let find_code t code_id = Code_id.Map.find_opt code_id t.codes

let declare_code t code_id ~arity ~results ~loc =
  if Code_id.Map.mem code_id t.codes
  then
    Misc.fatal_errorf "The code ID %a is already declared" Code_id.print code_id;
  let code_var = Jsir.Var.fresh () in
  let t =
    if Current_unit.is_current (Code_id.get_compilation_unit code_id)
    then { t with undefined_codes = Code_id.Set.add code_id t.undefined_codes }
    else
      let t =
        import_compilation_unit t (Code_id.get_compilation_unit code_id)
      in
      add_entry_prelude_instr t
        (Let
           (code_var, External_code { name = code_name code_id; arity; results }))
  in
  let code = { code_var; arity; results; loc } in
  { t with codes = Code_id.Map.add code_id code t.codes }, code

let define_code_exn t code_id =
  if not (Code_id.Set.mem code_id t.undefined_codes)
  then
    Misc.fatal_errorf
      "The code ID %a is defined twice, or is not declared, or is from another \
       compilation unit"
      Code_id.print code_id;
  { t with undefined_codes = Code_id.Set.remove code_id t.undefined_codes }

let bind_invalid_code t ~arity ~results =
  let params = List.init (arity + 1) (fun _ -> Jsir.Var.fresh ()) in
  let t, addr = new_block t ~params:[] in
  let exn = Jsir.Var.fresh () in
  let message =
    To_jsir_target.name_constant
      "call of the closure of a function that is never called indirectly"
  in
  let invalid : Jsir.expr =
    Prim (Extern ("caml_invalid_expr", None), [Pc message])
  in
  let t = add_instr_exn t (Let (exn, invalid)) in
  let t = end_block_with_last_exn t (Raise (exn, `Normal)) in
  let var = Jsir.Var.fresh () in
  let code : Jsir.expr =
    Code
      { params;
        cont = addr, [];
        hint = None;
        loc = None;
        export = None;
        results
      }
  in
  add_entry_prelude_instr t (Let (var, code)), var

let invalid_code_var t ~arity ~results =
  match List.assoc_opt (arity, results) t.invalid_codes with
  | Some var -> t, var
  | None ->
    let t, var = bind_invalid_code t ~arity ~results in
    { t with invalid_codes = ((arity, results), var) :: t.invalid_codes }, var

let exported_code_names ~codes ~exported_codes =
  Code_id.Set.fold
    (fun code_id export_names ->
      match Code_id.Map.find_opt code_id codes with
      | Some { code_var; arity = _; results = _; loc = _ } ->
        Jsir.Var.Map.add code_var (code_name code_id) export_names
      | None ->
        Misc.fatal_errorf "The exported code ID %a is not declared"
          Code_id.print code_id)
    exported_codes Jsir.Var.Map.empty

let set_code_export ~export_names (instr : Jsir.instr) : Jsir.instr =
  match instr with
  | Let (var, Code code) -> (
    match Jsir.Var.Map.find_opt var export_names with
    | Some _ as export -> Let (var, Code { code with export })
    | None -> instr)
  | Let
      ( _,
        ( Apply _ | Block _ | Field _ | Closure _ | Constant _ | Prim _
        | Special _ | External_code _ | Set_of_closures _
        | Project_function_slot _ | Project_value_slot _ | Apply_code _ ) )
  | Assign _ | Set_field _ | Offset_ref _ | Array_set _ | Event _ | Let_multi _
    ->
    instr

(* Patch [export] on [Code] instructions once the full unit has been translated
   and [exported_codes] is complete. *)
let export_codes (program : Jsir.program) ~codes ~exported_codes =
  if Code_id.Set.is_empty exported_codes
  then program
  else
    let export_names = exported_code_names ~codes ~exported_codes in
    let blocks =
      Jsir.Addr.Map.map
        (fun (block : Jsir.block) ->
          { block with
            body = List.map (set_code_export ~export_names) block.body
          })
        program.blocks
    in
    { program with blocks }

type program =
  { program : Jsir.program;
    imported_compilation_units : Compilation_unit.Set.t;
    symbol_imports : (Jsir.Var.t * Symbol.t) list;
    symbol_exports : (Symbol.t * Jsir.Var.t) list
  }

let to_program_exn
    { complete_blocks;
      current_blocks;
      next_addr = _;
      reserved_addrs;
      imported_compilation_units;
      entry_prelude;
      external_symbols;
      symbol_exports;
      codes;
      undefined_codes;
      exported_codes;
      invalid_codes = _;
      var_aliases;
      call_events = _;
      reachable_names = _
    } =
  if List.length current_blocks <> 0
  then
    Misc.fatal_errorf
      "To_jsir_result.to_program_exn: expected current_blocks to be empty, \
       instead found %d"
      (List.length current_blocks);
  if not (Jsir.Addr.Set.is_empty reserved_addrs)
  then
    Misc.fatal_error
      "To_jsir_result.to_program_exn: expected all reserved addresses to be \
       used";
  if not (Code_id.Set.is_empty undefined_codes)
  then
    Misc.fatal_errorf
      "To_jsir_result.to_program_exn: the code IDs %a are used but not defined"
      Code_id.Set.print undefined_codes;
  let complete_blocks =
    match entry_prelude with
    | [] -> complete_blocks
    | _ :: _ ->
      let entry_block = Jsir.Addr.Map.find Jsir.Addr.zero complete_blocks in
      let body = List.rev_append entry_prelude entry_block.body in
      Jsir.Addr.Map.add Jsir.Addr.zero { entry_block with body } complete_blocks
  in
  let free_pc = (Jsir.Addr.Map.max_binding complete_blocks |> fst) + 1 in
  let program =
    { Jsir.start = Jsir.Addr.zero; blocks = complete_blocks; free_pc }
  in
  let resolve = Jsir_subst.from_map (resolve_var_aliases var_aliases) in
  let program = Jsir_subst.Excluding_Binders.program resolve program in
  let program = export_codes program ~codes ~exported_codes in
  (* Predefined exceptions come from the runtime, not from a unit that could be
     linked. *)
  let symbol_imports =
    Symbol.Map.fold
      (fun symbol var imports ->
        if Symbol.is_predefined_exception symbol
        then imports
        else (var, symbol) :: imports)
      external_symbols []
  in
  let symbol_exports =
    List.rev_map (fun (symbol, var) -> symbol, resolve var) symbol_exports
  in
  { program; imported_compilation_units; symbol_imports; symbol_exports }
