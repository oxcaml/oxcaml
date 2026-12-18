(**********************************************************************************
 *                             MIT License                                        *
 *                                                                                *
 *                                                                                *
 * Copyright (c) 2014-2022 Jane Street Group LLC                                  *
 *                                                                                *
 * Permission is hereby granted, free of charge, to any person obtaining a copy   *
 * of this software and associated documentation files (the "Software"), to deal  *
 * in the Software without restriction, including without limitation the rights   *
 * to use, copy, modify, merge, publish, distribute, sublicense, and/or sell      *
 * copies of the Software, and to permit persons to whom the Software is          *
 * furnished to do so, subject to the following conditions:                       *
 *                                                                                *
 * The above copyright notice and this permission notice shall be included in all *
 * copies or substantial portions of the Software.                                *
 *                                                                                *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR     *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,       *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE    *
 * AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER         *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,  *
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE  *
 * SOFTWARE.                                                                      *
 *                                                                                *
 **********************************************************************************)

[@@@ocaml.warning "+a-4-30-40-41-42"]

open! Int_replace_polymorphic_compare

type dwarf_section =
  | Debug_info
  | Debug_abbrev
  | Debug_aranges
  | Debug_addr
  | Debug_loc
  | Debug_ranges
  | Debug_loclists
  | Debug_rnglists
  | Debug_str
  | Debug_line

type t =
  | DWARF of dwarf_section
  | Data
  | Read_only_data
  | Eight_byte_literals
  | Sixteen_byte_literals
  | Thirtytwo_byte_literals
  | Sixtyfour_byte_literals
  | Jump_tables
  | Text
  | Function_text of string
  | Stapsdt_base
  | Stapsdt_note
  | Probes
  | Note_ocaml_eh
  | Note_gnu_stack
  | Debuginfo_strings
  | Trace_pc_guards
  | Trace_pc_guard_gate
  | Trace_pc_guard_constructor
  | Trace_pc_guard_init_array
  | Frametable_index_entry of
      { code : Asm_symbol.t;
        unit : Compilation_unit.t
      }
  | Frametable_piece of { code : Asm_symbol.t }
  | Custom of
      { names : string list;
        flags : string option;
        args : string list;
        is_delayed : bool
      }

let dwarf_sections_in_order () =
  let sections =
    [ DWARF Debug_info;
      DWARF Debug_abbrev;
      DWARF Debug_aranges;
      DWARF Debug_str;
      DWARF Debug_line ]
  in
  let dwarf_version_dependent_sections =
    match !Dwarf_flags.gdwarf_version with
    | Four -> [DWARF Debug_loc; DWARF Debug_ranges]
    | Five -> [DWARF Debug_addr; DWARF Debug_loclists; DWARF Debug_rnglists]
  in
  sections @ dwarf_version_dependent_sections

let is_delayed = function
  (* Only .debug_line and .debug_frames are delayed. All other sections should
     be emitted directly. See PR #1719. *)
  | DWARF Debug_line -> true
  | DWARF
      ( Debug_info | Debug_abbrev | Debug_aranges | Debug_str | Debug_loclists
      | Debug_rnglists | Debug_addr | Debug_loc | Debug_ranges )
  | Data | Read_only_data | Eight_byte_literals | Sixteen_byte_literals
  | Thirtytwo_byte_literals | Sixtyfour_byte_literals | Jump_tables | Text
  | Function_text _ | Stapsdt_base | Stapsdt_note | Probes | Note_ocaml_eh
  | Note_gnu_stack | Debuginfo_strings | Trace_pc_guards | Trace_pc_guard_gate
  | Trace_pc_guard_constructor | Trace_pc_guard_init_array
  | Frametable_index_entry _ | Frametable_piece _ ->
    false
  | Custom { is_delayed; _ } -> is_delayed

let print ppf t =
  let str =
    match t with
    | DWARF Debug_info -> "(DWARF Debug_info)"
    | DWARF Debug_abbrev -> "(DWARF Debug_abbrev)"
    | DWARF Debug_aranges -> "(DWARF Debug_aranges)"
    | DWARF Debug_addr -> "(DWARF Debug_addr)"
    | DWARF Debug_loc -> "(DWARF Debug_loc)"
    | DWARF Debug_ranges -> "(DWARF Debug_ranges)"
    | DWARF Debug_loclists -> "(DWARF Debug_loclists)"
    | DWARF Debug_rnglists -> "(DWARF Debug_rnglists)"
    | DWARF Debug_str -> "(DWARF Debug_str)"
    | DWARF Debug_line -> "(DWARF Debug_line)"
    | Data -> "Data"
    | Read_only_data -> "Read_only_data"
    | Eight_byte_literals -> "Eight_byte_literals"
    | Sixteen_byte_literals -> "Sixteen_byte_literals"
    | Thirtytwo_byte_literals -> "Thirtytwo_byte_literals"
    | Sixtyfour_byte_literals -> "Sixtyfour_byte_literals"
    | Jump_tables -> "Jump_tables"
    | Text -> "Text"
    | Function_text name -> Printf.sprintf "(Function_text %s)" name
    | Stapsdt_base -> "Stapsdt_base"
    | Stapsdt_note -> "Stapsdt_note"
    | Probes -> "Probes"
    | Note_ocaml_eh -> "Note_ocaml_eh"
    | Note_gnu_stack -> "Note_gnu_stack"
    | Debuginfo_strings -> "Debuginfo_strings"
    | Trace_pc_guards -> "Trace_pc_guards"
    | Trace_pc_guard_constructor -> "Trace_pc_guard_constructor"
    | Trace_pc_guard_init_array -> "Trace_pc_guard_init_array"
    | Trace_pc_guard_gate -> "Trace_pc_guard_gate"
    | Frametable_index_entry { code; unit } ->
      Printf.sprintf "(Frametable_index_entry %s in %s)"
        (Asm_symbol.encode code)
        (Compilation_unit.full_path_as_string unit)
    | Frametable_piece { code } ->
      Printf.sprintf "(Frametable_piece %s)" (Asm_symbol.encode code)
    | Custom { names; _ } ->
      Printf.sprintf "(Custom %s)" (String.concat " " names)
  in
  Format.pp_print_string ppf str

let compare t1 t2 =
  match t1, t2 with
  | ( Frametable_index_entry { code = code1; unit = unit1 },
      Frametable_index_entry { code = code2; unit = unit2 } ) ->
    let c = Asm_symbol.compare code1 code2 in
    if c <> 0 then c else Compilation_unit.compare unit1 unit2
  | Frametable_piece { code = code1 }, Frametable_piece { code = code2 } ->
    Asm_symbol.compare code1 code2
  | ( ( Frametable_index_entry _ | Frametable_piece _ | DWARF _ | Data
      | Read_only_data | Eight_byte_literals | Sixteen_byte_literals
      | Thirtytwo_byte_literals | Sixtyfour_byte_literals | Jump_tables | Text
      | Function_text _ | Stapsdt_base | Stapsdt_note | Probes | Note_ocaml_eh
      | Note_gnu_stack | Debuginfo_strings | Trace_pc_guards
      | Trace_pc_guard_gate | Trace_pc_guard_constructor
      | Trace_pc_guard_init_array | Custom _ ),
      _ ) ->
    Stdlib.compare t1 t2

let equal t1 t2 = compare t1 t2 = 0

let hash t =
  match t with
  | Frametable_index_entry { code; unit } ->
    Hashtbl.hash (Asm_symbol.hash code, Compilation_unit.hash unit)
  | Frametable_piece { code } -> Asm_symbol.hash code
  | DWARF _ | Data | Read_only_data | Eight_byte_literals
  | Sixteen_byte_literals | Thirtytwo_byte_literals | Sixtyfour_byte_literals
  | Jump_tables | Text | Function_text _ | Stapsdt_base | Stapsdt_note | Probes
  | Note_ocaml_eh | Note_gnu_stack | Debuginfo_strings | Trace_pc_guards
  | Trace_pc_guard_gate | Trace_pc_guard_constructor | Trace_pc_guard_init_array
  | Custom _ ->
    Hashtbl.hash t

module Tbl = Hashtbl.Make (struct
  type nonrec t = t

  let equal = equal

  let hash = hash
end)

let section_is_text = function
  | Text | Function_text _ | Trace_pc_guard_constructor -> true
  | Data | Read_only_data | Eight_byte_literals | Sixteen_byte_literals
  | Thirtytwo_byte_literals | Sixtyfour_byte_literals | Jump_tables | DWARF _
  | Stapsdt_base | Stapsdt_note | Probes | Note_ocaml_eh | Note_gnu_stack
  | Debuginfo_strings | Trace_pc_guards | Trace_pc_guard_gate
  | Trace_pc_guard_init_array | Frametable_index_entry _ | Frametable_piece _ ->
    false
  | Custom { flags; _ } -> (
    (* Check if the section is executable based on flags *)
    match flags with
    | Some f -> String.contains f 'x'
    | None -> false)

type section_details =
  { names : string list;
    flags : string option;
    args : string list;
    is_delayed : bool
  }

(* The type of an ELF section, as written in a [.section] directive. Both the
   GNU assembler and LLVM's accept [@] and [%] before the type, except that [@]
   starts a comment on 32-bit ARM; this follows what C compilers emit for each
   architecture. *)
let elf_section_type (arch : Target_system.architecture) type_ =
  match arch with
  | ARM | AArch64 -> "%" ^ type_
  | IA32 | X86_64 | POWER | Z | Riscv -> "@" ^ type_

let progbits arch = elf_section_type arch "progbits"

let trace_pc_guard_constructor = "sancov.module_ctor_trace_pc_guard"

let details t first_occurrence =
  let first_occurrence =
    match first_occurrence with
    | `First_occurrence -> true
    | `Not_first_occurrence -> false
  in
  let text () = [".text"], None, [] in
  let data () = [".data"], None, [] in
  let rodata () = [".rodata"], None, [] in
  let system = Target_system.derived_system () in
  let names, flags, args =
    match t, Target_system.architecture (), system with
    | Text, _, _ -> text ()
    | Function_text name, _, _ -> [name], Some "ax", ["@progbits"]
    | Data, _, _ -> data ()
    | DWARF dwarf, _, MacOS_like ->
      let name =
        match dwarf with
        | Debug_info -> "__debug_info"
        | Debug_abbrev -> "__debug_abbrev"
        | Debug_aranges -> "__debug_aranges"
        | Debug_addr -> "__debug_addr"
        | Debug_loc -> "__debug_loc"
        | Debug_ranges -> "__debug_ranges"
        | Debug_loclists -> "__debug_loclists"
        | Debug_rnglists -> "__debug_rnglists"
        | Debug_str -> "__debug_str"
        | Debug_line -> "__debug_line"
      in
      ["__DWARF"; name], None, ["regular"; "debug"]
    | DWARF dwarf, _, _ ->
      let name =
        match dwarf with
        | Debug_info -> ".debug_info"
        | Debug_abbrev -> ".debug_abbrev"
        | Debug_aranges -> ".debug_aranges"
        | Debug_addr -> ".debug_addr"
        | Debug_loc -> ".debug_loc"
        | Debug_ranges -> ".debug_ranges"
        | Debug_loclists -> ".debug_loclists"
        | Debug_rnglists -> ".debug_rnglists"
        | Debug_str -> ".debug_str"
        | Debug_line -> ".debug_line"
      in
      let flags =
        match first_occurrence, dwarf with
        | true, Debug_str -> Some "MS" (* #3078 *)
        | true, _ -> Some ""
        | false, _ -> None
      in
      let args =
        match first_occurrence, dwarf with
        | true, Debug_str -> ["@progbits,1"] (* #3078 *)
        | true, _ -> ["@progbits"]
        | false, _ -> []
      in
      [name], flags, args
    (* Eight Byte Literals; based on corresponding upstream secions *)
    | Eight_byte_literals, _, MacOS_like ->
      ["__TEXT"; "__literal8"], None, ["8byte_literals"]
    | Eight_byte_literals, _, (MinGW_64 | Cygwin) -> [".rdata"], Some "dr", []
    | Eight_byte_literals, _, Win64 -> data ()
    | Eight_byte_literals, _, _ ->
      [".rodata.cst8"], Some "aM", ["@progbits"; "8"]
    (* Sixteen Byte Literals; based on corresponding upstream secions *)
    | Sixteen_byte_literals, _, MacOS_like ->
      ["__TEXT"; "__literal16"], None, ["16byte_literals"]
    | Sixteen_byte_literals, _, (MinGW_64 | Cygwin) -> [".rdata"], Some "dr", []
    | Sixteen_byte_literals, _, Win64 -> data ()
    | Sixteen_byte_literals, _, _ ->
      [".rodata.cst16"], Some "aM", ["@progbits"; "16"]
    | Thirtytwo_byte_literals, _, (MinGW_64 | Cygwin) ->
      [".rdata"], Some "dr", []
    | Thirtytwo_byte_literals, _, Win64 -> data ()
    | Thirtytwo_byte_literals, _, _ ->
      [".rodata.cst32"], Some "aM", ["@progbits"; "32"]
    | Sixtyfour_byte_literals, _, (MinGW_64 | Cygwin) ->
      [".rdata"], Some "dr", []
    | Sixtyfour_byte_literals, _, Win64 -> data ()
    | Sixtyfour_byte_literals, _, _ ->
      [".rodata.cst64"], Some "aM", ["@progbits"; "64"]
    | Jump_tables, _, (MinGW_64 | Cygwin) -> [".rdata"], Some "dr", []
    | Jump_tables, _, (MinGW_32 | Win32) -> data ()
    | Jump_tables, _, (MacOS_like | Win64) ->
      text () (* with LLVM/OS X and MASM, use the text segment *)
    | Jump_tables, _, _ -> [".rodata"], None, []
    | Read_only_data, _, MacOS_like -> ["__DATA"; "__const"], None, ["regular"]
    | Read_only_data, _, (MinGW_32 | Win32) -> data ()
    | Read_only_data, _, (MinGW_64 | Cygwin) -> [".rdata"], Some "dr", []
    | Read_only_data, _, _ -> rodata ()
    | Stapsdt_base, _, Linux ->
      [".stapsdt.base"], Some "aG", ["\"progbits\""; ".stapsdt.base"; "comdat"]
    | Stapsdt_base, _, _ ->
      Misc.fatal_error "stapsdt not supported on platforms other than Linux."
    | Stapsdt_note, _, MacOS_like ->
      ["__DATA"; "__note_stapsdt"], None, ["regular"]
      (* NOTE: This is section is currently not tested. *)
    | Stapsdt_note, _, (GNU | Solaris | Linux | Generic_BSD | BeOS) ->
      [".note.stapsdt"], Some "?", ["\"note\""]
    | Stapsdt_note, _, _ ->
      Misc.fatal_error "Target systems does not support stapsdt."
    | Probes, _, MacOS_like -> ["__TEXT"; "__probes"], None, ["regular"]
    | Probes, _, _ -> [".probes"], Some "wa", ["\"progbits\""]
    | Note_ocaml_eh, _, _ -> [".note.ocaml_eh"], Some "?", ["\"note\""]
    | Note_gnu_stack, _, _ -> [".note.GNU-stack"], Some "", ["@progbits"]
    | Debuginfo_strings, _, MacOS_like ->
      (* cstring_literals: de-duped by linker *)
      ["__TEXT"; "__cstring"], None, ["cstring_literals"]
    | Debuginfo_strings, arch, _ ->
      (* "aMS" = SHF_ALLOC | SHF_MERGE | SHF_STRINGS; de-duped by linker *)
      [".rodata.str1.1"], Some "aMS", [progbits arch; "1"]
    (* 1 = characters *)
    | ( ( Trace_pc_guards | Trace_pc_guard_gate | Trace_pc_guard_constructor
        | Trace_pc_guard_init_array ),
        _,
        MacOS_like ) ->
      Misc.fatal_error
        "-gated-trace-pc-guard is not supported on this target system"
    | Trace_pc_guards, arch, _ ->
      (* Writable data. The section has the name that clang uses, so that the
         linker concatenates the guard arrays of all compilation units, C ones
         included. That name is a valid C identifier, so that the linker defines
         [__start___sancov_guards] and [__stop___sancov_guards] around the
         result. *)
      ["__sancov_guards"], Some "aw", [progbits arch]
    | Trace_pc_guard_gate, arch, _ ->
      (* Writable data. *)
      ["__sancov_gate"], Some "aw", [progbits arch]
    | Trace_pc_guard_constructor, arch, _ ->
      (* Code, in a COMDAT group that also has the entry of the constructor in
         [Trace_pc_guard_init_array]: the linker keeps one copy of the group. *)
      let group = trace_pc_guard_constructor in
      [".text." ^ group], Some "axG", [progbits arch; group; "comdat"]
    | Trace_pc_guard_init_array, arch, _ ->
      (* An array of constructors of priority 2, in the same group. *)
      ( [".init_array.2"],
        Some "awG",
        [ elf_section_type arch "init_array";
          trace_pc_guard_constructor;
          "comdat" ] )
    | ( (Frametable_index_entry _ | Frametable_piece _),
        _,
        (MacOS_like | Win32 | Win64 | MinGW_32 | MinGW_64 | Cygwin) ) ->
      Misc.fatal_error "Frametable sections are only supported on ELF targets"
    (* "ao" = SHF_ALLOC | SHF_LINK_ORDER; the linker drops the section together
       with the section defining [code]. The name is particular to the unit and
       is a C identifier, so that the unit's index has start and stop
       symbols. *)
    | Frametable_index_entry { code; unit }, arch, _ ->
      ( ["caml_frametable_index" ^ Structured_mangling.mangle_ident unit []],
        Some "ao",
        [progbits arch; Asm_symbol.encode code] )
    (* "a" = SHF_ALLOC. The name starts with ".rodata." so that the linker
       places the section with the rest of the read-only data, and is particular
       to [code] so that the linker can drop the section alone. *)
    | Frametable_piece { code }, arch, _ ->
      ( [".rodata.caml_frametable." ^ Asm_symbol.encode code],
        Some "a",
        [progbits arch] )
    | Custom { names; flags; args; _ }, _, _ -> names, flags, args
  in
  let is_delayed = is_delayed t in
  { names; flags; args; is_delayed }

let of_names names =
  match names with
  | [".text"] -> Some Text
  | [".data"] -> Some Data
  | [".rodata"] -> Some Read_only_data
  | [".rodata.cst8"] -> Some Eight_byte_literals
  | [".rodata.cst16"] -> Some Sixteen_byte_literals
  | [".rodata.cst32"] -> Some Thirtytwo_byte_literals
  | [".rodata.cst64"] -> Some Sixtyfour_byte_literals
  | [".debug_info"] -> Some (DWARF Debug_info)
  | [".debug_abbrev"] -> Some (DWARF Debug_abbrev)
  | [".debug_aranges"] -> Some (DWARF Debug_aranges)
  | [".debug_addr"] -> Some (DWARF Debug_addr)
  | [".debug_loc"] -> Some (DWARF Debug_loc)
  | [".debug_ranges"] -> Some (DWARF Debug_ranges)
  | [".debug_loclists"] -> Some (DWARF Debug_loclists)
  | [".debug_rnglists"] -> Some (DWARF Debug_rnglists)
  | [".debug_str"] -> Some (DWARF Debug_str)
  | [".debug_line"] -> Some (DWARF Debug_line)
  | [".stapsdt.base"] -> Some Stapsdt_base
  | [".note.stapsdt"] -> Some Stapsdt_note
  | [".probes"] -> Some Probes
  | [".note.ocaml_eh"] -> Some Note_ocaml_eh
  | [".note.GNU-stack"] -> Some Note_gnu_stack
  (* macOS *)
  | ["__TEXT"; "__text"] -> Some Text
  | ["__DATA"; "__data"] -> Some Data
  | ["__DATA"; "__const"] -> Some Read_only_data
  | ["__TEXT"; "__literal8"] -> Some Eight_byte_literals
  | ["__TEXT"; "__literal16"] -> Some Sixteen_byte_literals
  | ["__TEXT"; "__probes"] -> Some Probes
  | ["__DWARF"; "__debug_info"] -> Some (DWARF Debug_info)
  | ["__DWARF"; "__debug_abbrev"] -> Some (DWARF Debug_abbrev)
  | ["__DWARF"; "__debug_aranges"] -> Some (DWARF Debug_aranges)
  | ["__DWARF"; "__debug_addr"] -> Some (DWARF Debug_addr)
  | ["__DWARF"; "__debug_loc"] -> Some (DWARF Debug_loc)
  | ["__DWARF"; "__debug_ranges"] -> Some (DWARF Debug_ranges)
  | ["__DWARF"; "__debug_loclists"] -> Some (DWARF Debug_loclists)
  | ["__DWARF"; "__debug_rnglists"] -> Some (DWARF Debug_rnglists)
  | ["__DWARF"; "__debug_str"] -> Some (DWARF Debug_str)
  | ["__DWARF"; "__debug_line"] -> Some (DWARF Debug_line)
  | ["__DATA"; "__note_stapsdt"] -> Some Stapsdt_note
  (* Windows *)
  | [".rdata"] -> Some Read_only_data
  (* Function sections - .text.caml.funcname etc. *)
  | [name]
    when String.length name > 5
         && String.equal (String.sub name 0 5) ".text"
         && Char.equal name.[5] '.' ->
    Some (Function_text name)
  | _ -> None

let to_string t =
  let { names; flags = _; args = _; is_delayed = _ } =
    details t `First_occurrence
  in
  String.concat " " names

let is_c_identifier name =
  let is_letter = function
    | 'A' .. 'Z' | 'a' .. 'z' | '_' -> true
    | _ -> false
  in
  let is_digit = function '0' .. '9' -> true | _ -> false in
  String.length name > 0
  && is_letter name.[0]
  && String.for_all (fun c -> is_letter c || is_digit c) name

let bound_symbol prefix t =
  let name = to_string t in
  (* The linker defines the symbol only if C code could refer to it. *)
  if not (is_c_identifier name)
  then
    Misc.fatal_errorf
      "Section %s has no start and stop symbols: its name is not a C identifier"
      name;
  Asm_symbol.create_without_encoding ~visibility:Global (prefix ^ name)

let start_symbol t = bound_symbol "__start_" t

let stop_symbol t = bound_symbol "__stop_" t
