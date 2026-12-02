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
(** Representation of object file sections. *)

[@@@ocaml.warning "+a-4-30-40-41-42"]

(** Sections that hold DWARF debugging information. *)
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
      (** Individual function section, e.g. ".text.caml.func" *)
  | Stapsdt_base
  | Stapsdt_note
  | Probes
  | Note_ocaml_eh
  | Note_gnu_stack
  | Debuginfo_strings  (** Mergeable string section for debuginfo strings *)
  | Trace_pc_guards
      (** The guards of [-gated-trace-pc-guard], see [Cfg_trace_pc_guard] *)
  | Trace_pc_guard_gate
      (** The gate of [-gated-trace-pc-guard], see [Cfg_trace_pc_guard] *)
  | Trace_pc_guard_constructor
      (** The code of the constructor that registers the guards of
          [-gated-trace-pc-guard], see [Cfg_trace_pc_guard] *)
  | Trace_pc_guard_init_array
      (** The entry for that constructor in the array of constructors *)
  | Frametable_piece of
      { unit_symbol : string;
        link_symbol : string;
        group : string option
      }
      (** Frame descriptors linked (SHF_LINK_ORDER) to the section defining the
          already-encoded [link_symbol], for [-frametable-sections] (ELF only).
          [unit_symbol] names the section after the compilation unit: it must be
          a C identifier that no other unit has. With a [group], the piece is
          also a member of that COMDAT group, so it is discarded along with a
          losing copy of the group's code. *)
  | Custom of
      { names : string list;
        flags : string option;
        args : string list;
        is_delayed : bool
      }
      (** A custom section with explicit details, for target-specific sections
          not covered by the other variants. *)

val to_string : t -> string

(** The symbols that the linker defines at the start and end of the output
    section into which it merges all the sections with this one's name (ELF
    only). The name must be a C identifier. *)
val start_symbol : t -> Asm_symbol.t

val stop_symbol : t -> Asm_symbol.t

val of_names : string list -> t option

type section_details = private
  { names : string list;
    flags : string option;
    args : string list;
    is_delayed : bool
  }

val dwarf_sections_in_order : unit -> t list

(* If [is_delayed] = true the corresponding section will be emitted after
   text *)
val is_delayed : t -> bool

(** The necessary information for a section directive. [first_occurrence] should
    be [`First_occurrence] iff the corresponding directive will be the first
    such in the relevant assembly file for the given section. *)
val details :
  t -> [`First_occurrence | `Not_first_occurrence] -> section_details

val print : Format.formatter -> t -> unit

val compare : t -> t -> int

val equal : t -> t -> bool

val hash : t -> int

module Tbl : Hashtbl.S with type key = t

(** The name of the constructor whose code is in [Trace_pc_guard_constructor].
    It is also the name of the COMDAT group that this section and
    [Trace_pc_guard_init_array] are in. *)
val trace_pc_guard_constructor : string

(** Whether the section holds code. *)
val section_is_text : t -> bool
