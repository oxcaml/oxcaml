(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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

module Owee_buf = Compiler_owee.Owee_buf
module Owee_elf = Compiler_owee.Owee_elf

(* A loadable segment (PT_LOAD program header): the bytes at file offsets
   [offset, offset + size) are loaded at link-time addresses [address, address +
   size). *)
module Segment = struct
  type t =
    { offset : int64;
      address : int64;
      size : int64;
      executable : bool
    }

  let pt_load = 1

  let pf_x = 1

  (* [Owee_elf] does not read the program headers. *)
  let read buffer (header : Owee_elf.header) index =
    let at = Int64.to_int header.e_phoff + (index * header.e_phentsize) in
    let cursor = Owee_buf.cursor ~at buffer in
    let p_type = Owee_buf.Read.u32 cursor in
    let p_flags = Owee_buf.Read.u32 cursor in
    let offset = Owee_buf.Read.u64 cursor in
    let address = Owee_buf.Read.u64 cursor in
    let _p_paddr = Owee_buf.Read.u64 cursor in
    let size = Owee_buf.Read.u64 cursor in
    if p_type = pt_load
    then Some { offset; address; size; executable = p_flags land pf_x <> 0 }
    else None

  let within ~start ~size n =
    Int64.compare start n <= 0 && Int64.compare n (Int64.add start size) < 0

  let address_of_offset t offset =
    if within ~start:t.offset ~size:t.size offset
    then Some (Int64.add t.address (Int64.sub offset t.offset))
    else None

  let offset_of_code_address t address =
    if t.executable && within ~start:t.address ~size:t.size address
    then Some (Int64.add t.offset (Int64.sub address t.address))
    else None
end

type t =
  { filename : string;
    e_type : int;
    buffer : Owee_buf.t;
    sections : Owee_elf.section array;
    segments : Segment.t list
  }

let filename t = t.filename

let et_dyn = 3

let is_pie t = t.e_type = et_dyn

(* Eta-expansion gives [create_process] and [waitpid] the unannotated types
   required by [Compiler_owee.Unix_intf.S]. *)
module Unix_for_owee = struct
  include Unix

  let create_process prog args stdin stdout stderr =
    Unix.create_process prog args stdin stdout stderr

  let waitpid flags pid = Unix.waitpid flags pid
end

let read filename =
  let buffer =
    Owee_buf.map_binary
      (module Unix_for_owee : Compiler_owee.Unix_intf.S)
      filename
  in
  let header, sections = Owee_elf.read_elf buffer in
  { filename;
    e_type = header.e_type;
    buffer;
    sections;
    segments =
      List.init header.e_phnum (Segment.read buffer header)
      |> List.filter_map Fun.id
  }

let shf_compressed = 0x800L

(* CR yusumez: read the sections of a split debug file, into which
   -gdwarf-fission=objcopy moves every .debug_* section (the FDO metadata
   included), and decompress compressed sections (which fission can make). *)
let section_body t name =
  Owee_elf.find_section t.sections name
  |> Option.map (fun (section : Owee_elf.section) ->
      if not (Int64.equal (Int64.logand section.sh_flags shf_compressed) 0L)
      then
        failwith (Printf.sprintf "%s: section %s is compressed" t.filename name);
      Owee_elf.section_body_string t.buffer section)

let code_byte t address =
  let offset =
    List.find_map
      (fun segment -> Segment.offset_of_code_address segment address)
      t.segments
  in
  Option.bind offset (fun offset ->
      if
        Int64.unsigned_compare offset (Int64.of_int (Owee_buf.size t.buffer))
        < 0
      then Some (Bigarray.Array1.get t.buffer (Int64.to_int offset))
      else None)

let address_of_offset t offset =
  List.find_map
    (fun segment -> Segment.address_of_offset segment offset)
    t.segments
