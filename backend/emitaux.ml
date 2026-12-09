(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-40-41-42"]

(* Common functions for emitting assembly code *)

open! Int_replace_polymorphic_compare

type error =
  | Stack_frame_too_large of int
  | Stack_frame_way_too_large of int
  | Inconsistent_probe_init of string * Debuginfo.t

exception Error of error

let output_channel = ref stdout

let output_prefix = ref ""

let emit_string s = output_string !output_channel s

let emit_buffer b = Buffer.output_buffer !output_channel b

(* Record live pointers at call points *)

type frame_debuginfo =
  | Dbg_alloc of Cmm.alloc_dbginfo
  | Dbg_raise of Debuginfo.t
  | Dbg_other of Debuginfo.t

(* Where a frame descriptor goes *)
type frame_descr_section =
  | Linked of
      { link_symbol : string;
        group : string option
      }
  (* In a piece linked to the given symbol's section. If that symbol is dropped,
     so is the whole piece. With a [group], the piece also joins that COMDAT
     group, so that it is discarded along with a losing copy of the group's
     code. Under [-frametable-sections] every descriptor is linked; otherwise
     only those of code in a COMDAT group. *)
  | Common (* With the rest of the unit's frametable *)

type frame_section =
  { fds_epoch : int;
        (* Identifies the text section the return address lives in. A "short"
           descriptor's delta is the difference between two return-address
           labels, which is only an assembly-time constant when both labels are
           in the same section; descriptors whose section differs from the
           previous one escape. *)
    fds_descr_section : frame_descr_section
  }

type frame_descr =
  { fd_lbl : Label.t; (* Return address *)
    fd_frame_size : int; (* Size of stack frame *)
    fd_live_offset : int list; (* Offsets/regs of live addresses *)
    fd_debuginfo : frame_debuginfo; (* Location, if any *)
    fd_long : bool; (* Use 32 instead of 16 bit format. *)
    fd_section : frame_section
  }

let frame_descriptors = ref ([] : frame_descr list)

(* The epoch bumps at each text-section change. In the compact frame-descriptor
   format a return address is a delta from the previous descriptor's -- an
   assembly-time constant only when both lie in the same section -- so
   descriptors record the epoch to decide where delta chains must break. *)
let frame_section_epoch = ref 0

let current_code_section = ref ""

let current_link_symbol = ref None

let current_group = ref None

let enter_code_section ?link_symbol ?group name =
  current_link_symbol := link_symbol;
  current_group := group;
  if not (String.equal name !current_code_section)
  then (
    current_code_section := name;
    incr frame_section_epoch)

(* Set by a backend before [emit_frames] when the short descriptor format cannot
   be emitted in the current context (currently only MASM, which has no .uleb128
   directive). Every descriptor then escapes to the normal format. *)
let disable_short_descriptors = ref false

let is_none_dbg d = Debuginfo.Dbg.is_none (Debuginfo.get_dbg d)

let get_flags debuginfo =
  match debuginfo with
  | Dbg_other d | Dbg_raise d -> if is_none_dbg d then 0 else 1
  | Dbg_alloc dbgs ->
    if
      !Clflags.debug
      && List.exists (fun d -> not (is_none_dbg d.Cmm.alloc_dbg)) dbgs
    then 3
    else 2

let is_long n =
  assert (n >= 0);
  (* Long frames must fit in 32-bit integer and not truncated upon conversion
     from int on any target. *)
  if n > 0x3FFF_FFFF then raise (Error (Stack_frame_way_too_large n));
  n >= !Oxcaml_flags.long_frames_threshold

let is_long_stack_index n = is_long n

let record_frame_descr ~label ~frame_size ~live_offset debuginfo =
  assert (frame_size land 3 = 0);
  let fd_long =
    is_long (frame_size + get_flags debuginfo)
    (* The checks below are redundant (if they fail, then frame size check above
       should have failed), but they make the safety of [emit_frame] clear. *)
    || is_long (List.length live_offset)
    || List.exists is_long_stack_index live_offset
  in
  if fd_long && not !Oxcaml_flags.allow_long_frames
  then raise (Error (Stack_frame_too_large frame_size));
  let fds_descr_section =
    match !current_link_symbol, !current_group with
    | Some link_symbol, (Some _ as group) -> Linked { link_symbol; group }
    | None, Some _ ->
      Misc.fatal_error "Frame descriptor in a COMDAT group without a piece"
    | (Some _ | None), None when not !Oxcaml_flags.frametable_sections -> Common
    | Some link_symbol, None -> Linked { link_symbol; group = None }
    | None, None ->
      Misc.fatal_error "Frame descriptor outside a -frametable-sections piece"
  in
  frame_descriptors
    := { fd_lbl = label;
         fd_frame_size = frame_size;
         fd_live_offset = List.sort_uniq ( - ) live_offset;
         fd_debuginfo = debuginfo;
         fd_long;
         fd_section = { fds_epoch = !frame_section_epoch; fds_descr_section }
       }
       :: !frame_descriptors

type emit_frame_actions =
  { efa_code_label : Label.t -> unit;
    efa_data_label : Label.t -> unit;
    efa_i8 : Numbers.Int8.t -> unit;
    efa_i16 : Numbers.Int16.t -> unit;
    efa_i32 : Int32.t -> unit;
    efa_u8 : Numbers.Uint8.t -> unit;
    efa_u16 : Numbers.Uint16.t -> unit;
    efa_u32 : Numbers.Uint32.t -> unit;
    efa_word : int -> unit;
    efa_align : int -> unit;
    efa_label_rel : Label.t -> int32 -> unit;
    efa_label_delta : Label.t -> Label.t -> unit;
    (* [efa_label_delta upper lower] emits the variable-width return-address
       delta of a "short" frame descriptor, as a ULEB128 constant. *)
    efa_def_label : Label.t -> unit
  }

let emit_frames ~debug_strings_section ~code_begin a =
  let module D = Asm_targets.Asm_directives in
  let module L = Asm_targets.Asm_label in
  let module Asm_section = Asm_targets.Asm_section in
  (* Debuginfo filename and defname strings go in [debug_strings_section]. On
     MacOS the assembler discards L<n> labels as temporaries; to make it into
     the symbol table we use l_caml<n> _private symbols_ instead (which the
     linker treats as local and strips). *)
  let macos_cstrings =
    Target_system.is_macos ()
    && Asm_section.equal debug_strings_section Asm_section.Debuginfo_strings
  in
  (* References carry the frametable section (the directive layer requires a
     referenced label's section to match the current one); definitions carry the
     strings section. The encoded name is the same either way. *)
  let string_label ~section lbl =
    if macos_cstrings
    then L.create_private_int section (Label.to_int lbl)
    else L.create_int section (Label.to_int lbl)
  in
  let string_label_rel lbl ofs =
    D.between_this_and_label_offset_32bit_expr
      ~upper:(string_label ~section:Asm_section.Read_only_data lbl)
      ~offset_upper:(Targetint.of_int32 ofs)
  in
  (* The emit functions below perform bounds checks for the corresponding ranges
     via the conversion functions that raise exceptions. [int32] does not have
     such a function so we perform the check manually here. *)
  let emit_u8 n =
    let n = Numbers.Uint8.of_nonnegative_int_exn n in
    a.efa_u8 n
  in
  let[@warning "-26"] emit_i8 n =
    (* unused, but here for completeness *)
    let n = Numbers.Int8.of_int_exn n in
    a.efa_i8 n
  in
  let[@warning "-26"] emit_i16 n =
    (* unused, but here for completeness *)
    let n = Numbers.Int16.of_int_exn n in
    a.efa_i16 n
  in
  let emit_u16 n =
    let n = Numbers.Uint16.of_nonnegative_int_exn n in
    a.efa_u16 n
  in
  let emit_i32 n =
    let min_i32 = Int64.neg (Int64.shift_left 1L 31) (* -0x8000_0000 *)
    and max_i32 = Int64.sub (Int64.shift_left 1L 31) 1L (* 0x7fff_ffff *)
    and n_64 = Int64.of_int n in
    if Int64.compare n_64 min_i32 < 0 || Int64.compare n_64 max_i32 > 0
    then
      Misc.fatal_errorf
        "attempting to emit signed 32-bit integer %d out of range" n
    else a.efa_i32 (Int32.of_int n)
  in
  let emit_u32 n =
    let n = Numbers.Uint32.of_nonnegative_int_exn n in
    a.efa_u32 n
  in
  let filenames = Hashtbl.create 7 in
  let label_filename name =
    try Hashtbl.find filenames name
    with Not_found ->
      let lbl = Cmm.new_label () in
      Hashtbl.add filenames name lbl;
      lbl
  in
  let defnames = Hashtbl.create 7 in
  let label_defname filename defname loc =
    try snd (Hashtbl.find defnames (filename, defname, loc))
    with Not_found ->
      let file_lbl = label_filename filename in
      let def_lbl = Cmm.new_label () in
      Hashtbl.add defnames (filename, defname, loc) (file_lbl, def_lbl);
      def_lbl
  in
  (* defname strings, each emitted once into the mergeable string section and
     referenced from the name_info / name_and_loc_info struct. *)
  let defstrings = Hashtbl.create 7 in
  let label_defstring defname =
    try Hashtbl.find defstrings defname
    with Not_found ->
      let lbl = Cmm.new_label () in
      Hashtbl.add defstrings defname lbl;
      lbl
  in
  let module Label_table = Hashtbl.Make (struct
    type t = bool * Debuginfo.Dbg.t

    let equal ((rs1 : bool), dbg1) (rs2, dbg2) =
      Bool.equal rs1 rs2 && Debuginfo.Dbg.compare dbg1 dbg2 = 0

    let hash (rs, dbg) = Hashtbl.hash (rs, Debuginfo.Dbg.hash dbg)
  end) in
  let debuginfos = Label_table.create 7 in
  let label_debuginfos rs dbg =
    let dbg = Debuginfo.get_dbg dbg in
    let key = rs, dbg in
    try Label_table.find debuginfos key
    with Not_found ->
      let lbl = Cmm.new_label () in
      Label_table.add debuginfos key lbl;
      lbl
  in
  (* Emit the debuginfo words. These are identical in the normal and short
     descriptor layouts: present iff the debug flag is set, one word per
     allocation for an alloc descriptor, otherwise one word. *)
  let emit_debug_words fd =
    let flags = get_flags fd.fd_debuginfo in
    match fd.fd_debuginfo with
    | _ when flags = 0 -> ()
    | Dbg_other dbg -> a.efa_label_rel (label_debuginfos false dbg) Int32.zero
    | Dbg_raise dbg -> a.efa_label_rel (label_debuginfos true dbg) Int32.zero
    | Dbg_alloc dbg ->
      if flags = 3
      then
        List.iter
          (fun Cmm.{ alloc_dbg; _ } ->
            if is_none_dbg alloc_dbg
            then emit_i32 0
            else a.efa_label_rel (label_debuginfos false alloc_dbg) Int32.zero)
          dbg
  in
  (* Emit one descriptor in the existing normal/long format, with no leading
     delta byte. Used as the body following a 0 (escape) delta byte. *)
  let emit_escaped_frame fd =
    let flags = get_flags fd.fd_debuginfo in
    a.efa_label_rel fd.fd_lbl 0l;
    (* For short format, the size is guaranteed to be less than the constant
       below. *)
    if fd.fd_long
    then (
      emit_u16 Oxcaml_flags.max_long_frames_threshold;
      (* Keep frame_data at offset 8 *)
      emit_u16 0);
    let emit_unsigned_16_or_32 = if fd.fd_long then emit_u32 else emit_u16 in
    (* The live offsets are always unsigned. *)
    let emit_live_offset n = emit_unsigned_16_or_32 n in
    emit_unsigned_16_or_32 (fd.fd_frame_size + flags);
    emit_unsigned_16_or_32 (List.length fd.fd_live_offset);
    List.iter emit_live_offset fd.fd_live_offset;
    begin match fd.fd_debuginfo with
    | Dbg_alloc dbg ->
      assert (List.length dbg < 256);
      emit_u8 (List.length dbg);
      List.iter
        (fun Cmm.{ alloc_words; _ } ->
          (* Possible allocations range between 2 and 257 *)
          assert (
            2 <= alloc_words
            && alloc_words - 1 <= Config.max_young_wosize
            && Config.max_young_wosize <= 256);
          emit_u8 (alloc_words - 2))
        dbg
    | Dbg_other _ | Dbg_raise _ -> () (* no alloc lengths *)
    end;
    emit_debug_words fd
  in
  let emit_merged_string str lbl =
    D.define_label (string_label ~section:debug_strings_section lbl);
    D.string (str ^ "\000")
  in
  (* Partition live offsets into live registers (low bit 1, value >>1 is the
     register number) and live stack-slot byte offsets (low bit 0). See
     [compute_live_offset] in the backends. *)
  let partition_live_offset live =
    List.partition_map
      (fun n -> if n land 1 = 1 then Either.Left (n lsr 1) else Either.Right n)
      live
  in
  (* Register-number -> hot-bitmap-bit-index. This is the inverse of
     [caml_frame_hot_regs] in runtime/caml/frame_descriptors.h; the compiler and
     the runtime MUST agree exactly or the GC scans the wrong registers (silent
     heap corruption). *)
  let hot_reg_bit reg =
    Array.find_index (fun r -> r = reg) Arch.frame_hot_regs
  in
  (* Compute the short-format encoding of a descriptor, or [None] if it must
     escape. Result: [(size_units, num_allocs, alloc_nibbles, reg_bitmap,
     slot_bitmap)], where [slot_bitmap] is the word-granular live-slot bitmap
     over the frame, [ceil (frame_words / 8)] bytes. *)
  let short_encoding fd =
    let flags = get_flags fd.fd_debuginfo in
    let has_alloc = flags land 2 <> 0 in
    let size = fd.fd_frame_size in
    if fd.fd_long || size <= 0 || size > 63 * 16 || size land 15 <> 0
    then None
    else
      let frame_words = size / Arch.size_addr in
      let regs, slots = partition_live_offset fd.fd_live_offset in
      let word_slots =
        List.map
          (fun byte_ofs ->
            assert (byte_ofs land (Arch.size_addr - 1) = 0);
            let w = byte_ofs / Arch.size_addr in
            (* A live slot outside the frame (an incoming stack parameter)
               cannot be represented in the frame-sized bitmap. *)
            if w >= frame_words then None else Some w)
          slots
      in
      let bad_slot = List.exists Option.is_none word_slots in
      let word_slots = List.filter_map Fun.id word_slots in
      if bad_slot
      then None
      else if (not has_alloc) && not (Misc.Stdlib.List.is_empty regs)
      then None
      else
        let reg_bits =
          List.fold_left
            (fun acc reg ->
              match acc with
              | None -> None
              | Some bits -> (
                match hot_reg_bit reg with
                | None -> None
                | Some b -> Some (bits lor (1 lsl b))))
            (Some 0) regs
        in
        match reg_bits with
        | None -> None
        | Some reg_bitmap ->
          let num_allocs, alloc_nibbles =
            match fd.fd_debuginfo with
            | Dbg_alloc dbg ->
              let sizes =
                List.map (fun Cmm.{ alloc_words; _ } -> alloc_words - 2) dbg
              in
              List.length sizes, sizes
            | Dbg_other _ | Dbg_raise _ -> 0, []
          in
          if
            num_allocs > 255
            || List.exists (fun s -> s < 0 || s > 15) alloc_nibbles
          then None
          else
            let slot_bitmap = Array.make ((frame_words + 7) / 8) 0 in
            List.iter
              (fun w ->
                slot_bitmap.(w / 8) <- slot_bitmap.(w / 8) lor (1 lsl (w land 7)))
              word_slots;
            Some (size / 16, num_allocs, alloc_nibbles, reg_bitmap, slot_bitmap)
  in
  (* Emit a short descriptor body (after its leading delta byte/bytes). *)
  let emit_short_body fd
      (size_units, num_allocs, alloc_nibbles, reg_bitmap, slot_bitmap) =
    let flags = get_flags fd.fd_debuginfo in
    let has_alloc = flags land 2 <> 0 in
    (* [size_units >= 1]: the byte is never zero, distinguishing a short body
       from an escape byte. *)
    emit_u8 ((size_units lsl 2) lor flags);
    if has_alloc
    then (
      (* reg_bitmap, num_allocs, alloc sizes *)
      emit_u8 reg_bitmap;
      emit_u8 num_allocs;
      let rec emit_nibbles = function
        | [] -> ()
        | [a] -> emit_u8 (a land 0xf)
        | a :: b :: rest ->
          emit_u8 (a land 0xf lor ((b land 0xf) lsl 4));
          emit_nibbles rest
      in
      emit_nibbles alloc_nibbles);
    (* Live stack slots: a word-granular bitmap over the frame. Its width
       derives from the size+flags byte, so no count byte is needed. *)
    Array.iter emit_u8 slot_bitmap;
    emit_debug_words fd
  in
  let emit_defname (_filename, defname, loc) (file_lbl, lbl) =
    let emit_loc (start_chr, end_chr, end_offset) =
      emit_u16 start_chr;
      emit_u16 end_chr;
      emit_i32 end_offset
    in
    (* The name_info / name_and_loc_info struct. Must be 32-bit aligned, because
       the low 2 bits of its address are used for flags in debuginfo *)
    a.efa_align 4;
    a.efa_def_label lbl;
    string_label_rel file_lbl 0l;
    (* [defname_offs] relative to the start of the struct, so offset by 4 *)
    string_label_rel (label_defstring defname) 4l;
    (* Then the extra 64 bits of location info that didn't pack into the main
       debuginfo word (name_and_loc_info only). *)
    Option.iter emit_loc loc
  in
  let fully_pack_info fd_raise d has_next =
    (* See format in caml_debuginfo_location in runtime/backtrace-nat.c *)
    let open Debuginfo in
    let kind = if fd_raise then 1 else 0
    and has_next = if has_next then 1 else 0
    and char_end = d.dinfo_char_end + d.dinfo_start_bol - d.dinfo_end_bol in
    let char_end_offset = d.dinfo_end_bol - d.dinfo_start_bol in
    Int64.(
      add
        (shift_left (of_int d.dinfo_line) 51)
        (add
           (shift_left (of_int (d.dinfo_end_line - d.dinfo_line)) 48)
           (add
              (shift_left (of_int d.dinfo_char_start) 42)
              (add
                 (shift_left (of_int char_end) 35)
                 (add
                    (shift_left (of_int char_end_offset) 26)
                    (add (shift_left (of_int kind) 1) (of_int has_next)))))))
  in
  let partially_pack_info fd_raise d has_next =
    (* Partially packed debuginfo: 1lllllllllmmmmmmmmddddddddddddkn 1 - d points
       to a name_and_loc_info struct l (19 bits) - start line number m (18 bits)
       - offset of end line number from start d (24 bits) - memory offset to
       name_and_loc_info struct k (1 bit) - fd_raise flag n (1 bit) - has_next
       flag *)
    let open Debuginfo in
    let start_line = Int.min 0x7FFFF d.dinfo_line
    and end_line = Int.min 0x3FFFF (d.dinfo_end_line - d.dinfo_line)
    and kind = if fd_raise then 1 else 0
    and has_next = if has_next then 1 else 0 in
    Int64.(
      add (shift_left Int64.one 63)
        (add
           (shift_left (of_int start_line) 44)
           (add
              (shift_left (of_int end_line) 26)
              (add (shift_left (of_int kind) 1) (of_int has_next)))))
  in
  (* Chain suffixes already emitted in this unit, keyed by their emitted content
     (per element: name-struct label and packed info word); the value is a label
     on the suffix's first element. A chain whose tail matches an emitted suffix
     ends with a 4-byte jump word to it instead of repeating the elements (see
     the jump-word comment in runtime/backtrace_nat.c). *)
  let emitted_suffixes = Hashtbl.create 7 in
  (* Matches [Debuginfo_jump_bias] in runtime/backtrace_nat.c. *)
  let debuginfo_jump_bias = 0x0300_0000l in
  let emit_debuginfo (rs, dbg) lbl =
    let rdbg = dbg |> Debuginfo.Dbg.to_list |> List.rev in
    (* Due to inlined functions, a single debuginfo may have multiple locations.
       These are represented sequentially in memory (innermost frame first),
       with the low bit of the packed debuginfo being 0 on the last entry. *)
    let rec contents rs ds =
      match ds with
      | [] -> []
      | d :: rest ->
        let open Debuginfo in
        let defname =
          Scoped_location.string_of_scopes ~include_zero_alloc:false
            d.dinfo_scopes
        in
        let char_end = d.dinfo_char_end + d.dinfo_start_bol - d.dinfo_end_bol in
        let is_fully_packable =
          d.dinfo_line <= 0xFFF
          && d.dinfo_end_line - d.dinfo_line <= 0x7
          && d.dinfo_char_start <= 0x3F && char_end <= 0x7F
          && d.dinfo_end_bol - d.dinfo_start_bol <= 0x1FF
        in
        let info =
          if is_fully_packable
          then fully_pack_info rs d (not (Misc.Stdlib.List.is_empty rest))
          else partially_pack_info rs d (not (Misc.Stdlib.List.is_empty rest))
        in
        let loc =
          if is_fully_packable
          then None
          else
            Some
              ( Int.min 0xFFFF d.dinfo_char_start,
                (* start_chr *)
                Int.min 0xFFFF char_end,
                (* end_chr *)
                Int.min 0x3FFFFFFF d.dinfo_char_end )
          (* end_offset *)
        in
        (label_defname d.dinfo_file defname loc, info) :: contents false rest
    in
    let elts = contents rs rdbg in
    assert (not (Misc.Stdlib.List.is_empty elts));
    a.efa_align 4;
    a.efa_def_label lbl;
    let rec emit_elts start_lbl elts =
      match elts with
      | [] -> ()
      | (name_lbl, info) :: rest -> (
        match Hashtbl.find_opt emitted_suffixes elts with
        | Some target ->
          (* The whole remaining suffix was already emitted: jump to it. *)
          a.efa_label_rel target debuginfo_jump_bias
        | None ->
          let start_lbl =
            match start_lbl with
            | Some l -> l
            | None ->
              let l = Cmm.new_label () in
              a.efa_def_label l;
              l
          in
          Hashtbl.add emitted_suffixes elts start_lbl;
          a.efa_label_rel name_lbl (Int64.to_int32 info);
          (* We use [efa_i32] directly here instead of [emit_i32] to avoid a
             round-trip via [int], which would break on 32-bit platforms. The
             right shift ensures that the integer is in range of [int32]. *)
          a.efa_i32 (Int64.to_int32 (Int64.shift_right info 32));
          emit_elts None rest)
    in
    emit_elts (Some lbl) elts
  in
  (* Descriptors are recorded in increasing return-address order (calls inline
     as they are emitted; allocations and polls when their out-of-line GC stub
     is emitted), so the prepended list is in decreasing order. Reverse it to
     emit the frame table in increasing return-address order. *)
  let descrs = List.rev !frame_descriptors in
  (* A unit with code in COMDAT groups uses pieces even without
     [-frametable-sections]. *)
  let use_pieces =
    !Oxcaml_flags.frametable_sections
    || List.exists
         (fun fd ->
           match fd.fd_section.fds_descr_section with
           | Linked _ -> true
           | Common -> false)
         descrs
  in
  (* The unit's pieces go in a section of their own, whose name must be a C
     identifier (see [Asm_section.start_symbol]). *)
  let unit_symbol =
    Structured_mangling.mangle_ident (Current_unit.get_cu_exn ()) []
  in
  let piece ~group link_symbol =
    Asm_section.Frametable_piece { unit_symbol; link_symbol; group }
  in
  (* The unit's own piece, linked to [code_begin] to be sure the linker doesn't
     drop it. *)
  let unit_piece = piece ~group:None code_begin in
  (* Emit each descriptor preceded by retaddr delta. The first descriptor of the
     frametable, and any descriptor that does not fit the short format, escapes:
     a 0 delta byte followed by the existing normal/long descriptor (which
     carries its own relative return address). A short descriptor is preceded by
     its return-address delta from the previous descriptor, as ULEB128. *)
  let emit_descr prev fd =
    let escape () =
      emit_u8 0;
      emit_escaped_frame fd;
      Some fd
    in
    if !disable_short_descriptors
    then escape ()
    else
      match prev with
      | Some prev_fd when prev_fd.fd_section.fds_epoch = fd.fd_section.fds_epoch
        -> (
        (* Same text section as the previous descriptor, so the delta is an
           assembly-time constant. *)
        match short_encoding fd with
        | Some enc ->
          a.efa_label_delta fd.fd_lbl prev_fd.fd_lbl;
          emit_short_body fd enc;
          Some fd
        | None -> escape ())
      | Some _ | None ->
        (* First descriptor of the frametable, or first of a new text section
           (no same-section previous return address for a delta): escape. *)
        (match fd.fd_section.fds_descr_section with
        | Common ->
          (* Leave the piece of any preceding code in a COMDAT group. *)
          if use_pieces then D.switch_to_section unit_piece
        | Linked { link_symbol; group } ->
          D.switch_to_section (piece ~group link_symbol));
        escape ()
  in
  if not use_pieces
  then begin
    a.efa_word (List.length descrs);
    ignore (List.fold_left emit_descr None descrs)
  end
  else begin
    (* Under [-frametable-sections], or in a unit with code in COMDAT groups,
       the frametable is in two parts:

       - a header: a -1 tag, the number of descriptors, then 32-bit
       self-relative offsets to the start and end of the unit's pieces section;

       - in the pieces section, a piece for each text section, holding the
       descriptors for that section's code (without the flag, only for each text
       section in a COMDAT group; the unit's own piece holds the rest).

       The linker merges the unit's pieces into one section, without those for
       any code that it drops. *)
    (* The linker defines these at the bounds of the merged section. *)
    let bounds =
      [Asm_section.start_symbol unit_piece; Asm_section.stop_symbol unit_piece]
    in
    a.efa_word (-1);
    a.efa_word (List.length descrs);
    List.iter D.between_this_and_symbol_32bit_expr bounds;
    (* Keep each executable or shared object's bounds private to it. *)
    List.iter D.hidden bounds;
    (* Must be true as a precondition of this function. *)
    assert (Asm_section.equal (D.current_section ()) Read_only_data);
    (* Emit the unit's own piece, so that the pieces section, and hence its
       bounds, exist even if no other piece does. *)
    D.switch_to_section unit_piece;
    ignore (List.fold_left emit_descr None descrs);
    (* Switch back. *)
    D.switch_to_section Asm_section.Read_only_data
  end;
  Label_table.iter emit_debuginfo debuginfos;
  (* The name structs are kept near the debuginfo words that reference them (a
     23-bit, 32 MB offset; bit 25 above it flags a suffix-sharing jump word).
     Emitting them also populates [defstrings]. *)
  Hashtbl.iter emit_defname defnames;
  a.efa_align Arch.size_addr;
  D.switch_to_section debug_strings_section;
  Hashtbl.iter emit_merged_string filenames;
  Hashtbl.iter emit_merged_string defstrings;
  D.switch_to_section Asm_section.Read_only_data;
  frame_descriptors := []

(* Detection of functions that can be duplicated between a DLL and the main
   program (PR#4690) *)

let isprefix s1 s2 =
  String.length s1 <= String.length s2
  && String.equal (String.sub s2 0 (String.length s1)) s1

let is_generic_function name =
  List.exists
    (fun p -> isprefix p name)
    ["caml_apply"; "caml_curry"; "caml_send"; "caml_tuplify"]

(* CFI directives *)

let is_cfi_enabled () = Config.asm_cfi_supported

(* Emit debug information *)

(* This assoc list is expected to be very short *)
let file_pos_nums = (ref [] : (string * int) list ref)

(* Number of files *)
let file_pos_num_cnt = ref 1

(* Reset debug state at beginning of asm file *)
let reset_debug_info () =
  file_pos_nums := [];
  file_pos_num_cnt := 1

let with_snapshot ~f =
  let saved_file_pos_nums = !file_pos_nums in
  let saved_file_pos_num_cnt = !file_pos_num_cnt in
  let saved_frame_descriptors = !frame_descriptors in
  let saved_frame_section_epoch = !frame_section_epoch in
  let saved_current_code_section = !current_code_section in
  let saved_current_link_symbol = !current_link_symbol in
  let saved_current_group = !current_group in
  let result = f () in
  file_pos_nums := saved_file_pos_nums;
  file_pos_num_cnt := saved_file_pos_num_cnt;
  frame_descriptors := saved_frame_descriptors;
  frame_section_epoch := saved_frame_section_epoch;
  current_code_section := saved_current_code_section;
  current_link_symbol := saved_current_link_symbol;
  current_group := saved_current_group;
  result

let current_group () = !current_group

let get_file_num ~file_emitter file_name =
  try List.assoc file_name !file_pos_nums
  with Not_found ->
    let file_num = !file_pos_num_cnt in
    incr file_pos_num_cnt;
    file_emitter ~file_num ~file_name;
    file_pos_nums := (file_name, file_num) :: !file_pos_nums;
    file_num

(* Some assemblers always build DWARF-5 line tables. The line table header
   contains a table of file names, and a ".file N" directive defines the entry
   at index N of that table; so a "file number" is nothing more than an index
   into the file name table. (".loc" directives, and attributes such as
   DW_AT_decl_file, identify files by these indexes.) In DWARF-5 the table is
   indexed from 0, rather than from 1 as in DWARF-4, and the entry at index 0 is
   defined to name the compilation unit's primary source file. If no ".file 0"
   directive is emitted, the assembler synthesizes the entry at index 0 by
   duplicating the one at index 1, which both records the wrong primary source
   file (the first file we register is the "none" placeholder; see
   [Asm_directives.debug_header]) and causes DWARF verifiers to warn about the
   duplicated entry. Emitting ".file 0" to name the real source file avoids both
   problems. *)
let register_primary_file ~file_emitter ~sourcefile =
  if Config.asm_file0_supported
  then (
    file_emitter ~file_num:0 ~file_name:sourcefile;
    file_pos_nums := (sourcefile, 0) :: !file_pos_nums)

let debug_line_info_enabled () =
  is_cfi_enabled () && (!Clflags.debug || Config.with_frame_pointers)

let has_source_line dbg =
  match List.rev (Debuginfo.Dbg.to_list (Debuginfo.get_dbg dbg)) with
  | [] -> false
  | { Debuginfo.dinfo_line; _ } :: _ -> dinfo_line > 0

(* We only display .file if the file has not been seen before. We display .loc
   for every instruction. *)
let emit_debug_info_gen ?discriminator dbg file_emitter loc_emitter =
  let dbg = Debuginfo.Dbg.to_list (Debuginfo.get_dbg dbg) in
  if debug_line_info_enabled ()
  then
    match List.rev dbg with
    | [] -> ()
    | ({ Debuginfo.dinfo_line = line; dinfo_char_start = col; _ } as item) :: _
      ->
      if line > 0
      then
        (* PR#6243 *)
        let file_num =
          get_file_num ~file_emitter (Debuginfo.item_file_path item)
        in
        loc_emitter ~file_num ~line ~col ?discriminator ()

let binary_backend_available = ref false

let reduce_heap_size ~reset =
  let _minor, _promoted, major_words = Gc.counters () in
  (* Uses [major_words] because it doesn't require a heap traversal to compute
     and for this workload a majority of major words are live at this point. *)
  let heap_reduction_threshold =
    if !Oxcaml_flags.heap_reduction_threshold >= 0
    then float !Oxcaml_flags.heap_reduction_threshold
    else Float.infinity
  in
  if Float.compare major_words heap_reduction_threshold > 0
  then
    Profile.record_call "compact" (fun () ->
        reset ();
        Gc.compact ())

module Dwarf_helpers = struct
  let dwarf = ref None

  let sourcefile_for_dwarf = ref None

  let ppf_dump = ref Format.err_formatter

  let record_function_range ~function_symbol ~start_label ~end_label
      ~offset_past_end_label =
    Option.iter
      (fun d ->
        Dwarf.record_function_range d ~function_symbol ~start_label ~end_label
          ~offset_past_end_label)
      !dwarf

  let begin_dwarf ~code_begin ~code_end ~file_emitter =
    match !sourcefile_for_dwarf with
    | None -> ()
    | Some sourcefile ->
      let asm_directives =
        Asm_targets.Asm_directives_dwarf.build_asm_directives ()
      in
      let get_file_num = get_file_num ~file_emitter in
      register_primary_file ~file_emitter ~sourcefile;
      Asm_targets.Asm_directives.debug_header ~get_file_num;
      let unit_name =
        (* CR lmaurer: This doesn't actually need to be an [Ident.t] *)
        Current_unit.symbol () |> Symbol.linkage_name |> Linkage_name.to_string
        |> Ident.create_persistent
      in
      let code_begin = Asm_targets.Asm_symbol.create_global code_begin in
      let code_end = Asm_targets.Asm_symbol.create_global code_end in
      let code_layout : Dwarf_state.code_layout =
        if
          !Clflags.function_sections
          || !Oxcaml_flags.module_entry_functions_section
        then
          (* Use Function_sections mode - ranges will be recorded via
             [record_function_range] as functions are emitted *)
          Dwarf_state.Function_sections
        else Dwarf_state.Continuous_code_section { code_begin; code_end }
      in
      dwarf
        := Some
             (Dwarf.create ~sourcefile ~unit_name ~asm_directives
                ~get_file_id:get_file_num ~code_layout)

  let reset_dwarf ppf =
    dwarf := None;
    sourcefile_for_dwarf := None;
    ppf_dump := ppf

  let init ~ppf_dump ~disable_dwarf ~sourcefile =
    reset_dwarf ppf_dump;
    let can_emit_dwarf = !Clflags.debug && not disable_dwarf in
    match
      ( can_emit_dwarf,
        Target_system.architecture (),
        Target_system.derived_system () )
    with
    | true, (X86_64 | AArch64), _ -> sourcefile_for_dwarf := sourcefile
    | true, (IA32 | ARM | POWER | Z | Riscv), _ | false, _, _ -> ()

  let emit_dwarf () =
    Option.iter
      (Dwarf.emit ~binary_backend_available:!binary_backend_available)
      !dwarf

  let emit_delayed_dwarf () =
    Option.iter
      (Dwarf.emit_delayed ~binary_backend_available:!binary_backend_available)
      !dwarf

  let record_dwarf_for_fundecl fundecl =
    match !dwarf with
    | None -> None
    | Some dwarf ->
      let fun_end_label = Cmm.new_label () in
      let ppf_dump = !ppf_dump in
      Some (Dwarf.dwarf_for_fundecl dwarf fundecl ~fun_end_label ~ppf_dump)
end

let report_error_doc ppf = function
  | Stack_frame_too_large n ->
    Format_doc.fprintf ppf
      "stack frame too large (%d bytes). \nUse -long-frames compiler flag." n
  | Stack_frame_way_too_large n ->
    Format_doc.fprintf ppf "stack frame too large (%d bytes)." n
  | Inconsistent_probe_init (name, dbg) ->
    Format_doc.fprintf ppf
      "Inconsistent use of ~enabled_at_init in [%%probe %s ..] at %a" name
      Debuginfo.doc_print_compact dbg

let report_error = Format_doc.compat report_error_doc

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer_file report_error_doc err)
    | _ -> None)

type preproc_stack_check_result =
  { max_frame_size : int;
    contains_nontail_calls : bool
  }

let preproc_stack_check ~fun_body ~frame_size ~trap_size =
  let rec loop (i : Linear.instruction) fs max_fs nontail_flag =
    match i.desc with
    | Lend -> { max_frame_size = max_fs; contains_nontail_calls = nontail_flag }
    | Ladjust_stack_offset { delta_bytes } ->
      let s = fs + delta_bytes in
      loop i.next s (max s max_fs) nontail_flag
    | Lpushtrap _ ->
      let s = fs + trap_size in
      loop i.next s (max s max_fs) nontail_flag
    | Lpoptrap _ -> loop i.next (fs - trap_size) max_fs nontail_flag
    | Lop (Stackoffset n) ->
      let s = fs + n in
      loop i.next s (max s max_fs) nontail_flag
    | Lcall_op (Lcall_ind | Lcall_imm _ | Lprobe _) ->
      loop i.next fs max_fs true
    | Lprologue | Lepilogue_open | Lepilogue_close
    | Lop
        ( Move | Spill | Reload | Opaque | Begin_region | End_region | Dls_get
        | Tls_get | Domain_index | Thread_self_id | Poll | Pause
        | Trace_pc_guard_gate | Trace_pc_guard _ | Const_int _ | Const_float32 _
        | Const_float _ | Const_symbol _ | Const_vec128 _ | Const_vec256 _
        | Const_vec512 _ | Const_mask _ | Load _
        | Store (_, _, _)
        | Intop _ | Int128op _
        | Intop_imm (_, _)
        | Intop_atomic _
        | Floatop (_, _)
        | Csel _ | Reinterpret_cast _ | Static_cast _ | Probe_is_enabled _
        | Specific _ | Name_for_debugger _ | Alloc _ )
    | Lcall_op (Ltailcall_ind | Ltailcall_imm _ | Lextcall _)
    | Lreloadretaddr | Lreturn | Llabel_for_jump_target _ | Llabel_for_dwarf _
    | Lbranch _ | Lcondbranch _ | Lcondbranch3 _ | Lswitch _ | Lentertrap
    | Lraise _ ->
      loop i.next fs max_fs nontail_flag
    | Lstackcheck _ ->
      (* should not be already present *)
      Misc.fatal_error
        "Emitaux.preproc_stack_check: Lstackcheck already present"
  in
  loop fun_body frame_size frame_size false

let add_stack_checks_if_needed (fundecl : Linear.fundecl) ~stack_offset
    ~stack_threshold_size ~trap_size =
  let frame_size =
    Proc.frame_size ~stack_offset ~num_stack_slots:fundecl.fun_num_stack_slots
      ~contains_calls:fundecl.fun_contains_calls
  in
  let { max_frame_size; contains_nontail_calls } =
    preproc_stack_check ~fun_body:fundecl.fun_body ~frame_size ~trap_size
  in
  let insert_stack_check =
    if Config.no_stack_checks
    then
      Domainstate.stack_guard_stride > 0
      && max_frame_size >= Domainstate.stack_guard_stride
    else contains_nontail_calls || max_frame_size >= stack_threshold_size
  in
  if insert_stack_check
  then
    let check =
      (* CR mshinwell: These availability sets aren't taking into account any
         potential clobbers by the stack check. *)
      Linear.instr_cons
        (Lstackcheck { max_frame_size_bytes = max_frame_size })
        [||] [||] ~available_before:fundecl.fun_body.available_before
        ~available_across:fundecl.fun_body.available_across fundecl.fun_body
        ~phantom_available_before:fundecl.fun_body.phantom_available_before
    in
    (* The check is at function entry, where the argument registers are live:
       the emitter must preserve them if the stack is reallocated. *)
    { fundecl with fun_body = { check with live = fundecl.fun_args } }
  else fundecl

let stapsdt_base_emitted = ref false

let emit_stapsdt_base_section () =
  let module D = Asm_targets.Asm_directives in
  let module S = Asm_targets.Asm_symbol in
  if not !stapsdt_base_emitted
  then (
    stapsdt_base_emitted := true;
    D.switch_to_section Stapsdt_base;
    (* Note that the Stapsdt symbols do not follow the usual symbol encoding
       convention. Hence, in this rare case, we create the symbol as a raw
       symbol for which no subsequent encoding will be done.*)
    let stapsdt_sym = S.Predef.stapsdt_base in
    if not (Target_system.is_macos ())
    then (
      D.weak stapsdt_sym;
      D.hidden stapsdt_sym);
    D.define_symbol_label ~section:Stapsdt_base stapsdt_sym;
    D.space ~bytes:1;
    D.size_const stapsdt_sym
      1L (* 1 byte; alternative would be . - _.stapsdt.base *))

let emit_elf_note ~section ~owner ~typ ~emit_desc =
  let module D = Asm_targets.Asm_directives in
  let module L = Asm_targets.Asm_label in
  let bytes = if Target_system.is_macos () then 8 else 4 in
  D.align ~fill:Zero ~bytes;
  let a = L.create section in
  let b = L.create section in
  let c = L.create section in
  let d = L.create section in
  D.between_labels_32_bit ~upper:b ~lower:a ();
  D.between_labels_32_bit ~upper:d ~lower:c ();
  D.int32 typ;
  D.define_label a;
  D.string (owner ^ "\000");
  D.define_label b;
  D.align ~fill:Zero ~bytes;
  D.define_label c;
  emit_desc ();
  D.define_label d;
  D.align ~fill:Zero ~bytes

type emit_data_item_actions =
  { global_maybe_protected : Asm_targets.Asm_symbol.t -> unit;
    symbol_defined : string -> unit;
    symbol_used : string -> unit
  }

let symbol_of_cmm_symbol (s : Cmm.symbol) : Asm_targets.Asm_symbol.t =
  let visibility : Asm_targets.Asm_symbol.visibility =
    (* [Weak] is treated as [Global] in [Asm_symbol.visibility]: at reference
       sites the linker does not distinguish them, and [Asm_symbol.visibility]
       is only used as an informational tag. [.weak] / COMDAT emission for
       [Weak] definitions is handled separately. *)
    match s.sym_global with
    | Cmm.Global | Cmm.Weak -> Global
    | Cmm.Local -> Local
  in
  Asm_targets.Asm_symbol.create ~visibility s.sym_name

let emit_data_item actions (d : Cmm.data_item) =
  let module D = Asm_targets.Asm_directives in
  let module L = Asm_targets.Asm_label in
  match d with
  | Cdefine_symbol s -> (
    let sym = symbol_of_cmm_symbol s in
    match s.sym_global with
    | Local -> D.define_label (L.create_label_for_local_symbol Data sym)
    | Global ->
      actions.global_maybe_protected sym;
      actions.symbol_defined s.sym_name;
      D.define_joint_label_and_symbol ~section:Data sym
    | Weak ->
      (* Only functions are deduplicated across units; see [Cmm.is_global]. *)
      Misc.fatal_errorf "Weak data symbols are not supported (symbol %s)"
        s.sym_name)
  | Cint8 n -> D.int8 (Numbers.Int8.of_int_exn n)
  | Cint16 n -> D.int16 (Numbers.Int16.of_int_exn n)
  | Cint32 n -> D.int32 (Numbers.Int64.to_int32_exn (Int64.of_nativeint n))
  (* CR mshinwell: Add [Targetint.of_nativeint] *)
  | Cint n -> D.targetint (Targetint.of_int64 (Int64.of_nativeint n))
  | Csingle bits -> D.float32_from_bits bits
  | Cdouble f -> D.float64 f
  (* SIMD vectors respect little-endian byte order *)
  | Cvec128 { word0; word1 } ->
    D.float64_from_bits word0;
    D.float64_from_bits word1
  | Cvec256 { word0; word1; word2; word3 } ->
    D.float64_from_bits word0;
    D.float64_from_bits word1;
    D.float64_from_bits word2;
    D.float64_from_bits word3
  | Cvec512 { word0; word1; word2; word3; word4; word5; word6; word7 } ->
    D.float64_from_bits word0;
    D.float64_from_bits word1;
    D.float64_from_bits word2;
    D.float64_from_bits word3;
    D.float64_from_bits word4;
    D.float64_from_bits word5;
    D.float64_from_bits word6;
    D.float64_from_bits word7
  | Csymbol_address s -> (
    actions.symbol_used s.sym_name;
    let sym = symbol_of_cmm_symbol s in
    match s.sym_global with
    | Global | Weak -> D.symbol sym
    | Local -> D.label (L.create_label_for_local_symbol Data sym))
  | Csymbol_offset (s, o) -> (
    actions.symbol_used s.sym_name;
    let sym = symbol_of_cmm_symbol s in
    match s.sym_global with
    | Global | Weak ->
      D.symbol_plus_offset ~offset_in_bytes:(Targetint.of_int_exn o) sym
    | Local ->
      D.label_plus_offset ~offset_in_bytes:(Targetint.of_int_exn o)
        (L.create_label_for_local_symbol Data sym))
  | Cstring s -> D.string s
  | Cskip n -> D.space ~bytes:n
  | Calign n -> D.align ~fill:Zero ~bytes:n

let reset () =
  reset_debug_info ();
  frame_descriptors := [];
  stapsdt_base_emitted := false
