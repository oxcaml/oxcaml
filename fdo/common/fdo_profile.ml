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

module Hash = Fdo_counter.Position_hash

exception Error of string

(*= The on-disk format. Integers are little-endian: "u32" is an unsigned 32-bit
    count or hash, "i64" a signed 64-bit count and "u64" an absolute file
    offset.

    header:
      magic number      its last byte is the version
      roots             u64    offset of the root index
      call targets      u64    offset of the call-target index
      bodies            u64    offset of the body index
    nodes, each child before its parent:
      children          u32 n, then n x entry, sorted by unsigned hash
    root index:         u32 n, then n x entry, sorted by unsigned hash
    call-target index:  same layout as the root index, with all counts 0. Each
                        root is a call site, and its children are the entry
                        positions of functions reached from that site.
    body index:         u32 n, then n x (entry position hash u32, body hash u32),
                        sorted by unsigned hash

    entry:
      hash              u32    of the position on the edge into the node
      count             i64    of the paths through the node
      node              u64    offset of the node's children

    A node's count lives in the entry that leads to it. Computing how many paths
    end at a node (its count minus its children's counts) therefore only reads
    its children array, without following each child's offset. *)

let magic_number = "oxcaml-fdo-profile\002"

type bigstring =
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

(* The bytes of a profile. Every read is bounds-checked, so that a corrupted
   file cannot make a read escape the data. *)
module Raw = struct
  type t =
    { filename : string;
      data : bigstring
    }

  let corrupted t fmt =
    Printf.ksprintf
      (fun message ->
        raise
          (Error
             (Printf.sprintf "Corrupted FDO profile %s: %s" t.filename message)))
      fmt

  let length t = Bigarray.Array1.dim t.data

  let check_bounds t pos len =
    if pos < 0 || len < 0 || pos > length t - len
    then corrupted t "unexpected end of profile data"

  let byte t pos = Char.code (Bigarray.Array1.unsafe_get t.data pos)

  let u32_unchecked t pos =
    byte t pos
    lor (byte t (pos + 1) lsl 8)
    lor (byte t (pos + 2) lsl 16)
    lor (byte t (pos + 3) lsl 24)

  let u32 t pos =
    check_bounds t pos 4;
    u32_unchecked t pos

  let i64 t pos =
    check_bounds t pos 8;
    let lo = Int64.of_int (u32_unchecked t pos) in
    let hi = Int64.of_int (u32_unchecked t (pos + 4)) in
    Int64.logor lo (Int64.shift_left hi 32)

  let string t pos len =
    check_bounds t pos len;
    String.init len (fun i -> Bigarray.Array1.unsafe_get t.data (pos + i))

  (* Keeping offsets within [length t] avoids overflow in offset arithmetic. *)
  let offset t pos =
    let offset = i64 t pos in
    if Int64.unsigned_compare offset (Int64.of_int (length t)) > 0
    then corrupted t "file offset %Lu out of bounds" offset;
    Int64.to_int offset

  let hash t pos = Hash.of_int32 (Int32.of_int (u32 t pos))
end

(* An array of entries, sorted by unsigned hash. *)
module Entries = struct
  type t =
    { base : int;  (** The offset of the first entry. *)
      length : int;
      entry_size : int
    }

  let node_entry_size = 20

  let body_entry_size = 8

  (* Entries are identified by their offset, which is also the handle of the
     node they lead to. *)
  let entry { base; entry_size; _ } i = base + (entry_size * i)

  let hash_at raw t i = Raw.hash raw (entry t i)

  let iter t ~f =
    for i = 0 to t.length - 1 do
      f (entry t i)
    done

  (* Since entries are sorted by hash, this uses interpolation search over the
     hash we're looking for. This is nice since we rapidly converge to the
     correct memory page, meaning we don't fetch unnecessary pages compared to,
     say, vanilla binary search. *)
  let find raw t hash =
    let value hash =
      Int64.logand (Int64.of_int32 (Hash.to_int32 hash)) 0xffffffffL
    in
    let needle = value hash in
    let key i = Raw.hash raw (entry t i) in
    let rec linear lo hi =
      if lo > hi
      then None
      else if Hash.equal hash (key lo)
      then Some lo
      else linear (lo + 1) hi
    and search lo hi =
      if hi - lo < 8
      then linear lo hi
      else
        let lower = key lo and upper = key hi in
        if Hash.compare hash lower <= 0
        then if Hash.equal hash lower then Some lo else None
        else if Hash.compare hash upper >= 0
        then if Hash.equal hash upper then Some hi else None
        else
          (* [lower < hash < upper], so the divisor is positive. The product
             fits in 64 bits as an unsigned integer. *)
          let offset =
            Int64.(
              to_int
                (unsigned_div
                   (mul (of_int (hi - lo)) (sub needle (value lower)))
                   (sub (value upper) (value lower))))
          in
          let mid = max (lo + 1) (min (hi - 1) (lo + offset)) in
          match Hash.compare hash (key mid) with
          | 0 -> Some mid
          | c when c < 0 -> search lo (mid - 1)
          | _ -> search (mid + 1) hi
    in
    Option.map (entry t) (search 0 (t.length - 1))

  let read raw ~entry_size pos =
    let length = Raw.u32 raw pos in
    let base = pos + 4 in
    Raw.check_bounds raw base (entry_size * length);
    { base; length; entry_size }

  let end_ t = entry t t.length
end

(* A node, by the offset of the entry leading to it. *)
module Handle = struct
  let hash raw t = Raw.hash raw t

  let count raw t = Raw.i64 raw (t + 4)

  (* Children come before the entry leading to their parent, so that every walk
     down a trie ends, even in a corrupted profile. *)
  let children raw t =
    let children =
      Entries.read raw ~entry_size:Entries.node_entry_size
        (Raw.offset raw (t + 12))
    in
    if Entries.end_ children > t
    then Raw.corrupted raw "children after their parent";
    children

  (* Returns the counts of paths ending at [t] and continuing to children. *)
  let split raw t =
    let children = children raw t in
    let continuing =
      Seq.fold_left
        (fun acc i -> Int64.add acc (count raw (Entries.entry children i)))
        0L
        (Seq.init children.length Fun.id)
    in
    Int64.sub (count raw t) continuing, continuing

  let child raw t hash = Entries.find raw (children raw t) hash
end

type t =
  { raw : Raw.t;
    roots : Entries.t;
    call_roots : Entries.t;
    bodies : Entries.t
  }

let check_magic (raw : Raw.t) =
  let length = String.length magic_number in
  if Raw.length raw < length
  then raise (Error ("Not an FDO profile: " ^ raw.filename));
  let s = Raw.string raw 0 length in
  if not (String.equal s magic_number)
  then
    if
      String.equal
        (String.sub s 0 (length - 1))
        (String.sub magic_number 0 (length - 1))
    then raise (Error (raw.filename ^ " is an FDO profile of another version"))
    else raise (Error ("Not an FDO profile: " ^ raw.filename))

let of_data ~filename data =
  let raw = { Raw.filename; data } in
  check_magic raw;
  let index ~entry_size pos =
    Entries.read raw ~entry_size (Raw.offset raw pos)
  in
  let header = String.length magic_number in
  { raw;
    roots = index ~entry_size:Entries.node_entry_size header;
    call_roots = index ~entry_size:Entries.node_entry_size (header + 8);
    bodies = index ~entry_size:Entries.body_entry_size (header + 16)
  }

let mmap : (string -> bigstring) option ref = ref None

let register_mmap f = mmap := Some f

let read_file filename =
  In_channel.with_open_bin filename (fun ic ->
      let length = Int64.to_int (In_channel.length ic) in
      let data =
        Bigarray.Array1.create Bigarray.char Bigarray.c_layout length
      in
      match In_channel.really_input_bigarray ic data 0 length with
      | Some () -> data
      | None ->
        raise
          (Error
             ("Corrupted FDO profile " ^ filename
            ^ ": unexpected end of profile data")))

let map_or_read filename =
  match !mmap with
  | None -> read_file filename
  | Some map_file -> (
    (* Mapping can fail (an empty file, an exotic file system); reading then
       either succeeds or reports a proper error. *)
    match map_file filename with
    | data -> data
    | exception _ -> read_file filename)

let load ~filename =
  match map_or_read filename with
  | data -> of_data ~filename data
  | exception Sys_error message ->
    raise (Error ("Cannot open FDO profile: " ^ message))

let find_root t hash = Entries.find t.raw t.roots hash

let body_hash_at t pos =
  Fdo_counter.Body_hash.of_int32 (Int32.of_int (Raw.u32 t.raw (pos + 4)))

let find_body t hash =
  Option.map (body_hash_at t) (Entries.find t.raw t.bodies hash)

module Body_status = struct
  type t =
    | Unknown_function
    | Same_body
    | Changed_body

  let to_string = function
    | Unknown_function -> "unknown"
    | Same_body -> "same"
    | Changed_body -> "changed"
end

let body_status t ~function_ ~body_hash : Body_status.t =
  match find_body t (Fdo_counter.Function.entry_position_hash function_) with
  | None -> Unknown_function
  | Some old ->
    if Fdo_counter.Body_hash.equal old body_hash
    then Same_body
    else Changed_body

(* Check whether [position] existed in the profiled build. Its function must
   appear in [t.bodies], and interior positions must match its body hash. *)
let position_existed t position =
  let function_ = Fdo_counter.Position.function_ position in
  match Fdo_counter.Position.body_hash position with
  | None ->
    Option.is_some
      (find_body t (Fdo_counter.Function.entry_position_hash function_))
  | Some body_hash -> (
    match body_status t ~function_ ~body_hash with
    | Same_body -> true
    | Unknown_function | Changed_body -> false)

module Bound = struct
  type t =
    { lower : float;
      upper : float;
      estimate : float option
    }

  let exact x = { lower = x; upper = x; estimate = Some x }

  let unbounded = { lower = 0.; upper = infinity; estimate = None }

  let print ppf { lower; upper; estimate } =
    Option.iter (fun e -> Format.fprintf ppf "%.0f " e) estimate;
    if Float.is_finite upper
    then Format.fprintf ppf "in %.0f..%.0f" lower upper
    else Format.fprintf ppf "in %.0f.." lower
end

(* CR-someday yusumez: If [counter] doesn't exist in the profile and it is
   specialized, we should be able to fall back to gradually more unspecialized
   versions. The counter representation will change once the whole FDO stack
   lands, at which point it will be easier to do this. *)
(* The count of the paths from the root [node] through [context]. *)
let count_in_context t node context : Bound.t =
  let float = Int64.to_float in
  (* - [lost]: paths that ended early at ancestor nodes due to missing context.
     They may belong to this counter, so they widen [upper].

     - [scale]: cumulative factor scaling [count] for the estimate, assuming
     lost paths at each step split across children like continuing paths. *)
  let rec descend node ~lost ~scale : _ -> Bound.t = function
    | [] ->
      let count = float (Handle.count t.raw node) in
      let upper = count +. float lost in
      { lower = count;
        upper;
        estimate = Some (Float.min upper (count *. scale))
      }
    | position :: rest -> (
      let ending, continuing = Handle.split t.raw node in
      let lost = Int64.add lost ending in
      match Handle.child t.raw node (Fdo_counter.Position.hash position) with
      | Some child ->
        let scale =
          if Int64.equal continuing 0L
          then scale
          else scale *. float (Int64.add ending continuing) /. float continuing
        in
        descend child ~lost ~scale rest
      | None ->
        (* If [position] existed in the profiled build, [continuing] paths are
           for other contexts. Otherwise they could belong to this counter. *)
        if position_existed t position
        then { lower = 0.; upper = float lost; estimate = Some 0. }
        else
          { lower = 0.;
            upper = float (Int64.add lost continuing);
            estimate = None
          })
  in
  descend node ~lost:0L ~scale:1. context

let count t counter : Bound.t =
  let position = Fdo_counter.position counter in
  match find_root t (Fdo_counter.Position.hash position) with
  | Some node -> count_in_context t node (Fdo_counter.inlining_stack counter)
  | None ->
    if position_existed t position then Bound.exact 0. else Bound.unbounded

let call_targets t callsite =
  match
    Entries.find t.raw t.call_roots
      (Fdo_counter.Position.hash (Fdo_counter.position callsite))
  with
  | None -> []
  | Some node ->
    (* Look up each callee's entry in the calling context of [callsite]. *)
    let context =
      Fdo_counter.position callsite :: Fdo_counter.inlining_stack callsite
    in
    let children = Handle.children t.raw node in
    List.init children.length (Entries.hash_at t.raw children)
    |> List.filter_map (fun callee ->
        Option.map
          (fun root -> callee, count_in_context t root context)
          (find_root t callee))

let print_tries ~name ppf t =
  let rec print_entries ~depth entries =
    Entries.iter entries ~f:(fun node ->
        let count = Handle.count t.raw node in
        let ending, _ = Handle.split t.raw node in
        Format.fprintf ppf "%s%s: %Ld%s@."
          (String.make (2 * depth) ' ')
          (name (Handle.hash t.raw node))
          count
          (if Int64.equal ending 0L || Int64.equal ending count
           then ""
           else Printf.sprintf ", %Ld without further context" ending);
        print_entries ~depth:(depth + 1) (Handle.children t.raw node))
  in
  print_entries ~depth:1 t.roots

let print ~name ppf t =
  print_tries ~name ppf t;
  Format.fprintf ppf "bodies:@.";
  Entries.iter t.bodies ~f:(fun pos ->
      Format.fprintf ppf "  %s %a@."
        (name (Raw.hash t.raw pos))
        Fdo_counter.Body_hash.print (body_hash_at t pos));
  Format.fprintf ppf "call targets:@.";
  Entries.iter t.call_roots ~f:(fun node ->
      Format.fprintf ppf "  %s@." (name (Handle.hash t.raw node));
      Entries.iter (Handle.children t.raw node) ~f:(fun callee ->
          Format.fprintf ppf "    %s@." (name (Handle.hash t.raw callee))))

module Writer = struct
  module Node = struct
    type t =
      { mutable count : int64;
        children : t Hash.Tbl.t
      }

    let create () = { count = 0L; children = Hash.Tbl.create 4 }

    let child table hash =
      match Hash.Tbl.find_opt table hash with
      | Some node -> node
      | None ->
        let node = create () in
        Hash.Tbl.add table hash node;
        node
  end

  type t =
    { roots : Node.t Hash.Tbl.t;
      bodies : Fdo_counter.Body_hash.t Hash.Tbl.t
    }

  let create () = { roots = Hash.Tbl.create 1024; bodies = Hash.Tbl.create 256 }

  let add_body t ~entry body_hash =
    if not (Hash.Tbl.mem t.bodies entry)
    then Hash.Tbl.add t.bodies entry body_hash

  let add_path roots path ~count =
    let (_ : Node.t Hash.Tbl.t) =
      List.fold_left
        (fun table hash ->
          let (node : Node.t) = Node.child table hash in
          node.count <- Int64.add node.count count;
          node.children)
        roots path
    in
    ()

  let add t path ~count = add_path t.roots path ~count

  (* Invert the first level of function-entry tries to map each call site to the
     function entries it reached. *)
  let call_targets t =
    let index = Hash.Tbl.create 256 in
    Hash.Tbl.iter
      (fun callee (node : Node.t) ->
        if Hash.is_function_entry callee
        then
          Hash.Tbl.iter
            (fun callsite _ -> add_path index [callsite; callee] ~count:0L)
            node.children)
      t.roots;
    index

  let sorted table =
    Hash.Tbl.fold (fun hash value acc -> (hash, value) :: acc) table []
    |> List.sort (fun (a, _) (b, _) -> Hash.compare a b)

  let add_u32 buf n = Buffer.add_int32_le buf (Int32.of_int n)

  let add_offset buf n = Buffer.add_int64_le buf (Int64.of_int n)

  let add_hash buf hash = Buffer.add_int32_le buf (Hash.to_int32 hash)

  let add_entry buf (hash, (node : Node.t), offset) =
    add_hash buf hash;
    Buffer.add_int64_le buf node.count;
    add_offset buf offset

  let add_entries buf entries =
    add_u32 buf (List.length entries);
    List.iter (add_entry buf) entries

  (* Emit subtrees bottom-up into [body] (starting at file offset [base]) so
     child offsets are known before writing their parent's entries. *)
  let rec emit_nodes body ~base table =
    List.map
      (fun (hash, (node : Node.t)) ->
        let children = emit_nodes body ~base node.children in
        let offset = base + Buffer.length body in
        add_entries body children;
        hash, node, offset)
      (sorted table)

  let serialize t =
    let header_size = String.length magic_number + 24 in
    let body = Buffer.create 65536 in
    let roots = emit_nodes body ~base:header_size t.roots in
    let call_roots = emit_nodes body ~base:header_size (call_targets t) in
    let roots_offset = header_size + Buffer.length body in
    add_entries body roots;
    let call_roots_offset = header_size + Buffer.length body in
    add_entries body call_roots;
    let bodies_offset = header_size + Buffer.length body in
    let bodies = sorted t.bodies in
    add_u32 body (List.length bodies);
    List.iter
      (fun (hash, body_hash) ->
        add_hash body hash;
        Buffer.add_int32_le body (Fdo_counter.Body_hash.to_int32 body_hash))
      bodies;
    let header = Buffer.create header_size in
    Buffer.add_string header magic_number;
    add_offset header roots_offset;
    add_offset header call_roots_offset;
    add_offset header bodies_offset;
    header, body

  let write t ~filename =
    let header, body = serialize t in
    Out_channel.with_open_bin filename (fun oc ->
        Buffer.output_buffer oc header;
        Buffer.output_buffer oc body)

  module For_testing = struct
    let to_profile t =
      let header, body = serialize t in
      let contents = Buffer.contents header ^ Buffer.contents body in
      of_data ~filename:"<in-memory profile>"
        (Bigarray.Array1.init Bigarray.char Bigarray.c_layout
           (String.length contents) (String.get contents))
  end
end

let () =
  Location.register_error_of_exn (function
    | Error message ->
      Some (Location.error_of_printer_file Format_doc.pp_print_text message)
    | _ -> None)
