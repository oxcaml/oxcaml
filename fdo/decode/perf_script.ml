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

(* Each sample is printed as the period, the ip and the branch stack entries on
   one line, or, when the profile has call chains (perf record --call-graph), as
   the period alone on a line, then one tab-indented line per call chain frame,
   then the branch stack entries on a line. The ip and the frames are
   hexadecimal without prefix; an entry is <from>/<to>/<flags...> (the flags
   vary with the perf version and are ignored), most recent first.

   The ip is not used: only Intel's LBR (and the tests' emulator) freezes the
   branch stack at the sampled instruction.

   A position-independent executable is loaded at an address chosen at run time,
   separately in every process, so the sampled addresses differ from the
   link-time ones of the metadata. With the executable, the profile is read with
   its mmap and task events, which say where each process mapped which part of
   the file, and every address is translated to the link-time address of the
   same byte of the executable. Addresses in other code (the C library, the
   kernel) become [foreign].

   Samples are delivered as they are, without aggregating or reordering their
   branches: the decoder needs the execution order to track calls. *)

module Branch = struct
  type t =
    { source : int64;
      target : int64
    }
end

module Sample = struct
  type t =
    { count : int64;
      branches : Branch.t list
    }
end

module Executable = struct
  type t =
    { path : string;
      address_of_offset : int64 -> int64 option
    }

  (* The paths perf may name the executable by: as given, and resolved. *)
  let paths t =
    match Unix.realpath t.path with
    | realpath -> [t.path; realpath]
    | exception Unix.Unix_error _ -> [t.path]
end

let foreign = -1L

(* A mapping of part of the executable into a process: the bytes from file
   offset [offset] are at runtime addresses [start, start + size). *)
module Mapping = struct
  type t =
    { start : int64;
      size : int64;
      offset : int64
    }

  let file_offset t address =
    if
      Int64.compare t.start address <= 0
      && Int64.compare address (Int64.add t.start t.size) < 0
    then Some (Int64.add t.offset (Int64.sub address t.start))
    else None
end

(* The mappings of the executable in every process seen so far. *)
module Processes = struct
  module Pid_tbl = Hashtbl.Make (Int)

  type t = Mapping.t list Pid_tbl.t

  let create () : t = Pid_tbl.create 16

  let mappings t pid = Option.value (Pid_tbl.find_opt t pid) ~default:[]

  let add_mapping t pid mapping =
    Pid_tbl.replace t pid (mapping :: mappings t pid)

  (* The child inherits the parent's mappings, until it execs. *)
  let fork t ~parent ~child =
    if child <> parent
    then
      Option.iter
        (fun mappings -> Pid_tbl.replace t child mappings)
        (Pid_tbl.find_opt t parent)

  (* A new image: its mappings follow, the old ones are gone. *)
  let exec t pid = Pid_tbl.remove t pid

  let is_empty t = Pid_tbl.length t = 0

  let translate t (executable : Executable.t) ~pid address =
    List.find_map
      (fun mapping ->
        Option.bind
          (Mapping.file_offset mapping address)
          executable.address_of_offset)
      (mappings t pid)
    |> Option.value ~default:foreign
end

let split_nonempty c s =
  String.split_on_char c s |> List.filter (fun s -> not (String.equal s ""))

let drop_prefix ~prefix s =
  if String.starts_with ~prefix s
  then
    Some
      (String.sub s (String.length prefix)
         (String.length s - String.length prefix))
  else None

(* The suffix of [s] starting at the first occurrence of [sub], if any. *)
let suffix_from ~sub s =
  let n = String.length sub in
  Seq.init (String.length s - n + 1) Fun.id
  |> Seq.find (fun i -> String.equal (String.sub s i n) sub)
  |> Option.map (fun i -> String.sub s i (String.length s - i))

(* The parts of an event line (perf script --show-mmap-events
   --show-task-events), without its leading pid:

   PERF_RECORD_MMAP2 pid/tid: [0xstart(0xsize) @ 0xpgoff ...]: perms path
   PERF_RECORD_MMAP pid/tid: [0xstart(0xsize) @ 0xpgoff]: perms path
   PERF_RECORD_FORK(pid:tid):(ppid:ptid) PERF_RECORD_COMM exec: name:pid/tid

   The others (COMM without exec, EXIT, ...) carry nothing needed here. *)
module Event = struct
  let fail line = failwith (Printf.sprintf "cannot parse perf event %S" line)

  let int64 ~line s =
    match Int64.of_string_opt s with Some n -> n | None -> fail line

  let int ~line s =
    match int_of_string_opt (String.trim s) with
    | Some n -> n
    | None -> fail line

  (* The pid of "pid/tid" or "pid:tid". *)
  let pid ~line s =
    match split_nonempty '/' s @ split_nonempty ':' s with
    | pid :: _ -> int ~line pid
    | [] -> fail line

  (* [0xstart(0xsize) @ 0xpgoff ...] *)
  let mapping ~line inside : Mapping.t =
    match String.index_opt inside '(', String.index_opt inside ')' with
    | Some lp, Some rp when lp < rp -> (
      let start = int64 ~line (String.sub inside 0 lp) in
      let size = int64 ~line (String.sub inside (lp + 1) (rp - lp - 1)) in
      match
        split_nonempty ' '
          (String.sub inside (rp + 1) (String.length inside - rp - 1))
      with
      | "@" :: offset :: _ -> { start; size; offset = int64 ~line offset }
      | _ -> fail line)
    | _ -> fail line

  let mmap ~line ~paths processes rest =
    match String.index_opt rest '[', String.index_opt rest ']' with
    | Some lb, Some rb when lb < rb -> (
      let pid = pid ~line (String.trim (String.sub rest 0 lb)) in
      let mapping = mapping ~line (String.sub rest (lb + 1) (rb - lb - 1)) in
      match
        split_nonempty ' '
          (String.sub rest (rb + 1) (String.length rest - rb - 1))
      with
      | ":" :: perms :: path ->
        if String.contains perms 'x' && List.mem (String.concat " " path) paths
        then Processes.add_mapping processes pid mapping
      | _ -> fail line)
    | _ -> fail line

  let fork ~line processes rest =
    match
      split_nonempty ':'
        (String.map (function '(' | ')' -> ' ' | c -> c) rest)
    with
    | child :: _ :: parent :: _ ->
      Processes.fork processes ~parent:(int ~line parent)
        ~child:(int ~line child)
    | _ -> fail line

  let exec ~line processes rest =
    match String.rindex_opt rest ':' with
    | Some i ->
      Processes.exec processes
        (pid ~line (String.sub rest (i + 1) (String.length rest - i - 1)))
    | None -> fail line

  let handle ~paths processes line =
    let handlers =
      [ "PERF_RECORD_MMAP2 ", mmap ~line ~paths processes;
        "PERF_RECORD_MMAP ", mmap ~line ~paths processes;
        "PERF_RECORD_FORK", fork ~line processes;
        "PERF_RECORD_COMM exec: ", exec ~line processes ]
    in
    List.find_map
      (fun (prefix, handle) -> Option.map handle (drop_prefix ~prefix line))
      handlers
    |> Option.value ~default:()
end

(* The state of the reader between lines: the mappings, and the pid and period
   of a sample whose branch stack is still to come (after its call chain). *)
type state =
  { executable : Executable.t option;
    paths : string list;
    processes : Processes.t;
    mutable pending : (int * int64) option
  }

let is_entry token = String.contains token '/'

let handle_line state line ~f =
  let fail () = failwith (Printf.sprintf "cannot parse sample %S" line) in
  let int64 s =
    match Int64.of_string_opt s with Some n -> n | None -> fail ()
  in
  let hex s = ignore (int64 ("0x" ^ s) : int64) in
  let tokens = split_nonempty ' ' (String.trim line) in
  match tokens with
  | [frame] when (not (is_entry frame)) && String.starts_with ~prefix:"\t" line
    ->
    (* A call chain frame. *)
    if Option.is_none state.pending then fail ();
    hex frame
  | _ -> (
    (* With the executable, every other line starts with the pid. *)
    let pid, tokens =
      match state.executable, tokens with
      | None, tokens -> 0, tokens
      | Some _, pid :: tokens when not (is_entry pid) -> (
        match int_of_string_opt pid with
        | Some pid -> pid, tokens
        | None -> fail ())
      | Some _, ([] | _ :: _) -> fail ()
    in
    let translate address =
      match state.executable with
      | None -> address
      | Some executable ->
        Processes.translate state.processes executable ~pid address
    in
    let branch token : Branch.t =
      match String.split_on_char '/' token with
      | source :: target :: _ ->
        { source = translate (int64 source); target = translate (int64 target) }
      | [_] | [] -> fail ()
    in
    let sample ~count entries =
      state.pending <- None;
      f { Sample.count; branches = List.map branch entries }
    in
    match tokens with
    | [] -> ()
    | event :: _ when String.starts_with ~prefix:"PERF_RECORD_" event -> (
      match suffix_from ~sub:"PERF_RECORD_" line with
      | Some event -> Event.handle ~paths:state.paths state.processes event
      | None -> fail ())
    | [period] when not (is_entry period) ->
      (* A sample with a call chain, whose frames and branch stack follow. *)
      state.pending <- Some (pid, int64 period)
    | first :: rest when not (is_entry first) -> (
      match rest with
      | ip :: entries when not (is_entry ip) ->
        hex ip;
        sample ~count:(int64 first) entries
      | entries -> sample ~count:(int64 first) entries)
    | entries ->
      let count =
        match state.pending with Some (_, period) -> period | None -> 1L
      in
      sample ~count entries)

let iter_channel ?executable ic ~f =
  let state =
    { executable;
      paths = Option.fold ~none:[] ~some:Executable.paths executable;
      processes = Processes.create ();
      pending = None
    }
  in
  In_channel.fold_lines (fun () line -> handle_line state line ~f) () ic;
  match executable with
  | Some (executable : Executable.t) when Processes.is_empty state.processes ->
    failwith
      (Printf.sprintf
         "the perf data has no mapping of %s; was it recorded running this \
          executable?"
         executable.path)
  | Some _ | None -> ()

let collect ~executable ~perf_data ~f =
  let args =
    [| "perf";
       "script";
       "-i";
       perf_data;
       "--no-demangle";
       "--show-mmap-events";
       "--show-task-events";
       "-F";
       "pid,period,ip,brstack"
    |]
  in
  let ic = Unix.open_process_args_in "perf" args in
  let saw_branches = ref false in
  (match
     iter_channel ~executable ic ~f:(fun (sample : Sample.t) ->
         if not (List.is_empty sample.branches) then saw_branches := true;
         f sample)
   with
  | () -> ()
  | exception exn ->
    ignore (Unix.close_process_in ic : Unix.process_status);
    raise exn);
  (match Unix.close_process_in ic with
  | WEXITED 0 -> ()
  | WEXITED _ | WSIGNALED _ | WSTOPPED _ ->
    failwith (Printf.sprintf "perf script -i %s failed" perf_data));
  if not !saw_branches
  then
    failwith
      (Printf.sprintf
         "%s has no branch stacks; record with perf record -j any,u" perf_data)
