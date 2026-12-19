(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

open Lean_io_error

external untag : int -> int# = "%untag_int"

external tag : int# -> int = "%tag_int"

external unbox_int64 : int64 -> int64_u = "%unbox_int64"

let lean_io_remove_file path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.unlink path)

let lean_io_create_dir path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.mkdir path 0o777)

(* A directory that looks empty to the program may still contain a file that a
   dropped handle keeps open. On NFS, a file removed while it is open remains in
   its directory under another name until it is closed. If the directory is not
   empty and some handle is open, the unreachable handles are therefore closed
   and the removal is tried once more. *)
let lean_io_remove_dir path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () ->
      try Unix.rmdir path
      with
      | Unix.Unix_error ((ENOTEMPTY | EEXIST), _, _)
      when Lean_handle.any_open ()
      ->
        Lean_handle.close_unreachable_if_due ();
        Unix.rmdir path)

let lean_io_rename source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:(source ^ " and/or " ^ target) (fun () ->
      Unix.rename source target)

(* Lean renames atomically without replacing the target, which [Unix] cannot do
   (see [lean_file_stubs.c]). As in Lean, there is no non-atomic fallback: this
   fails where neither the operating system nor the file system supports such a
   rename. *)
external rename_if_new : string -> string -> unit = "lean_rename_if_new"

let lean_io_rename_if_new source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:(source ^ " and/or " ^ target) (fun () ->
      rename_if_new source target)

let lean_io_hard_link source target =
  without_nul [source; target] @@ fun () ->
  protect ~file:source (fun () -> Unix.link source target)

let lean_chmod path mode =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () -> Unix.chmod path (tag mode))

(* The entries are in the order returned by [readdir]. Here and below, the names
   returned by the system are converted to valid UTF-8, as in Lean. *)
let read_dir_entries path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () ->
      let dir = Lean_handle.retry_out_of_files (fun () -> Unix.opendir path) in
      let rec entries acc =
        match Unix.readdir dir with
        | "." | ".." -> entries acc
        | name -> entries ((path, Lean_stream.make_valid_utf_8 name) :: acc)
        | exception End_of_file -> List.rev acc
      in
      Fun.protect ~finally:(fun () -> Unix.closedir dir) (fun () -> entries []))

let lean_io_current_dir () =
  protect (fun () -> Lean_stream.make_valid_utf_8 (Unix.getcwd ()))

(* As in Lean, any failure is reported as no such file. *)
let realpath path =
  match Unix.realpath path with
  | result -> Ok (Lean_stream.make_valid_utf_8 result)
  | exception Unix.Unix_error _ ->
    Error (No_file_or_directory (path, "", errno ENOENT))

let lean_io_realpath path = without_nul [path] @@ fun () -> realpath path

(* Lean locates the running program, and the C library names temporary files,
   differently on Linux and on macOS. *)
let linux = String.starts_with ~prefix:"linux" Lean_target.system

(* As in Lean, the path is read from the system at each call on Linux, where it
   follows the executable when it is renamed. Elsewhere it is the path that the
   program was started with, without its symbolic links. *)
let lean_io_app_path () =
  if linux
  then
    match Unix.readlink "/proc/self/exe" with
    | path -> Ok (Lean_stream.make_valid_utf_8 path)
    | exception Unix.Unix_error _ ->
      Error (User_error "failed to locate application")
  else
    match realpath Sys.executable_name with
    | Ok _ as path -> path
    | Error _ ->
      Error
        (User_error
           "failed to resolve symbolic links when locating application")

(* A time is [Int] seconds and [UInt32] nanoseconds. *)
type system_time =
  { sec : Lean_nat.lean_int;
    nsec : int#
  }

type metadata =
  { accessed : system_time;
    modified : system_time;
    byte_size : int64_u;
    num_links : int64_u;
    file_type : int#
  }

(* Times are rounded to the precision of a [float], about a tenth of a
   microsecond. *)
let system_time t =
  let sec = Float.floor t in
  let nsec = Int.min (Float.to_int ((t -. sec) *. 1e9)) 999_999_999 in
  { sec = Lean_nat.int_of_int (Float.to_int sec); nsec = untag nsec }

let metadata ~lstat path =
  without_nul [path] @@ fun () ->
  protect ~file:path (fun () ->
      let stat = if lstat then Unix.LargeFile.lstat else Unix.LargeFile.stat in
      let st = stat path in
      let file_type =
        match st.st_kind with
        | S_DIR -> 0
        | S_REG -> 1
        | S_LNK -> 2
        | S_CHR | S_BLK | S_FIFO | S_SOCK -> 3
      in
      { accessed = system_time st.st_atime;
        modified = system_time st.st_mtime;
        byte_size = unbox_int64 st.st_size;
        num_links = unbox_int64 (Int64.of_int st.st_nlink);
        file_type = untag file_type
      })

let lean_io_metadata path = metadata ~lstat:false path

let lean_io_symlink_metadata path = metadata ~lstat:true path

(* The directory for temporary files, as libuv's [uv_os_tmpdir] chooses it: the
   value of the first of these variables that is set, even if it is empty, or
   /tmp if none is set. One trailing slash is removed from a longer value. *)
let temp_dir_name () =
  let dir =
    match List.find_map Sys.getenv_opt ["TMPDIR"; "TMP"; "TEMP"; "TEMPDIR"] with
    | Some dir -> dir
    | None -> "/tmp"
  in
  let length = String.length dir in
  if length > 1 && dir.[length - 1] = '/'
  then String.sub dir 0 (length - 1)
  else dir

(* Creates a file named after Lean's pattern [tmp.XXXXXXXX] in the directory for
   temporary files with [make], trying other names while the name is taken, as
   [mkstemp] and [mkdtemp] do. The C library replaces the X at the end of the
   pattern with random letters and digits: all of them on macOS, and the last
   six on Linux. As in Lean, an empty name for the directory is an error. *)
let make_temporary make =
  let random = Random.State.make_self_init () in
  let dir = temp_dir_name () in
  if String.equal dir "" then raise (Unix.Unix_error (ENOENT, "mkstemp", ""));
  let dir = if String.ends_with ~suffix:"/" dir then dir else dir ^ "/" in
  let characters =
    "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
  in
  let random_part count =
    String.init count (fun _ ->
        characters.[Random.State.int random (String.length characters)])
  in
  let rec attempt tries =
    let name =
      if linux then "tmp.XX" ^ random_part 6 else "tmp." ^ random_part 8
    in
    let path = dir ^ name in
    match make path with
    | result -> path, result
    | exception Unix.Unix_error (EEXIST, _, _) when tries > 0 ->
      attempt (tries - 1)
  in
  attempt 100

(* As in Lean, the handle is created from the descriptor that created the file.
   The file is removed if the handle cannot be created. *)
let lean_io_create_tempfile () =
  protect (fun () ->
      Lean_handle.retry_out_of_files (fun () ->
          let flags = Unix.[O_RDWR; O_CREAT; O_EXCL; O_CLOEXEC] in
          let path, fd =
            make_temporary (fun path -> Unix.openfile path flags 0o600)
          in
          match Lean_handle.handle_of_descr fd flags with
          | handle -> handle, Lean_stream.make_valid_utf_8 path
          | exception exn ->
            (try Unix.unlink path with Unix.Unix_error _ -> ());
            raise exn))

let lean_io_create_tempdir () =
  protect (fun () ->
      let path, () = make_temporary (fun path -> Unix.mkdir path 0o700) in
      Lean_stream.make_valid_utf_8 path)
