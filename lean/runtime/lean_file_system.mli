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

(*= OxCaml-Written-By: ai:fable-5.2
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Files and directories for the Lean runtime: the functions of Lean's [IO.FS]
    that take paths. *)

(** Removes a file: [IO.FS.removeFile]. *)
val lean_io_remove_file : string -> unit Lean_io_error.io

(** Creates a directory: [IO.FS.createDir]. *)
val lean_io_create_dir : string -> unit Lean_io_error.io

(** Removes an empty directory: [IO.FS.removeDir]. *)
val lean_io_remove_dir : string -> unit Lean_io_error.io

(** Renames a file or directory, replacing the target: [IO.FS.rename]. *)
val lean_io_rename : string -> string -> unit Lean_io_error.io

(** Renames a file or directory atomically, failing if the target exists:
    [IO.FS.renameIfNew]. As in Lean, this fails where neither the operating
    system nor the file system supports such a rename. *)
val lean_io_rename_if_new : string -> string -> unit Lean_io_error.io

(** Creates the second path as a hard link to the file at the first:
    [IO.FS.hardLink]. *)
val lean_io_hard_link : string -> string -> unit Lean_io_error.io

(** Sets the permission bits of a file to the given mode:
    [IO.Prim.setAccessRights]. *)
val lean_chmod : string -> int# -> unit Lean_io_error.io

(** The entries of a directory, as pairs of the path of the directory and the
    name of the entry. Invalid UTF-8 in a name is replaced by U+FFFD. For
    [Lean_runtime]. *)
val read_dir_entries : string -> (string * string) list Lean_io_error.io

(** The working directory of the process: [IO.currentDir]. *)
val lean_io_current_dir : unit -> string Lean_io_error.io

(** The canonical absolute path of a file, with symbolic links resolved:
    [IO.FS.realPath]. As in Lean, a failure to resolve the path is reported as
    no such file, and a NUL byte in the path as an invalid argument. Invalid
    UTF-8 in the result is replaced by U+FFFD, so the result may not name the
    file. *)
val lean_io_realpath : string -> string Lean_io_error.io

(** The path of the program being run: [IO.appPath]. On Linux it is the target
    of [/proc/self/exe], which has [(deleted)] appended once the file of the
    program has been removed. Elsewhere it is the name that the program was
    started with, without its symbolic links. *)
val lean_io_app_path : unit -> string Lean_io_error.io

(** Lean's [IO.FS.SystemTime] and [IO.FS.Metadata], which Lean code reads. *)
type system_time = private
  { sec : Lean_nat.lean_int;
    nsec : int#
  }

(** Lean's [IO.FS.Metadata]: the times of last access and modification, the size
    in bytes, the number of hard links and the [IO.FS.FileType] ([dir], [file],
    [symlink] or [other], numbered from 0). *)
type metadata = private
  { accessed : system_time;
    modified : system_time;
    byte_size : int64_u;
    num_links : int64_u;
    file_type : int#
  }

(** The metadata of a file, following symbolic links:
    [System.FilePath.metadata]. The times are rounded to the precision of a
    [float]. *)
val lean_io_metadata : string -> metadata Lean_io_error.io

(** The metadata of a file, or of a symbolic link itself:
    [System.FilePath.symlinkMetadata]. The times are rounded to the precision of
    a [float]. *)
val lean_io_symlink_metadata : string -> metadata Lean_io_error.io

(** Creates a new empty file, readable and writable only by its owner, in the
    directory for temporary files: [IO.FS.createTempFile]. Returns a handle open
    for reading and writing the file, and the path of the file. *)
val lean_io_create_tempfile :
  unit -> (Lean_handle.handle * string) Lean_io_error.io

(** Creates a new directory, usable only by its owner, in the directory for
    temporary files, and returns its path: [IO.FS.createTempDir]. *)
val lean_io_create_tempdir : unit -> string Lean_io_error.io
