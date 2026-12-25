(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                   Jeremie Dimino, Jane Street Europe                   *)
(*                                                                        *)
(*   Copyright 2018 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Management of include directories.

    This module offers a high level interface to locating files in the load
    path, which is constructed from [-I] and [-H] command line flags and a few
    other parameters.

    It makes the assumption that the contents of include directories
    doesn't change during the execution of the compiler.
*)

(* CR aodintsov/mshinwell: merge the remaining oxcaml changes
   upstream *)

type visibility = Visible | Hidden

type include_flags =
  { visibility : visibility;
    cmx_guaranteed : bool }

val add_dir : include_flags -> string -> unit
(** Add a directory to the end of the load path (i.e. at lowest priority.) *)

val remove_dir : string -> unit
(** Remove a directory from the load path *)

val reset : unit -> unit
(** Remove all directories *)

module Dir : sig
  type t
  (** Represent one directory in the load path. *)

  val create : include_flags -> string -> t

  val basenames : t -> string list
  (** All the files in that directory. This doesn't include files in
      sub-directories of this directory. *)
end

type auto_include_callback =
  (Dir.t -> string -> string option) -> string -> string
(** The type of callback functions on for [init ~auto_include] *)

val no_auto_include : auto_include_callback
(** No automatic directory inclusion: misses in the load path raise [Not_found]
    as normal. *)

val init :
  auto_include:auto_include_callback
  -> visible:Clflags.include_dir list
  (** Visible include directories, from highest to lowest priority. *)
  -> hidden:Clflags.include_dir list
  (** Hidden include directories, from highest to lowest priority. *)
  -> unit
(** Clears load path and repopulates it using provided include directories
    and build-system command-line flags (-I-manifest/-H-manifest/-H(x)-file).
    Additionally updates auto-include callback. *)

(* val auto_include_otherlibs :
  config:Mconfig.t -> (string -> unit) -> auto_include_callback *)
(** [auto_include_otherlibs alert] is a callback function to be passed to
    {!Load_path.init} and automatically adds [-I +lib] to the load path after
    calling [alert lib]. *)

val get_path_list : unit -> string list
(** Return the list of directories passed to [add_dir] so far. *)

type paths =
  { visible : Clflags.include_dir list;
    hidden : Clflags.include_dir list }

val get_paths : unit -> paths
(** Return the directories passed to [add_dir] so far. *)

val find : string -> string
(** Locate a file in the load path. Raise [Not_found] if the file
    cannot be found. This function is optimized for the case where the
    filename is a basename, i.e. doesn't contain a directory
    separator. *)

val find_normalized : string -> string
(** Same as [find], but search also for normalized unit name (see
    {!Misc.normalized_unit_filename}), i.e. if name is [Foo.ml], allow
    [/path/Foo.ml] and [/path/foo.ml] to match. *)

val find_normalized_with_include_flags : string -> string * include_flags
(** Same as [find_normalized], but also reports the [include_flags] of the
    load path entry the file was found in, e.g. whether it was found in a
    -I directory (Visible) or a -H directory (Hidden) *)

val[@deprecated] add : Dir.t -> unit
(** Old name for {!append_dir} *)

val append_dir : Dir.t -> unit
(** [append_dir d] adds [d] to the end of the load path (i.e. at lowest
    priority. *)

val prepend_dir : Dir.t -> unit
(** [prepend_dir d] adds [d] to the start of the load path (i.e. at highest
    priority. *)

type dirs_and_files =
  { dirs : Dir.t list
  ; basenames : string list
  }

val get_visible : unit -> dirs_and_files
(** Same as [get_paths ()], except that it returns a [Dir.t list], and doesn't
    include the -H paths. *)

val basenames_of_listed_files : unit -> string list
(** The basenames that the load path maps to single files, as opposed to the
    files of include directories. These are the basenames of the entries of
    the manifests given with [-I-manifest] and [-H-manifest], of the manifests
    that these include, and of the options [-H-file] and [-Hx-file]. Visible
    and hidden entries are both listed, in no particular order, and a basename
    can occur more than once. The file of a basename is the one that {!find}
    returns. This function reads the hidden manifests that no lookup has
    needed so far. The basenames of [-H-file] and [-Hx-file] are those of the
    flags at the time of the call, so the function is to be called after
    {!init}, with the flags unchanged since then. *)

module For_testing : sig
  exception Parse_error of string

  val split_and_unescape : buffer:Buffer.t -> string -> string list
  val set_manifest_files_root : string option -> unit
end
