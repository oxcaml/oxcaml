(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*           Pierre Chambart and Pierrick Couderc, OCamlPro               *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2020 OCamlPro SAS                                    *)
(*   Copyright 2014--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Handling of the names of compilation units, including associated "-for-pack"
   prefixes and instance arguments.

   By "compilation unit" we mean the code and data associated with the
   compilation of a single .ml source file: that is to say, file-level entities
   having OCaml semantics. The notion neither includes the special "startup"
   files nor external libraries. If the source file was compiled with
   "-parameter", then in addition to the compilation unit for the .ml file
   itself (the _base_), instantiation will produce further compilation units
   (the _instances_; see [create_instance]). *)

[@@@ocaml.warning "+a-9-40-41-42"]

module Name : sig
  (** The name of a compilation unit without any "-for-pack" prefix. *)
  type t

  (** Printing, comparison, sets, maps, etc. *)
  include Identifiable.S with type t := t

  (** [dummy] is a placeholder for units that does not have a valid name, as in
      the, or during initialisation of the compiler. It is not a valid
      identifier and thus cannot be generated through [of_string]. *)
  val dummy : t

  (** [of_string s] checks the given module name is a valid compilation unit
      name and generates its representation. *)
  val of_string : string -> t

  val to_string : t -> string

  val of_head_of_global_name : Global_module.Name.t -> t

  val of_head_of_global : Global_module.t -> t

  val of_parameter_name : Global_module.Parameter_name.t -> t

  val to_global_name : t -> Global_module.Name.t

  (** The name of the distinguished compilation unit for predefined exceptions.
  *)
  val predef_exn : t

  (** Print the name for use in error messages. Uses [Format_doc.formatter] and
      applies inline code styling. *)
  val print_as_inline_code : Format_doc.formatter -> t -> unit

  val print : Format_doc.formatter -> t -> unit
end

module Prefix : sig
  (** A pack name prefix, as specified to "-for-pack". Such a prefix may be
      empty. *)
  type t

  (** Printing, comparison, sets, maps, etc. *)
  include Identifiable.S with type t := t

  val empty : t

  (** [parse_for_pack p] returns the list of nested packed modules, as expressed
      in the syntax of the "-for-pack" argument. *)
  val parse_for_pack : string -> t

  (** Return the prefix specified to "-for-pack". Returns the empty prefix if no
      "-for-pack" was passed. *)
  val from_clflags : unit -> t

  (** Return the list of names comprising the prefix, outermost first. *)
  val to_list : t -> Name.t list

  val to_string : t -> string

  val is_empty : t -> bool

  val print : Format_doc.formatter -> t -> unit
end

(** The name of a compilation unit qualified with any "-for-pack" prefix that
    was specified when the unit was compiled. For example if compiling foo.ml
    with "-for-pack Baz.Bar", the corresponding value of type [t] would
    represent "Baz.Bar.Foo", with its [name] representing "Foo" and its [prefix]
    representing "Baz.Bar". *)
type t

(** Printing, comparison, sets, maps, etc. *)
include Identifiable.S with type t := t

val print : Format_doc.formatter -> t -> unit

(** Print only the name of the given compilation unit. *)
val print_name : Format_doc.formatter -> t -> unit

val print_debug : Format_doc.formatter -> t -> unit

(** Print the compilation unit for use in error messages. Uses
    [Format_doc.formatter] and applies inline code styling. *)
val print_as_inline_code : Format_doc.formatter -> t -> unit

(** Create a compilation unit with the given [name] (which is not encoded or
    mangled in any way). *)
val create : Prefix.t -> Name.t -> t

(** Convert a compilation unit to a prefix. Used to form a child of a pack. *)
val to_prefix : t -> Prefix.t

(** Combines [create] and [to_prefix]. *)
val create_child : t -> Name.t -> t

type argument =
  { param : Name.t;
    value : t
  }

(** Create a compilation unit that's an instantiation of another unit with given
    arguments. The arguments will be sorted alphabetically by parameter name. *)
val create_instance : t -> argument list -> t

(** Convert the compilation unit to a [Global_module.Name.t], if possible (which
    is to say, if its prefix is empty). *)
val to_global_name : t -> Global_module.Name.t option

(** Like [to_global_name] but throw a fatal error if there is a non-empty
    prefix. *)
val to_global_name_exn : t -> Global_module.Name.t

(** Create the compilation unit named by the given [Global_module.t]. Throws a
    fatal error if the global is not a complete instantiation, which is to say,
    if it has any hidden arguments at any depth. *)
val of_complete_global_exn : Global_module.t -> t

(** Create a compilation unit from the given [name]. No prefix is allowed;
    throws a fatal error if there is a "." in the name. (As a special case, a
    "." is allowed as the first character, to handle compilation units which
    take their names from hidden files.) *)
val of_string : string -> t

(** Create a global [Ident.t] representing this compilation unit. Only intended
    for use in bytecode; most uses of [Ident.t]s that are known to be global
    should simply use [t] instead. *)
val to_global_ident_for_bytecode : t -> Ident.t

(** Find whether one compilation unit has another as a child. That is, whether
    the other unit has this one as its path prefix. *)
val is_parent : t -> child:t -> bool

(** Find whether one compilation unit can access another directly, without going
    through a pack. Equivalently, find whether one unit's .cmx file is visible
    while compiling another. Access to a packed unit is allowed only "from
    inside the pack," which is to say, a unit can only access its own members
    and those of its ancestors, though not the ancestors themselves. Thought of
    as a node in a tree, this means a module can access its own children, its
    own siblings, and its ancestors' siblings.

    In terms of paths, in order for [X] to access [Y],

    (1) [Y]'s prefix must be equal to or a prefix of [X]'s full path, and (2)
    [Y] itself must not be (strictly) a prefix of [X] (though [X] and [Y] may be
    equal).

    For example:

    - [A.B.C] _can_ access [A.Q] because [A.Q] is a member of [A] and [A] is an
      ancestor of [A.B.C]. In other words, [A.Q]'s prefix is [A] and [A] is a
      prefix of [A.B.C].
    - [A.Q] _cannot_ access [A.B.C] because [A.B] is not a prefix of [A.Q].
    - [A.Q] _can_ however access [A.B], because [A] _is_ a prefix of [A.Q].
    - [A.Q] _can_ also access its own member, [A.Q.R], because [A.Q.R]'s prefix
      is exactly [A.Q].
    - [A.Q] _cannot_ access [A.Q.R.S], because [A.Q.R] is not a prefix of [A.Q].
    - [A.Q] _can_ access [F], since [F]'s prefix is the empty path, which is
      trivially a prefix of [A.Q].
    - [A.Q] _cannot_ access [F.G] (by criterion 1) or [A] (by criterion 2). *)
val can_access_by_name : t -> accessed_by:t -> bool

(** A clearer name for [can_access_by_name] when the .cmx file is what's of
    interest. *)
val can_access_cmx_file : t -> accessed_by:t -> bool

(*_ CR-someday lmaurer: Arguably [which_cmx_file] should return a different
  type, since "compilation unit for which we can load the .cmx" is an important
  constraint. *)

(** Determine which .cmx file to load for a given compilation unit. This is
    tricky in the case of packs. It can be done by lining up the desired
    compilation unit's full path (i.e. pack prefix then unit name) against the
    accessing unit's full path and observing when/if they diverge.

    This is only used for native code compilation. *)
val which_cmx_file : t -> accessed_by:t -> t

(** A distinguished compilation unit for initialisation of mutable state. *)
val dummy : t

(** A distinguished compilation unit for predefined exceptions. *)
val predef_exn : t

(** The name of the compilation unit, excluding any [for_pack_prefix]. *)
val name : t -> Name.t

(** The name of the compilation unit, excluding any [for_pack_prefix], as as a
    string. *)

(* CR mshinwell: Try to delete this as soon as the functor packs work is
   finished. *)
val name_as_string : t -> string

(** Whether the compilation unit is a name without any prefix or instance
    arguments. *)
val is_plain_name : t -> bool

(** Whether the compilation unit has the given name and neither a prefix nor any
    instance arguments. *)
val equal_to_name : t -> Name.t -> bool

(** The "-for-pack" prefix associated with the given compilation unit. *)
val for_pack_prefix : t -> Prefix.t

(** Replace the "-for-pack" prefix for the given compilation unit. *)
val with_for_pack_prefix : t -> Prefix.t -> t

(** Returns [true] iff the given compilation unit has a non-empty
    [for_pack_prefix]. *)
val is_packed : t -> bool

(** Returns the full path of the compilation unit. The basename of the unit will
    be the last component of the returned list. *)
val full_path : t -> Name.t list

(** Returns the full path of the compilation unit, as a string, following usual
    conventions. *)
val full_path_as_string : t -> string

(** Returns the full path of the compilation unit including its arguments in the
    mangled form suitable to create its linkage name and using the given
    [pack_separator] when relevant. (See at the finishing steps in
    {!Symbol.linkage_name_for_compilation_unit}). *)
val mangle_for_linkage_name : pack_separator:(unit -> string) -> t -> string

(** Returns the string that should form the base of the .cmx/o file for this
    unit. Usually just [name_as_string t] uncapitalized, but if there are
    instance arguments, they're encoded in a Bash-friendly but otherwise
    unspecified manner. *)
val base_filename : t -> Misc.filepath

(** Return a representation of the name as its prefix, its name, and its
    arguments with nesting levels attached. Good for implementing horrible name
    mangling and little else. So:

    - [Foo] ==> [[], "Foo", []]
    - [Foo[X:Bar]] ==> [[], "Foo", [(0, "X", "Bar")]]
    - [Foo[X:Bar][Y:Baz]] ==> [[], "Foo", [(0, "X", "Bar"); (0, "Y", "Baz")]]
    - [Foo[X:Bar[Y:Baz]]] ==> [[], "Foo", [(0, "X", "Bar"); (1, "Y", "Baz")]]

    I believe it's possible to parse this form back to the usual nested form,
    which one should only want to do in order to prove the encoding is
    unambiguous. *)
val flatten : t -> Prefix.t * Name.t * (int * Name.t * Name.t) list

(** Returns the arguments in the compilation unit, if it is an instance, or the
    empty list otherwise. *)
val instance_arguments : t -> argument list

(** Returns [true] iff the given compilation unit is an instance (equivalent to
    [instance_arguments t <> []]). *)
val is_instance : t -> bool

(** Returns the unit that was instantiated and the arguments it was given, if
    this is an instance, throwing a fatal error otherwise. *)
val split_instance_exn : t -> t * argument list

(** A compilation unit together with the location of its .cmx file, when
    recorded. Most users should traffic in plain [t]; a [Found.t] additionally
    remembers where the .cmx file is, as a path relative to the manifest files
    root (see [Load_path.found]), so that later lookups load it from there
    instead of searching the load path. Locations are recorded only under
    [-persistent-deps], and only for .cmx files found through manifests. The
    path does not affect identity: it is ignored by [compare], [equal] and
    [hash]. *)
module Found : sig
  type cu := t

  type t

  (** Create without a recorded .cmx location. *)
  val without_cmx_path : cu -> t

  val unit : t -> cu

  (** Record the location of the unit's .cmx file. *)
  val with_cmx_path : t -> Misc.filepath -> t

  (** The recorded location of the .cmx file, if any. *)
  val cmx_path : t -> Misc.filepath option

  (** [Compilation_unit.which_cmx_file] on the unit, keeping the recorded
      location: a location recorded on a unit is that of the .cmx file
      describing it, which is the file to load. *)
  val which_cmx_file : t -> accessed_by:cu -> t

  (** Printing, comparison, sets, maps, etc.; all ignore the path. *)
  include Identifiable.S with type t := t

  val print : Format_doc.formatter -> t -> unit
end

type error = private
  | Invalid_character of char * string
  | Bad_compilation_unit_name of string
  | Child_of_instance of { parent_name : string }
  | Packed_instance of { name : string }
  | Already_an_instance of { name : string }

(** The exception raised by conversion functions in this module. *)
exception Error of error

(** Set an override for the name mangling scheme used while compiling the
    current unit. Typically called by the driver when the
    [-name-mangling-scheme] command-line option is used. The override applies
    for the lifetime of the [ocamlopt] invocation. *)
val set_name_mangling_scheme_override : Config.name_mangling_scheme -> unit

(** Returns the name mangling scheme to use for the unit currently being
    compiled. If [set_name_mangling_scheme_override] has been called, that value
    is returned; otherwise [Config.name_mangling_scheme] is returned.

    There is no per-[t] equivalent: linkage names are baked in when each unit is
    compiled and serialised with its [.cmx], so when reading another unit we
    never need to know which scheme it was compiled under. *)
val name_mangling_scheme_for_current_unit : unit -> Config.name_mangling_scheme
