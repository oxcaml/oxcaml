(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*   Xavier Leroy, projet Gallium, INRIA Rocquencourt                     *)
(*   Gabriel Scherer, projet Parsifal, INRIA Saclay                       *)
(*                                                                        *)
(*   Copyright 2019 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Misc

module CUI := Compilation_unit_intf

module Consistbl : module type of struct
  include Consistbl.Make (Compilation_unit_intf.Found) (Unit)
end

type error =
  | Illegal_renaming of Compilation_unit.Name.t * Compilation_unit.Name.t * filepath
  | Inconsistent_import of Compilation_unit.Name.t * filepath * filepath
  | Need_recursive_types of Compilation_unit.Name.t
  | Direct_reference_from_wrong_package of
      Compilation_unit.t * filepath * Compilation_unit.Prefix.t
  | Illegal_import_of_parameter of Global_module.Name.t * filepath
  | Not_compiled_as_parameter of Global_module.Name.t
  | Imported_module_has_unset_parameter of
      { imported : Global_module.Name.t;
        parameter : Global_module.Parameter_name.t;
      }
  | Imported_module_has_no_such_parameter of
      { imported : Compilation_unit.Name.t;
        valid_parameters : Global_module.Parameter_name.t list;
        parameter : Global_module.Parameter_name.t;
        value : Global_module.Name.t;
      }
  | Not_compiled_as_argument of
      { param : Global_module.Parameter_name.t;
        value : Global_module.Name.t;
        filename : filepath;
      }
  | Argument_type_mismatch of
      { value : Global_module.Name.t;
        filename : filepath;
        expected : Global_module.Parameter_name.t;
        actual : Global_module.Parameter_name.t;
      }
  | Unbound_module_as_argument_value of
      { instance : Global_module.Name.t; value : Global_module.Name.t; }
  | Recorded_cmi_unavailable of
      { intf : CUI.t;
        cmi_path : filepath;
        filename : filepath option;
      }
  | Pending_imports of
      { intf : CUI.t;
        cmi_path : filepath;
      }
    (* [cmi_path] is the location recorded on a reference to [intf] or on an
       import of it (see [CUI.Found]). For [Recorded_cmi_unavailable], it
       could not be resolved against the manifest files root
       ([filename = None]) or resolved to a file that does not exist. For
       [Pending_imports], [-ignore-persistent-deps] forbids loading the .cmi
       from there, and it is not in the load path. *)

type exn += private Error of error

(* Data relating directly to a .cmi - does not depend on arguments *)
type import = private {
  imp_is_param : bool;
  imp_params : Global_module.Parameter_name.t list;
  imp_arg_signature : Types.arg_signature option;
  imp_impl : Compilation_unit.t option; (* None iff import is a parameter *)
  imp_raw_sign : Signature_with_global_bindings.t;
  imp_filename : string;
  imp_manifest_location : filepath;
  imp_uid : Shape.Uid.t;
  imp_include_flags: Load_path.include_flags;
  imp_crc : Digest.t;
  imp_crcs : Import_info.Intf.t array;
  imp_flags : Cmi_format.pers_flags list;
  imp_cmi_name : Compilation_unit.Name.t;
}

val report_error: error Format_doc.format_printer
val report_error_doc: error Format_doc.printer

module Persistent_signature : sig
  type t =
    { filename : string; (** Name of the file containing the signature. *)
      cmi : Cmi_format.cmi_infos_lazy;
      include_flags : Load_path.include_flags;
      manifest_location : string option;
      (** See [Load_path.found]. *)
    }

  (** Function used to load a persistent signature. The default is to load
      the .cmi file from the location recorded on [unit_name], if any and
      unless [-ignore-persistent-deps] is set (raising
      [Error (Recorded_cmi_unavailable _)] when that fails), and otherwise to
      look for it in the load path. This function can be
      overridden to load it from memory, for instance to build a
      self-contained toplevel. *)
  val load :
    (allow_hidden:bool -> unit_name:CUI.Found.t -> t option) ref
end

type can_load_cmis =
  | Can_load_cmis
  | Cannot_load_cmis of Lazy_backtrack.log

type 'a t

val empty : unit -> 'a t

val short_paths_basis : 'a t -> Short_paths.Basis.t

val clear : 'a t -> unit
val clear_missing : 'a t -> unit

val fold : 'a t -> (Global_module.Name.t -> 'a -> 'b -> 'b) -> 'b -> 'b

type address =
  | Aunit of Compilation_unit.t * Mode.With_regionality.l
  | Alocal of Ident.t
  | Adot of address * Types.module_representation * int

(* The mode of a compilation unit: legacy on every axis, with the given
   staticity. *)
(* CR-soon zqian: all persistent modules should always be [Static], at which
   point the [staticity] parameter can be removed. *)
val mode_pers_mod : Mode.Staticity.Const.t -> Mode.With_regionality.lr

type 'a sig_reader =
  Subst.Lazy.persistent_signature
  -> Global_module.Name.t
  -> Shape.Uid.t
  -> shape:Shape.t
  -> address:address
  -> flags:Cmi_format.pers_flags list
  -> 'a

(* [read penv intf cmi] reads the file [cmi] as the interface [intf], binding
   it to the global name with no arguments. *)
val read : 'a t -> Compilation_unit.Name.t -> Unit_info.Artifact.t
  -> Subst.Lazy.persistent_signature

(** [read_cmi_file] is a variant of [read] that takes the path of a cmi
    file directly: it reads the cmi and registers it as a hidden import
    under the module name stored inside the cmi (rather than one inferred
    from the filename or supplied by the caller). Returns the resulting
    global name and signature. [cmx_guaranteed] records whether the cmi's
    corresponding cmx is guaranteed to be available. *)
val read_cmi_file :
     'a t -> cmx_guaranteed:bool -> string
  -> Global_module.Name.t * Subst.Lazy.persistent_signature

(** Read a CU and register it as an "import" of the current compilation
    unit — i.e., type checking of the current CU relies on the content
    of that CU.  Does NOT register it as a persistent module, which
    would impose typing constraints between it and the current
    persistent module, such as the "parameter subset rule". *)
val find_import : 'a t -> Compilation_unit.Name.t -> import
val find : allow_hidden:bool -> 'a t -> 'a sig_reader
  -> (Global_module.Name.t -> 'a -> Short_paths.Desc.Module.components Lazy.t)
  -> Global_module.Name.t -> allow_excess_args:bool -> 'a

val find_in_cache : 'a t -> Global_module.Name.t -> 'a option

val check : allow_hidden:bool -> 'a t -> 'a sig_reader
  -> (Global_module.Name.t -> 'a -> Short_paths.Desc.Module.components Lazy.t)
  -> loc:Location.t -> Global_module.Name.t -> unit

(* Lets it be known that the given module is a parameter to this module and thus is
   expected to have been compiled as such. Raises an exception if the module has already
   been imported as a non-parameter. *)
val register_parameter : 'a t -> Global_module.Parameter_name.t -> unit

(* [is_parameter_import penv md] checks if [md] is a loaded parameter or has
   been registered as a parameter. *)
val is_parameter_import : 'a t -> Global_module.Name.t -> bool

(* [looked_up penv md] checks if one has already tried
   to read the signature for [md] in the environment
   [penv] (it may have failed) *)
val looked_up : 'a t -> Global_module.Name.t -> bool

(* [is_imported_opaque penv md] checks if [md] has been imported
   in [penv] as an opaque module *)
val is_imported_opaque : 'a t -> Compilation_unit.Name.t -> bool

(* [register_import_as_opaque penv md] registers [md] in [penv] as an
   opaque module *)
val register_import_as_opaque : 'a t -> Compilation_unit.Name.t -> unit

val global_of_global_name : 'a t
  -> check:bool
  -> Global_module.Name.t
  -> allow_excess_args:bool
  -> Global_module.t

(* [normalize_global_name penv g] returns [g] with any excess arguments removed,
   loading any .cmi files necessary to do so. *)
val normalize_global_name : 'a t -> Global_module.Name.t -> Global_module.Name.t

(* [name] with the location of its head's cmi recorded (see [CUI.Found]), if
   [-persistent-deps] is set and this compilation loaded that cmi through a
   manifest or a recorded location. *)
val with_recorded_cmi_path :
  'a t -> Global_module.Name.t -> Global_module.Name.t

val make_cmi : 'a t
  -> Compilation_unit.Name.t
  -> Cmi_format.kind
  -> Subst.Lazy.signature * Mode.Staticity.Const.t
  -> referenced_units:Compilation_unit.Name.Set.t
  -> alerts
  -> Cmi_format.cmi_infos_lazy

val save_cmi : 'a t -> Persistent_signature.t -> unit

val can_load_cmis : 'a t -> can_load_cmis
val set_can_load_cmis : 'a t -> can_load_cmis -> unit
val without_cmis : 'a t -> ('b -> 'c) -> 'b -> 'c
(* [without_cmis penv f arg] applies [f] to [arg], but does not
    allow [penv] to openi cmis during its execution *)

(* may raise Consistbl.Inconsistency *)
(* Loads the interfaces imported with a recorded location, which checks their
   imports, until none is left to be loaded (see
   [Import_info.Intf.create_loaded]). *)
val resolve_pending_imports : 'a t -> unit

val import_crcs : 'a t -> source:filepath ->
  Import_info.Intf.t array -> unit

(* Return the set of compilation units imported, with their CRC *)
val imports : 'a t -> Import_info.Intf.t list

(* Require that the provided interface will be available at quotation
   compile time. *)
val require_intf_for_quote: 'a t -> Compilation_unit.Name.t -> unit

(* Return the set of interfaces referenced by quotes *)
val quoted_intfs: 'a t -> Compilation_unit.Name.Set.t

(* Compute the transitive closure of the dependencies of these interfaces that
   have been loaded by typing. Always includes the input interfaces. *)
val loaded_transitive_dependencies : 'a t
  -> Compilation_unit.Name.Set.t
  -> Compilation_unit.Name.Set.t

(* Require that the provided implementation will be available at quotation
   compile time. *)
val require_impl_for_quote: 'a t -> Compilation_unit.t -> unit

(* Return the set of implementations referenced by quotes *)
val quoted_impls: 'a t -> Compilation_unit.Set.t

(* Return the set of imports represented as runtime parameters. If this module is indeed
   parameterised (that is, [parameters] returns a non-empty list), it will be compiled as
   a functor rather than a [struct] as usual, and the parameters to this functor are what
   we refer to as "runtime parameters." They include (a) all imported parameters (not all
   parameters are necessarily imported; see [parameters]) and (b) all imported
   parameterised modules.

   Note that the word "runtime" is a bit of a fiction reflecting a front-end view of the
   world. In fact we aim to inline away all passing of runtime parameters. *)
val runtime_parameter_bindings : 'a t -> (Global_module.t * Ident.t) list

(* Return whether the given identifier is a local that appears in
   [runtime_parameter_bindings]. *)
val is_bound_to_runtime_parameter : 'a t -> Ident.t -> bool

(* Find whether a module has been imported as a parameter. This means that it
   is a registered parameter import (see [register_parameter_import]) _and_ it has
   been actually imported (i.e., it has occurred at least once). *)
val is_imported_parameter : 'a t -> Global_module.Name.t -> bool

(* Return the list of parameters specified for the current unit, in alphabetical order.
   All of these will have been specified by [-parameter] but not all of them are
   necessarily imported - any that don't appear in the source are still considered
   parameters of the module but will not appear in [imports]. *)
val parameters : 'a t -> Global_module.Parameter_name.t list

(* Return the CRC of the interface of the given compilation unit *)
val crc_of_unit: 'a t
  -> Compilation_unit.Name.t -> Digest.t

(* Forward declaration to break mutual recursion with Typecore. *)
val add_delayed_check_forward: ((unit -> unit) -> unit) ref

(* helper for merlin *)
val with_cmis : 'a t -> ('b -> 'c) -> 'b -> 'c

val forall :
  found:(Compilation_unit.Name.t -> filepath -> Compilation_unit.Name.t -> bool) ->
  invalid:(Compilation_unit.Name.t -> filepath -> Compilation_unit.Name.t -> bool) ->
  missing:(Compilation_unit.Name.t -> bool) ->
  'a t -> bool
