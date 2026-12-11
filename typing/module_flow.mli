(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*   Copyright 2026 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Facts for computing the bipartite flow graph from module types
    (declarations) to module type paths and flows from module values
    (definitions) to module paths. The type graph and value graph are
    connected via bipartite edges: type ascriptions `M : MT` or using
    module type of `MT = module type of M`.

    These facts are stored in the .cms and .cmsi files for Merlin's use. *)

module Uid = Shape.Uid

type value_kind =
  | Struct
  | Functor

type ascription_kind =
  | Annotation
  | Parameter
  | Package
  | Interface

type type_reason =
  | Definition
  | Include
  | Include_functor
  | With
  | Subst
  | Strengthen

type t =
  { values : (Uid.t * value_kind * Location.t) list;
        (** A [struct ... end] (also the items before an [include functor],
            and a whole implementation) or a functor with one parameter. *)
    bindings : (Uid.t * Uid.t) list;
        (** A module name and the node it is bound to: [module M = e],
            [let module M = e in ...], [module M := P] in a signature, and
            a compilation unit and its implementation. *)
    parameters : (Uid.t * Uid.t) list;  (** A functor and its parameter. *)
    bodies : (Uid.t * Uid.t) list;  (** A functor and its body. *)
    applications : (Uid.t * Uid.t * Uid.t option) list;
        (** An application, its functor and its argument ([None] for [()]). *)
    fields : (Uid.t * string * Uid.t) list;
        (** A module field of a structure. *)
    projections : (Uid.t * Uid.t * string) list;
        (** A module path [P.N], the node of [P] and [N]. *)
    includes : (Uid.t * Uid.t) list;
        (** A structure and the node it includes. *)
    ascriptions : (Uid.t * Uid.t option * Uid.t * ascription_kind) list;
        (** A node checked against a module type: the node, the node it
            constrains ([e] in [(e : S)] and [(module e : S)]; [None] for a
            functor parameter and a unit checked against its interface),
            the module type, and how it is checked. *)
    type_edges : (Uid.t * Uid.t * type_reason) list;
        (** A module type built from another. *)
    type_ofs : (Uid.t * Uid.t) list;
        (** [module type of] a node, or the type a [with module N = P]
            constraint gives [N]. *)
    functor_types : (Uid.t * Uid.t option * Uid.t) list;
        (** A functor type with one parameter: its parameter type ([None]
            for [()]) and its result type. *)
    sig_fields : (Uid.t * string * Uid.t) list;
        (** A module field a signature declares, and its type. *)
    anonymous_types : (Uid.t * Location.t) list;
        (** Where a module type that has a fresh uid is written. *)
    binds : (Uid.t * Uid.t * Uid.t) list;
        (** A [with module type U = MT] (or [:=], or [A.U]) constraint, the
            module type [U] declared in the constrained signature (in [A]),
            and [MT]. *)
    removes : (Uid.t * string) list;
        (** A module type and a module field it removes from the type it
            builds on: [N] for a [with module N := P] constraint, and [A]
            then, in [A]'s new type, [N] for [with module A.N := P]. *)
    alias_types : (Uid.t * Uid.t) list;
        (** A module alias type [(module P)] and the node of [P]. *)
    unpacks : (Uid.t * Uid.t) list;
        (** A module unpacked from a first-class module, [(val e)], and the
            module type of its package type. *)
    type_projections : (Uid.t * Uid.t * string) list;
        (** A module type that is the type another gives its module field
            [A], for a [with module A.N := P] constraint. *)
  }

val empty : t

val of_binary_annots :
  Compilation_unit.t -> sourcefile:string option -> Cmt_format.binary_annots
  -> t
