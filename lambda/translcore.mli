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

(* Translation from typed abstract syntax to lambda terms,
   for the core language *)

open Asttypes
open Typedtree
open Lambda

val pure_module : module_expr -> let_kind

(* [record_binding_scopes id ~scopes] records that the module or primitive [id]
   of the current unit is bound in [scopes], which names the closures of the
   primitives reached through it; [clear_binding_scopes] forgets every such
   record, at the start of a unit. *)
val record_binding_scopes :
  Ident.t -> scopes:Debuginfo.Scoped_location.scopes -> unit
val clear_binding_scopes : unit -> unit

(* Used for translating Alloc_heap values in classes and modules. *)
val transl_exp: transl_ctx:transl_ctx -> Lambda.layout -> expression -> lambda
val transl_apply: transl_ctx:transl_ctx
                  -> ?tailcall:tailcall_attribute
                  -> ?inlined:inlined_attribute
                  -> ?specialised:specialise_attribute
                  -> ?position:region_close
                  -> ?mode:return_mode
                  -> ?yielding:yielding_kind
                  -> result_layout:Lambda.layout
                  -> lambda
                  -> (arg_label * apply_arg) list
                  -> scoped_location -> lambda
val transl_let: transl_ctx:transl_ctx -> return_layout:layout
                  -> ?in_structure:bool
                  -> rec_flag -> value_binding list -> lambda -> lambda

val transl_extension_constructor: transl_ctx:transl_ctx ->
  Env.t -> Longident.t option ->
  extension_constructor -> lambda

val transl_scoped_exp : transl_ctx:transl_ctx ->
  Lambda.layout -> expression -> lambda

type error =
    Free_super_var
  | Unreachable_reached
  | Bad_probe_layout of Ident.t
  | Unknown_probe_layout of Ident.t
  | Illegal_void_record_field
  | Illegal_product_record_field of Jkind.Sort.Const.t
  | Void_sort of Types.type_expr
  | Unboxed_vector_or_mask_in_array_comprehension
  | Unboxed_product_in_array_comprehension
  | Unboxed_product_in_let_mutable
  | Mixed_record_atomic_loc of Longident.t

exception Error of Location.t * error

val report_error: error Format_doc.format_printer
val report_error_doc: error Format_doc.printer

(* Forward declaration -- to be filled in by Translmod.transl_module *)
val transl_module :
      (transl_ctx:transl_ctx -> module_coercion -> Longident.t option ->
       module_expr -> lambda) ref
val transl_object :
      (transl_ctx:transl_ctx -> Ident.t -> string list ->
       class_expr -> lambda) ref
