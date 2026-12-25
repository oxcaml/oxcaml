(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                   Jeremie Dimino, Jane Street Europe                   *)
(*                                                                        *)
(*   Copyright 2016 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Execute a list of phrases from a .ml file and compare the result to the
   expected output, written inside [%%expect ...] nodes. At the end, create
   a .corrected file containing the corrected expectations. The test is
   successful if there is no differences between the two files.

   An [%%expect] node always contains both the expected outcome with and
   without -principal. When the two differ the expectation is written as
   follows:

   {[
     [%%expect {|
     output without -principal
     |}, Principal{|
     output with -principal
     |}]
   ]}
*)

type expectation_filter = Principal | X86_64 | Arm64 | Raw | Simplify | Reaper

type expectation_kind =
  | Expect_toplevel
  | Expect_asm of { whole_function : bool }
  | Expect_fexpr

val map_expectations :
  string ->
  f:(expectation_kind -> expectation_filter list -> string -> string) ->
  string

module type Toplevel = sig
  val override_sys_argv : string array -> unit
  val initialize_toplevel_env : unit -> unit
  val load_file : Format.formatter -> string -> bool

  (* Either [Toploop.execute_phrase] or [Opttoploop.execute_phrase] *)
  val execute_phrase :
    bool -> Format.formatter -> Parsetree.toplevel_phrase -> bool

  (* [Sys.with_async_exns], so that e.g. stack overflows are reported as
     errors of the phrase that caused them. *)
  val with_async_exns : (unit -> 'a) -> 'a
end

(** Hook to capture assembly output for [%%expect_asm]. This function should be
    set by expectnat.ml. *)
val register_assembly_callback : ((string -> unit) -> unit) option ref

(** Set before compiling each chunk: tells the backend whether the
    [%%expect_asm] capture should extend to the whole function, including the
    trailing out-of-line code. *)
val set_assembly_whole_function : (bool -> unit) option ref

(** Hook to capture phrase compilation unit for [%%expect_fexpr]. This
    function should be set by expectnat.ml. *)
val register_compilation_unit_callback :
  ((Compilation_unit.t -> unit) -> unit) option ref

val read_anonymous_arg : object_extensions:string list -> string -> unit

val run
  :  read_anonymous_arg:(string -> unit)
  -> extra_args:(Arg.key * Arg.spec * Arg.doc) list
  -> extra_init:(unit -> unit)
  -> (module Toplevel)
  -> unit
