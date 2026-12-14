(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                      Pierre Chambart, OCamlPro                         *)
(*                                                                        *)
(*   Copyright 2015 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Compiler performance recording

  {b Warning:} this module is unstable and part of
  {{!Compiler_libs}compiler-libs}.

*)

type file = string

module Counters : sig
  type t

  val create : unit -> t
  val is_empty : t -> bool
  val get : string -> t -> int
  val set : string -> int -> t -> t
  val incr : string -> t -> t
  val union : t -> t -> t
  val to_string : t -> string
end

val reset : unit -> unit
(** erase all recorded profile information *)

val record_call :
  ?accumulate:bool -> ?level:int -> string -> (unit -> 'a) -> 'a
(** [record_call pass f] calls [f] and records its profile information.

    [level] (default 1) is the least value of [Clflags.profile_level] at which
    [pass], and any nested calls to [record_] functions, are profiled. *)

val record_call_with_counters :
  ?accumulate:bool -> ?level:int -> counter_f:('a -> Counters.t) ->
  string -> (unit -> 'a) -> 'a
(** [record_call_with_counters counter_f pass f] calls [f] and records its
    profile information (including counter information given by calling
    [counter_f] on the result of calling [f]).

    [level] (default 1) is the least value of [Clflags.profile_level] at which
    [pass], and any nested calls to [record_] functions, are profiled. *)

(** Tells a profiled function whether it has to gather counter information as
    it runs: it returns the counters when [Counting], and nothing otherwise. *)
type _ counting =
  | Counting : Counters.t counting
  | Not_counting : unit counting

type 'a gated = { f : 'c. 'c counting -> 'a * 'c }

val record_call_with_gated_counters :
  ?accumulate:bool -> ?level:int -> string -> 'a gated -> 'a
(** [record_call_with_gated_counters pass gated] is like
    [record_call_with_counters], for a pass that has to gather the counter
    information as it runs, rather than by inspecting its result afterwards.
    [gated.f] is called with [Counting] if the counter information is going to
    be recorded, and with [Not_counting] otherwise.

    [level] (default 1) is the least value of [Clflags.profile_level] at which
    [pass], and any nested calls to [record_] functions, are profiled. *)

val record : ?accumulate:bool -> ?level:int -> string -> ('a -> 'b) -> 'a -> 'b
(** [record pass f arg] records the profile information of [f arg].

    [level] (default 1) is the least value of [Clflags.profile_level] at which
    [pass], and any nested calls to [record_] functions, are profiled. *)

val record_with_counters :
  ?accumulate:bool -> ?level:int -> counter_f:('b -> Counters.t) ->
  string -> ('a -> 'b) -> 'a -> 'b
(** [record_with_counters counter_f pass f arg] records the profile information
    of [f arg] and records counter information given by calling [counter_f] on
    the result of [f arg].

    [level] (default 1) is the least value of [Clflags.profile_level] at which
    [pass], and any nested calls to [record_] functions, are profiled. *)

(* val annotate_file_name : string -> string *)
(** Annotates profiling pass for file names. *)

val print :
  Format.formatter -> Clflags.profile_column list -> timings_precision:int ->
  unit
(** Prints the selected recorded profiling information to the formatter. *)

val output_to_csv :
Format.formatter -> Clflags.profile_column list -> timings_precision:int -> unit
(** Outputs the selected recorded profiling information in CSV format to the
    formatter. *)

val output_to_action_trace : Clflags.profile_column list -> unit
(** Outputs the selected recorded profiling information to the action trace
    (see {!Action_trace}). *)

(** Command line flags *)

val options_doc : string
val all_columns : Clflags.profile_column list

(** A few pass names that are needed in several places, and shared to
    avoid typos. *)

val generate : string
val transl : string
val typing : string
