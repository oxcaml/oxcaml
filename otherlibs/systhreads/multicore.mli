# 2 "multicore.mli"
(**************************************************************************)
(*                                                                        *)
(*                                 OxCaml                                 *)
(*                                                                        *)
(*                  Vesa Karvonen, Jane Street Europe                     *)
(*                                                                        *)
(*   Copyright 2025 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

@@ portable

(** [Multicore] allows spawning preemptively scheduled threads to run on domains
    running in parallel. *)

(** [max_domains ()] is the maximum number of domains. Schedulers should not
    spawn more workers than [max_domains ()].

    The value is the minimum of the number of CPU cores visible to pthreads,
    the [OXCAML_MAX_CORES] environment variable, and [OCAMLRUNPARAM=d=N].

    For testing only (e.g. simulating parallelism on a single-CPU host) it can
    be overridden with OCAMLRUNPARAM=Xoverride_max_domains_test_only_not_for_prod=N.
    The override does not affect [default_domains]. *)
val max_domains : unit -> int

(** [default_domains ()] is the recommended minimum number of domains, or the
    number of domains expected to be utilized in steady state. Idle schedulers
    should maintain [default_domains ()] worker threads.

    The value is the maximum of 1 and the [OXCAML_DEFAULT_CORES] environment
    variable, capped at [max_domains]. *)
val default_domains : unit -> int

(** [current_domain ()] is the index of the domain that the current thread is
    running on.

    @raise Invalid_argument
      in case [current_domain ()] is not called from the initial domain or one
      of the other domains managed by this library. *)
val current_domain : unit -> int

type ('a : value_or_null) spawn_result =
  | Spawned
  | Failed of 'a * exn @@ aliased many * Printexc.raw_backtrace @@ aliased many

(** [spawn_on ~domain action] spawns [action] as a thread running on the
    specified [domain].

    The [action] should handle all exceptions. In case the action raises an
    exception, it will be allowed to propagate and the uncaught exception
    handler will be called.

    @raise Invalid_argument
      in case the [domain] index is less than [0] or greater than
      [max_domains () - 1].

    @raise Sys_error in case the system fails to create a new thread. *)
val spawn_on
  :  ('a : value_or_null).
     domain:int
  -> ('a @ contended once portable unique -> unit) @ once portable unyielding
  -> 'a @ contended once portable unique
  -> 'a spawn_result @ contended once portable unique

(** [spawn action] spawns [action] as a thread running on some domain.

    The [action] should handle all exceptions. In case the action raises an
    exception, it will be allowed to propagate and the uncaught exception
    handler will be called.

    The domain used to spawn the thread on is selected semi-probabilistically
    so as to balance the load per domain.

    @raise Sys_error in case the system fails to create a new thread. *)
val spawn
  :  ('a : value_or_null).
     ('a @ contended once portable unique -> unit) @ once portable unyielding
  -> 'a @ contended once portable unique
  -> 'a spawn_result @ contended once portable unique
