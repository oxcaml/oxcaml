# 2 "multicore.ml"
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

[@@@alert "-do_not_spawn_domains"]

module Semaphore = struct
  type t : sync_data

  external create : unit -> t @@ portable = "caml_multicore_sem_create"
  external wait : t -> unit @@ portable = "caml_multicore_sem_wait"
  external post : t -> unit @@ portable = "caml_multicore_sem_post"
end

type ('a : value_or_null) spawn_result =
  | Spawned
  | Failed of 'a * exn @@ aliased many * Printexc.raw_backtrace @@ aliased many

type ('a : value_or_null) request_inner : value mod contended portable =
  { action : 'a @ contended once portable unique -> unit @@ portable
  ; argument : 'a @@ contended portable
  ; mutable spawn_result : 'a spawn_result Modes.Portended.t [@atomic]
  ; result_ready : Semaphore.t
  }

type request : value mod contended portable =
    Request : ('a : value_or_null). 'a request_inner -> request
[@@unboxed]

type t : value mod contended portable =
  { mutable threads : int [@atomic]
  ; mutable incoming : request list [@atomic]
  (** Closures which have been requested to be run on this domain *)
  ; work_available : Semaphore.t
  }

(* CR-someday vkarvonen: Implement an API in the runtime to directly allow
   spawning threads on a given domain without having a manager thread running
   on the domain. *)

let current_domain = Domain.self_index

external gc_tweak_get : string -> int @@ portable = "caml_gc_tweak_get"

(* Sized by [Domain.recommended_domain_count] unless overridden by the gc
   tweak, which lets tests exercise many domains on hosts with few CPUs;
   clamped to [Domain.max_domain_count] since [spawn] creates real domains. *)
let domains =
  let n =
    match gc_tweak_get "override_max_domains_test_only_not_for_prod" with
    | 0 -> Domain.recommended_domain_count ()
    | n -> Int.min n Domain.max_domain_count
  in
  Array.init
    n
    (fun i ->
      { threads = Bool.to_int (i = 0)
      ; incoming = []
      ; work_available = Semaphore.create ()
      })

let[@inline] max_domains () =
  (* [domains] should be an [iarray], but we can't use [iarray] yet *)
  let domains = Obj.magic_uncontended domains in
  Array.length domains

let get i =
  (* [domains] should be an [iarray], but we can't use [iarray] yet *)
  let domains = Obj.magic_uncontended domains in
  Array.unsafe_get domains i

external magic_unique__contended_portable
  :  ('a : value_or_null).
     'a @ contended portable
  -> 'a @ contended portable unique @@ portable
  = "%identity"

let[@inline] push t request =
  let rec loop backoff =
    let before = Atomic.Loc.get [%atomic.loc t.incoming] in
    let after = request :: before in
    if Atomic.Loc.compare_and_set [%atomic.loc t.incoming] before after then (
      (* One permit per batch, consumed before the manager takes the list. *)
      if before == [] then Semaphore.post t.work_available)
    else loop (Backoff.once backoff)
  in
  loop Backoff.default

(** Run some function on a new thread. *)
let thread (Request { action; argument; _ })=
  let decr () =
    let t = get (current_domain ()) in
    Atomic.Loc.decr [%atomic.loc t.threads]
  in
  (* SAFETY: We know each value is only popped from the request stack once *)
  match action (magic_unique__contended_portable argument) with
  | () -> decr ()
  | exception exn ->
    let bt = Printexc.get_raw_backtrace () in
    (* We catch unhandled exceptions in order to adjust the number of running
       threads. *)
    decr ();
    Printexc.raise_with_backtrace exn bt

(* The manager thread, one of which runs per domain *)
let rec manager_loop t =
  Semaphore.wait t.work_available;
  let requests = Atomic.Loc.exchange [%atomic.loc t.incoming] [] in
  List.iter (fun ((Request req) as request) ->
    (match Thread.Portable.create thread request with
     | _ -> ()
     | exception exn ->
       (* This might fail if the user tries to create too many threads *)
       let bt = Printexc.get_raw_backtrace () in
       Atomic.Loc.decr [%atomic.loc t.threads];
       req.spawn_result <- { portended = Failed (req.argument, exn, bt) });
    Semaphore.post req.result_ready)
    requests;
  manager_loop t

let manager () =
  let i = current_domain () in
  if i < max_domains () then (
    let t = get i in
    Atomic.Loc.incr [%atomic.loc t.threads];
    manager_loop t)
  else
    let open struct
      external caml_thread_fatal_spawn_outside_multicore
        : unit -> 'a @@ portable
        = "caml_thread_fatal_spawn_outside_multicore"
    end in
    caml_thread_fatal_spawn_outside_multicore ()

let n_managers = Atomic.make 0

let[@inline never] rec create_manager_slow_path i =
  let n = Atomic.get n_managers in
  if n <= i then (
    if Atomic.compare_and_set n_managers n (n + 1) then (
      if n = 0 then (
        assert (0 = current_domain ());
        ignore (Thread.Portable.create manager ()))
      else
        ignore (Domain.Safe.spawn manager));
    create_manager_slow_path i)

let[@inline] create_manager i =
  let n = Atomic.get n_managers in
  if n <= i then create_manager_slow_path i

let spawn_on ~domain:i f a =
  if i < 0 || max_domains () <= i
  then invalid_arg "Multicore.spawn_on: invalid domain index";
  create_manager i;
  let open struct
    (* CR-someday vkarvonen: Perhaps at some point we might have a nice way to
       pass a function through a data structure such that it is statically known
       to be used only once without having to use a mutable box to do so. *)
    external magic_many__contended_portable
      :  ('a : value_or_null).
         'a @ contended once portable
      -> 'a @ contended many portable
      @@ portable
      = "%identity"
  end in
  let f = magic_many__contended_portable f in
  let a = magic_many__contended_portable a in
  let target_domain = get i in
  let req =
    { action = f;
      argument = a;
      spawn_result = { portended = Spawned };
      result_ready = Semaphore.create () }
  in
  Atomic.Loc.incr [%atomic.loc target_domain.threads];
  push target_domain (Request req);
  Semaphore.wait req.result_ready;
  magic_unique__contended_portable req.spawn_result.portended

let spawn f =
  let i =
    (* We first try to deterministically use all the domains. *)
    let n = Atomic.get n_managers in
    if 0 = n && max_domains () > 1
    then 1
    else if n < max_domains ()
    then n
    else (
      (* We then try to pick a lightly loaded domain.

         Instead of expensively maintaining a priority queue, for example, we
         take random samples from the domains and pick the domain that has fewer
         threads running on it. *)
      (* CR-someday vkarvonen: Use better metrics for the load on a domain. *)
      let x = Random.int (max_domains ()) in
      let y = Random.int (max_domains ()) in
      if Atomic.Loc.get [%atomic.loc (get x).threads]
         < Atomic.Loc.get [%atomic.loc (get y).threads]
      then x
      else y)
  in
  spawn_on ~domain:i f
