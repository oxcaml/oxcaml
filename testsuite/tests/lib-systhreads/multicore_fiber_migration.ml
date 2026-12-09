(* TEST
 modules = "multicore_fiber_migration_stubs.c";
 include systhreads;
 hassysthreads;
 poll_insertion;
 native;
*)

open Effect
open Effect.Deep

external install_hook : unit -> unit = "test_install_wakeup_hook"
external tick_on_wakeup : unit -> unit = "test_tick_on_wakeup"
external enable_tick_thread : bool -> unit = "caml_enable_tick_thread"
external poll : unit -> unit = "%poll"

let spawn () =
  match Multicore.spawn_on ~domain:0 (fun () -> ()) () with
  | Spawned -> ()
  | Failed ((), exn, bt) -> Printexc.raise_with_backtrace exn bt

let () =
  (* With periodic ticks disabled, the manager on domain 0 can only run once
     the sender blocks for its result. Request a tick on the sender's return
     from that wait, then resume the suspended fiber on the main thread. *)
  enable_tick_thread false;
  install_hook ();
  spawn ();
  let resume = ref None in
  let sender () =
    Preemptible.try_with ~on_tick:(fun () -> Preempt)
      (fun () ->
        tick_on_wakeup ();
        spawn ();
        (* Also poll if spawn returns straight after waking up. *)
        poll ())
      ()
      { effc = fun (type a) (e : a Effect.t) -> match e with
        | Preemption -> Some (fun (k : (a, _) continuation) ->
            resume := Some (fun () -> continue k ()))
        | _ -> None }
  in
  Thread.join (Thread.create sender ());
  (Option.get !resume) ()
