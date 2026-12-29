[@@@alert "-unsafe_multidomain-do_not_spawn_domains-unsafe_effects"]

type _ Effect.t += Pause : unit Effect.t

(* Runs [f] in a fiber up to its [Pause], and the rest in another domain, or in
   this one if the runtime only has one. *)
let run f =
  let resume = ref (fun () -> ()) in
  Effect.Deep.match_with f ()
    { retc = Fun.id;
      exnc = raise;
      effc =
        (fun (type a) (e : a Effect.t) ->
          match e with
          | Pause ->
            Some
              (fun (k : (a, _) Effect.Deep.continuation) ->
                resume := fun () -> Effect.Deep.continue k ())
          | _ -> None)
    };
  match Domain.spawn !resume with
  | domain -> Domain.join domain
  | exception Failure _ -> !resume ()

let () =
  run (fun () ->
      let ok =
        Migrate.domain_state_in_handler (fun () ->
            Effect.perform Pause;
            raise_notrace Exit)
      in
      Printf.printf "handler: %b\n%!" ok);
  run (fun () ->
      let sum = Migrate.sum_after (fun () -> Effect.perform Pause) in
      Printf.printf "arguments: %d\n%!" sum)
