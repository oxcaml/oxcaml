(* TEST
   multicore;
   { bytecode; }
   { native; }
*)

open Effect
open Effect.Deep

type _ t += Park : int t

let () =
  let slot : (int, int) continuation option Atomic.t = Atomic.make None in
  let d =
    Domain.spawn (fun () ->
      let rec wait () =
        match Atomic.exchange slot None with
        | None -> Domain.cpu_relax (); wait ()
        | Some k ->
          Gc.minor ();
          Gc.full_major ();
          Gc.compact ();
          continue k 100
      in
      wait ())
  in
  let _ =
    try_with
      (fun () ->
        let young_arr = Array.init 8 (fun i -> i + 10) in
        let v = perform Park in
        young_arr.(3) + v)
      ()
      { effc = fun (type a) (e : a t) ->
          match e with
          | Park -> Some (fun (k : (a, _) continuation) ->
              Atomic.set slot (Some k);
              0)
          | _ -> None }
  in
  let res = Domain.join d in
  assert (res = 113);
  print_endline "cross_domain_steal ok"
