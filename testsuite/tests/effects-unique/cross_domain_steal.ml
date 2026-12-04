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
          let k = Obj.magic_unique k in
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
          | Park -> This (fun (k : (a, _) continuation @ unique) ->
              Atomic.set slot (Some k);
              0)
          | _ -> Null }
  in
  let res = Domain.join d in
  assert (res = 113);
  print_endline "cross_domain_steal ok"
