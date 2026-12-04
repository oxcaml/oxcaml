(* TEST
   { native; }
*)

open Effect
open Effect.Deep

type _ t += Inc : int t

let[@inline never] loop n =
  let acc = ref 0 in
  (* Warm up before measuring *)
  let _ = Sys.opaque_identity (perform Inc) in
  let before = Gc.minor_words () in
  for _ = 1 to n do
    acc := !acc + perform Inc
  done;
  let after = Gc.minor_words () in
  (!acc, int_of_float (after -. before))

let[@inline never] run_deep n =
  try_with loop n
    { effc = fun (type a) (e : a t) ->
        match e with
        | Inc -> This (fun (k : (a, _) continuation @ unique) ->
            continue k 1)
        | _ -> Null }

let[@inline never] run_reperform n =
  try_with
    (fun n ->
      try_with loop n
        { effc = fun (type a) (_ : a t) -> Null })
    n
    { effc = fun (type a) (e : a t) ->
        match e with
        | Inc -> This (fun (k : (a, _) continuation @ unique) ->
            continue k 1)
        | _ -> Null }

let () =
  let res1, alloc1 = run_deep 10_000 in
  assert (res1 = 10_000);
  Printf.printf "deep: res=%d alloc=%d\n" res1 alloc1;
  assert (alloc1 = 0);
  let res2, alloc2 = run_reperform 10_000 in
  assert (res2 = 10_000);
  Printf.printf "reperform: res=%d alloc=%d\n" res2 alloc2;
  assert (alloc2 = 0)
