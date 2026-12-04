(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/effects/idle_stacks.ml: the items of it that reach
   code in typing/ that no other coverage test reaches, compiled with
   ocamlopt.opt. *)

open Effect

type _ Effect.t += E : int -> int Effect.t
let churn n =
  let r = ref [] in
  for i = 1 to n do
    r := [ i ] :: !r
  done;
  ignore (Sys.opaque_identity !r)

(* Suspend many fibers at once (enough to pass the default bound on
   guarded stacks), promote them all, then wake and finish each. *)
let test_shallow_rehandle () =
  let saved : (int, int) Effect.Shallow.continuation option ref = ref None in
  let fib = Effect.Shallow.fiber (fun () -> perform (E 1) + 10) in
  let parked =
    Effect.Shallow.continue_with fib ()
      { Effect.Shallow.retc = (fun v -> v);
        exnc = raise;
        effc =
          (fun (type a) (e : a Effect.t) ->
             match e with
             | E _ ->
               (* Force promotion (and hence idling) of the continuation before
                  it is re-handled. *)
               churn 100_000;
               Gc.minor ();
               Some
                 (fun (k : (a, int) Effect.Shallow.continuation) ->
                    saved := Some k;
                    0)
             | _ -> None) }
  in
  assert (parked = 0);
  match !saved with
  | Some k ->
    (* The fiber computes 5 + 10 and must return through *this* value
       handler, multiplying by 100. *)
    let v =
      Effect.Shallow.continue_with k 5
        { Effect.Shallow.retc = (fun v -> v * 100);
          exnc = raise;
          effc = (fun (type a) (_ : a Effect.t) -> None) }
    in
    Printf.printf "shallow_rehandle: %d\n" v
  | None -> assert false
