(* TEST
 compile_only = "true";
 flambda2;
 flags = "-O3";
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte;
*)

(* A boxed-number continuation parameter used as an effect operation argument
   lives in [Apply.call_kind], not in the argument list. Unboxing it must
   rewrite those [Simple.t]s too, or the variable becomes unbound. *)
external continue : ('a, 'b) Effect.Deep.continuation -> 'a -> 'b = "%continue"

let[@inline never] g (n : int) (k : (int64, int64) Effect.Deep.continuation) =
  let r = ref 0L in
  for i = 0 to n do
    if i mod 2 = 0 then r := Int64.add !r 1L
  done;
  continue k !r
