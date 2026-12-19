(* TEST
 modules = "direct_call_closure_a.mli direct_call_closure_a.ml";
 flambda2;
 flags = "-O3 -flambda2-reaper -djsir -nopervasives";
 jsir-wasm;
*)

(* Verify in [-djsir] output that [wasm_of_ocaml] direct calls pass a closure
   only when [Code_metadata.is_my_closure_used] is true:
   - [add] uses its closure and is called as [!!(...) [closure:...]];
   - [with_closure] and [Direct_call_closure_a.g] (called via [external_code]
     after inlining [f]) do not, and are called as [!!(...)] without loading
     a closure. *)

external ( + ) : int -> int -> int = "%addint"
external ( = ) : int -> int -> bool = "%eq"
external raise : exn -> 'a = "%raise"

exception Wrong_result

let[@inline never] with_closure x =
  let[@inline never] [@local never] add y = x + y in
  add 1 + add 2

let () =
  if Direct_call_closure_a.f 1 + with_closure 10 = 26
  then ()
  else raise Wrong_result
