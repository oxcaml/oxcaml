(* Dependency of [direct_call_closure.ml]. *)

external ( + ) : int -> int -> int = "%addint"
external fst : 'a * 'b -> 'a = "%field0_immut"
external snd : 'a * 'b -> 'b = "%field1_immut"

(* Hidden by the interface so the reaper unboxes the pair and drops [_unused];
   other units that inline [f] then call [g] via [Apply_code] without a
   closure. *)
let[@inline never] [@local never] g (p : int * int) (_unused : int) =
  fst p + snd p

let[@inline always] f x = g (x, x + 1) 0
