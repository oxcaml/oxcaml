(* Dependency of [tail_call_return_representation.ml]: codes with a [float#]
   result which the main unit calls directly. *)

let step = ref (fun (_ : int) (x : float#) -> x)

(* Calls a closure in tail position *)
let[@inline never] first n (x : float#) =
  if n = 0 then x else (!step [@tailcall]) (n - 1) x

(* Only calls itself in tail position *)
let[@inline never] rec echo n (x : float#) =
  if n = 0 then x else (echo [@tailcall]) (n - 1) x
