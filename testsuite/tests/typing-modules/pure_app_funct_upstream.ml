(* TEST
 flags = "-pure-app-funct -extension-universe upstream_compatible";
 expect;
*)

external create : (unit -> int) -> (unit -> int) = "%identity"
external id : 'a -> 'a = "%identity"
[%%expect{|
external create : (unit -> int) -> unit -> int = "%identity"
external id : 'a -> 'a = "%identity"
|}]

(* Applications of [%identity] to pure values are pure *)
module F (X : sig val n : int end) = struct
  let t = create (fun () -> X.n)
  let l = id [X.n]
end
[%%expect{|
module F :
  functor [@pure] (X : sig val n : int end) ->
    sig val t : unit -> int val l : int list end
|}]

(* ... but, as in upstream OCaml, they are not generalized *)
let f = id (fun x -> x)
[%%expect{|
val f : '_weak1 -> '_weak1 = <fun>
|}]
