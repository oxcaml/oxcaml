(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* regression test: see PR#7298 *)
module M : sig
  val f : ('a : value mod portable). 'a -> 'a @ portable
end = struct
  let f x = (x : _ @ nonportable)
end
[%%expect.type {|

module M : sig val f : ('a : value mod portable). 'a -> 'a @ portable end
|}]
