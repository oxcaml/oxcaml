(* TEST
 native;
*)

(* CSE must not replace an operation by a move from a register of another
   type.

   [f] reads [v] as an integer and adds 4 to it, which computes [v + 8] into a
   register that the GC does not update. The address of [v.b] is the same sum.
   CSE replaced the second sum by a move from the first. The allocation of [r]
   comes in between and can run the GC, which moves [v], so the store to [v.b]
   went to where [v] was before. *)

type t =
  { mutable a : string;
    mutable b : string
  }

let[@inline never] f (v : t) (x : string) =
  let n = (Obj.magic v : int) + 4 in
  if n > 0
  then (
    let r = ref x in
    v.b <- x;
    Some r)
  else None

let () =
  let lost = ref 0 in
  for _ = 1 to 1_000_000 do
    let v = { a = "a"; b = "b" } in
    ignore (Sys.opaque_identity (f v "x"));
    if not (String.equal v.b "x") then incr lost
  done;
  Printf.printf "%d stores lost\n" !lost
