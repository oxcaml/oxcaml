(* TEST
 flags += " -O3 -use-ssa -regalloc irc -regalloc-validate";
 flags += " -regalloc-param SPLIT_REMATERIALIZE:on";
 {
   native;
 }
 {
   flags += " -regalloc ls";
   native;
 }
 {
   flags += " -regalloc gi";
   native;
 }
*)

(* [Cfg_comballoc] merges the three allocations and computes the address of
   [z] from the one of [y]. The GC moves the blocks independently, so [z],
   which is live across the call to [collect], must be reloaded after it
   rather than rematerialized from [y]. SSA is needed for [z] to be defined
   directly by the address computation. *)

type t2 =
  { mutable a2 : int;
    mutable b2 : int
  }

type t3 =
  { mutable a3 : int;
    mutable b3 : int;
    mutable c3 : int
  }

let[@inline never] collect () = Gc.minor ()

let[@inline never] use x y z = !x + y.a2 + z.a3

let[@inline never] test a b c =
  let x = ref a in
  let y = { a2 = b; b2 = b } in
  let z = { a3 = c; b3 = c; c3 = c } in
  collect ();
  use x y z

let () = Printf.printf "%d\n" (test 1 2 3)
