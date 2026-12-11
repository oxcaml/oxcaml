(* TEST
 flambda2;
 {
   native;
 } {
   flags = "-O3";
   native;
 } {
   flags = "-Oclassic";
   native;
 } {
   bytecode;
 }
*)

(* A compare-exchange whose comparison and replacement values are both tagged
   integers needs no write barrier, but when the comparison fails it still
   returns the contents of the atomic, which can be a pointer. Check that the
   GC treats that result as a root. *)

type t =
  | A
  | B
  | Payload of string

type record =
  { filler : int;
    mutable field : t [@atomic]
  }

(* Not inlined, so that the block is allocated on the minor heap rather than
   statically. *)
let[@inline never] payload c = Payload (String.make 20 c)

let[@inline never] compare_exchange_then_gc r =
  let old = Atomic.compare_exchange r A B in
  Gc.minor ();
  old

let[@inline never] loc_compare_exchange_then_gc r =
  let old = Atomic.Loc.compare_exchange [%atomic.loc r.field] A B in
  Gc.minor ();
  old

let check ~old ~current c =
  assert (old == current);
  match old with
  | A | B -> assert false
  | Payload s -> assert (String.equal s (String.make 20 c))

let () =
  let r = Atomic.make (payload 'x') in
  let old = compare_exchange_then_gc r in
  check ~old ~current:(Atomic.get r) 'x'

let () =
  let r = { filler = 0; field = payload 'y' } in
  let old = loc_compare_exchange_then_gc r in
  check ~old ~current:r.field 'y'

(* The comparison succeeds, so the atomic is updated. *)

let () =
  let r = Atomic.make A in
  assert (compare_exchange_then_gc r == A);
  assert (Atomic.get r == B)

let () =
  let r = { filler = 0; field = A } in
  assert (loc_compare_exchange_then_gc r == A);
  assert (r.field == B)
