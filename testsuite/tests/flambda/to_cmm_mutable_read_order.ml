(* TEST
 flambda2;
 {
   ocamlopt_flags = "-flambda2-expert-cmm-safe-subst";
   native;
 }{
   ocamlopt_flags = "-O3 -flambda2-expert-cmm-safe-subst";
   native;
 }{
   ocamlopt_flags = "-Oclassic -flambda2-expert-cmm-safe-subst";
   native;
 }
*)

(* Reads of mutable fields must not be moved past an allocation, since that can
   run code which changes the fields. Here, the code is a [Gc.Memprof] callback
   that increments [m] and [n], which are otherwise always equal. *)

type t =
  { mutable m : int;
    mutable n : int
  }

let[@inline never] read_then_copy t =
  let m = t.m in
  let copy = Obj.dup (Obj.repr t) in
  copy, m

type reads =
  { first : int;
    pair : int * int;
    second : int
  }

let[@inline never] read_twice t x =
  let first = t.m in
  let second = t.n in
  let pair = x, x in
  { first; pair; second }

let () =
  let t = { m = 0; n = 0 } in
  let callback _ =
    t.m <- t.m + 1;
    t.n <- t.n + 1;
    None
  in
  let tracker = { Gc.Memprof.null_tracker with alloc_minor = callback } in
  let (_ : Gc.Memprof.t) = Gc.Memprof.start ~sampling_rate:1. tracker in
  let copy, m = read_then_copy t in
  let copy : t = Obj.obj copy in
  let { first; second; pair = _ } = read_twice t 0 in
  Gc.Memprof.stop ();
  (* The fields only ever increase, so a later read cannot give less. *)
  Printf.printf "read_then_copy: %b\n" (m <= copy.m);
  Printf.printf "read_twice: %b\n" (first <= second)
