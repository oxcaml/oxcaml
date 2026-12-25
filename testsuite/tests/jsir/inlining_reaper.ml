(* TEST
 modules = "inlining_reaper_a.ml";
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   ocamlopt_flags = "-O3 -flambda2-reaper -reaper-local-fields -reaper-unbox \
     -reaper-change-calling-conventions";
   jsir;
 }{
   ocamlopt_flags = "-O3 -flambda2-reaper -reaper-local-fields -reaper-unbox \
     -reaper-change-calling-conventions -link-jsir";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -flambda2-reaper -reaper-local-fields -reaper-unbox \
     -reaper-change-calling-conventions -X reaper-lambda-lifting=1";
   jsir;
 }{
   ocamlopt_flags = "-O3 -flambda2-reaper -reaper-local-fields -reaper-unbox \
     -reaper-change-calling-conventions -X reaper-lambda-lifting=1 \
     -link-jsir";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -inline 2000 -flambda2-inline-max-depth 5 \
     -flambda2-reaper -reaper-local-fields -reaper-unbox \
     -reaper-change-calling-conventions";
   jsir-wasm;
 }
*)

(* Test the reaper combined with cross-unit inlining: closure unboxing,
   calling-convention changes, and removal of unused value slots and
   parameters. With [-X reaper-lambda-lifting=1], direct-only functions have
   their closures unboxed so this unit calls their exported code without a
   closure. *)

module A = Inlining_reaper_a

let opaque = A.opaque

let () =
  Printf.printf "direct_only: %d %d\n" (A.direct_only 1 2)
    (A.direct_only (opaque 3) (opaque 4));
  Printf.printf "slot_used_sometimes: %d %d %d\n"
    (A.slot_used_sometimes 1 2 (fun _ -> 10))
    (A.slot_used_sometimes 1 2 (fun y -> y * 10))
    (A.slot_used_sometimes (opaque 1) (opaque 2) (opaque (fun y -> y + 1)));
  let r, g = A.escapes_and_direct 10 in
  let r', g' = A.escapes_and_direct (opaque 20) in
  Printf.printf "escapes_and_direct: %d %d %d %d %d\n" r (g 1 1) r' (g' 1 1)
    ((opaque g') 2 2);
  Printf.printf "unused_param: %d %d\n" (A.unused_param 5)
    (A.unused_param (opaque 6));
  Printf.printf "rec_direct: %d %d\n" (A.rec_direct 5 2)
    (A.rec_direct (opaque 6) (opaque 3));
  Printf.printf "returns_tuple: %d %d\n" (A.returns_tuple 2)
    (A.returns_tuple (opaque 3));
  Printf.printf "local_use: %d\n" (A.local_use 2 3);
  Printf.printf "call_top: %.1f %.1f %.1f\n" (A.call_top 1)
    (A.call_top (opaque 2))
    (A.top_direct (opaque (1, 2)) (0.5, 0.25));
  Printf.printf "in_block: %d %d\n" (A.in_block 2) (A.in_block (opaque 3))

(* Same reaper transformations on closures defined in this unit. *)
let[@inline never] local_closures x y =
  let[@inline never] [@local never] g (p : int * int) z =
    fst p + snd p + z + x
  in
  let[@inline never] [@local never] h f = f (x, y) 3 in
  let[@inline never] [@local never] never_called a = g (a, a) a in
  ignore never_called;
  g (x, y) 1 + h g

let rec even n = if n = 0 then true else odd (n - 1)

and odd n = if n = 0 then false else even (n - 1)

and unused_in_set n = even n && odd n

let () =
  Printf.printf "local: %d %b %b\n" (local_closures 1 2) (even 10) (odd 10)
