(* TEST
 modules = "multi_return_units_a.ml";
 include stdlib_upstream_compatible;
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   ocamlopt_flags = "-O3";
   jsir;
 }{
   ocamlopt_flags = "-O3 -link-jsir";
   jsir;
 }{
   ocamlopt_flags = "-Oclassic";
   jsir;
 }{
   ocamlopt_flags = "-O3 -inline 2000 -flambda2-inline-max-depth 5 \
     -flambda2-reaper";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -flambda2-reaper -reaper-local-fields -reaper-unbox \
     -reaper-change-calling-conventions";
   jsir;
 }
*)

(* Test functions returning unboxed products (several values, for
   [wasm_of_ocaml]) across compilation units: direct calls of the code of
   another unit, calls through closures, partial applications, and inlining. *)

module A = Multi_return_units_a
module Float_u = Stdlib_upstream_compatible.Float_u

let () =
  let #(q, r) = A.divmod 17 5 in
  let #(q', r') = (A.opaque A.divmod) 17 5 in
  let p = A.divmod 23 in
  let #(q'', r'') = p 7 in
  let #(q''', r''') = (A.opaque p) 4 in
  Printf.printf "divmod: %d %d %d %d %d %d %d %d\n" q r q' r' q'' r'' q''' r'''

let () =
  let #(s, p, name) = A.stats #1.5 #2.5 in
  let #(s', p', name') = (A.opaque A.stats) #2.5 #3.5 in
  Printf.printf "stats: %.2f %.2f %s %.2f %.2f %s\n" (Float_u.to_float s)
    (Float_u.to_float p) name (Float_u.to_float s') (Float_u.to_float p') name'

let () =
  let #(a, #(#(), x), b) = A.nested 3 in
  let #(a', #(#(), x'), b') = (A.opaque A.nested) 4 in
  Printf.printf "nested: %d %.1f %d %d %.1f %d\n" a (Float_u.to_float x) b a'
    (Float_u.to_float x') b'

let () =
  let scale = A.make_scaler 3 in
  let #(a, b) = scale 4 in
  let #(c, d) = (A.opaque scale) 5 in
  let shift = A.make_shift (A.opaque 10) in
  let #(e, f) = shift 1 2 in
  let #(g, h) = (A.opaque shift) 3 4 in
  let #(i, j) = (shift 5) 6 in
  Printf.printf "closures: %d %d %d %d %d %d %d %d %d %d\n" a b c d e f g h i j

let () =
  let #(steps, n) = A.collatz 27 0 in
  let #(steps', n') = (A.opaque A.collatz) 6 0 in
  Printf.printf "collatz: %d %d %d %d\n" steps n steps' n'

let () =
  let scale = A.make_scaler 2 in
  Printf.printf "higher order: %d %d %d %d\n" (A.apply_pair scale 5)
    (A.apply_pair_inlined scale 5)
    (A.apply_pair (fun x -> #(x, x)) 3)
    (A.apply_pair_inlined (fun x -> #(x + 1, x)) 3)

let () =
  let #(sum, count) = A.sum_and_count [3; 1; 4; 1; 5; 9; 2; 6] in
  let #(sum', count') = A.sum_and_count (A.opaque []) in
  Printf.printf "inlined loop: %d %d %d %d\n" sum count sum' count'

(* Tail calls and exceptions. *)
let rec sum_min_max l sum lo hi =
  match l with
  | [] -> #(sum, lo, hi)
  | x :: l -> sum_min_max l (sum + x) (min lo x) (max hi x)

let[@inline never] summary l =
  match l with
  | [] ->
    let x : int = raise Not_found in
    #(x, x, x)
  | x :: l -> sum_min_max l x x x

let[@inline never] summary_or_zero l =
  match summary l with
  | #(sum, lo, hi) -> #(sum, lo, hi)
  | exception Not_found -> #(0, 0, 0)

let () =
  let #(sum, lo, hi) = summary [3; 1; 4; 1; 5; 9; 2; 6] in
  let #(sum', lo', hi') = summary_or_zero (A.opaque []) in
  let #(sum'', lo'', hi'') = (A.opaque summary_or_zero) [7; 8] in
  Printf.printf "tail calls: %d %d %d %d %d %d %d %d %d\n" sum lo hi sum' lo'
    hi' sum'' lo'' hi''

(* Products bound in toplevel code and captured by closures. *)
let () =
  let #(q, r) = A.divmod (A.opaque 47) 6 in
  let[@inline never] use x = #(x + q, x + r) in
  let #(a, b) = use 100 in
  let #(c, d) = (A.opaque use) 200 in
  Printf.printf "captured: %d %d %d %d\n" a b c d
