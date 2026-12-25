(* TEST
 modules = "inlining_units_a.ml inlining_units_b.ml inlining_units_c.ml";
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   ocamlopt_flags = "-O3";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -link-jsir";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -inline 2000 -flambda2-inline-max-depth 5 \
     -flambda2-reaper";
   jsir-wasm;
 }{
   setup-ocamlopt.jsir-wasm-build-env;
   flags = "-O3";
   module = "inlining_units_a.ml";
   ocamlopt.jsir-wasm;
   flags = "-O3 -opaque";
   module = "inlining_units_b.ml";
   ocamlopt.jsir-wasm;
   flags = "-O3";
   module = "inlining_units_c.ml";
   ocamlopt.jsir-wasm;
   module = "inlining_units.ml";
   ocamlopt.jsir-wasm;
   flags = "-O3";
   module = "";
   program = "${test_build_directory}/inlining_units.js";
   all_modules = "inlining_units_a.cmx-wasm inlining_units_b.cmx-wasm \
     inlining_units_c.cmx-wasm inlining_units.cmx-wasm";
   ocamlopt.jsir-wasm;
   run-wasm;
   check-program-output;
 }{
   setup-ocamlopt.jsir-wasm-build-env;
   flags = "-O3 -link-jsir";
   module = "inlining_units_a.ml";
   ocamlopt.jsir-wasm;
   flags = "-O3 -link-jsir -opaque";
   module = "inlining_units_b.ml";
   ocamlopt.jsir-wasm;
   flags = "-O3 -link-jsir";
   module = "inlining_units_c.ml";
   ocamlopt.jsir-wasm;
   module = "inlining_units.ml";
   ocamlopt.jsir-wasm;
   flags = "-O3 -link-jsir";
   module = "";
   program = "${test_build_directory}/inlining_units.js";
   all_modules = "inlining_units_a.cmx-wasm inlining_units_b.cmx-wasm \
     inlining_units_c.cmx-wasm inlining_units.cmx-wasm";
   ocamlopt.jsir-wasm;
   run-wasm;
   check-program-output;
 }{
   setup-ocamlopt.jsir-wasm-build-env;
   flags = "-O3 -w -58";
   module = "inlining_units_a.ml";
   ocamlopt.jsir-wasm;
   flags = "-O3 -w -58";
   module = "inlining_units_b.ml";
   ocamlopt.jsir-wasm;
   script = "mv ${test_build_directory}/inlining_units_b.cmx-wasm \
     ${test_build_directory}/inlining_units_b.hidden";
   script;
   flags = "-O3 -w -58";
   module = "inlining_units_c.ml";
   ocamlopt.jsir-wasm;
   module = "inlining_units.ml";
   ocamlopt.jsir-wasm;
   script = "mv ${test_build_directory}/inlining_units_b.hidden \
     ${test_build_directory}/inlining_units_b.cmx-wasm";
   script;
   flags = "-O3";
   module = "";
   program = "${test_build_directory}/inlining_units.js";
   all_modules = "inlining_units_a.cmx-wasm inlining_units_b.cmx-wasm \
     inlining_units_c.cmx-wasm inlining_units.cmx-wasm";
   ocamlopt.jsir-wasm;
   run-wasm;
   check-program-output;
 }{
   setup-ocamlopt.jsir-wasm-build-env;
   flags = "-O3 -link-jsir -w -58";
   module = "inlining_units_a.ml";
   ocamlopt.jsir-wasm;
   flags = "-O3 -link-jsir -w -58";
   module = "inlining_units_b.ml";
   ocamlopt.jsir-wasm;
   script = "mv ${test_build_directory}/inlining_units_b.cmx-wasm \
     ${test_build_directory}/inlining_units_b.hidden";
   script;
   flags = "-O3 -link-jsir -w -58";
   module = "inlining_units_c.ml";
   ocamlopt.jsir-wasm;
   module = "inlining_units.ml";
   ocamlopt.jsir-wasm;
   script = "mv ${test_build_directory}/inlining_units_b.hidden \
     ${test_build_directory}/inlining_units_b.cmx-wasm";
   script;
   flags = "-O3 -link-jsir";
   module = "";
   program = "${test_build_directory}/inlining_units.js";
   all_modules = "inlining_units_a.cmx-wasm inlining_units_b.cmx-wasm \
     inlining_units_c.cmx-wasm inlining_units.cmx-wasm";
   ocamlopt.jsir-wasm;
   run-wasm;
   check-program-output;
 }
*)

(* Test transitive cross-unit inlining for [wasm_of_ocaml] across a four-unit
   chain ([A -> B -> C -> main]), both with and without [-link-jsir]. Also
   tests compiling [B] with [-opaque] and hiding [B]'s [.cmx-wasm] while
   compiling downstream units. *)

module A = Inlining_units_a

module B = Inlining_units_b

module C = Inlining_units_c

let () = print_endline "init main"

let opaque = A.opaque

let () =
  Printf.printf "adders: %d %d %d %d\n" (B.add1 1) (C.add2 1)
    ((C.make_adder3 (opaque 2)) 1)
    ((A.make_adder 7) 1);
  Printf.printf "state: %d\n" !A.state

let () =
  Printf.printf "show: %s %s\n" (C.show 1) (C.show (opaque 2));
  let e, o = C.parity 5 in
  let e', o' = C.parity (opaque 8) in
  Printf.printf "parity: %b %b %b %b\n" e o e' o';
  Printf.printf "counter: %d %d\n" (C.counter_sum 0) (C.counter_sum (opaque 5));
  Printf.printf "helper: %d %d\n" (C.helper 1) (C.helper (opaque 3))

module S3 = C.Sum3 (A.Int_s)

module S3f = C.Sum3 (struct
  type t = float

  let zero = 0.

  let add = ( +. )

  let to_string = Printf.sprintf "%.2f"
end)

let () =
  Printf.printf "functors: %s %s %s %s\n"
    (B.SI.show [1; 2])
    (C.SS.show2 ["a"; "b"])
    (S3.show3 [1; 2; 3])
    (S3f.show3 [0.25; 0.5]);
  ignore (S3.next ());
  ignore (C.SS.next ());
  ignore (C.SS.next ());
  Printf.printf "functor state: %d %d %d %d\n" (B.SI.next ()) (C.SS.next ())
    (S3.next ()) (S3f.next ())

let () =
  Printf.printf "exceptions: %s %s %s\n" (C.raise_c 0) (C.raise_c 3)
    (C.raise_c (opaque 4));
  (match A.raise_a (opaque 2) with
  | exception A.A_error n -> Printf.printf "A_error %d\n" n
  | _ -> print_endline "no exception");
  match B.raise_b (opaque 2) with
  | exception B.B_error s -> Printf.printf "B_error %s\n" s
  | _ -> print_endline "no exception"

let () =
  Printf.printf "fold: %d %d\n"
    (C.sum_scaled [1; 2; 3])
    (A.fold (fun acc x -> acc - x) (opaque 100) [1; 2; 3]);
  let p = C.partial 1 in
  let q = opaque p in
  Printf.printf "partial: %d %d %d\n" (C.partial 1 2 3) (p 4 5) (q 6 7);
  Printf.printf "over: %d %d\n" (C.over 1) (C.over (opaque 2));
  Printf.printf "unboxed: %.2f %.2f %Ld %Ld\n" (C.float_sum 1.25)
    (C.float_sum (opaque 2.5))
    (C.int64_sum 1L)
    (C.int64_sum (opaque Int64.max_int));
  Printf.printf "apply_adders: %s\n"
    (String.concat "," (List.map string_of_int (B.apply_adders 10)));
  Printf.printf "not_inlined: %d\n" (A.not_inlined (A.make_adder 3) 1);
  Printf.printf "state: %d\n" !A.state
