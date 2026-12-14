(* TEST
 flambda2;
 {
   flags = "${test_source_directory}/extern_void_stubs.js";
   jsir-js;
 }{
   flags = "${test_source_directory}/extern_void_stubs.wat";
   jsir-wasm;
 }
*)

(* Externals that take or return void use their native name and the native
   calling convention: a void argument is not passed to the stub (bytecode
   passes unit). The stubs only exist under the native names, and check the
   arguments they receive. *)

type void : void mod everything

external void : unit -> void = "%unbox_unit"

let[@inline never] use_void (v : void) =
  let _ : void = v in
  1

external void_to_void : void -> void = "void_to_void_bytecode" "void_to_void"

external void_to_seven : void -> int = "void_to_seven_bytecode" "void_to_seven"

external seven_to_void : int -> void = "seven_to_void_bytecode" "seven_to_void"

external six_to_void_to_seven : int -> void -> int
  = "six_to_void_to_seven_bytecode" "six_to_seven"

external void_to_six_to_seven : void -> int -> int
  = "void_to_six_to_seven_bytecode" "six_to_seven"

external void_to_six_to_void_to_seven : void -> int -> void -> int
  = "void_to_six_to_void_to_seven_bytecode" "six_to_seven"

external six_to_void_to_seven_to_eight : int -> void -> int -> int
  = "six_to_void_to_seven_to_eight_bytecode" "six_to_seven_to_eight"

external void_to_void_void : void -> #(void * void)
  = "void_to_void_void_bytecode" "void_to_void"

external void_to_void_seven : void -> #(void * int)
  = "void_to_void_seven_bytecode" "void_to_seven"

let () =
  assert (use_void (void_to_void (void ())) = 1);
  assert (void_to_seven (void ()) = 7);
  assert (use_void (seven_to_void 7) = 1);
  assert (six_to_void_to_seven 6 (void ()) = 7);
  assert (void_to_six_to_seven (void ()) 6 = 7);
  assert (void_to_six_to_void_to_seven (void ()) 6 (void ()) = 7);
  assert (six_to_void_to_seven_to_eight 6 (void ()) 7 = 8);
  let #(v1, v2) = void_to_void_void (void ()) in
  assert (use_void v1 = 1 && use_void v2 = 1);
  let #(v, i) = void_to_void_seven (void ()) in
  assert (use_void v = 1 && i = 7)

(* The same externals as closures, partially applied *)

let () =
  let void_to_seven = Sys.opaque_identity void_to_seven in
  assert (void_to_seven (void ()) = 7);
  let six_to_void_to_seven = Sys.opaque_identity six_to_void_to_seven in
  let partial = six_to_void_to_seven 6 in
  assert (partial (void ()) = 7);
  let void_to_six_to_seven = Sys.opaque_identity void_to_six_to_seven in
  let partial = void_to_six_to_seven (void ()) in
  assert (partial 6 = 7);
  let six_to_void_to_seven_to_eight =
    Sys.opaque_identity six_to_void_to_seven_to_eight
  in
  let partial = six_to_void_to_seven_to_eight 6 (void ()) in
  assert (partial 7 = 8)
