(* TEST
 {
   flags = "-link-jsir -jsoo-effects cps";
   jsir-js;
 }{
   jsir-wasm;
 }{
   compiler_reference2 =
     "${test_source_directory}/effects_cps.rejected.reference";
   setup-ocamlopt.jsir-wasm-build-env;
   compile_only = "true";
   ocamlopt.jsir-wasm;
   flags = "-jsoo-effects cps";
   ocamlopt_jsir_wasm_exit_status = "2";
   ocamlopt.jsir-wasm;
   compile_only = "false";
   ocamlopt.jsir-wasm;
   all_modules = "effects_cps.cmx-wasm";
   ocamlopt.jsir-wasm;
   flags = "-link-jsir";
   all_modules = "effects_cps.ml";
   compile_only = "true";
   ocamlopt_jsir_wasm_exit_status = "0";
   ocamlopt.jsir-wasm;
   flags = "-link-jsir -jsoo-effects cps";
   ocamlopt_jsir_wasm_exit_status = "2";
   ocamlopt.jsir-wasm;
   all_modules = "effects_cps.cmx-wasm";
   compile_only = "false";
   ocamlopt.jsir-wasm;
   check-ocamlopt.jsir-wasm-output;
 }
*)

(* Check that [-jsoo-effects cps] works for [js_of_ocaml] (block 1), that the
   default effects backend works for [wasm_of_ocaml] (block 2), and that
   [-jsoo-effects cps] is rejected for [wasm_of_ocaml] during compilation,
   whole-program linking, and separate linking, both with and without
   [-link-jsir] (block 3). *)

[@@@ocaml.alert "-unsafe_effects"]

type _ Effect.t += Ask : int Effect.t

let () =
  let v =
    Effect.Deep.try_with
      (fun () -> Effect.perform Ask + 1)
      ()
      { effc =
          (fun (type a) (eff : a Effect.t) ->
            match eff with
            | Ask ->
              Some
                (fun (k : (a, _) Effect.Deep.continuation) ->
                  Effect.Deep.continue k 41)
            | _ -> None)
      }
  in
  Printf.printf "%d\n" v
