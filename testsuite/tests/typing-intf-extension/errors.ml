(* TEST
 readonly_files = "no_mli.ml no_mli.reference in_mli.mli in_mli.reference sig_payload.mli sig_payload.ml sig_payload.reference bad_payload.mli bad_payload.ml bad_payload.reference shadow.mli shadow.ml shadow.reference value_hint.mli value_hint.ml value_hint.reference no_hint.mli no_hint.ml no_hint.reference mismatch.mli mismatch.ml mismatch.reference";
 setup-ocamlc.byte-build-env;
 module = "sig_payload.mli";
 ocamlc.byte;
 module = "bad_payload.mli";
 ocamlc.byte;
 module = "shadow.mli";
 ocamlc.byte;
 module = "value_hint.mli";
 ocamlc.byte;
 module = "no_hint.mli";
 ocamlc.byte;
 module = "mismatch.mli";
 ocamlc.byte;
 {
   module = "no_mli.ml";
   compiler_output = "no_mli.output";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "no_mli.reference";
   check-ocamlc.byte-output;
 }
 {
   module = "in_mli.mli";
   compiler_output = "in_mli.output";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "in_mli.reference";
   check-ocamlc.byte-output;
 }
 {
   module = "sig_payload.ml";
   compiler_output = "sig_payload.output";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "sig_payload.reference";
   check-ocamlc.byte-output;
 }
 {
   module = "bad_payload.ml";
   compiler_output = "bad_payload.output";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "bad_payload.reference";
   check-ocamlc.byte-output;
 }
 {
   module = "shadow.ml";
   compiler_output = "shadow.output";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "shadow.reference";
   check-ocamlc.byte-output;
 }
 {
   module = "value_hint.ml";
   compiler_output = "value_hint.output";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "value_hint.reference";
   check-ocamlc.byte-output;
 }
 {
   module = "no_hint.ml";
   compiler_output = "no_hint.output";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "no_hint.reference";
   check-ocamlc.byte-output;
 }
 {
   module = "mismatch.ml";
   compiler_output = "mismatch.output";
   ocamlc_byte_exit_status = "2";
   ocamlc.byte;
   compiler_reference = "mismatch.reference";
   check-ocamlc.byte-output;
 }
*)

(* Errors for misuses of [%intf]. Each case is in its own file. *)
