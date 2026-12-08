(* TEST
 readonly_files = "float32_note.sh";
 probes;
 arch_amd64;
 linux;
 setup-ocamlopt.opt-build-env;
 flags = "-S";
 module = "float32_note.ml";
 ocamlopt.opt;
 script = "sh ${test_source_directory}/float32_note.sh \
           ${test_build_directory}/float32_note.s";
 output = "${test_build_directory}/float32_note.output";
 stdout = "${output}";
 script;
 check-program-output;
*)

(* The probe note gives the size of a [float32_u] argument as 4 bytes, not the
   8 bytes of its stack slot. *)

external box_float32 : float32_u -> float32 = "%box_float32"
external box_float : float# -> float = "%box_float"

let[@inline never] f (x : float32_u) (y : float#) =
  [%probe "float32_note"
    (ignore (Sys.opaque_identity (box_float32 x, box_float y)))]
