(* TEST
 readonly_files = "probe_note_args.sh";
 probes;
 arch_amd64;
 linux;
 setup-ocamlopt.opt-build-env;
 flags = "-S";
 module = "probe_note_args.ml";
 ocamlopt.opt;
 script = "sh ${test_source_directory}/probe_note_args.sh \
           ${test_build_directory}/probe_note_args.s";
 output = "${test_build_directory}/probe_note_args.output";
 stdout = "${output}";
 script;
 check-program-output;
*)

(* Probe notes describe the arguments of a probe only if tools can read all of
   them: at most 12 arguments, each of 1, 2, 4 or 8 bytes in a general-purpose
   register or in memory. *)

external box_float : float# -> float = "%box_float"
external box_float32 : float32_u -> float32 = "%box_float32"

let[@inline never] values (n : int) (s : string) =
  [%probe "values" (ignore (Sys.opaque_identity (n, s)))]

let[@inline never] float (n : int) (x : float#) =
  [%probe "float" (ignore (Sys.opaque_identity (n, box_float x)))]

let[@inline never] float32 (n : int) (x : float32_u) =
  [%probe "float32" (ignore (Sys.opaque_identity (n, box_float32 x)))]

let[@inline never] twelve (g : int -> int) =
  let a0 = g 0 and a1 = g 1 and a2 = g 2 and a3 = g 3 and a4 = g 4
  and a5 = g 5 and a6 = g 6 and a7 = g 7 and a8 = g 8 and a9 = g 9
  and a10 = g 10 and a11 = g 11 in
  [%probe "twelve"
    (ignore
       (Sys.opaque_identity
          [ a0; a1; a2; a3; a4; a5; a6; a7; a8; a9; a10; a11 ]))]

let[@inline never] thirteen (g : int -> int) =
  let a0 = g 0 and a1 = g 1 and a2 = g 2 and a3 = g 3 and a4 = g 4
  and a5 = g 5 and a6 = g 6 and a7 = g 7 and a8 = g 8 and a9 = g 9
  and a10 = g 10 and a11 = g 11 and a12 = g 12 in
  [%probe "thirteen"
    (ignore
       (Sys.opaque_identity
          [ a0; a1; a2; a3; a4; a5; a6; a7; a8; a9; a10; a11; a12 ]))]
