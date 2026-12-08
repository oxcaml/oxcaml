(* TEST
 readonly_files = "perturb.ml poly.ml withc.mli";
 include ocamlcommon;
 setup-ocamlc.byte-build-env;
 flags = "-dno-canonical-ids";
 module = "perturb.ml";
 ocamlc.byte;
 module = "poly.ml";
 ocamlc.byte;
 module = "withc.mli";
 ocamlc.byte;
 src = "poly.cmi withc.cmi";
 dst = "orig/";
 script = "mkdir orig";
 script;
 copy;
 flags = "-dno-canonical-ids -open Perturb";
 module = "poly.ml";
 ocamlc.byte;
 module = "withc.mli";
 ocamlc.byte;
 flags = "-I ${ocamlsrcdir}/utils -I ${ocamlsrcdir}/parsing \
          -I ${ocamlsrcdir}/typing -I ${ocamlsrcdir}/file_formats";
 expect;
*)

(* The CRC of a [.cmi] is a digest of its signature (its import table is
   not part of it). Compiling the same source twice, the second time after
   [-open Perturb] has shifted the compiler's stamp counter, must give the
   same CRC.

   [poly.ml] used to leak a stamp through the jkind history of a generalized
   row variable, and [withc.mli] through the debugging reason recorded for a
   type declaration created by a [with type] constraint.

   ocamltest passes [-dcanonical-ids] by default, which makes printed stamps
   deterministic and would hide the [withc.mli] leak, so it is disabled. *)

let own_crc file =
  let cmi = Cmi_format.read_cmi file in
  match Array.to_list cmi.Cmi_format.cmi_crcs with
  | own :: _ -> Import_info.crc own
  | [] -> None

let same file =
  own_crc ("ocamlc.byte/orig/" ^ file) = own_crc ("ocamlc.byte/" ^ file)
;;

same "poly.cmi", same "withc.cmi"
;;
[%%expect {|
val own_crc : string -> string option = <fun>
val same : string -> bool = <fun>
- : bool * bool = (true, true)
|}]
