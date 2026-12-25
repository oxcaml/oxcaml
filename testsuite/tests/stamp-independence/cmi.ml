(* TEST
 readonly_files = "perturb.ml poly.ml withc.mli strengthen.ml pkg.ml";
 include ocamlcommon;
 setup-ocamlc.byte-build-env;
 flags = "-dno-canonical-ids";
 module = "perturb.ml";
 ocamlc.byte;
 module = "poly.ml";
 ocamlc.byte;
 module = "withc.mli";
 ocamlc.byte;
 module = "strengthen.ml";
 ocamlc.byte;
 module = "pkg.ml";
 ocamlc.byte;
 src = "poly.cmi withc.cmi strengthen.cmi pkg.cmi";
 dst = "orig/";
 script = "mkdir orig";
 script;
 copy;
 flags = "-dno-canonical-ids -open Perturb";
 module = "poly.ml";
 ocamlc.byte;
 module = "withc.mli";
 ocamlc.byte;
 module = "strengthen.ml";
 ocamlc.byte;
 module = "pkg.ml";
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
   row variable. The other files used to leak one through the debugging
   reason recorded for a type declaration created by a [with type]
   constraint ([withc.mli]), by strengthening ([strengthen.ml]) or by a
   package constraint ([pkg.ml]).

   ocamltest passes [-dcanonical-ids] by default, which makes printed stamps
   deterministic and would hide the debugging-reason leaks, so it is
   disabled. *)

let own_crc file =
  let cmi = Cmi_format.read_cmi file in
  match Array.to_list cmi.Cmi_format.cmi_crcs with
  | own :: _ -> Import_info.crc own
  | [] -> None

let same file =
  own_crc ("ocamlc.byte/orig/" ^ file) = own_crc ("ocamlc.byte/" ^ file)
;;

List.map same ["poly.cmi"; "withc.cmi"; "strengthen.cmi"; "pkg.cmi"]
;;
[%%expect {|
val own_crc : string -> string option = <fun>
val same : string -> bool = <fun>
- : bool list = [true; true; true; true]
|}]
