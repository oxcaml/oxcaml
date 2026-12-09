(* TEST
 setup-ocamlc.byte-build-env;
 flags = "-dlambda -dno-unique-ids";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* [lazy x] is [x] itself unless [x] may be a block whose tag would be
   mistaken for a lazy value: then it is a block with [Forward_tag] that
   holds [x]. *)

type ext : value mod external_

(* An integer is never a block. *)
let lazy_int (x : int) = lazy x

(* A string is a block whose tag is known. *)
let lazy_string (x : string) = lazy x

(* A pointer outside the OCaml heap may point to a block with any tag. *)
let lazy_ext (x : ext) = lazy x

(* A value of an unknown type may be a block with any tag. *)
let lazy_any (x : 'a) = lazy x
