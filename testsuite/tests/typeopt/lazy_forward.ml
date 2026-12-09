(* TEST
 setup-ocamlc.byte-build-env;
 flags = "-dlambda -dno-unique-ids";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* For the types below, [lazy x] is [x] itself unless [x] may be a block whose
   tag would be mistaken for a lazy value: then it is a block with
   [Forward_tag] that holds [x]. A float follows another rule, which depends on
   whether float arrays are flat, and has no case here. *)

type ext : value mod external_

(* An integer is never a block. *)
let lazy_int (x : int) = lazy x

(* A string is a block whose tag is known. *)
let lazy_string (x : string) = lazy x

(* A pointer outside the OCaml heap may point to a block with any tag. *)
let lazy_ext (x : ext) = lazy x

(* The inner lazy value may itself have the tag of a lazy value. *)
let lazy_lazy (x : int Lazy.t) = lazy x

(* A value of an unknown type may be a block with any tag. *)
let lazy_any (x : 'a) = lazy x
