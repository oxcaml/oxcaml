(* TEST

flags = "-bin-annot -bin-annot-occurrences";
compile_only = "true";
(* Bound the stack so that non-termination fails quickly. *)
ocamlrunparam += ",l=1M";
setup-ocamlc.byte-build-env;
all_modules = "index_recmodule_cycle.ml";
ocamlc_byte_exit_status = "2";
ocamlc.byte;
check-ocamlc.byte-output;

program = "-quiet -index index_recmodule_cycle.cmt";
output = "out_objinfo";
ocamlobjinfo;

check-program-output;
*)

(* The type error prevents the reduction of the whole structure's shape, which
   would otherwise leave [T] unexpanded in the memoization tables, so the
   occurrence of [M.empty] is the first to expand the recursive module [T]. *)

module rec T : Set.OrderedType = struct
  type t = int
  let compare = compare
  module S = Set.Make (T)
end

module M = Set.Make (T)

let _ = (M.empty : int)
