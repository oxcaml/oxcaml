(* TEST
 readonly_files = "hash_type_aliases.ml";
 setup-ocamlc.byte-build-env;
 module = "hash_type_aliases.ml";
 flags = "-short-paths";
 ocamlc.byte;
 flags += " -I ocamlc.byte";
 oxpect;
*)

(* From testsuite/tests/printing-types/test_hash_type_aliases.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* [int64_u] beats [Hash_type_aliases.i64] *)
let f : unit -> Hash_type_aliases.i64 = fun () -> ()
[%%expect.error {|
File "_", line 1, characters 50-52:
Error: The constructor () has type unit
       but an expression was expected of type int64_u
|}]
