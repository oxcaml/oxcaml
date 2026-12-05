(* TEST
    flags = "-extension layouts_alpha -no-ikinds -w -220";
    oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-jkind-bounds/subsumption/modalities.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* Non-modal axes other than externality are not supported in with-bounds *)
type 'a t : value with 'a @@ non_null
[%%expect.error {|
File "_", line 1, characters 29-37:
Error: Unrecognized modality non_null.
|}]
