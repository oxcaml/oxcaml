(* TEST
 flags = "-no-ikinds";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/gadt_mode_crossing_existentials.ml, an expect test. *)

(* A type whose constructor holds a value of an argument that crosses every
   mode crosses every mode itself, whatever the argument is. *)

type 'a t = A : ('b : value mod everything). 'b -> 'b t
[%%expect.type {|
type 'a t = A : ('b : value mod everything). 'b -> 'b t
|}]
type u : immutable_data = int ref t
[%%expect.type {|
type u = int ref t
|}]

