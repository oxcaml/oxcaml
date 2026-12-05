(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/unique_local_module_quotes.ml, an expect test. *)

#syntax quotations on

(* The uniqueness analysis goes through quotes and splices in a local module
   (see [unique_local_module_uses.ml]); they contain no uses of the outer
   variable. *)

let unique_id (x @ unique) = ignore x
[%%expect.type {|
val unique_id : 'a @ unique -> unit
|}]
let f () =
  let x = "foo" in
  unique_id x;
  let module M = struct
    type 'a q = <[$'a -> int]> expr
    let e = <[ 1 ]>
    let e2 = <[ $(e) + 1 ]>
    let y = x
  end in
  ()
[%%expect.error {|
File "_", line 7, characters 12-13:
Error: This value is used here, but it has already been used as unique at:
File "_", line 2, characters 12-13:
  
|}]

