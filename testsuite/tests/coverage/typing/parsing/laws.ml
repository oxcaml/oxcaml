(* TEST
 flags = "";
 oxpect;
*)

(* From testsuite/tests/parsing/laws.ml (expect test): the items of it that
   reach code that no other test in stage 1 reaches, converted to oxpect. *)

law_? length_nonneg (xs : 'a list) : length xs >= 0
[%%expect.error {|
File "_", line 1, characters 0-51:
Error: Laws are not supported yet.
|}]

law_? unzip_zip (xs : int list) (ys : int list) :
  length xs = length ys implies_
  let xs', ys' = List.split (List.combine xs ys) in
  xs' = xs && ys' = ys
[%%expect.error {|
File "_", lines 1-3, characters 0-22:
Error: Laws are not supported yet.
|}]

module M = struct
  law_? trivial : true
end
[%%expect.error {|
File "_", line 1, characters 2-22:
Error: Laws are not supported yet.
|}]

module type S = sig
  val f : int -> int
  law_? f_id (x : int) : x >= 0 implies_ f x = x [@@attr]
end
[%%expect.error {|
File "_", line 2, characters 2-57:
Error: Laws are not supported yet.
|}]
