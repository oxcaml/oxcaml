(* TEST
 flags = "";
 oxpect;
*)

(* From testsuite/tests/basic/patmatch_split_no_or.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(******************************************************************************)

(* Check that the extra split indeed happens when the last row is made of
   "variables" only *)

let last_is_anys = function
  | true, false -> 1
  | _, false -> 2
  | _, _ -> 3
[%%expect.type {|
val last_is_anys : bool * bool -> int
|}]
[%%expect.lambda {|
last_is_anys =
  (function (param[value<int>], param[value<int>]) : int
    (catch (if param (if param (exit 2) 1) (if param (exit 2) 2)) with (2) 3))
|}]
;;


