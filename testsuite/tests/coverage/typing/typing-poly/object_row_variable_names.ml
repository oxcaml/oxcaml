(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/object_row_variable_names.ml, an expect test. *)

(* Unifying two objects that both have extra methods merges their row
   variables. The merged variable keeps the name of a named one; if both are
   named, that of the one from the outermost scope. *)

let f (x : < m : int; .. > as 'a) (y : < n : int; .. >) = [x; y]


let f (x : < m : int; .. > as 'a) (y : < n : int; .. >) = [y; x]


let r : (< m : int; .. > as 'a) option ref = ref None
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The type of this expression,
       (< m : int; n : int; .. > as '_a) option ref,
       contains the non-generalizable type variable(s): '_a.
       (see manual section 6.1.2)
|}]
let f (y : < n : int; .. > as 'b) = match !r with Some x -> [y; x] | None -> []


let f (y : < n : int; .. > as 'b) = match !r with Some x -> [x; y] | None -> []

