(* TEST
  oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/once_values.ml, an expect test. *)

(* Errors for values that are used more than once. *)

let ignore_once (_ @ once) = ()
[%%expect.type {|
val ignore_once : 'a @ once -> unit
|}]


(* Matching on an array uses it. *)
let foo (x @ once) = (match x with [| |] -> () | _ -> ()); ignore_once x
[%%expect.error {|
File "_", line 1, characters 71-72:
Error: This value is defined as once and used here,
       but it has already been used in an array pattern at:
File "_", line 1, characters 35-40:
  
|}]


(* A once value can't be used in a local module, which could use it many
   times. *)
let foo (x @ once) = let module N = struct let y = x end in ()
[%%expect.error {|
File "_", line 1, characters 51-52:
Error: This value is once but used as many.
Hint: This value comes from outside the current module or class.
|}]

