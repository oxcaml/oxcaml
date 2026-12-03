(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-unique/unique.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* The following is bad, because k is once and cannot be used more than once*)
let f () =
  let (k @ once) = fun x -> x in
  for i = 1 to 5 do
    k
  done
[%%expect.error {|
File "_", line 3, characters 4-5:
Error: The value k is once
       but is expected to be many
         because it is used in a loop (at file "<phrase_0>", lines 2-4, characters 2-6).
|}]

(* In the following we won't use module *)
(* printed modes are imprecise *)
let unique_id : 'a @ unique -> 'a @ unique = fun x -> x
[%%expect.type {|
val unique_id : 'a @ unique -> 'a @ unique
|}]

let curry =
  let (x @ unique) = "foo" in
  let foo () = (x : @ unique) in
  (foo (), foo ())
[%%expect.error {|
File "_", line 3, characters 11-14:
Error: This value is used here,
       but it is defined as once and is also being used at:
File "_", line 3, characters 3-6:
  
|}]

type box = { x : int }
[%%expect.type {|
type box = { x : int; }
|}]

let use_unique (x @ unique) = ()
[%%expect.type {|
val use_unique : 'a @ unique -> unit
|}]

let curry : box @ unique -> (box @ unique -> unit) = fun b1 b2 -> use_unique b1; ()
[%%expect.error {|
File "_", line 1, characters 57-59:
Error: The pattern is aliased
         because it is used inside the function at file "<phrase_5>", line 1, characters 53-83
         which is expected to be many.
       However, the pattern highlighted is expected to be unique.
|}]

let constant_pat_barrier (opt : int option) =
  match opt with
  | Some 1 -> unique_id opt
  | _ -> None
[%%expect.error {|
File "_", line 2, characters 24-27:
Error: This value is used here as unique,
       but part of it has already been used in a constant pattern at:
File "_", line 2, characters 9-10:
  
|}]

let lazy_pat_barrier (l : int Lazy.t) =
  match l with
  | lazy 1 -> unique_id l
  | _ -> lazy 2
[%%expect.error {|
File "_", line 2, characters 24-25:
Error: This value is used here as unique,
       but it has already been used in a lazy pattern at:
File "_", line 2, characters 4-10:
  
|}]
