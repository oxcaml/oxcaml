(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-unique/unique_analysis.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* This file is to test uniqueness_analysis.ml *)

(* First some helper functions *)
let unique_id : 'a @ unique -> 'a @ unique = fun x -> x
[%%expect.type {|
val unique_id : 'a @ unique -> 'a @ unique
|}]

type point = { dim : int; x : float; y : float; z : float }
[%%expect.type {|
type point = { dim : int; x : float; y : float; z : float; }
|}]

(* testing Texp_function; closure over implicit borrowing *)
let foo () =
  let (r @ unique) = {dim=1; x=2.0; y=3.0; z=4.0} in
  let _bar () = match r with
    | {dim; x; y; z} -> ()
   in
  unique_id r
[%%expect.error {|
File "_", line 5, characters 12-13:
Error: This value is used here as unique,
       but it has already been read from in a closure that might be called later at:
File "_", line 3, characters 6-20:
  
|}]

type mfoo = {
  mutable a : string;
  b : string;
}
[%%expect.type {|
type mfoo = { mutable a : string; b : string; }
|}]

(* testing Texp_setfield *)

(* the following is bad - unique_id could strongly update x *)
let foo () =
  let x = {a = "hello"; b = "world"} in
  ignore (unique_id x);
  x.a <- "olleh"
[%%expect.error {|
File "_", line 3, characters 2-3:
Error: This value is written to here,
       but it has already been used as unique at:
File "_", line 2, characters 20-21:
  
|}]
