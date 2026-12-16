(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(* Checks of the Lean runtime for which Lean itself is no oracle: results that
   Lean's own runtime gets wrong, laws rather than values, and what only an
   OxCaml program can observe or provoke (the collector, raw representations).
   The program prints nothing and exits with 0 if all is well; otherwise it
   reports the first failure and exits with 1.

   To run it, with a compiler that finds the [unix] and [lean_runtime]
   libraries:

   {v ocamlopt unix.cmxa lean_runtime.cmxa runtime_checks.ml -o checks ./checks
   v} *)

module R = Lean_runtime
module E = Lean_expr

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline ("runtime_checks: " ^ message);
      exit 1)
    fmt

let check condition fmt =
  Printf.ksprintf (fun message -> if not condition then fail "%s" message) fmt

let nat = R.nat_of_int

let two_to n = R.lean_nat_pow (nat 2) (nat n)

let to_bool b = R.tag b <> 0

(* Raw substrings: positions that are not character boundaries, beyond the end,
   inverted or too big for a word. The expected results are those of Lean's
   definitions in [Init/Data/String/Substring.lean]. *)

let sub s start stop : Obj.t = Obj.repr (s, start, stop)

let position (n : Obj.t) = R.lean_nat_big_to_decimal n

let show ss =
  let s, start, stop = (Obj.obj ss : string * Obj.t * Obj.t) in
  Printf.sprintf "%S[%s,%s]" s (position start) (position stop)

let expect what actual expected =
  check
    (String.equal actual expected)
    "%s = %s, expected %s" what actual expected

let check_substrings () =
  let e_a = "\xc3\xa9a" in
  let big = R.lean_nat_add (two_to 64) (nat 3) in
  let inside = sub e_a (nat 1) (nat 3) in
  expect "prev inside a character"
    (position (R.lean_substring_prev inside (nat 1)))
    "0";
  expect "prev at 0" (position (R.lean_substring_prev inside (nat 0))) "0";
  expect "prev of a big position"
    (position (R.lean_substring_prev inside big))
    "18446744073709551618";
  expect "prev beyond the end"
    (position (R.lean_substring_prev (sub "a" (nat 3) (two_to 63)) (nat 5)))
    "4";
  expect "prev from a big start"
    (position (R.lean_substring_prev (sub "a" big big) (nat 2)))
    "1";
  check
    (to_bool (R.lean_substring_beq inside (sub "" (nat 0) (nat 0))))
    "a substring that starts inside a character is not equal to the empty one";
  check
    (to_bool
       (R.lean_substring_beq
          (sub e_a (nat 0) (nat 1))
          (sub e_a (nat 0) (nat 3))))
    "an end inside a character is not taken for the end of the string";
  check
    (to_bool
       (R.lean_substring_beq (sub e_a big (nat 0)) (sub "x" (nat 1) (nat 0))))
    "inverted substrings are not equal";
  check
    (not
       (to_bool
          (R.lean_substring_beq
             (sub e_a (nat 0) (nat 2))
             (sub e_a (nat 2) (nat 3)))))
    "different substrings are equal";
  check
    (to_bool
       (R.lean_substring_beq
          (sub "xa" (nat 1) (nat 2))
          (sub e_a (nat 2) (nat 3))))
    "equal substrings of different strings are not equal";
  check
    (not
       (to_bool
          (R.lean_substring_isempty (sub "" big (R.lean_nat_add big (nat 1))))))
    "a substring between big positions is empty";
  check
    (to_bool (R.lean_substring_isempty (sub "abc" (nat 2) (nat 1))))
    "an inverted substring is not empty";
  expect "tostring from a big start"
    (R.lean_substring_tostring (sub "abc" big (R.lean_nat_add big (nat 1))))
    "";
  expect "tostring to a big end"
    (R.lean_substring_tostring (sub "abc" (nat 1) big))
    "bc";
  check
    (R.tag (R.lean_substring_get (sub "abc" (nat 1) (nat 3)) big) = 65)
    "get at a big position";
  expect "drop within the string"
    (show (R.lean_substring_drop (sub e_a (nat 0) (nat 3)) (nat 1)))
    (show (sub e_a (nat 2) (nat 3)));
  expect "drop stops at the end"
    (show (R.lean_substring_drop (sub e_a (nat 0) (nat 3)) big))
    (show (sub e_a (nat 3) (nat 3)));
  expect "drop only stops at the end itself"
    (show (R.lean_substring_drop (sub e_a (nat 0) (nat 1)) (nat 2)))
    (show (sub e_a (nat 3) (nat 1)));
  expect "drop of an inverted substring"
    (show (R.lean_substring_drop (sub "a" (nat 3) (nat 0)) (nat 300)))
    (show (sub "a" (nat 303) (nat 0)));
  expect "drop from a big start"
    (show (R.lean_substring_drop (sub "a" big (two_to 70)) (nat 2)))
    (show (sub "a" (R.lean_nat_add big (nat 2)) (two_to 70)));
  expect "drop up to a big end"
    (show
       (R.lean_substring_drop
          (sub "a" big (R.lean_nat_add big (nat 2)))
          (nat 7)))
    (show (sub "a" (R.lean_nat_add big (nat 2)) (R.lean_nat_add big (nat 2))));
  expect "extract between big positions"
    (show
       (R.lean_substring_extract
          (sub "a" (nat 0) (nat 1))
          big
          (R.lean_nat_add big (nat 1))))
    (show (sub "a" (nat 1) (nat 1)));
  expect "extract of nothing"
    (show (R.lean_substring_extract (sub "a" (nat 0) (nat 1)) big big))
    (show (sub "" (nat 0) (nat 0)));
  expect "extract from a big start"
    (show (R.lean_substring_extract (sub "a" big (two_to 70)) (nat 1) (nat 2)))
    (show (sub "a" (R.lean_nat_add big (nat 1)) (R.lean_nat_add big (nat 2))));
  let is_a c = c = 65 in
  expect "takewhile beyond the end, where every character is the default one"
    (show (R.lean_substring_takewhile (sub "a" (nat 3) (two_to 63)) is_a))
    (show (sub "a" (nat 3) (two_to 63)));
  expect "takewhile of nothing beyond the end"
    (show
       (R.lean_substring_takewhile
          (sub "a" (nat 3) (two_to 63))
          (fun c -> not (is_a c))))
    (show (sub "a" (nat 3) (nat 3)));
  expect "takewhile from a big start"
    (show (R.lean_substring_takewhile (sub "a" big (nat 0)) is_a))
    (show (sub "a" big big));
  check
    (to_bool
       (R.lean_substring_all (sub e_a (nat 0) (nat 3)) (fun c -> c <> 65)))
    "all"

let () = check_substrings ()
