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

(* An OxCaml client of the Lean module [Demo]. Its interface, Demo.mli, is
   generated when Demo.lean is compiled (see dune). Lean's inductive types
   become OxCaml variants and records, and [List] becomes [list]. *)

let nat = Lean_types.Nat.of_int

let int = Lean_types.Nat.to_int

let show l = String.concat "; " (List.map (fun n -> string_of_int (int n)) l)

let rec depth (tree : Demo.tree) =
  match tree with
  | Leaf -> 0
  | Node (left, _, right) -> 1 + max (depth left) (depth right)

let () =
  Lean_program.start ();
  let tree = Demo.from_list (List.map nat [5; 3; 8; 1]) in
  Printf.printf "Tree.sum = %d\n" (int (Demo.tree_sum tree));
  Printf.printf "Tree.toList = [%s]\n" (show (Demo.tree_to_list tree));
  Printf.printf "depth = %d\n" (depth tree);
  Printf.printf "sum of an OxCaml-built tree = %d\n"
    (int (Demo.tree_sum (Node (Leaf, nat 20, Node (Leaf, nat 22, Leaf)))));
  Printf.printf "addAll = [%s]\n"
    (show (Demo.add_all (List.map nat [1; 2; 3]) (nat 10)));
  Printf.printf "useTwice 5 = %d\n" (int (Demo.use_twice (nat 5)));
  let add4 = Demo.adder (nat 4) in
  Printf.printf "adder 4 38 = %d\n" (int (add4 (nat 38)));
  Printf.printf "twice succ 0 = %d\n"
    (int
       (Demo.twice
          (Lean_value.unchecked_pure (fun x -> nat (int x + 1)))
          (nat 0)));
  Printf.printf "answer = %d\n" (int Demo.answer);
  Printf.printf "greeting = %s\n" Demo.greeting;
  Printf.printf "twiceIO 40 = %d\n"
    (int (Demo.twice_io (nat 40) Lean_value.token));
  Printf.printf "P.f = %.1f\n"
    (Demo.p_f (Demo.mk_p (Lean_types.Uint8.of_int 2) 1.5 (nat 0)))
