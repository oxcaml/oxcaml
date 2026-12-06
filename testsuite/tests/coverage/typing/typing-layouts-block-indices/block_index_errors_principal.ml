(* TEST
 flags = "-extension layouts_beta";
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-block-indices/block_index_errors.ml, with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t = private { p : int }
let f () = (.p)

(* An unboxed access must be to a field of an unboxed record. *)

type pt = { x : int }
let f () = (.x.#x)
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: The index preceding this unboxed access has element type int,
       which is not an unboxed record with field x.
|}]

(* Deepening an index: the kind of the result is that of the index. *)

let idx_imm x = (.idx_imm(x))
let idx_mut x = (.idx_mut(x))
let idx_atomic x = (.idx_atomic(x))

type t = { imm: int; mutable mut: int; mutable atomic: int [@atomic] }
[%%expect.error {|
File "_", line 1, characters 0-70:
Error: Illegal shadowing of included type t/2 by t/1.
File "_", line 1, characters 0-28:
  Type t/2 came from this include.
File "_", line 1, characters 4-5:
  The value f has no valid type if t/2 is shadowed.
|}]
let valid_imm = (.idx_imm((.imm)))
let valid_mut = (.idx_mut((.mut)))
let valid_atomic = (.idx_atomic((.atomic)))
let atomic_field = (.atomic)

type inner = { y: int }
type outer = { mutable x: inner# [@atomic] }
let unbox_idx_atomic = (.x.#y)
let fst = (.x)
let snd = (.idx_atomic(fst).#y)
let h x = (.idx_mut(x).#y)

(* An index whose base type is not the expected one. *)

type s = { s : string }
let h () : (s, _) idx_imm = (.imm)
[%%expect.error {|
File "_", line 1, characters 30-33:
Error: This block index is expected to have base type s
       There is no field imm within type s
|}]
