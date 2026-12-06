(* TEST
 flags = "-extension layouts_beta";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-block-indices/block_index_errors.ml, an expect test. *)

(* Block indices into records whose representation they don't support. *)

type t = { f : float }
let f () = (.f)
[%%expect.error {|
File "_", line 1, characters 13-14:
Error: Block indices do not support float records.
|}]


type t = { f : float; g : float# } [@@flatten_floats]
let f () = (.f)
[%%expect.error {|
File "_", line 1, characters 13-14:
Error: Block indices do not support [@@flatten_floats] records.
|}]


type t = { f : float# } [@@represent_as_float_array]
let f () = (.f)
[%%expect.error {|
File "_", line 1, characters 13-14:
Error: Block indices do not support [@@represent_as_float_array] records.
|}]


type t = { i : int } [@@unboxed]
let f () = (.i)
[%%expect.error {|
File "_", line 1, characters 13-14:
Error: Block indices do not support [@@unboxed] records.
|}]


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


(* Mutable indices to polymorphic fields would allow writing
   non-polymorphic values. *)

type poly_mut = { mutable p_mut : 'a. 'a option }
let f () = (.p_mut)
[%%expect.error {|
File "_", line 1, characters 13-18:
Error: Mutable block indices to polymorphic record fields
       (here p_mut) are forbidden.
|}]


type poly_unboxed = #{ p_u : 'a. 'a option }
type r = { mutable pu : poly_unboxed }
let f () = (.pu.#p_u)
[%%expect.error {|
File "_", line 1, characters 17-20:
Error: Mutable block indices to polymorphic record fields
       (here p_u) are forbidden.
|}]


(* Elements must have the default modalities of their mutability. *)

type m = { m : int @@ aliased }
let f () = (.m)
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: Block indices do not yet support non-default modalities. In particular,
       immutable elements must have the identity modality, but this is aliased.
|}]


type m = { mutable m : int @@ portable }
let f () = (.m)
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: Block indices do not yet support non-default modalities. In particular,
       mutable elements must have the identity modality, but this is portable.
|}]


(* Mutable fields are [many] by default; [once] removes that, so the element
   is not [many]. *)
type m = { mutable m : int @@ once }
let f () = (.m)
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: Block indices do not yet support non-default modalities. In particular,
       mutable elements must be many, but this is once.
|}]


(* The base type of an index built from another index must match the
   expected base type. *)
type r = { f : int }
type s = { g : int }
let f (i : (r, int) idx_imm) : (s, int) idx_imm = (.idx_imm(i))
[%%expect.error {|
File "_", line 1, characters 50-63:
Error: This expression has type (r, int) idx_imm
       but an expression was expected of type (s, int) idx_imm
       Type r is not compatible with type s
|}]

