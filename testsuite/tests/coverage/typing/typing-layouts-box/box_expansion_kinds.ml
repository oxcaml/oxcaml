(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-box/box_expansion_kinds.ml, an expect test. *)

(* Outside principal mode, a kind check on [int box] can expand it, and ikinds
   give the expansion the kind of a box of an [int], which is mod many. The
   kind of [int box] itself is [value]. *)

(* CR-someday lwhite: The kind of [int box] should be as precise as that of its
   expansion, so that the checks below also pass in principal mode. *)

let l (x : int box) = (x : (_ : value mod many))
[%%expect.type {|
val l : int box -> int box
|}]


type ('a : value mod many) t1
[%%expect.type {|
type ('a : value mod many) t1
|}]
type u = int box t1
[%%expect.type {|
type u = int box t1
|}]


type t2 = int box
[%%expect.type {|
type t2 = int box
|}]
let h (x : t2) = (x : (_ : value mod many))
[%%expect.type {|
val h : t2 -> t2
|}]

