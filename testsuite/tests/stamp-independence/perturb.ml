(* Opening this module before compiling another one creates identifiers and
   types, so it shifts the compiler's internal stamp and type-id counters. *)

type a = A of int | B of string
type 'a r = { f1 : 'a; f2 : 'a list; f3 : int }

let x1 = 1
let x2 = 2
let x3 = 3

module M = struct
  type t = int
  let v = 0
  let w = 1
end

module type S = sig
  type t
  val v : t
  val w : t
end
