(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-layouts-address-patterns/basics.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

let or_around = function addr_ (Some x) | addr_ (None as x) -> x
[%%expect.type {|
val or_around : ('a : any). 'a option option addr -> 'a option
|}]

(* ...but not [any] *)
let bad : ('a : any). 'a addr -> unit = fun (addr_ _) -> ()
[%%expect.error {|
File "_", line 1, characters 40-59:
Error: This definition has type 'b addr -> unit which is less general than
         ('a : any). 'a addr -> unit
       The layout of 'a is any
         because of the annotation on the universal variable 'a.
       But the layout of 'a must be representable
         because it's the type of the value at an address
         in an address pattern.
|}]

(***************************************)
(* Modes of immutable address patterns *)

let use_global : 'a -> unit = fun _ -> ()
[%%expect.type {|
val use_global : 'a -> unit
|}]

(* The value at an immutable address has the mode of the address *)
let bad_local (a : string addr_imm @ local) =
  match a with
  | addr_imm_ x -> use_global x
[%%expect.error {|
File "_", line 2, characters 30-31:
Error: This value is local to the parent region
         because it is the value at the address at file "<phrase_3>", line 2, characters 4-15
         which is local to the parent region.
       However, the highlighted expression is expected to be global.
|}]

(*************************************)
(* Modes of mutable address patterns *)

(* Mutable addresses cannot be read at contended or corrupted modes *)
let bad_contended (a : int addr @ contended) =
  match a with
  | addr_ _ -> ()
[%%expect.error {|
File "_", line 2, characters 4-11:
Error: This value is contended
       but is expected to be shared or uncontended
         because the value it points to is being read.
|}]

let non_exhaustive = function addr_ true -> 0
[%%expect.warn {|
File "_", line 1, characters 21-45:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: addr_ false
|}]
[%%expect.type {|
val non_exhaustive : bool addr -> int
|}]

let non_exhaustive_imm = function
  | addr_imm_ (Some true) -> 0
  | addr_imm_ None -> 1
[%%expect.warn {|
File "_", lines 1-2, characters 25-23:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: addr_imm_ (Some false)
|}]
[%%expect.type {|
val non_exhaustive_imm : bool option addr_imm -> int
|}]
