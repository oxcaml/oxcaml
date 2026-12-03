(* TEST
 flags = " -w +A -strict-sequence";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-products/typing_warnings_implicit_unboxed_records.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* NOTE: When adding tests to this file, consider updating
   [typing-layouts-products/typing_warnings_unboxed_records.ml] *)
external ignore_product : ('a : value & value). 'a -> unit = "%ignore"
[%%expect.type {|
external ignore_product : ('a : value & value). 'a -> unit = "%ignore"
|}]

module M = struct
  type t = {x:int}
  module N = struct type s = t = {x:int} end
end
[%%expect.type {|
module M :
  sig type t = { x : int; } module N : sig type s = t = { x : int; } end end
|}]
module OK = struct
  open M.N
  let f (r : M.t) = r.x
  let g (r : M.t#) = r.#x
end
[%%expect.warn {|
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 3, characters 6-7:
Warning 32 [unused-value-declaration]: unused value g.
File "_", lines 1-4, characters 0-3:
Warning 60 [unused-module]: unused module OK.
|}]
[%%expect.type {|
module OK : sig val f : M.t -> int val g : M.t# -> int end
|}]

(* Use field information *)
module M = struct
  type u = {x:bool;y:int;z:char}
  type t = {x:int;y:bool}
end
[%%expect.type {|
module M :
  sig
    type u = { x : bool; y : int; z : char; }
    type t = { x : int; y : bool; }
  end
|}]

module OK = struct
  open M
  let f #{x;z} = x,z
end
[%%expect.warn {|
File "_", line 2, characters 10-11:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 2, characters 8-14:
Warning 9 [missing-record-field-pattern]: the following labels are not bound
  in this unboxed record pattern: y.
  Either bind these labels explicitly or add ; _ to the pattern.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value f.
File "_", lines 1-3, characters 0-3:
Warning 60 [unused-module]: unused module OK.
|}]
[%%expect.type {|
module OK : sig val f : M.u# -> bool * char end
|}]

module F3 = struct
  open M
  let r = #{x=true;z='z'}
end
[%%expect.error {|
File "_", line 2, characters 10-25:
Error: Some unboxed record fields are undefined: y
|}]
[%%expect.warn {|
File "_", line 2, characters 12-13:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 2-8:
Warning 33 [unused-open]: unused open M.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value r.
|}]

module OK = struct
  type u = {x:int;y:bool}
  type t = {x:bool;y:int;z:char}
  let r () = #{x=3; y=true}
end
[%%expect.warn {|
File "_", line 3, characters 15-16:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 3, characters 20-21:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
|}]
[%%expect.type {|
module OK :
  sig
    type u = { x : int; y : bool; }
    type t = { x : bool; y : int; z : char; }
    val r : unit -> u#
  end
|}]

(* Corner cases *)
module F4 = struct
  type foo = {x:int; y:int}
  type bar = {x:int}
  let b : bar = #{x=3; y=4}
end
[%%expect.warn {|
File "_", line 1, characters 2-27:
Warning 34 [unused-type-declaration]: unused type foo.
File "_", line 1, characters 14-20:
Warning 69 [unused-field]: unused record field x.
File "_", line 1, characters 21-26:
Warning 69 [unused-field]: unused record field y.
File "_", line 2, characters 14-19:
Warning 69 [unused-field]: unused record field x.
File "_", line 3, characters 6-7:
Warning 32 [unused-value-declaration]: unused value b.
|}]
[%%expect.error {|
File "_", line 3, characters 16-27:
Error: This unboxed record expression should be boxed instead,
       the expected type is bar
|}]

module N = struct type bar = {x:int;y:int} end
[%%expect.type {|
module N : sig type bar = { x : int; y : int; } end
|}]

module MN = struct include M include N end
[%%expect.type {|
module MN :
  sig
    type u = M.u = { x : bool; y : int; z : char; }
    type t = M.t = { x : int; y : bool; }
    type bar = N.bar = { x : int; y : int; }
  end
|}]
module NM = struct include N include M end
[%%expect.type {|
module NM :
  sig
    type bar = N.bar = { x : int; y : int; }
    type u = M.u = { x : bool; y : int; z : char; }
    type t = M.t = { x : int; y : bool; }
  end
|}]

let r = #{MN.x = 3; NM.y = 4}
[%%expect.error {|
File "_", line 1, characters 20-24:
Error: The unboxed record field NM.y belongs to the type NM.t# = M.t#
       but is mixed here with fields of type MN.bar# = N.bar#
|}]
[%%expect.warn {|
File "_", line 1, characters 8-29:
Warning 41 [ambiguous-name]: x belongs to several types: MN.bar# MN.t#.
  The first one was selected. Please disambiguate if this is wrong.
File "_", line 1, characters 8-29:
Warning 41 [ambiguous-name]: y belongs to several types: NM.t# NM.bar#.
  The first one was selected. Please disambiguate if this is wrong.
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value r.
|}]

(* Lpw25 *)
module M = struct
  type foo = { x: int; y: int }
  type bar = { x:int; y: int; z: int}
end
[%%expect.warn {|
File "_", line 1, characters 15-22:
Warning 69 [unused-field]: record field x is never read.
  (However, this field is used to build or mutate values.)
File "_", line 1, characters 23-29:
Warning 69 [unused-field]: unused record field y.
File "_", line 2, characters 2-37:
Warning 34 [unused-type-declaration]: unused type bar.
File "_", line 2, characters 15-21:
Warning 69 [unused-field]: unused record field x.
File "_", line 2, characters 22-29:
Warning 69 [unused-field]: unused record field y.
File "_", line 2, characters 30-36:
Warning 69 [unused-field]: unused record field z.
|}]
[%%expect.type {|
module M :
  sig
    type foo = { x : int; y : int; }
    type bar = { x : int; y : int; z : int; }
  end
|}]

module F5 = struct
  open M
  let f r = ignore_product (r: foo#); #{r with x = 2; z = 3}
end
[%%expect.error {|
File "_", line 2, characters 54-55:
Error: This unboxed record expression is expected to have type M.foo#
       There is no unboxed record field z within type M.foo#
|}]
[%%expect.warn {|
File "_", line 2, characters 47-48:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value f.
|}]

module Shadow2 = struct
  type t = {x: int}
  module M = struct
    type s = {x: string}
  end
  open M  (* this open shadows label 'x' *)
  let y = #{x = ""}
end
[%%expect.warn {|
File "_", line 5, characters 2-8:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  unboxed label identifier x (which is later used)
File "_", line 6, characters 10-19:
Warning 41 [ambiguous-name]: these field labels belong to several types:
    M.s# t#.
  The first one was selected. Please disambiguate if this is wrong.
|}]
[%%expect.type {|
module Shadow2 :
  sig
    type t = { x : int; }
    module M : sig type s = { x : string; } end
    val y : M.s#
  end
|}]

(* Remove interaction between branches *)
module P6235' = struct
  type t = { loc : string; }
  type v = { loc : string; x : int; }
  type u = [ `Key of t# ]
  let f = function
    | (_ : u) when false -> ""
    |`Key #{loc} -> loc
end
[%%expect.warn {|
File "_", line 6, characters 12-15:
Warning 42 [disambiguated-name]: this use of loc relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
|}]
[%%expect.type {|
module P6235' :
  sig
    type t = { loc : string; }
    type v = { loc : string; x : int; }
    type u = [ `Key of t# ]
    val f : u -> string
  end
|}]

(** no candidates after filtering;
    This caused a temporary trunk regression identified by Florian Angeletti
    while reviewing #9196
 *)
module M = struct
  type t = { x:int; y:int}
end
[%%expect.warn {|
File "_", line 1, characters 2-26:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 1, characters 13-19:
Warning 69 [unused-field]: unused record field x.
File "_", line 1, characters 20-25:
Warning 69 [unused-field]: unused record field y.
|}]
[%%expect.type {|
module M : sig type t = { x : int; y : int; } end
|}]
type u = { a:int }
[%%expect.type {|
type u = { a : int; }
|}]
let _ = ( #{ M.x=0 } : u# )
[%%expect.error {|
File "_", line 1, characters 13-16:
Error: The unboxed record field M.x belongs to the unboxed record type M.t#
       but a unboxed record field was expected belonging to the unboxed record type
         u#
|}]

(* PR#8747 *)
module M = struct type t = { x : int; y: char } end
[%%expect.type {|
module M : sig type t = { x : int; y : char; } end
|}]
let f (x : M.t#) () = #{ x with y = 'a' }
[%%expect.warn {|
File "_", line 1, characters 32-33:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 22-41:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t# contains
  fields that are not visible in the current scope: y.
  They will not be selected if the type becomes unknown.
|}]
[%%expect.type {|
val f : M.t# -> unit -> M.t#
|}]
let g (x : M.t#) () = #(#{ x with y = 'a' }, [])
[%%expect.warn {|
File "_", line 1, characters 34-35:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 24-43:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t# contains
  fields that are not visible in the current scope: y.
  They will not be selected if the type becomes unknown.
|}]
[%%expect.type {|
val g : ('a : any). M.t# -> unit -> #(M.t# * 'a list)
|}]
let h (x : M.t#) () = #(#{ x with y = 'a' }, #(#{ x with y = 'b' }, []))
[%%expect.warn {|
File "_", line 1, characters 34-35:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 24-43:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t# contains
  fields that are not visible in the current scope: y.
  They will not be selected if the type becomes unknown.
File "_", line 1, characters 57-58:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 47-66:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t# contains
  fields that are not visible in the current scope: y.
  They will not be selected if the type becomes unknown.
|}]
[%%expect.type {|
val h : ('a : any). M.t# -> unit -> #(M.t# * #(M.t# * 'a list))
|}]
