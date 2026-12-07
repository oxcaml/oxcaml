(* TEST
 flags = " -w +A -strict-sequence";
 oxpect;
*)

(* NOTE: When adding tests to this file, consider updating
   [typing-layouts-products/typing_warnings_implicit_unboxed_records.ml] *)

module Duplicate_label_definitions = struct
  type t = { a : int }
  and t2 = #{ a : int }
end
[%%expect.type {|
module Duplicate_label_definitions :
  sig type t = { a : int; } and t2 = #{ a : int; } end
|}]

module Duplicate_label_definitions2 = struct
  type t = #{ a : int }
  and t2 = #{ a : int }
end
[%%expect.warn {|
File "_", line 2, characters 14-21:
Warning 30 [duplicate-definitions]: the unboxed record label a is defined in both types t and t2.
|}]
[%%expect.type {|
module Duplicate_label_definitions2 :
  sig type t = #{ a : int; } and t2 = #{ a : int; } end
|}]

external ignore_product : ('a : value & value). 'a -> unit = "%ignore"
[%%expect.type {|
external ignore_product : ('a : value & value). 'a -> unit = "%ignore"
|}]

(* This below tests are adapted from
   [testsuite/tests/typing-warnings/records.ml]. *)

(* Use type information *)
module M1 = struct
  type t = #{x: int; y: int}
  type u = #{x: bool; y: bool}
end;;
[%%expect.type {|
module M1 :
  sig type t = #{ x : int; y : int; } type u = #{ x : bool; y : bool; } end
|}]

module OK = struct
  open M1
  let f1 (r:t) = r.#x (* ok *)
  let f2 r = ignore_product (r:t); r.#x (* non principal *)

  let f3 (r: t) =
    match r with #{x; y} -> y + y (* ok *)
end;;
[%%expect.warn {|
File "_", line 2, characters 20-21:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 3, characters 38-39:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 6, characters 19-20:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 6, characters 22-23:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 2, characters 6-8:
Warning 32 [unused-value-declaration]: unused value f1.
File "_", line 3, characters 6-8:
Warning 32 [unused-value-declaration]: unused value f2.
File "_", line 5, characters 6-8:
Warning 32 [unused-value-declaration]: unused value f3.
File "_", line 6, characters 19-20:
Warning 27 [unused-var-strict]: unused variable x.
File "_", lines 1-7, characters 0-3:
Warning 60 [unused-module]: unused module OK.
|}]
[%%expect.type {|
module OK :
  sig val f1 : M1.t -> int val f2 : M1.t -> int val f3 : M1.t -> int end
|}]

module F1 = struct
  open M1
  let f r = match r with #{x; y} -> y + y
end;; (* fails *)
[%%expect.warn {|
File "_", line 2, characters 25-32:
Warning 41 [ambiguous-name]: these field labels belong to several types:
    M1.u M1.t.
  The first one was selected. Please disambiguate if this is wrong.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value f.
File "_", line 2, characters 27-28:
Warning 27 [unused-var-strict]: unused variable x.
|}]
[%%expect.error {|
File "_", line 2, characters 36-37:
Error: The value y has type bool but an expression was expected of type int
|}]
[%%expect.type {|
|}]

module F2 = struct
  open M1
  let f r =
    ignore_product (r: t);
    match r with
       #{x; y} -> y + y
end;; (* fails for -principal *)
[%%expect.warn {|
File "_", line 5, characters 9-10:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 5, characters 12-13:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 5, characters 9-10:
Warning 27 [unused-var-strict]: unused variable x.
|}]
[%%expect.type {|
module F2 : sig val f : M1.t -> int end
|}]

(* Use type information with modules*)
module M = struct
  type t = #{x:int}
  type u = #{x:bool}
end;;
[%%expect.warn {|
File "_", line 2, characters 2-20:
Warning 34 [unused-type-declaration]: unused type u.
File "_", line 2, characters 13-19:
Warning 69 [unused-field]: unused unboxed record field x.
|}]
[%%expect.type {|
module M : sig type t = #{ x : int; } type u = #{ x : bool; } end
|}]
let f (r:M.t) = r.#M.x;; (* ok *)
[%%expect.warn {|
File "_", line 1, characters 19-22:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.type {|
val f : M.t -> int
|}]
let f (r:M.t) = r.#x;; (* warning *)
[%%expect.warn {|
File "_", line 1, characters 19-20:
Warning 40 [name-out-of-scope]: x was selected from type M.t.
  It is not visible in the current scope, and will not be selected
  if the type becomes unknown.
File "_", line 1, characters 19-20:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.type {|
val f : M.t -> int
|}]
let f (#{x}:M.t) = x;; (* warning *)
[%%expect.warn {|
File "_", line 1, characters 9-10:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 7-11:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t contains
  fields that are not visible in the current scope: x.
  They will not be selected if the type becomes unknown.
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.type {|
val f : M.t -> int
|}]

module M = struct
  type t = #{x: int; y: int}
end;;
[%%expect.warn {|
File "_", line 1, characters 21-27:
Warning 69 [unused-field]: unused unboxed record field y.
|}]
[%%expect.type {|
module M : sig type t = #{ x : int; y : int; } end
|}]
module N = struct
  type u = #{x: bool; y: bool}
end;;
[%%expect.warn {|
File "_", line 1, characters 2-30:
Warning 34 [unused-type-declaration]: unused type u.
File "_", line 1, characters 13-21:
Warning 69 [unused-field]: unused unboxed record field x.
File "_", line 1, characters 22-29:
Warning 69 [unused-field]: unused unboxed record field y.
|}]
[%%expect.type {|
module N : sig type u = #{ x : bool; y : bool; } end
|}]
module OK = struct
  open M
  open N
  let f (r:M.t) = r.#x
end;;
[%%expect.warn {|
File "_", line 3, characters 21-22:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 2, characters 2-8:
Warning 33 [unused-open]: unused open N.
File "_", line 3, characters 6-7:
Warning 32 [unused-value-declaration]: unused value f.
File "_", lines 1-4, characters 0-3:
Warning 60 [unused-module]: unused module OK.
|}]
[%%expect.type {|
module OK : sig val f : M.t -> int end
|}]

module M = struct
  type t = #{x:int}
  module N = struct type s = t = #{x:int} end
  type u = #{x:bool}
end;;
[%%expect.warn {|
File "_", line 3, characters 2-20:
Warning 34 [unused-type-declaration]: unused type u.
File "_", line 3, characters 13-19:
Warning 69 [unused-field]: unused unboxed record field x.
|}]
[%%expect.type {|
module M :
  sig
    type t = #{ x : int; }
    module N : sig type s = t = #{ x : int; } end
    type u = #{ x : bool; }
  end
|}]
module OK = struct
  open M.N
  let f (r:M.t) = r.#x
end;;
[%%expect.warn {|
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value f.
File "_", lines 1-3, characters 0-3:
Warning 60 [unused-module]: unused module OK.
|}]
[%%expect.type {|
module OK : sig val f : M.t -> int end
|}]

(* Use field information *)
module M = struct
  type u = #{x:bool;y:int;z:char}
  type t = #{x:int;y:bool}
end;;
[%%expect.warn {|
File "_", line 1, characters 20-26:
Warning 69 [unused-field]: unused unboxed record field y.
File "_", line 2, characters 2-26:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 2, characters 13-19:
Warning 69 [unused-field]: unused unboxed record field x.
File "_", line 2, characters 19-25:
Warning 69 [unused-field]: unused unboxed record field y.
|}]
[%%expect.type {|
module M :
  sig
    type u = #{ x : bool; y : int; z : char; }
    type t = #{ x : int; y : bool; }
  end
|}]
module OK = struct
  open M
  let f #{x;z} = x,z
end;; (* ok *)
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
module OK : sig val f : M.u -> bool * char end
|}]
module F3 = struct
  open M
  let r = #{x=true;z='z'}
end;; (* fail for missing label *)
[%%expect.warn {|
File "_", line 2, characters 12-13:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 2-8:
Warning 33 [unused-open]: unused open M.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value r.
|}]
[%%expect.error {|
File "_", line 2, characters 10-25:
Error: Some unboxed record fields are undefined: y
|}]
[%%expect.type {|
|}]

module OK = struct
  type u = #{x:int;y:bool}
  type t = #{x:bool;y:int;z:char}
  let r () = #{x=3; y=true}
end;; (* ok *)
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
    type u = #{ x : int; y : bool; }
    type t = #{ x : bool; y : int; z : char; }
    val r : unit -> u
  end
|}]

(* Corner cases *)

module F4 = struct
  type foo = #{x:int; y:int}
  type bar = #{x:int}
  let b : bar = #{x=3; y=4}
end;; (* fail but don't warn *)
[%%expect.error {|
File "_", line 3, characters 23-24:
Error: This unboxed record expression is expected to have type bar
       There is no unboxed record field y within type bar
|}]
[%%expect.warn {|
File "_", line 1, characters 2-28:
Warning 34 [unused-type-declaration]: unused type foo.
File "_", line 1, characters 15-21:
Warning 69 [unused-field]: unused unboxed record field x.
File "_", line 1, characters 22-27:
Warning 69 [unused-field]: unused unboxed record field y.
File "_", line 2, characters 15-20:
Warning 69 [unused-field]: unboxed record field x is never read.
  (However, this field is used to build or mutate values.)
File "_", line 3, characters 6-7:
Warning 32 [unused-value-declaration]: unused value b.
|}]
[%%expect.type {|
|}]

module M = struct type foo = #{x:int;y:int} end;;
[%%expect.type {|
module M : sig type foo = #{ x : int; y : int; } end
|}]
module N = struct type bar = #{x:int;y:int} end;;
[%%expect.type {|
module N : sig type bar = #{ x : int; y : int; } end
|}]
let r = #{ M.x = 3; N.y = 4; };; (* error: different definitions *)
[%%expect.error {|
File "_", line 1, characters 20-23:
Error: The unboxed record field N.y belongs to the type N.bar
       but is mixed here with fields of type M.foo
|}]
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value r.
|}]
[%%expect.type {|
|}]

module MN = struct include M include N end
module NM = struct include N include M end;;
[%%expect.type {|
module NM :
  sig
    type bar = N.bar = #{ x : int; y : int; }
    type foo = M.foo = #{ x : int; y : int; }
  end
|}]
let r = #{MN.x = 3; NM.y = 4};; (* error: type would change with order *)
[%%expect.warn {|
File "_", line 1, characters 8-29:
Warning 41 [ambiguous-name]: x belongs to several types: MN.bar MN.foo.
  The first one was selected. Please disambiguate if this is wrong.
File "_", line 1, characters 8-29:
Warning 41 [ambiguous-name]: y belongs to several types: NM.foo NM.bar.
  The first one was selected. Please disambiguate if this is wrong.
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value r.
|}]
[%%expect.error {|
File "_", line 1, characters 20-24:
Error: The unboxed record field NM.y belongs to the type NM.foo = M.foo
       but is mixed here with fields of type MN.bar = N.bar
|}]
[%%expect.type {|
|}]

(* Lpw25 *)

module M = struct
  type foo = #{ x: int; y: int }
  type bar = #{ x:int; y: int; z: int}
end;;
[%%expect.warn {|
File "_", line 1, characters 16-23:
Warning 69 [unused-field]: unboxed record field x is never read.
  (However, this field is used to build or mutate values.)
File "_", line 1, characters 24-30:
Warning 69 [unused-field]: unboxed record field y is never read.
  (However, this field is used to build or mutate values.)
File "_", line 2, characters 2-38:
Warning 34 [unused-type-declaration]: unused type bar.
File "_", line 2, characters 16-22:
Warning 69 [unused-field]: unused unboxed record field x.
File "_", line 2, characters 23-30:
Warning 69 [unused-field]: unused unboxed record field y.
File "_", line 2, characters 31-37:
Warning 69 [unused-field]: unused unboxed record field z.
|}]
[%%expect.type {|
module M :
  sig
    type foo = #{ x : int; y : int; }
    type bar = #{ x : int; y : int; z : int; }
  end
|}]
module F5 = struct
  open M
  let f r = ignore_product (r: foo); #{r with x = 2; z = 3}
end;;
[%%expect.warn {|
File "_", line 2, characters 46-47:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.error {|
File "_", line 2, characters 53-54:
Error: This unboxed record expression is expected to have type M.foo
       There is no unboxed record field z within type M.foo
|}]
[%%expect.type {|
|}]
module M = struct
  include M
  type other = #{ a: int; b: int }
end;;
[%%expect.warn {|
File "_", line 2, characters 18-25:
Warning 69 [unused-field]: unused unboxed record field a.
File "_", line 2, characters 26-32:
Warning 69 [unused-field]: unused unboxed record field b.
|}]
[%%expect.type {|
module M :
  sig
    type foo = M.foo = #{ x : int; y : int; }
    type bar = M.bar = #{ x : int; y : int; z : int; }
    type other = #{ a : int; b : int; }
  end
|}]
module F6 = struct
  open M
  let f r = ignore_product (r: foo); #{ r with x = 3; a = 4 }
end;;
[%%expect.warn {|
File "_", line 2, characters 47-48:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.error {|
File "_", line 2, characters 54-55:
Error: This unboxed record expression is expected to have type M.foo
       There is no unboxed record field a within type M.foo
|}]
[%%expect.type {|
|}]
module F7 = struct
  open M
  let r () = #{x=1; y=2}
  let r () : other = #{x=1; y=2}
end;;
[%%expect.warn {|
File "_", line 2, characters 15-16:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 2, characters 20-21:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value r.
File "_", line 3, characters 6-7:
Warning 32 [unused-value-declaration]: unused value r.
|}]
[%%expect.error {|
File "_", line 3, characters 23-24:
Error: This unboxed record expression is expected to have type M.other
       There is no unboxed record field x within type M.other
|}]
[%%expect.type {|
|}]

module A = struct type t = #{x: int} end
module B = struct type t = #{x: int} end;;
[%%expect.type {|
module B : sig type t = #{ x : int; } end
|}]
let f (r : B.t) = r.#A.x;; (* fail *)
[%%expect.error {|
File "_", line 1, characters 21-24:
Error: The unboxed record field A.x belongs to the unboxed record type A.t
       but a unboxed record field was expected belonging to the unboxed record type
         B.t
|}]
[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.type {|
|}]

(* Spellchecking *)

module F8 = struct
  type t = #{x:int; yyy:int}
  let a : t = #{x=1;yyz=2}
end;;
[%%expect.error {|
File "_", line 2, characters 20-23:
Error: This unboxed record expression is expected to have type t
       There is no unboxed record field yyz within type t
Hint:                      Did you mean yyy?
|}]
[%%expect.warn {|
File "_", line 1, characters 13-19:
Warning 69 [unused-field]: unboxed record field x is never read.
  (However, this field is used to build or mutate values.)
File "_", line 1, characters 20-27:
Warning 69 [unused-field]: unused unboxed record field yyy.
File "_", line 2, characters 6-7:
Warning 32 [unused-value-declaration]: unused value a.
|}]
[%%expect.type {|
|}]

(* PR#6004 *)

type t = A
type s = A

class f (_ : t) = object end;;
[%%expect.type {|
class f : t -> object  end
|}]
class g = f A
[%%expect.warn {|
File "_", line 1, characters 12-13:
Warning 42 [disambiguated-name]: this use of A relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 0-13:
Warning 34 [unused-type-declaration]: unused type g.
|}];; (* ok *)

class f (_ : 'a) (_ : 'a) = object end;;
[%%expect.type {|
class f : 'a -> 'a -> object  end
|}]
class g = f (A : t) A;; (* warn with -principal *)
[%%expect.warn {|
File "_", line 1, characters 13-14:
Warning 42 [disambiguated-name]: this use of A relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 20-21:
Warning 42 [disambiguated-name]: this use of A relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
|}]
[%%expect.type {|
class g : f
|}]


(* PR#5980 *)

module Shadow1 = struct
  type t = #{x: int}
  module M = struct
    type s = #{x: string}
  end
  open M  (* this open is unused, it isn't reported as shadowing 'x' *)
  let y : t = #{x = 0}
end;;
[%%expect.warn {|
File "_", line 6, characters 16-17:
Warning 42 [disambiguated-name]: this use of x relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 5, characters 2-8:
Warning 33 [unused-open]: unused open M.
|}]
[%%expect.type {|
module Shadow1 :
  sig
    type t = #{ x : int; }
    module M : sig type s = #{ x : string; } end
    val y : t
  end
|}]
module Shadow2 = struct
  type t = #{x: int}
  module M = struct
    type s = #{x: string}
  end
  open M  (* this open shadows label 'x' *)
  let y = #{x = ""}
end;;
[%%expect.warn {|
File "_", line 5, characters 2-8:
Warning 44 [open-shadow-identifier]: this open statement shadows the
  unboxed label identifier x (which is later used)
File "_", line 6, characters 10-19:
Warning 41 [ambiguous-name]: these field labels belong to several types:
    M.s t.
  The first one was selected. Please disambiguate if this is wrong.
|}]
[%%expect.type {|
module Shadow2 :
  sig
    type t = #{ x : int; }
    module M : sig type s = #{ x : string; } end
    val y : M.s
  end
|}]

(* PR#6235 *)

module P6235 = struct
  type t = #{ loc : string; }
  type v = #{ loc : string; x : int; }
  type u = [ `Key of t ]
  let f (u : u) = match u with `Key #{loc} -> loc
end;;
[%%expect.warn {|
File "_", line 4, characters 38-41:
Warning 42 [disambiguated-name]: this use of loc relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
|}]
[%%expect.type {|
module P6235 :
  sig
    type t = #{ loc : string; }
    type v = #{ loc : string; x : int; }
    type u = [ `Key of t ]
    val f : u -> string
  end
|}]

(* Remove interaction between branches *)

module P6235' = struct
  type t = #{ loc : string; }
  type v = #{ loc : string; x : int; }
  type u = [ `Key of t ]
  let f = function
    | (_ : u) when false -> ""
    |`Key #{loc} -> loc
end;;
[%%expect.warn {|
File "_", line 6, characters 12-15:
Warning 42 [disambiguated-name]: this use of loc relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
|}]
[%%expect.type {|
module P6235' :
  sig
    type t = #{ loc : string; }
    type v = #{ loc : string; x : int; }
    type u = [ `Key of t ]
    val f : u -> string
  end
|}]

(** no candidates after filtering;
    This caused a temporary trunk regression identified by Florian Angeletti
    while reviewing #9196
 *)
module M = struct
  type t = #{ x:int; y:int}
end
[%%expect.warn {|
File "_", line 1, characters 2-27:
Warning 34 [unused-type-declaration]: unused type t.
File "_", line 1, characters 14-20:
Warning 69 [unused-field]: unused unboxed record field x.
File "_", line 1, characters 21-26:
Warning 69 [unused-field]: unused unboxed record field y.
|}]
type u = #{ a:int }
let _ = ( #{ M.x=0 } : u );;
[%%expect.error {|
File "_", line 1, characters 13-16:
Error: The unboxed record field M.x belongs to the unboxed record type M.t
       but a unboxed record field was expected belonging to the unboxed record type
         u
|}]
[%%expect.type {|
|}]

(* PR#8747 *)
module M = struct type t = #{ x : int; y: char } end
let f (x : M.t) () = #{ x with y = 'a' }
[%%expect.warn {|
File "_", line 1, characters 31-32:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 21-40:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t contains
  fields that are not visible in the current scope: y.
  They will not be selected if the type becomes unknown.
|}]
let g (x : M.t) () = #(#{ x with y = 'a' }, [])
[%%expect.warn {|
File "_", line 1, characters 33-34:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 23-42:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t contains
  fields that are not visible in the current scope: y.
  They will not be selected if the type becomes unknown.
|}]
let h (x : M.t) () = #(#{ x with y = 'a' }, #(#{ x with y = 'b' }, []));;
[%%expect.warn {|
File "_", line 1, characters 33-34:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 23-42:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t contains
  fields that are not visible in the current scope: y.
  They will not be selected if the type becomes unknown.
File "_", line 1, characters 56-57:
Warning 42 [disambiguated-name]: this use of y relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 1, characters 46-65:
Warning 40 [name-out-of-scope]: this unboxed record of type M.t contains
  fields that are not visible in the current scope: y.
  They will not be selected if the type becomes unknown.
|}]
[%%expect.type {|
val h : ('a : any). M.t -> unit -> #(M.t * #(M.t * 'a list))
|}]
