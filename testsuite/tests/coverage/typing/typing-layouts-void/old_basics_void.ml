(* TEST
 flags = "-extension layouts_beta";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-void/old_basics_void.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* CR layouts v5: eliminate various restructions about how void is used from
   this file. *)
type t_void : void mod everything
[%%expect.type {|
type t_void : void mod everything
|}]

type void_rec = { v : t_void } [@@unboxed]
[%%expect.type {|
type void_rec = { v : t_void; } [@@unboxed]
|}]

external t_void : unit -> t_void = "%unbox_unit"
[%%expect.type {|
external t_void : unit -> t_void = "%unbox_unit"
|}]

let void_rec () = { v = t_void () }
[%%expect.type {|
val void_rec : unit -> void_rec
|}]

(**************************************************)
(* Test 1: Evaluation order of records with voids *)
type baz = { a1 : void_rec;
             a2 : void_rec;
             x : int;
             v : void_rec;
             z : int;
             b1 : void_rec;
             b2 : void_rec}
[%%expect.type {|
type baz = {
  a1 : void_rec;
  a2 : void_rec;
  x : int;
  v : void_rec;
  z : int;
  b1 : void_rec;
  b2 : void_rec;
}
|}]

let r = ref []
[%%expect.type {|
val r : int list ref
|}]

let cons_r x = r := x :: !r
[%%expect.type {|
val cons_r : int -> unit
|}]

let id1 {a1; a2; x; v; z; b1; b2} =
  {a1 = (cons_r 11; {v = ((cons_r 12; a1).v)});
   a2 = (cons_r 9; {v = ((cons_r 10; a2).v)});
   x = (cons_r 8; x);
   v = (cons_r 6; {v = ((cons_r 7; v).v)});
   z = (cons_r 5; z);
   b1 = (cons_r 3; {v = ((cons_r 4; b1).v)});
   b2 = (cons_r 1; {v = ((cons_r 2; b2).v)});
  }
[%%expect.type {|
val id1 : baz -> baz
|}]

let b' : baz = {
  a1 = void_rec ();
  a2 = void_rec ();
  x = 3;
  v = void_rec ();
  z = 42;
  b1 = void_rec ();
  b2 = void_rec ();
}
[%%expect.type {|
val b' : baz
|}]

let b' = id1 b'
[%%expect.type {|
val b' : baz
|}]

let _ = assert (List.for_all2 (=) !r [12;11;10;9;8;7;6;5;4;3;2;1])
[%%expect.type {|

|}]

(*************************************)
(* Test 4: Void to left of semicolon *)
let () = r := []
[%%expect.type {|

|}]

type void_holder = V of t_void [@immediate_all_void_constructor]
[%%expect.type {|
type void_holder = V of t_void [@immediate_all_void_constructor]
|}]
let vh : void_holder = V (t_void ())
[%%expect.type {|
val vh : void_holder
|}]

let [@warning "-10"] f4 (V v) =
  v;
  cons_r 1;
  (cons_r 2; { v = (cons_r 3; v) });
  cons_r 4;
  (cons_r 5; v);
  cons_r 6
[%%expect.type {|
val f4 : void_holder -> unit
|}]

let _ = f4 vh
[%%expect.type {|

|}]

let _ = assert (List.for_all2 (=) !r [6;5;4;3;2;1])
[%%expect.type {|

|}]
