(* TEST
 include stdlib_stable;
 include stdlib_upstream_compatible;
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* A block whose only field is an unboxed product stores the fields of that
   product directly, rather than a pointer to a separately allocated product.
   This is needed to maintain the boxing invariant. As an example, the types
   [{ p : #(int * int) }] and [{ x : int; y : int }] both have layout
   [(value & value) box]; these tests check that they are represented
   identically, and that operations on them work as expected. This test only
   runs in bytecode, as the native toplevel prints unboxed product fields as
   [<abstr>]. *)

open Stdlib_stable
[%%expect.error {|
Line 1, characters 5-18:
1 | open Stdlib_stable
         ^^^^^^^^^^^^^
Error: Unbound module "Stdlib_stable"
|}]
module Float_u = Stdlib_upstream_compatible.Float_u
[%%expect.error {|
Line 1, characters 17-43:
1 | module Float_u = Stdlib_upstream_compatible.Float_u
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Unbound module "Stdlib_upstream_compatible"
|}]

external[@layout_poly] get_ptr :
  'a ('b : any). #('a * ('a, 'b) idx_mut) -> 'b = "%unsafe_get_ptr"

external[@layout_poly] set_ptr :
  'a ('b : any). #('a * ('a, 'b) idx_mut) -> 'b -> unit = "%unsafe_set_ptr"

let size x = Obj.size (Obj.repr x)

type pair = #{ a : int; b : int }
[%%expect.type {|
type pair = #{ a : int; b : int; }
|}]

(* Records *)

type tup = { t : #(int * string) }

let r = { t = #(1, "one") }

let r_size = size r

let r_t =
  let #(i, s) = r.t in
  i, s
[%%expect.type {|
val r_t : int * string
|}]

type rp = { mutable p : pair }

(* The products are not literals, so their fields must be read out of them *)
let r = { p = Sys.opaque_identity #{ a = 1; b = 2 } }

let r_size = size r

let r_p =
  r.p <- Sys.opaque_identity #{ a = 3; b = 4 };
  r.p.#a, r.p.#b
[%%expect.type {|
val r_p : int * int
|}]

type nest = #{ inner : pair; c : int }

type rn = { mutable n : nest }

(* Only the outer product is flattened: [inner] is still boxed *)
let r = { n = #{ inner = Sys.opaque_identity #{ a = 1; b = 2 }; c = 3 } }

let r_size = size r

let r_n_initial = r.n.#inner.#a, r.n.#inner.#b, r.n.#c

let deepened =
  let i : (rn, pair) idx_mut = (.n.#inner) in
  Idx_mut.set r (.idx_mut(i).#b) 20;
  (* The field access is compiled to [Getfield]s, whereas the index is a
     runtime path followed in C; we check that they agree. *)
  r.n.#inner.#b, Idx_mut.get r (.idx_mut(i).#b)
[%%expect.error {|
Line 3, characters 2-9:
3 |   Idx_mut.set r (.idx_mut(i).#b) 20;
      ^^^^^^^
Error: Unbound module "Idx_mut"
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let i : (rn, pair) idx_mut = (.n.#inner) in
          ^
Warning 26 [unused-var]: unused variable "i".
|}]

let r_n =
  r.n <- #{ inner = #{ a = 4; b = 5 }; c = 6 };
  r.n.#inner.#a, r.n.#inner.#b, r.n.#c
[%%expect.type {|
val r_n : int * int * int
|}]

type mixed = #{ x : int; u : float# }

type rm = { mutable m : mixed }

let r = { m = #{ x = 1; u = #2.0 } }

let r_size = size r

let r_m_initial = r.m.#x, Float_u.to_float r.m.#u
[%%expect.error {|
Line 1, characters 26-33:
1 | let r_m_initial = r.m.#x, Float_u.to_float r.m.#u
                              ^^^^^^^
Error: Unbound module "Float_u"
Hint:    Did you mean "Float"?
|}]

let u_via_idx =
  Idx_mut.set r (.m.#u) #3.0;
  Float_u.to_float (Idx_mut.get r (.m.#u))
[%%expect.error {|
Line 2, characters 2-9:
2 |   Idx_mut.set r (.m.#u) #3.0;
      ^^^^^^^
Error: Unbound module "Idx_mut"
|}]

let r_m =
  r.m <- #{ x = 4; u = #5.0 };
  r.m.#x, Float_u.to_float r.m.#u
[%%expect.error {|
Line 3, characters 10-17:
3 |   r.m.#x, Float_u.to_float r.m.#u
              ^^^^^^^
Error: Unbound module "Float_u"
Hint:    Did you mean "Float"?
|}]

let m_via_idx =
  Idx_mut.set r (.m) #{ x = 6; u = #7.0 };
  let m = Idx_mut.get r (.m) in
  m.#x, Float_u.to_float m.#u
[%%expect.error {|
Line 2, characters 2-9:
2 |   Idx_mut.set r (.m) #{ x = 6; u = #7.0 };
      ^^^^^^^
Error: Unbound module "Idx_mut"
|}]
[%%expect.type {|
|}]

(* Void is not an unboxed product, so a block whose only field is void is not
   flattened: the void keeps its slot, like any other field in bytecode. *)

type ru = { mutable e : unit# }

let r = { e = #() }

let r_size = size r

let r_size_after_set =
  r.e <- #();
  let { e = #() } = r in
  size r
[%%expect.type {|
val r_size_after_set : int
|}]

(* A one-field unboxed record is represented like its field, so wrapping the
   product in any number of them does not change the layout. *)

type ('a : any) wrap = #{ w : 'a }

type rwp = { mutable wp : pair wrap wrap wrap }

let mk_wp a b = #{ w = #{ w = #{ w = #{ a; b } } } }

let read_wp r =
  let p = r.wp.#w.#w.#w in
  p.#a, p.#b

let r = { wp = Sys.opaque_identity (mk_wp 1 2) }

let r_size = size r

let r_initial = read_wp r

let r_after_set =
  r.wp <- mk_wp 3 4;
  read_wp r
[%%expect.type {|
val r_after_set : int * int
|}]

(* The wrappers add nothing to the path, so this index refers to the whole
   block *)
let whole () : (rwp, pair wrap wrap) idx_mut = (.wp.#w)

let after_idx_set =
  Idx_mut.set r (whole ()) (mk_wp 5 6).#w;
  read_wp r
[%%expect.error {|
Line 2, characters 2-9:
2 |   Idx_mut.set r (whole ()) (mk_wp 5 6).#w;
      ^^^^^^^
Error: Unbound module "Idx_mut"
|}]

let via_idx_get =
  let p = (Idx_mut.get r (whole ())).#w.#w in
  p.#a, p.#b
[%%expect.error {|
Line 2, characters 11-18:
2 |   let p = (Idx_mut.get r (whole ())).#w.#w in
               ^^^^^^^
Error: Unbound module "Idx_mut"
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let p = (Idx_mut.get r (whole ())).#w.#w in
          ^
Warning 26 [unused-var]: unused variable "p".
|}]

let after_inner_idx_set =
  Idx_mut.set r (.wp.#w.#w.#w.#a) 7;
  read_wp r
[%%expect.error {|
Line 2, characters 2-9:
2 |   Idx_mut.set r (.wp.#w.#w.#w.#a) 7;
      ^^^^^^^
Error: Unbound module "Idx_mut"
|}]

let after_deepened_idx_set =
  Idx_mut.set r (.idx_mut(whole ()).#w.#w.#b) 8;
  read_wp r
[%%expect.error {|
Line 2, characters 2-9:
2 |   Idx_mut.set r (.idx_mut(whole ()).#w.#w.#b) 8;
      ^^^^^^^
Error: Unbound module "Idx_mut"
|}]
[%%expect.type {|
|}]

(* Block indices to the whole product, whose runtime path is empty *)

let idx_whole_product =
  let r = { p = #{ a = 1; b = 2 } } in
  let i : (rp, pair) idx_mut = (.p) in
  let v = Idx_mut.get r i in
  Idx_mut.set r i #{ a = 3; b = 4 };
  let after_set = r.p.#a, r.p.#b in
  (* Deepening an index with an empty runtime path *)
  Idx_mut.set r (.idx_mut(i).#b) 40;
  let after_deepened_set = r.p.#b, Idx_mut.get r (.idx_mut(i).#b) in
  (* Pointers built from such an index *)
  let ptr = #(r, i) in
  set_ptr ptr #{ a = 5; b = 6 };
  let via_ptr = get_ptr ptr in
  (v.#a, v.#b), after_set, after_deepened_set, (via_ptr.#a, via_ptr.#b), r
[%%expect.error {|
Line 4, characters 10-17:
4 |   let v = Idx_mut.get r i in
              ^^^^^^^
Error: Unbound module "Idx_mut"
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let r = { p = #{ a = 1; b = 2 } } in
          ^
Warning 26 [unused-var]: unused variable "r".

Line 3, characters 6-7:
3 |   let i : (rp, pair) idx_mut = (.p) in
          ^
Warning 26 [unused-var]: unused variable "i".

Line 4, characters 6-7:
4 |   let v = Idx_mut.get r i in
          ^
Warning 26 [unused-var]: unused variable "v".
|}]
[%%expect.type {|
|}]

(* Regression test: deepening an index with an empty runtime path by adding
   nothing to the path, creating another empty index. Runtime must not allocate
   an empty block (observed by compacting). *)

let deepen_empty_by_empty =
  let r = { wp = mk_wp 1 2 } in
  let i : (rwp, pair wrap) idx_mut =
    (.idx_mut(Sys.opaque_identity (whole ())).#w)
  in
  Gc.compact ();
  Idx_mut.set r i (mk_wp 3 4).#w.#w;
  let p = (Idx_mut.get r i).#w in
  (p.#a, p.#b), read_wp r
[%%expect.error {|
Line 7, characters 2-9:
7 |   Idx_mut.set r i (mk_wp 3 4).#w.#w;
      ^^^^^^^
Error: Unbound module "Idx_mut"
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let r = { wp = mk_wp 1 2 } in
          ^
Warning 26 [unused-var]: unused variable "r".

Line 3, characters 6-7:
3 |   let i : (rwp, pair wrap) idx_mut =
          ^
Warning 26 [unused-var]: unused variable "i".
|}]
[%%expect.type {|
|}]

(* Constructors *)

type v =
  | Const
  | A of #(int * string)
  | B of { f : pair }
  | C of #(int * float#)
  | D of { mutable g : pair }

let a = Sys.opaque_identity (A #(1, "one"))

let b = Sys.opaque_identity (B { f = #{ a = 2; b = 3 } })

let c = Sys.opaque_identity (C #(4, #5.0))

let d = Sys.opaque_identity (D { g = #{ a = 6; b = 7 } })

let sizes = List.map size [a; b; c; d]
[%%expect.type {|
val sizes : int list
|}]

let args =
  ( (match a with A #(i, s) -> i, s | _ -> assert false),
    (match b with B { f = #{ a; b } } -> a, b | _ -> assert false),
    (match c with C #(i, f) -> i, Float_u.to_float f | _ -> assert false),
    match d with D { g = #{ a; b } } -> a, b | _ -> assert false )
[%%expect.error {|
Line 4, characters 34-41:
4 |     (match c with C #(i, f) -> i, Float_u.to_float f | _ -> assert false),
                                      ^^^^^^^
Error: Unbound module "Float_u"
Hint:    Did you mean "Float"?
|}]

let d_after_set =
  match d with
  | D r ->
    r.g <- #{ a = 8; b = 9 };
    (r.g.#a, r.g.#b), d
  | _ -> assert false
[%%expect.type {|
val d_after_set : (int * int) * v
|}]

type vw = W of #(int * string) wrap wrap

let w = Sys.opaque_identity (W #{ w = #{ w = #(7, "seven") } })

let w_size = size w

let w_arg = match w with W #{ w = #{ w = #(i, s) } } -> i, s
[%%expect.type {|
val w_arg : int * string
|}]

(* Recursive definitions, whose sizes are computed by [Value_rec_compiler] *)

type self = { s : self_inner }

and self_inner = #{ me : self; k : int }

type self_mixed = { sm : self_mixed_inner }

and self_mixed_inner = #{ me_m : self_mixed; f : float# }

type cyc = Cyc of #(cyc * int)

let x =
  let rec x = { s = #{ me = x; k = 1 } } in
  x

let x_props = size x, x.s.#me == x, x.s.#k

let y =
  let rec y = { sm = #{ me_m = y; f = #2.0 } } in
  y

let y_props = size y, y.sm.#me_m == y, Float_u.to_float y.sm.#f
[%%expect.error {|
Line 1, characters 39-46:
1 | let y_props = size y, y.sm.#me_m == y, Float_u.to_float y.sm.#f
                                           ^^^^^^^
Error: Unbound module "Float_u"
Hint:    Did you mean "Float"?
|}]

let z =
  let rec z = Cyc #(z, 3) in
  z

let z_props = size z, match z with Cyc #(z', i) -> z' == z, i
[%%expect.type {|
val z_props : int * (bool * int)
|}]

(* Modules whose only binding is an unboxed product *)

module type S = sig
  val pair : #(int * string)
end

module M : S = struct
  let pair = #(1, "m")
end

module F (X : S) = struct
  let first () =
    let #(i, _) = X.pair in
    i
end

(* Packing a module gives access to its block, to check its size *)
let m_size = size (module M : S)

let m_pair =
  let #(i, s) = M.pair in
  i, s

let fresh =
  (module struct
    let pair = Sys.opaque_identity #(2, "fresh")
  end : S)

let fresh_size = size fresh

let functor_result =
  let module Fresh = F ((val fresh : S)) in
  Fresh.first ()
[%%expect.type {|
val functor_result : int
|}]
