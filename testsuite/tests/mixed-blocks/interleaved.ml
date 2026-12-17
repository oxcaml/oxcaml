(* TEST
 include stdlib_upstream_compatible;
 flambda2;
 {
   native;
 }{
   bytecode;
 }
*)

(* Mixed blocks whose values and non-values are interleaved: the fields
   of a mixed block are laid out in declaration order. Each shape is
   built, pushed through the garbage collector, and read back. *)

module Float_u = Stdlib_upstream_compatible.Float_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Int32_u = Stdlib_upstream_compatible.Int32_u

external[@layout_poly] get_idx :
  'a ('b : any). 'a -> ('a, 'b) idx_imm -> 'b = "%get_idx_imm"

let fu i = Float_u.of_float (float i)
let s i = string_of_int i
let collect () = Gc.minor (); Gc.full_major (); Gc.compact ()

(* A short record: its scan mask is in its header. *)

type short =
  { a : float#; b : string; c : int64_u; d : string; e : int32_u; f : int list }

let mk_short i =
  { a = fu i; b = s i; c = Int64_u.of_int i; d = s (i + 1);
    e = Int32_u.of_int i; f = [i; i + 1] }

let chk_short i (r @ local) =
  assert (Float_u.to_float r.a = float i);
  assert (r.b = s i);
  assert (Int64_u.to_int r.c = i);
  assert (r.d = s (i + 1));
  assert (Int32_u.to_int r.e = i);
  assert (r.f = [i; i + 1])

(* A record longer than the header's scan mask, which still describes
   it: the mask's last two bits repeat. *)

type pair = #(string * float#)
type tiled =
  { p0 : pair; p1 : pair; p2 : pair; p3 : pair; p4 : pair; p5 : pair;
    p6 : pair; p7 : pair; p8 : pair; p9 : pair; mutable last : string }

let mk_tiled i =
  let p k = #(s (i + k), fu (i + k)) in
  { p0 = p 0; p1 = p 1; p2 = p 2; p3 = p 3; p4 = p 4; p5 = p 5; p6 = p 6;
    p7 = p 7; p8 = p 8; p9 = p 9; last = s i }

let chk_tiled i r =
  let chk k #(str, flt) =
    assert (str = s (i + k));
    assert (Float_u.to_float flt = float (i + k))
  in
  chk 0 r.p0; chk 1 r.p1; chk 2 r.p2; chk 3 r.p3; chk 4 r.p4; chk 5 r.p5;
  chk 6 r.p6; chk 7 r.p7; chk 8 r.p8; chk 9 r.p9;
  assert (String.length r.last > 0)

(* A record which the header can't describe, so it has a layout word,
   which is a scan word: no repeat of the mask's last bits gives sixteen
   values and then a non-value. *)

type v4 = #(string * string * string * string)
type v16 = #(v4 * v4 * v4 * v4)
type long =
  { l0 : pair; l1 : pair; l2 : pair; l3 : pair; l4 : pair; l5 : pair;
    l6 : pair; l7 : pair; vs : v16; lz : float#; mutable llast : string }

let mk_v16 i =
  let v = s i in
  let v4 = #(v, v, v, v) in
  #(v4, v4, v4, v4)

let chk_v16 i (#(#(first, _, _, _), _, _, #(_, _, _, last)) : v16) =
  assert (first = s i && last = s i)

let mk_long i =
  let p k = #(s (i + k), fu (i + k)) in
  { l0 = p 0; l1 = p 1; l2 = p 2; l3 = p 3; l4 = p 4; l5 = p 5; l6 = p 6;
    l7 = p 7; vs = mk_v16 i; lz = fu i; llast = s i }

let chk_long i r =
  let chk k #(str, flt) =
    assert (str = s (i + k));
    assert (Float_u.to_float flt = float (i + k))
  in
  chk 0 r.l0; chk 1 r.l1; chk 2 r.l2; chk 3 r.l3; chk 4 r.l4; chk 5 r.l5;
  chk 6 r.l6; chk 7 r.l7; chk_v16 i r.vs;
  assert (Float_u.to_float r.lz = float i);
  assert (String.length r.llast > 0)

(* Records too big for the minor heap: with a repeat in the header ... *)

type p4 = #(pair * pair * pair * pair)
type p16 = #(p4 * p4 * p4 * p4)
type p64 = #(p16 * p16 * p16 * p16)
type huge = { h0 : p64; h1 : p64; h2 : p64; tail : string }

let mk_huge i =
  let p = #(s i, fu i) in
  let p4 = #(p, p, p, p) in
  let p16 = #(p4, p4, p4, p4) in
  let p64 = #(p16, p16, p16, p16) in
  { h0 = p64; h1 = p64; h2 = p64; tail = s i }

let chk_huge i r =
  let chk #(str, flt) =
    assert (str = s i);
    assert (Float_u.to_float flt = float i)
  in
  let #(#(#(first, _, _, _), _, _, _), _, _, _) = r.h0 in
  let #(_, _, _, #(_, _, _, #(_, _, _, last))) = r.h2 in
  chk first; chk last;
  assert (r.tail = s i)

(* ... with a layout block ... *)

type huge_long = { g0 : p64; gvs : v16; gz : float#; g1 : p64 }

let mk_huge_long i =
  let p = #(s i, fu i) in
  let p4 = #(p, p, p, p) in
  let p16 = #(p4, p4, p4, p4) in
  let p64 = #(p16, p16, p16, p16) in
  { g0 = p64; gvs = mk_v16 i; gz = fu i; g1 = p64 }

let chk_huge_long i r =
  let chk #(str, flt) =
    assert (str = s i);
    assert (Float_u.to_float flt = float i)
  in
  let #(#(#(first, _, _, _), _, _, _), _, _, _) = r.g0 in
  let #(_, _, _, #(_, _, _, #(_, _, _, last))) = r.g1 in
  chk first; chk last; chk_v16 i r.gvs;
  assert (Float_u.to_float r.gz = float i)

(* ... and with a uniform tail. *)

type v64 = #(v16 * v16 * v16 * v16)
type v256 = #(v64 * v64 * v64 * v64)
type huge_inline = { x : float#; str : string; y : int64_u; rest : v256 }

let mk_huge_inline i =
  let v = s i in
  let v4 = #(v, v, v, v) in
  let v16 = #(v4, v4, v4, v4) in
  let v64 = #(v16, v16, v16, v16) in
  { x = fu i; str = s i; y = Int64_u.of_int i;
    rest = #(v64, v64, v64, v64) }

let chk_huge_inline i r =
  assert (Float_u.to_float r.x = float i && r.str = s i);
  assert (Int64_u.to_int r.y = i);
  let #(#(#(#(first, _, _, _), _, _, _), _, _, _), _, _, _) = r.rest in
  let #(_, _, _, #(_, _, _, #(_, _, _, #(_, _, _, last)))) = r.rest in
  assert (first = s i && last = s i)

let () =
  let n = 2000 in
  let shorts = Array.init n mk_short in
  let tileds = Array.init n mk_tiled in
  let longs = Array.init n mk_long in
  let huges = Array.init 50 mk_huge in
  let huge_longs = Array.init 50 mk_huge_long in
  let huge_inlines = Array.init 50 mk_huge_inline in
  for round = 1 to 3 do
    collect ();
    Array.iteri (fun i r -> chk_short i r) shorts;
    Array.iteri chk_tiled tileds;
    Array.iteri chk_long longs;
    Array.iteri chk_huge huges;
    Array.iteri chk_huge_long huge_longs;
    Array.iteri chk_huge_inline huge_inlines;
    let str i = String.make (1 + ((i + round) mod 5)) 'x' in
    Array.iteri (fun i r -> r.last <- str i) tileds;
    Array.iteri (fun i r -> r.llast <- str i) longs
  done;
  print_endline "heap: ok"

(* On the stack. *)

let[@inline never] local_short i =
  let r =
    stack_
      { a = fu i; b = s i; c = Int64_u.of_int i; d = s (i + 1);
        e = Int32_u.of_int i; f = [i; i + 1] }
  in
  collect ();
  chk_short i r;
  ()

let () =
  local_short 7;
  print_endline "stack: ok"

(* Static. *)

let static_short =
  { a = #1.0; b = "b"; c = #2L; d = "d"; e = #3l; f = [4; 5] }

let () =
  collect ();
  let r = Sys.opaque_identity static_short in
  assert (Float_u.to_float r.a = 1.0 && r.b = "b" && Int64_u.to_int r.c = 2);
  assert (r.d = "d" && Int32_u.to_int r.e = 3 && r.f = [4; 5]);
  print_endline "static: ok"

(* Recursive values, whose blocks are allocated before they are filled. *)

type node = { w : float#; next : node; k : int64_u; name : string }

let rec n1 = { w = (Gc.full_major (); #1.0); next = n2; k = #2L; name = s 1 }
and n2 = { w = #3.0; next = n1; k = #4L; name = s 2 }

type tiled_node =
  { t0 : pair; t1 : pair; t2 : pair; t3 : pair; t4 : pair; t5 : pair;
    t6 : pair; t7 : pair; t8 : pair; tself : tiled_node; tz : float# }

let rec tn =
  let p = #((Gc.full_major (); s 5), #5.0) in
  { t0 = p; t1 = p; t2 = p; t3 = p; t4 = p; t5 = p; t6 = p; t7 = p; t8 = p;
    tself = tn; tz = #6.0 }

type long_node = { q0 : pair; qs : v16; self : long_node; z : float# }

let rec ln =
  { q0 = #((Gc.full_major (); s 3), #3.0); qs = mk_v16 3; self = ln;
    z = #4.0 }

let () =
  collect ();
  assert (Float_u.to_float n1.w = 1.0 && n1.next == n2 && n1.name = "1");
  assert (Int64_u.to_int n1.k = 2 && Int64_u.to_int n2.k = 4);
  assert (Float_u.to_float n2.w = 3.0 && n2.next == n1 && n2.name = "2");
  let #(str, flt) = tn.t8 in
  assert (str = "5" && Float_u.to_float flt = 5.0);
  assert (tn.tself == tn && Float_u.to_float tn.tz = 6.0);
  let #(str, flt) = ln.q0 in
  assert (str = "3" && Float_u.to_float flt = 3.0);
  chk_v16 3 ln.qs;
  assert (ln.self == ln && Float_u.to_float ln.z = 4.0);
  print_endline "recursive: ok"

(* Tail calls modulo constructor, into a field after non-values, with
   and without a layout word. *)

type tmc_short = Nil | Cons of { x : float#; hd : string; tl : tmc_short }

let[@tail_mod_cons] rec build_short n =
  if n = 0 then Nil
  else Cons { x = fu n; hd = s n; tl = build_short (n - 1) }

let rec chk_tmc_short n = function
  | Nil -> assert (n = 0)
  | Cons { x; hd; tl } ->
    assert (Float_u.to_float x = float n && hd = s n);
    chk_tmc_short (n - 1) tl

type tmc_long =
  | Lnil
  | Lcons of { r0 : pair; rs : v16; ltl : tmc_long; y : float# }

let[@tail_mod_cons] rec build_long n =
  if n = 0 then Lnil
  else
    Lcons
      { r0 = #(s n, fu n); rs = mk_v16 n; ltl = build_long (n - 1); y = fu n }

let rec chk_tmc_long n = function
  | Lnil -> assert (n = 0)
  | Lcons { r0 = #(str0, flt0); rs; ltl; y } ->
    assert (str0 = s n && Float_u.to_float flt0 = float n);
    chk_v16 n rs;
    assert (Float_u.to_float y = float n);
    chk_tmc_long (n - 1) ltl

let () =
  let short = build_short 1000 in
  let long = build_long 1000 in
  collect ();
  chk_tmc_short 1000 short;
  chk_tmc_long 1000 long;
  print_endline "tmc: ok"

(* Block indices: to a value after non-values, to a product of both,
   and into that product, with and without a layout word. *)

type vf = #{ v : string; fl : float# }
type idx_long = { j8 : pair; js : v16; vf : vf; jz : string }

let () =
  let r = mk_short 5 in
  assert (get_idx r (.d) = s 6);
  assert (Int64_u.to_int (get_idx r (.c)) = 5);
  let l =
    { j8 = #(s 1, fu 1); js = mk_v16 4; vf = #{ v = s 2; fl = fu 2 };
      jz = s 3 }
  in
  collect ();
  let #(str, flt) = get_idx l (.j8) in
  assert (str = s 1 && Float_u.to_float flt = 1.0);
  let #{ v; fl } = get_idx l (.vf) in
  assert (v = s 2 && Float_u.to_float fl = 2.0);
  assert (get_idx l (.vf.#v) = s 2);
  assert (Float_u.to_float (get_idx l (.vf.#fl)) = 2.0);
  chk_v16 4 (get_idx l (.js));
  assert (get_idx l (.jz) = s 3);
  print_endline "indices: ok"
