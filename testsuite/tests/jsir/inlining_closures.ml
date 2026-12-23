(* TEST
 include stdlib_upstream_compatible;
 flags = "-w -55";
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   ocamlopt_flags = "-O3";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -link-jsir";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -inline 2000 -flambda2-inline-max-depth 5 \
     -flambda2-reaper";
   jsir-wasm;
 }
*)

(* Test sets of closures created by inlining: many function and value slots,
   nested captures, self-returning closures, unboxed and local values, and
   sets with dead function slots. *)

let[@inline never] opaque x = Sys.opaque_identity x

(* Large set of functions with 1 to 9 parameters and shared value slots:
   direct-only, escaping, and never-called functions. *)
let[@inline always] make_set a b c =
  let rec f0 () = a + f1 1
  and f1 x = if x > 100 then x else x + b + f2 x x
  and f2 x y = if x > 50 then y else f3 x y c
  and f3 x y z = x + y + z + f4 1 2 3 4
  and f4 x y z t = x + y + z + t + f5 1 2 3 4 5
  and f5 x y z t u = x + y + z + t + u + a + b + c
  and f6 x y z t u v = f5 x y z t u + v + f0 ()
  and f7 x y z t u v w = f6 x y z t u v + w
  and f8 x y z t u v w s = f7 x y z t u v w + s
  and f9 x y z t u v w s r = f8 x y z t u v w s + r
  and _never_called x = f9 x x x x x x x x x in
  f0, f1, f2, f5, f9

let () =
  let f0, f1, f2, f5, f9 = make_set 1 2 3 in
  let g0, g1, g2, g5, g9 = make_set (opaque 10) (opaque 20) (opaque 30) in
  Printf.printf "set: %d %d %d %d %d\n" (f0 ()) (f1 5) (f2 1 2)
    (f5 1 2 3 4 5)
    (f9 1 2 3 4 5 6 7 8 9);
  Printf.printf "set: %d %d %d %d %d\n" (g0 ()) (g1 5) (g2 1 2)
    (g5 1 2 3 4 5)
    (g9 1 2 3 4 5 6 7 8 9);
  (* Indirect and partial calls of closures from the same set. *)
  let l = [f1; g1; opaque f1; f2 1; g5 1 2 3 4] in
  Printf.printf "indirect: %s\n"
    (String.concat "," (List.map (fun f -> string_of_int (f 7)) l));
  let p = (opaque f9) 1 2 3 in
  let q = p 4 5 6 in
  Printf.printf "partial: %d %d\n" (q 7 8 9) (p 1 1 1 1 1 1)

(* Closures capturing closures from both their own set and enclosing sets. *)
let[@inline always] capture_chain k =
  let[@inline never] f x = x + k in
  let[@inline never] g x = f (x * 2) in
  let rec h x = if x > 1000 then x else i (g x)
  and i x = h (f x) in
  let[@inline never] j x = h x + g x + f x in
  f, g, h, i, j

let () =
  let f, g, h, i, j = capture_chain 3 in
  let f', g', h', i', j' = capture_chain (opaque 4) in
  Printf.printf "capture: %d %d %d %d %d\n" (f 1) (g 1) (h 1) (i 1) (j 1);
  Printf.printf "capture: %d %d %d %d %d\n" (f' 1) (g' 1) (h' 1) (i' 1) (j' 1)

(* Mutually recursive closures returning sibling closures from their own
   set. *)
type fn = Fn of (int -> fn) | Stop of int

let[@inline always] self_returning base =
  let rec a n = if n = 0 then Stop base else Fn b
  and b n = if n = 0 then Fn a else Fn c
  and c n = Stop (n + base) in
  a

let[@inline never] run f l =
  let rec go f = function
    | [] -> -1
    | x :: l -> ( match f x with Stop n -> n | Fn f -> go f l)
  in
  go f l

let () =
  Printf.printf "self: %d %d %d %d\n"
    (run (self_returning 10) [0])
    (run (self_returning 20) [1; 1; 5])
    (run (self_returning (opaque 30)) [1; 0; 0])
    (run (self_returning (opaque 40)) [1; 0; 1; 1; 2])

(* Capturing boxed numbers, [char], and [string] in a multi-function set. *)
let[@inline always] unboxed_slots (f : float) (i : int64) (j : int32)
    (n : nativeint) (c : char) (s : string) =
  let rec get_f () = f +. 1.
  and get_i () = Int64.add i 1L
  and get_j () = Int32.add j 1l
  and get_n () = Nativeint.add n 1n
  and all () =
    Printf.sprintf "%.1f %Ld %ld %nd %c %s" (get_f ()) (get_i ()) (get_j ())
      (get_n ()) c s
  in
  all, get_f, get_i

let () =
  let all, get_f, get_i = unboxed_slots 1.5 2L 3l 4n 'x' "s" in
  let all', get_f', get_i' =
    unboxed_slots (opaque 2.5) (opaque 3L) (opaque 4l) (opaque 5n) (opaque 'y')
      (opaque "t")
  in
  Printf.printf "unboxed slots: %s %.1f %Ld\n" (all ()) (get_f ()) (get_i ());
  Printf.printf "unboxed slots: %s %.1f %Ld\n" (all' ()) (get_f' ())
    (get_i' ())

(* Unboxed scalar types ([float#], [int64_u], [int32_u]) in value slots and
   parameters. *)
module F = Stdlib_upstream_compatible.Float_u
module I64 = Stdlib_upstream_compatible.Int64_u
module I32 = Stdlib_upstream_compatible.Int32_u

let[@inline always] unboxed_closure (x : float#) (y : int64_u) (z : int32_u) =
  let[@inline never] f (a : float#) = F.add x a in
  let[@inline never] g (a : int64_u) = I64.add y a in
  let[@inline never] h (a : int32_u) = I32.add z a in
  let[@inline never] all () =
    F.to_float (f #1.0)
    +. Int64.to_float (I64.to_int64 (g #1L))
    +. Int32.to_float (I32.to_int32 (h #1l))
  in
  f, g, h, all

let () =
  let f, g, h, all = unboxed_closure #1.5 #2L #3l in
  let f', g', h', all' =
    unboxed_closure
      (F.of_float (opaque 2.5))
      (I64.of_int64 (opaque 3L))
      (I32.of_int32 (opaque 4l))
  in
  Printf.printf "unboxed closure: %.1f %Ld %ld %.1f\n"
    (F.to_float (f #0.5))
    (I64.to_int64 (g #10L))
    (I32.to_int32 (h #20l))
    (all ());
  Printf.printf "unboxed closure: %.1f %Ld %ld %.1f\n"
    (F.to_float (f' #0.5))
    (I64.to_int64 (g' #10L))
    (I32.to_int32 (h' #20l))
    (all' ())

(* Unboxed products as captured value slots, parameters, and results. *)
let[@inline always] product_closure (p : #(int * float# * string)) =
  let[@inline never] f (q : #(int * float#)) : #(int * float# * string) =
    let #(a, b, s) = p in
    let #(c, d) = q in
    #(a + c, F.add b d, s ^ "!")
  in
  f

let () =
  let f = product_closure #(1, #2.0, "a") in
  let g = product_closure #(opaque 2, F.of_float (opaque 3.0), opaque "b") in
  let #(a, b, s) = f #(10, #20.0) in
  let #(c, d, t) = g #(opaque 10, #20.0) in
  let #(e, ff, u) = (opaque g) #(100, #200.0) in
  Printf.printf "products: %d %.1f %s %d %.1f %s %d %.1f %s\n" a (F.to_float b)
    s c (F.to_float d) t e (F.to_float ff) u

(* Local closures and closures capturing stack-allocated values. *)
let[@inline always] with_local (x : int) (f : (int -> int) @ local -> 'a) =
  let (g @ local) y = x + y in
  let r = f g in
  r

let[@inline never] apply_local (f : (int -> int) @ local) x = f x + f (x + 1)

let[@inline always] local_pair a b =
  let p = stack_ (a, b) in
  let (f @ local) () =
    let x, y = p in
    x + y
  in
  f () + f ()

let () =
  Printf.printf "local: %d %d %d %d\n"
    (with_local 1 (fun g -> g 2 + g 3))
    (with_local (opaque 10) (fun g -> apply_local g 5))
    (local_pair 1 2)
    (local_pair (opaque 3) (opaque 4))

(* Unrolled local recursive function capturing a parameter. *)
let[@inline never] local_rec n k =
  let rec go i acc = if i = 0 then acc else go (i - 1) (acc + (k * i)) in
  (go [@unrolled 2]) n 0

let () = Printf.printf "local rec: %d %d\n" (local_rec 10 2) (local_rec 0 2)

let[@inline always] many_slots a b c d e f g h i j k l m n o p =
  let[@inline never] sum () =
    a + b + c + d + e + f + g + h + i + j + k + l + m + n + o + p
  in
  let[@inline never] alt x = if x then a + c + e + g else b + d + f + h in
  sum, alt

let () =
  let sum, alt = many_slots 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 in
  let o = opaque in
  let sum', alt' =
    many_slots (o 1) (o 2) (o 3) (o 4) (o 5) (o 6) (o 7) (o 8) (o 9) (o 10)
      (o 11) (o 12) (o 13) (o 14) (o 15) (o 16)
  in
  Printf.printf "many slots: %d %d %d %d %d %d\n" (sum ()) (alt true)
    (alt false) (sum' ()) (alt' true) (alt' false)

(* Set where inlining eliminates one function slot and another is never
   called. *)
let[@inline always] partially_used x =
  let rec used y = if y = 0 then x else unused_after_inlining (y - 1)
  and unused_after_inlining y = used y
  and dead (_ : int) : int = assert false in
  let (_ : int -> int) = Sys.opaque_identity dead in
  used

let () =
  Printf.printf "partially used: %d %d\n" ((partially_used 3) 4)
    ((partially_used (opaque 5)) 0)
