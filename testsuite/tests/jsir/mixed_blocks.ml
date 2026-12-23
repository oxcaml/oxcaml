(* TEST
 modules = "mixed_blocks_a.ml";
 include stdlib_stable;
 include stdlib_upstream_compatible;
 flambda2;
 {
   native;
 }{
   flags = "-O3";
   native;
 }{
   jsir;
 }{
   flags = "-O3";
   jsir;
 }
*)

(* wasm_of_ocaml represents a mixed block as a struct whose flat fields are
   unboxed. This checks that mixed blocks behave as in native code. *)

module Float_u = Stdlib_upstream_compatible.Float_u
module Int32_u = Stdlib_upstream_compatible.Int32_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Nativeint_u = Stdlib_upstream_compatible.Nativeint_u
module Float32_u = Stdlib_stable.Float32_u
module Int8_u = Stdlib_stable.Int8_u
module Int16_u = Stdlib_stable.Int16_u
module Int_u = Stdlib_stable.Int_u
module Idx_mut = Stdlib_stable.Idx_mut
module Idx_atomic = Stdlib_stable.Idx_atomic
module A = Mixed_blocks_a

let opaque = Sys.opaque_identity

(* Every kind of field *)

type all =
  { mutable s : string;
    mutable i : int;
    mutable f : float#;
    mutable f32 : float32_u;
    mutable i32 : int32_u;
    mutable i64 : int64_u;
    mutable n : nativeint_u;
    mutable i8 : int8#;
    mutable i16 : int16#;
    mutable u : int#
  }

let print_all name { s; i; f; f32; i32; i64; n; i8; i16; u } =
  Printf.printf "%s: %s %d %g %g %ld %Ld %nd %d %d %d\n" name s i
    (Float_u.to_float f)
    (Float_u.to_float (Float32_u.to_float f32))
    (Int32_u.to_int32 i32) (Int64_u.to_int64 i64)
    (Nativeint_u.to_nativeint n)
    (Int8_u.to_int i8) (Int16_u.to_int i16) (Int_u.to_int u)

let static_all =
  { s = "static";
    i = 1;
    f = #2.5;
    f32 = #3.5s;
    i32 = #4l;
    i64 = #5_000_000_000L;
    n = #6n;
    i8 = #7s;
    i16 = #8S;
    u = #9m
  }

let[@inline never] make_all s k =
  { s;
    i = k;
    f = Float_u.of_float (float_of_int k +. 0.25);
    f32 = Float32_u.of_int (k + 1);
    i32 = Int32_u.of_int (k + 2);
    i64 = Int64_u.of_int (k + 3);
    n = Nativeint_u.of_int (k + 4);
    i8 = Int8_u.of_int (k + 5);
    i16 = Int16_u.of_int (k + 6);
    u = Int_u.of_int (k + 7)
  }

let[@inline never] update_all t =
  t.s <- t.s ^ "!";
  t.i <- t.i * 2;
  t.f <- Float_u.mul t.f #2.;
  t.f32 <- Float32_u.add t.f32 #1.s;
  t.i32 <- Int32_u.neg t.i32;
  t.i64 <- Int64_u.shift_left t.i64 40;
  t.n <- Nativeint_u.sub t.n #100n;
  t.i8 <- Int8_u.of_int (Int8_u.to_int t.i8 + 120);
  t.i16 <- Int16_u.of_int (Int16_u.to_int t.i16 + 32760);
  t.u <- Int_u.of_int (Int_u.to_int t.u - 1000)

let () =
  print_all "static" static_all;
  let t = make_all "dynamic" (opaque 10) in
  print_all "dynamic" t;
  update_all t;
  print_all "updated" t;
  update_all static_all;
  print_all "static updated" static_all;
  let copy = { t with s = "copy"; i64 = #1L } in
  t.i <- 0;
  print_all "copy" copy;
  print_all "original" t

(* Constructors *)

type shape =
  | Empty
  | Point of { mutable x : float#; mutable y : float# }
  | Named of string * float# * int32_u
  | Boxed of float * int
  | Other

let print_shape = function
  | Empty -> print_endline "Empty"
  | Point { x; y } ->
    Printf.printf "Point %g %g\n" (Float_u.to_float x) (Float_u.to_float y)
  | Named (s, f, i) ->
    Printf.printf "Named %s %g %ld\n" s (Float_u.to_float f)
      (Int32_u.to_int32 i)
  | Boxed (f, i) -> Printf.printf "Boxed %g %d\n" f i
  | Other -> print_endline "Other"

let static_point = Point { x = #1.; y = #2. }

let () =
  let shapes =
    [ Empty;
      static_point;
      Point { x = Float_u.of_float (opaque 3.); y = #4. };
      Named (opaque "n", #5., #6l);
      Boxed (7., 8);
      Other ]
  in
  List.iter print_shape shapes;
  List.iter
    (function Point p -> p.x <- Float_u.add p.x p.y | _ -> ())
    shapes;
  List.iter print_shape shapes

(* Mixed tuples *)

let[@inline never] swap ((a, b, c) : string * float# * int64_u) = c, b, a

let () =
  let c, b, a = swap (opaque "tuple", #1.5, #2L) in
  Printf.printf "%s %g %Ld\n" a (Float_u.to_float b) (Int64_u.to_int64 c)

(* Mixed blocks as values: polymorphic functions, containers, closures,
   physical equality *)

type pair = { label : string; mutable value : float# }

let[@inline never] id x = x

let () =
  let p = { label = opaque "p"; value = #1. } in
  let q = { label = "p"; value = #1. } in
  let table = Hashtbl.create 3 in
  Hashtbl.add table "p" p;
  let array = Array.make 3 q in
  array.(1) <- p;
  let r = ref (Some (id p)) in
  let get () = match !r with Some p -> p | None -> assert false in
  (get ()).value <- #2.;
  Printf.printf "%g %g %g %b %b %b\n"
    (Float_u.to_float (Hashtbl.find table "p").value)
    (Float_u.to_float array.(1).value)
    (Float_u.to_float array.(2).value)
    (p == get ())
    (p == q)
    (array.(0) == array.(2));
  let forced = Lazy.force (lazy (id p)) in
  let from_val = Lazy.force (Lazy.from_val p) in
  Printf.printf "%b %b\n" (forced == p) (from_val == p)

(* Recursive definitions *)

type node = { weight : float#; mutable visits : int64_u; next : node }

let rec first = { weight = #1.; visits = #0L; next = second }
and second = { weight = #2.; visits = #0L; next = first }

let[@inline never] cycle weight =
  let rec a = { weight; visits = #0L; next = b }
  and b = { weight = Float_u.add weight #1.; visits = #0L; next = c }
  and c = { weight = Float_u.add weight #2.; visits = #0L; next = a } in
  a

let[@inline never] walk node n =
  let node = ref node in
  let total = ref 0. in
  for _ = 1 to n do
    let current = !node in
    current.visits <- Int64_u.add current.visits #1L;
    total := !total +. Float_u.to_float current.weight;
    node := current.next
  done;
  !total

let () =
  let total = walk first 5 in
  Printf.printf "%g %Ld %Ld %b\n" total
    (Int64_u.to_int64 first.visits)
    (Int64_u.to_int64 second.visits)
    (first.next.next == first);
  let a = cycle (Float_u.of_float (opaque 10.)) in
  let total = walk a 7 in
  Printf.printf "%g %Ld %Ld %b %b\n" total
    (Int64_u.to_int64 a.visits)
    (Int64_u.to_int64 a.next.next.visits)
    (a.next.next.next == a)
    (a.next == a);
  let copy = { a with visits = #100L } in
  Printf.printf "%g %Ld %b %d\n" (Float_u.to_float copy.weight)
    (Int64_u.to_int64 copy.visits)
    (copy.next == a.next)
    (Obj.size (Obj.repr a))

(* Atomic fields *)

type counter =
  { mutable hits : int [@atomic];
    mutable total : float#;
    mutable name : string [@atomic]
  }

let () =
  let c = { hits = 0; total = #0.5; name = opaque "a" } in
  c.hits <- c.hits + 1;
  Idx_atomic.incr c (.hits);
  Idx_atomic.set c (.hits) (Idx_atomic.get c (.hits) + 10);
  let swapped = Idx_atomic.compare_and_set c (.hits) 12 13 in
  let previous = Idx_atomic.exchange c (.name) "b" in
  let added = Idx_atomic.fetch_and_add c (.hits) 5 in
  c.name <- c.name ^ "c";
  c.total <- #1.5;
  Printf.printf "%d %g %s %b %s %d\n" c.hits (Float_u.to_float c.total) c.name
    swapped previous added

(* Block indices *)

type indexed = { mutable a : string; mutable b : float#; mutable c : int32_u }

let[@inline never] get_float t (index : (indexed, float#) idx_mut) =
  Idx_mut.get t index

let () =
  let t = { a = opaque "a"; b = #1.; c = #2l } in
  Idx_mut.set t (.b) #3.;
  Idx_mut.set t (.a) "z";
  Idx_mut.set t (.c) (Int32_u.add (Idx_mut.get t (.c)) #40l);
  Printf.printf "%s %g %ld %g\n"
    (Idx_mut.get t (.a))
    (Float_u.to_float (get_float t (.b)))
    (Int32_u.to_int32 t.c)
    (Float_u.to_float t.b)

(* Other units. The block of a unit with unboxed bindings is a mixed block. *)

let () =
  let t = A.make (opaque "other") #2.5 #1L in
  A.bump t;
  A.bump A.static;
  let copy = { A.static with weight = A.weight t } in
  Printf.printf "%g %s %Ld\n" (Float_u.to_float A.unboxed) A.after
    (Int64_u.to_int64 (A.M.count ()));
  Printf.printf "%s %g %Ld %s %g %Ld %s %g %Ld\n" t.name
    (Float_u.to_float t.weight)
    (Int64_u.to_int64 t.count)
    A.static.name
    (Float_u.to_float (A.weight A.static))
    (Int64_u.to_int64 A.static.count)
    copy.name
    (Float_u.to_float copy.weight)
    (Int64_u.to_int64 copy.count)
