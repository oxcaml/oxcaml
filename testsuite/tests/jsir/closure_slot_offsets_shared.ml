(* TEST
 modules = "closure_slot_offsets_shared_dep.ml";
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   ocamlopt_flags = "-O3";
   jsir;
 }{
   ocamlopt_flags = "-O4";
   jsir;
 }{
   ocamlopt_flags = "-O3 -flambda2-reaper -no-reaper-unbox -no-reaper-change-calling-conventions";
   jsir;
 }{
   ocamlopt_flags = "-O3 -flambda2-reaper -no-reaper-unbox -no-reaper-change-calling-conventions -link-jsir";
   jsir;
 }
*)

(* Test sparse slot offsets when inlining duplicates sets of closures within
   and across units. With unboxing and calling-convention changes disabled, the
   reaper drops unused value slots per copy while keeping each surviving slot
   at its shared offset, leaving unused offsets in the environment. *)

open Closure_slot_offsets_shared_dep

(* Inlined copies of [mk] from the dependency unit, each using fewer slots. *)
let[@inline never] use_f a b c d x =
  let f, _, _ = mk a b c d in
  call f x

let[@inline never] use_gh a b c d x =
  let _, g, h = mk a b c d in
  call2 g h x

let[@inline never] use_fh a b c d x =
  let f, _, h = mk a b c d in
  call2 f h x

let[@inline never] escape a b c d = mk a b c d

(* Local set duplicated by inlining; passing the closures to local helpers
   lets the reaper see they do not escape and drop unused value slots. *)
let[@inline never] local_call f x = f x + 1

let[@inline never] local_call2 f g x = f x + g x

let[@inline] local a b c d =
  let rec f x = x + String.length a + String.length d
  and g x = x * (String.length b + 1)
  and h x = x - String.length c - String.length d in
  f, g, h

let[@inline never] local_f a b c d x =
  let f, _, _ = local a b c d in
  local_call f x

let[@inline never] local_g a b c d x =
  let _, g, _ = local a b c d in
  local_call g x

let[@inline never] local_h a b c d x =
  let _, _, h = local a b c d in
  local_call h x

let[@inline never] local_fg a b c d x =
  let f, g, _ = local a b c d in
  local_call2 f g x

let[@inline never] local_gh a b c d x =
  let _, g, h = local a b c d in
  local_call2 g h x

let[@inline never] local_fh a b c d x =
  let f, _, h = local a b c d in
  local_call2 f h x

let[@inline never] local_escape a b c d = local a b c d

(* [disjoint] is hidden by the signature, so its own allocation is dead and no
   copy keeps all value slots, allowing disjoint value slots to share an
   offset. *)
module Disjoint : sig
  val f : string -> string -> string -> int -> int

  val g : string -> string -> string -> int -> int

  val h : string -> string -> string -> int -> int
end = struct
  let[@inline] disjoint a b c =
    let rec f x = x + String.length a
    and g x = x * (String.length b + 1)
    and h x = x - String.length c in
    f, g, h

  let[@inline never] f a b c x =
    let f, _, _ = disjoint a b c in
    local_call f x

  let[@inline never] g a b c x =
    let _, g, _ = disjoint a b c in
    local_call g x

  let[@inline never] h a b c x =
    let _, _, h = disjoint a b c in
    local_call h x
end

(* Local closures capturing closures from an inlined cross-unit set. *)
let[@inline never] wrap a b c d =
  let f, g, h = mk a b c d in
  let rec w1 x = if x = 0 then f 1 else w2 (x - 1) + g 1
  and w2 x = if x = 0 then h 1 else w1 (x - 1) in
  w1, w2

let () =
  let a = opaque "a"
  and b = opaque "bb"
  and c = opaque "ccc"
  and d = opaque "dddd" in
  Printf.printf "dep: %d %d %d\n" (use_h a b c d 10) (use_fg a b c d 10)
    (use_g a b c d 10);
  Printf.printf "imported: %d %d %d\n" (use_f a b c d 10) (use_gh a b c d 10)
    (use_fh a b c d 10);
  let f, g, h = escape a b c d in
  Printf.printf "imported: %d %d %d %d %d %d\n" (f 1) (g 2) (h 3)
    ((opaque f) 1)
    ((opaque g) 2)
    ((opaque h) 3);
  Printf.printf "local: %d %d %d %d %d %d\n" (local_f a b c d 10)
    (local_g a b c d 10) (local_h a b c d 10) (local_fg a b c d 10)
    (local_gh a b c d 10) (local_fh a b c d 10);
  let f, g, h = local_escape a b c d in
  Printf.printf "local: %d %d %d %d %d %d\n" (f 1) (g 2) (h 3)
    ((opaque f) 1)
    ((opaque g) 2)
    ((opaque h) 3);
  Printf.printf "disjoint: %d %d %d\n" (Disjoint.f a b c 10)
    (Disjoint.g a b c 10) (Disjoint.h a b c 10);
  let w1, w2 = wrap a b c d in
  Printf.printf "wrap: %d %d %d %d\n" (w1 0) (w1 3) (w2 0) ((opaque w2) 4)

(* Static inlined copies keeping different subsets of value slots. *)
let sf, _, _ = mk "x" "yy" "zzz" "tttt"

let _, sg, sh = mk "xxxx" "yyyyy" "zzzzzz" "ttttttt"

let () =
  Printf.printf "static: %d %d %d\n"
    ((opaque sf) 1)
    ((opaque sg) 2)
    ((opaque sh) 3)

(* Inlined copies of the mutually recursive set [mkrec]. *)
let[@inline never] rec_f a b c d =
  let f, _, _ = mkrec a b c d in
  f

let[@inline never] rec_gh a b c d =
  let _, g, h = mkrec a b c d in
  g, h

let () =
  let f = rec_f (opaque "1") (opaque "22") (opaque "333") (opaque "4444") in
  let g, h =
    rec_gh (opaque "55555") (opaque "666666") (opaque "7777777")
      (opaque "88888888")
  in
  for i = 0 to 5 do
    Printf.printf "rec %d: %d %d %d %d %d %d\n" i (f i) (g i) (h i)
      ((opaque f) i)
      ((opaque g) i)
      ((opaque h) i)
  done

let[@inline never] counters s t =
  let get, up, down = counter s t in
  get () + up 3 + down 4, up, down

let () =
  let n, up, down = counters (opaque 10) (opaque 3) in
  Printf.printf "counter: %d %d %d %d %d\n" n (up 0) (up 5) (down 0)
    ((opaque down) 6);
  let get, up, _ = counter 100 7 in
  Printf.printf "counter: %d %d\n" (get ()) (up 2)
