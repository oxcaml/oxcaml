(* Dependency of [inlining_reaper.ml]: inlinable functions whose local
   closures and helpers the reaper can unbox or rewrite. *)

let[@inline never] opaque x = Sys.opaque_identity x

(* Direct-only [g]: reaper can unbox its closure and tuple parameter. *)
let[@inline always] direct_only x y =
  let[@inline never] [@local never] g (p : int * int) z =
    fst p + snd p + z + x
  in
  g (x, y) 1 + g (y, x) 2

(* [g] captures [y], which is only needed when the caller's [h] uses it. *)
let[@inline always] slot_used_sometimes x y h =
  let[@inline never] [@local never] g k = x + k y in
  g h

(* Local closure [g] that both is called directly and escapes. *)
let[@inline always] escapes_and_direct x =
  let[@inline never] [@local never] g a b = a + b + x in
  let r = g 1 2 in
  r, g

(* Local function with an unused parameter and partially unused tuple result. *)
let[@inline always] unused_param x =
  let[@inline never] [@local never] g _unused a = a + x, a - x in
  let r, _ = g (x, x) 1 in
  let _, s = g (x, 1) 2 in
  r + s

(* Direct-only mutually recursive local functions passing tuples and
   closures. *)
let[@inline always] rec_direct n k =
  let[@inline never] [@local never] rec go (acc : int * int) f i =
    if i = 0
    then fst acc + snd acc
    else stay (fst acc + f i, snd acc + k) f (i - 1)
  and[@inline never] [@local never] stay acc f i = go acc f i in
  go (0, 0) (fun i -> i * k) n

(* Local function returning a nested tuple destructured at every call site. *)
let[@inline always] returns_tuple x =
  let[@inline never] [@local never] g a = a + x, a * x, (a, x) in
  let a, b, (c, d) = g 3 in
  let a', _, _ = g 4 in
  a + b + c + d + a'

(* Non-inlined caller exercising the functions above within this unit. *)
let[@inline never] local_use x y =
  direct_only x y + unused_param x + returns_tuple y + rec_direct x y

(* Toplevel function called directly here and via inlined [call_top]
   elsewhere. *)
let[@inline never] top_direct (p : int * int) (q : float * float) =
  float_of_int (fst p + snd p) +. fst q +. snd q

let[@inline always] call_top x = top_direct (x, x + 1) (1.5, float_of_int x)

(* Closures stored in a local record and projected back for calls. *)
type t =
  { f : int -> int;
    g : int -> int -> int
  }

let[@inline always] in_block x =
  let r = { f = (fun a -> a + x); g = (fun a b -> a * b * x) } in
  r.f 1 + r.g 2 3
