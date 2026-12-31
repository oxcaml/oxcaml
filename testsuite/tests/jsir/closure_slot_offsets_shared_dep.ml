(* Dependency of [closure_slot_offsets_shared.ml]: defines inlinable functions
   whose closure sets fix slot offsets exported to the main unit. *)

let[@inline never] opaque x = Sys.opaque_identity x

let[@inline never] call f x = f x + 1

let[@inline never] call2 f g x = f x + g x

(* One set of closures whose three functions use different value slots. *)
let[@inline] mk a b c d =
  let rec f x = x + String.length a + String.length d
  and g x = x * (String.length b + 1)
  and h x = x - String.length c - String.length d in
  f, g, h

(* Non-escaping copies of [mk] in the defining unit; the reaper drops unused
   value slots per copy while preserving shared offsets. *)
let[@inline never] use_h a b c d x =
  let _, _, h = mk a b c d in
  call h x

let[@inline never] use_fg a b c d x =
  let f, g, _ = mk a b c d in
  call2 f g x

let[@inline never] use_g a b c d x =
  let _, g, _ = mk a b c d in
  call g x

let[@inline] mkrec a b c d =
  let rec f x = if x <= 0 then String.length a else g (x - 1) + String.length b
  and g x = if x <= 0 then String.length c else h (x - 1) + 1
  and h x = if x <= 0 then String.length d else f (x - 1) + 2 in
  f, g, h

(* Nested sets of closures where one set captures a closure from the other and
   a runtime-computed toplevel value. *)
let top = opaque "toplevel"

let[@inline] counter start step =
  let get () = start + step + String.length top in
  let rec up n = if n = 0 then get () else down (n - 1) + step
  and down n = if n = 0 then get () - start else up (n - 1) - 1 in
  get, up, down
