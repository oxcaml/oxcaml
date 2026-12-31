(* TEST
 probes;
 {
   native;
 }{
   flags = "-O3";
   native;
 }{
   flags = "-Oclassic";
   native;
 }{
   flags = "-no-probes-optimized";
   native;
 }
*)

(* Probe handlers can refer to variables of non-value layouts. *)

external box_float : float# -> float = "%box_float"
external box_int64 : int64_u -> int64 = "%box_int64"
external box_int32 : int32_u -> int32 = "%box_int32"
external box_float32 : float32_u -> float32 = "%box_float32"
external float_of_float32 : float32 -> float = "%floatoffloat32"

let[@inline never] f (x : float#) (y : int32_u) (z : int64_u) (v : string)
    (w : float32_u) =
  let p = #(x, v, z) in
  [%probe "unboxed" ~enabled_at_init:true
    (let #(a, b, c) = p in
     Printf.printf "%.1f %ld %Ld %s %.1f / %.1f %s %Ld\n" (box_float x)
       (box_int32 y) (box_int64 z) v
       (float_of_float32 (box_float32 w))
       (box_float a) b (box_int64 c))]

let () = f #1.5 #2l #3L "four" #5.5s

external unbox_float : float -> float# = "%unbox_float"

(* More floating-point variables than there are argument registers. *)
let[@inline never] many_floats (g : float -> float#) =
  let a0 = g 0. and a1 = g 1. and a2 = g 2. and a3 = g 3. and a4 = g 4.
  and a5 = g 5. and a6 = g 6. and a7 = g 7. and a8 = g 8. and a9 = g 9.
  and a10 = g 10. and a11 = g 11. in
  [%probe "many_floats" ~enabled_at_init:true
    (Printf.printf "%.0f %.0f %.0f %.0f %.0f %.0f %.0f %.0f %.0f %.0f %.0f %.0f\n"
       (box_float a0) (box_float a1) (box_float a2) (box_float a3)
       (box_float a4) (box_float a5) (box_float a6) (box_float a7)
       (box_float a8) (box_float a9) (box_float a10) (box_float a11))]

let () = many_floats (fun x -> unbox_float (x +. 0.))

(* Instance variables are bound to the indices of their fields. *)
class c = object
  val x = 6.5
  val mutable y = 7
  method m =
    y <- y + 1;
    [%probe "ivar" ~enabled_at_init:true (Printf.printf "%.1f %d\n" x y)]
end

let () = (new c)#m
