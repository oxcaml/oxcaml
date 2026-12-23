(* TEST
 flambda2;
 {
   native;
 }{
   flags = "-O3";
   native;
 }{
   jsir-wasm;
 }{
   flags = "-O3";
   jsir-wasm;
 }{
   flags = "-Oclassic";
   jsir-wasm;
 }
*)

(* The arithmetic of 63-bit integers where it wraps around or is at a bound.
   For WebAssembly, it is done on naked immediates, which are 64-bit integers.
   Not for JavaScript, where integers have 32 bits. *)

external bswap16 : int -> int = "%bswap16"

let o = Sys.opaque_identity

let[@inline never] add x y = x + y

let () =
  let m = o max_int in
  Printf.printf "add: %b %b %d\n" (m + 1 < 0) (m + 1 = min_int)
    (add max_int max_int);
  let y = o max_int + 1 in
  Printf.printf "div of wrapped: %b %d\n" (y < 0) (y / 2);
  Printf.printf "sub: %d %d\n" (o min_int - 1) (- o min_int);
  Printf.printf "mul: %d %b %d\n" (o max_int * 2) (o (max_int * 2) = -2)
    (o (1 lsl 62) * 2);
  Printf.printf "div, mod by -1: %d %d\n" (min_int / o (-1)) (min_int mod o (-1));
  Printf.printf "div, mod of negative: %d %d %d\n" (o (-7) / 2) (o (-7) mod 2)
    (o 7 mod -2);
  Printf.printf "abs: %d\n" (abs (o min_int));
  let r = ref max_int in
  incr r;
  Printf.printf "incr: %d\n" !r;
  let r = ref min_int in
  decr r;
  Printf.printf "decr: %d\n" !r;
  Printf.printf "shifts by 63: %d %d %d\n" (o (-8) asr 63) (o (-8) lsr 63)
    (o 1 lsl 63);
  Printf.printf "constant shifts by 63: %d %d %d\n" (-8 asr 63) (-8 lsr 63)
    (1 lsl 63);
  Printf.printf "shifts: %d %d %d\n" (o 1 lsl 62) (o (-1) lsr 1) (o min_int asr 62);
  Printf.printf "lnot, lxor: %d %d\n" (lnot (o 5)) (o 5 lxor -1);
  Printf.printf "bswap16: %d %d %d %d\n"
    (bswap16 (o (-2)))
    (bswap16 (-2))
    (bswap16 (o 0x1234))
    (bswap16 (o 0x12345678));
  Printf.printf "comparisons: %b %b %b %d\n"
    (o (-1) < o 0)
    (o min_int < o max_int)
    (compare (o (max_int + 1)) 0 < 0)
    (compare (o min_int) (o max_int));
  let a = [| 1; 2; 3 |] in
  (try ignore a.(o min_int) with Invalid_argument s -> print_endline s);
  (try ignore a.(o (-1)) with Invalid_argument s -> print_endline s);
  (try ignore a.(o max_int) with Invalid_argument s -> print_endline s);
  (try ignore "abc".[o min_int] with Invalid_argument s -> print_endline s);
  (try ignore "abc".[o max_int] with Invalid_argument s -> print_endline s);
  let s = ref 0 in
  for i = max_int - 3 to max_int do
    s := !s + i
  done;
  Printf.printf "for: %d\n" !s;
  Printf.printf "hash: %d\n" (Hashtbl.hash (o (max_int + 1)))
