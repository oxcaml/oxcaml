(* TEST
 {
   flags = "-Oclassic -dcmm-check-machtypes";
   native;
 } {
   flags = "-O3 -dcmm-check-machtypes";
   native;
 }
*)

(* In classic mode, each call below is inlined together with the arms of the
   other types, where the argument is used at a type that it does not have:
   e.g. the integer 42 as the address of a boxed float. The types of words are
   never checked in classic mode. *)

type _ ty =
  | Int : int ty
  | Float : float ty
  | String : string ty
  | Pair : (int * int) ty

let[@inline] to_float : type a. a ty -> a -> float =
 fun ty x ->
  match ty with
  | Int -> float_of_int x
  | Float -> x +. 1.
  | String -> float_of_int (String.length x)
  | Pair ->
    let a, b = x in
    float_of_int (a + b)

let of_int () = to_float Int 42

let of_float () = to_float Float 1.5

let of_string () = to_float String "abc"

let of_pair () = to_float Pair (1, 2)

let () =
  Printf.printf "%g %g %g %g\n" (of_int ()) (of_float ()) (of_string ())
    (of_pair ())
