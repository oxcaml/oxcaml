(* TEST
 flags = "-O3 -Oclassic";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-layouts-or-null/custom_runtime.ml: the items of
   it that reach code in typing/ that no other coverage test reaches, compiled
   with ocamlopt.opt. *)

type void : void mod everything
external void : unit -> void = "%unbox_unit"

let[@inline never] use_void (v : void) =
  let _ : void = v in
  1

type void_product_null =
  | This_void_product of int
  | Null_void_product of #(void * void)
[@@or_null]

let () =
  match Null_void_product #(void (), void ()) with
  | Null_void_product #(v1, v2) when use_void v1 = 1 && use_void v2 = 1 -> ()
  | _ -> assert false

(* GADT constructors keep the same null/payload representation. *)
type 'a gadt = N : 'a gadt | P : 'a -> 'a gadt [@@or_null]

let[@inline never] map_gadt : type a b. (a -> b) -> a gadt -> b gadt =
  fun f -> function N -> N | P x -> P (f x)

let () =
  assert (map_gadt succ (P 3) = P 4);
  assert (map_gadt succ N = N);
  assert (map_gadt String.length (P "abc") = P 3);
  assert (map_gadt (fun x -> x +. 1.) (P 2.5) = P 3.5);
  assert (map_gadt (fun x -> x +. 1.) N = N);
  let xs = [|P 1; N; P 3|] in
  xs.(1) <- P 2;
  xs.(0) <- N;
  assert (Array.fold_left
    (fun sum -> function N -> sum | P x -> sum + x) 0 xs = 5);
  let round_trip (x : int gadt) : int gadt =
    Marshal.from_bytes (Marshal.to_bytes x []) 0
  in
  assert (round_trip N = N);
  assert (round_trip (P 7) = P 7);
  assert (compare (N : int gadt) (P 0) < 0);
  assert (compare (P 0) (N : int gadt) > 0)
