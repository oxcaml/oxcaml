(* TEST
 flambda2;
 flags = "-O3 -djsir -nopervasives";
 jsir-wasm;
*)

(* Verify dense slot offsets for [wasm_of_ocaml] in [-djsir] output: because
   [Function_slot.header_size] is 0, [make]'s three function slots get offsets
   [fun@0/1], [fun@1/1], and [fun@2/1], followed by value slots 3 and 4. *)

external ( + ) : int -> int -> int = "%addint"
external ( - ) : int -> int -> int = "%subint"
external ( = ) : int -> int -> bool = "%eq"
external raise : exn -> 'a = "%raise"

exception Wrong_result

let[@inline never] make x y =
  let rec a n = if n = 0 then x else b (n - 1)
  and b n = if n = 0 then y else c (n - 1)
  and c n = if n = 0 then x + y else a (n - 1) in
  a

let () =
  let a = make 10 20 in
  if a 0 + a 1 + a 2 + a 3 = 10 + 20 + 30 + 10 then () else raise Wrong_result
