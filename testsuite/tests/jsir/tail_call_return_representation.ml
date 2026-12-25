(* TEST
 flambda2;
 ocamlopt_flags = "-O3";
 { native; }
 { jsir; }
*)

(* Regression test for mutually recursive tail calls in [wasm_of_ocaml]: [f]
   returns a captured [int64] value slot while [g] returns a computed [int64].
   Their return representations must agree, or converting the result after a
   call would break tail-call elimination and overflow the stack. *)
let[@inline never] make captured =
  let rec f n x =
    if n = 0 then captured else g (n - 1) x 0
  and g n x y =
    if n = 0 then Int64.of_int (x + y) else f (n - 1) x
  in
  f, g

let () =
  let f, _ = make (Sys.opaque_identity 12L) in
  assert (f 100_001 42 = 42L)
