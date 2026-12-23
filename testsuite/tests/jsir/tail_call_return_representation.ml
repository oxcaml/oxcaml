(* TEST
 modules = "tail_call_return_representation_dep.ml";
 flambda2;
 ocamlopt_flags = "-O3";
 { native; }
 { jsir; }
 { ocamlopt_flags = "-O3 -link-jsir"; jsir-wasm; }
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

(* A closure returns [float#] boxed. Check that the caller forwards the
   result, even around a cycle that includes direct calls. *)

external box : float# -> float = "%box_float"

(* The JavaScript target does not eliminate indirect tail calls. *)
let depth = if Sys.word_size = 64 then 500_000 else 1_000

let step = ref (fun (_ : int) -> #0.)

let[@inline never] loop n =
  if n = 0 then #3.5 else (!step [@tailcall]) (n - 1)

let[@inline never] direct n = (loop [@tailcall]) n

let () =
  step := loop;
  assert (box (loop depth) = 3.5);
  step := direct;
  assert (box (loop depth) = 3.5)

(* [second] calls [Dep.first] directly across units. [Dep.first] calls
   back through a closure. Both functions also have an unboxed argument. *)
module Dep = Tail_call_return_representation_dep

let[@inline never] second n x = (Dep.first [@tailcall]) n x

(* Unlike [Dep.first], [Dep.echo] has an unboxed-result body. Exercise
   both export conventions on each. *)
let[@inline never] forward n x = (Dep.echo [@tailcall]) n x

let () =
  Dep.step := second;
  assert (box (second depth #1.5) = 1.5);
  assert (box (Dep.first depth #2.5) = 2.5);
  assert (box (forward depth #4.5) = 4.5);
  assert (box (Dep.echo depth #5.5) = 5.5)
