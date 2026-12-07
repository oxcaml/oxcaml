(* TEST
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   ocamlopt_flags = "-flambda2-reaper";
   jsir;
 }
*)

(* Test [Function_slot.arity] agreement with code arity for [wasm_of_ocaml].
   Covers ordinary functions (with unboxed products, void, and unboxed
   scalars), partial-application wrappers from closure conversion and from
   simplification after inlining [id], [@unboxable] functions, and non-exported
   functions whose calling convention the reaper changes. *)

external float_of_unboxed : float# -> float = "%float_of_float#"

let[@inline never] products #(a, b) (c : float#) #(#(), d) e =
  a + int_of_float b + int_of_float (float_of_unboxed c) + d + e

let products_1 = products #(1, 2.)

let products_2 = products_1 #3.

let products_3 = (Sys.opaque_identity products_2) #(#(), 4)

let[@inline never] only_void #() = 5

let[@inline never] add3 a b c = a + b + c

let[@inline never] apply f x = f x

let[@inline] id x = x

let products_inlined = (id products) #(1, 2.)

let add3_inlined = (id add3) 1

type point =
  { x : float;
    y : float
  }

let[@inline never] [@unboxable] unboxable ((a [@unboxable]) : float)
    ((p [@unboxable]) : int * string) ((q [@unboxable]) : point) (n : int32) :
    float =
  a +. float_of_int (fst p)
  +. float_of_int (String.length (snd p))
  +. q.x +. q.y +. Int32.to_float n

let unboxable_1 = unboxable 1.

(* Hidden by the [.mli] so the reaper can unbox the floats and pair and drop
   [_unused]. *)
let[@inline never] [@local never] changed (a : float) (_unused : int)
    (p : int * int) (b : float) =
  a +. b +. float_of_int (fst p + snd p)

let[@inline never] [@local never] changed_same_count (a : float) (b : float) =
  a *. b

let[@inline never] [@local never] not_changed a b = a - b

let run () =
  Printf.printf "products: %d %d %d\n"
    (products #(1, 2.) #3. #(#(), 4) 5)
    (products_3 5)
    (products_inlined #3. #(#(), 4) 5);
  Printf.printf "only_void: %d\n" (only_void #());
  Printf.printf "add3: %d %d %d\n"
    (apply (add3 1 2) 3)
    (apply (apply (add3 1) 2) 3)
    (apply (add3_inlined 2) 3);
  Printf.printf "unboxable: %.1f %.1f %.1f\n"
    (unboxable 1. (2, "abc") { x = 4.; y = 5. } 6l)
    (unboxable_1 (2, "abc") { x = 4.; y = 5. } 6l)
    (apply (Sys.opaque_identity unboxable 1. (2, "abc") { x = 4.; y = 5. }) 6l);
  let n = Sys.opaque_identity 3 in
  Printf.printf "changed: %.1f %.1f\n"
    (changed (float_of_int n) 0 (n, n + 1) 0.5)
    (changed_same_count (float_of_int n) 1.5);
  Printf.printf "not_changed: %d %d\n"
    (not_changed n 1)
    (apply (not_changed n) 2)

let () = run ()
