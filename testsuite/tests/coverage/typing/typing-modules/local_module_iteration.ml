(* TEST
 flags = "-extension-universe alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/local_module_iteration.ml, an expect test. *)

(* The uniqueness analysis looks for the free variables of local modules
   by iterating over their typed trees. *)
module type S = sig val x : int end
[%%expect.type {|
module type S = sig val x : int end
|}]
module G (M : S) () = struct let y = M.x end
[%%expect.type {|
module G : functor (M : S) () -> sig val y : int end
|}]
let f () = let module M = struct let x = 1 include functor G end in M.y
[%%expect.type {|
val f : unit -> int
|}]


let g () =
  let module M = struct let h = fun x (type a) (y : a) -> (x, y) end in M.h
[%%expect.type {|
val g : unit -> 'a -> 'b -> 'a * 'b
|}]


(* CR-someday: overwriting is not implemented yet. *)
(* Moved to local_module_iteration_crash.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

