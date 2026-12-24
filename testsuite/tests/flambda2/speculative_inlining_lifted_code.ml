(* TEST
   compile_only = "true";
   flambda2;
   ocamlopt_flags += " -flambda2-inline-small-functor-size 0";
   setup-ocamlopt.opt-build-env;
   ocamlopt.opt;
 *)

[@@@ocaml.flambda_o3]

(* The application of [Make] below is speculatively inlined at toplevel. Inside
   the inlined body, [apply_partially] is inlined too. This creates a wrapper
   for the partial application. The body refers only to the lifted closure of
   that wrapper.

   The lifted closure for [make_atoms] has [v] as a value slot, and [v] is a
   continuation parameter. This closure is reachable only through the code of
   the wrapper.

   Previously, the flow analysis did not follow the dependencies of code
   during speculation, so it did not mark [v] as required. However, the
   upwards traversal places the lifted closure that uses [v]. This caused a
   fatal error: "The data_flow analysis marked the following param as not
   required, but the free_names indicate it is actually used".

   In [M], the wrapper is used only as a value. Its code is reachable only
   from its lifted closure. In [N], the wrapper is also called directly, so
   its code is used unconditionally. The flow analysis must follow the
   dependencies of the code in both cases. *)

module type S = sig
  val apply_partially : (int -> int -> int) -> int
end

module Make (X : S) : sig
  val columns : int -> int
end = struct
  let v = (Sys.opaque_identity Array.make) 3 0

  let add make_atoms =
    let columns x = x + 1 in
    ignore (X.apply_partially (fun a r -> make_atoms r ~self:columns a) : int);
    columns

  let columns = add (fun r ~self a -> Array.length v + r + a + self 0)
end

module M = Make (struct
  let apply_partially (f : int -> int -> int) =
    let g = f 1 in
    (Sys.opaque_identity g) 2
end)

module N = Make (struct
  let apply_partially (f : int -> int -> int) =
    let g = f 1 in
    (g [@inlined never]) 2
end)
