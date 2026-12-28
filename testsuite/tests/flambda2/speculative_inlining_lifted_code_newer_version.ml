(* TEST
   compile_only = "true";
   flambda2;
   ocamlopt_flags += " -flambda2-inline-small-functor-size 0";
   setup-ocamlopt.opt-build-env;
   ocamlopt.opt;
 *)

[@@@ocaml.flambda_o3]

(* This test is like [speculative_inlining_lifted_code.ml]. Here, one lifted
   closure uses the continuation parameter [v]. This closure is reachable only
   through the [newer_version_of] field of a piece of lifted code.

   During the speculative inlining of [Make], the closure that [mk] returns is
   simplified twice. The first time is in the body of [mk]. This version of
   its code refers to the lifted closures of [g] and [g2]. The second time is
   when [mk] is inlined with [b = false]. This newer version refers only to
   the lifted closure of [g2]. Then [X.partial] creates a wrapper for a
   partial application. The code of the wrapper refers only to the newer
   version.

   During speculation, older versions of code are never deleted. The upwards
   traversal places both versions. So it also places the lifted closure of
   [g], which has [v] as a value slot. For this reason, the flow analysis must
   follow [newer_version_of] like any other dependency between pieces of
   code. *)

module type S = sig
  val x : int

  val app : (bool -> int -> int -> int) -> bool -> int -> int -> int

  val partial : (int -> int -> int) -> int
end

module Make (X : S) : sig
  val r : int
end = struct
  let v = (Sys.opaque_identity Array.make) 3 X.x

  let[@inline never] g r = Array.length v + r

  let w = (Sys.opaque_identity Array.make) 4 X.x

  let[@inline never] g2 r = Array.length w + r

  let[@inline] mk b = fun a r -> if b then g a + g r else g2 a + g2 r

  let f = X.app mk false

  let r = X.partial f
end

module M = Make (struct
  let x = 0

  let app f b = f b

  let partial (f : int -> int -> int) =
    let p = f 1 in
    (Sys.opaque_identity p) 2
end)
