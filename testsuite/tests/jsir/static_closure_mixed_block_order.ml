(* TEST
 include stdlib_upstream_compatible;
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   flags = "-O3";
   jsir;
 }{
   ocamlopt_flags = "-Oclassic";
   jsir;
 }
*)

(* As [static_closure_block_order.ml], for lifted mixed blocks: in
   WebAssembly, these are structs with unboxed fields. *)

open Stdlib_upstream_compatible

type t =
  { f : unit -> t;
    v : int64_u;
    x : float#
  }

(* A closure that refers to a mixed block containing itself. *)
let rec f () = Sys.opaque_identity { f; v = #5L; x = #1.5 }

type u =
  | U of (unit -> u list) * int64_u
  | V of float# * (unit -> u list)

(* Mutually recursive closures that refer to mixed blocks containing each
   other. *)
let rec g () = Sys.opaque_identity [U (h, #7L)]

and h () = Sys.opaque_identity [V (#2.5, g); U (h, #9L)]

let () =
  let r = f () in
  assert (r.f == f);
  assert (Int64_u.to_int64 r.v = 5L && Float_u.to_float r.x = 1.5);
  let r' = r.f () in
  assert (r'.f == f);
  assert (Int64_u.to_int64 r'.v = 5L && Float_u.to_float r'.x = 1.5);
  (match g () with
  | [U (h', v)] -> assert (h' == h && Int64_u.to_int64 v = 7L)
  | _ -> assert false);
  match h () with
  | [V (x, g'); U (h', v)] ->
    assert (g' == g && h' == h);
    assert (Float_u.to_float x = 2.5 && Int64_u.to_int64 v = 9L)
  | _ -> assert false

type w = W of (int -> unit -> w * int) * float#

(* A closure whose nested, dynamically allocated closure refers to a mixed
   block containing the outer closure. *)
let rec k y = Sys.opaque_identity (fun () -> W (k, #0.5), y)

let () =
  let W (k1, x1), y1 = k 1 () in
  assert (k1 == k && y1 == 1 && Float_u.to_float x1 = 0.5);
  let W (k2, _), y2 = k1 2 () in
  assert (k2 == k && y2 == 2)
