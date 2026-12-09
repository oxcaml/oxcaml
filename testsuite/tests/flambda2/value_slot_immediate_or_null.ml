(* TEST
 flambda2;
 arch64;
 unset OCAMLPARAM;
 {
   native;
 } {
   flags = "-O3";
   native;
 }
*)

(* A closure keeps a value that is a tagged integer or null in a field that
   the GC does not scan, like a tagged integer that is never null.

   The number of scanned fields also depends on how the program is optimized,
   whatever the closure captures. With an [int] in place of the value below,
   classic mode gives the partial application two scanned fields, and the
   reaper with local fields gives each closure one. So this test does not take
   parameters from OCAMLPARAM. *)

module Int_or_null : sig
  type t : immediate_or_null

  val null : t
  val of_int : int -> t
  val to_string : t -> string
end = struct
  type t = int or_null

  let null = Null
  let of_int i = This i
  let[@inline] to_string = function Null -> "null" | This i -> string_of_int i
end

(* The number of fields of a closure that the GC scans. The second field of a
   closure records where the scanned fields start: see [Start_env_closinfo] in
   runtime/caml/mlvalues.h. *)
let scanned_fields (f : _ -> _) =
  let closure = Obj.repr f in
  let info : int = Obj.obj (Obj.field closure 1) in
  let start_env = info land ((1 lsl 54) - 1) in
  Obj.size closure - start_env

let[@inline never] capture (x : Int_or_null.t) =
  fun () -> Int_or_null.to_string x

let[@inline never] capture_string (x : string) = fun () -> x ^ x

let[@inline never] two_args (x : Int_or_null.t) (y : int) =
  Int_or_null.to_string x ^ " " ^ string_of_int y

let[@inline] apply f x = f x

(* The partial application appears once [apply] is inlined. *)
let[@inline never] apply_partially (x : Int_or_null.t) = apply two_args x

let () =
  let test v =
    let closure = capture v in
    let partial = apply_partially v in
    Gc.full_major ();
    Printf.printf "closure: %s, scanned fields: %d\n" (closure ())
      (scanned_fields closure);
    Printf.printf "partial application: %s, scanned fields: %d\n" (partial 1)
      (scanned_fields partial)
  in
  test (Sys.opaque_identity Int_or_null.null);
  test (Sys.opaque_identity (Int_or_null.of_int 42));
  Printf.printf "closure over a string: scanned fields: %d\n"
    (scanned_fields (capture_string (Sys.opaque_identity "s")))
