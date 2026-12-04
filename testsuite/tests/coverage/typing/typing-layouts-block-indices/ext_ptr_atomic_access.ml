(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-layouts-block-indices/ext_ptr_atomic_access.ml:
   the items of it that reach code in typing/ that no other coverage test
   reaches, compiled with ocamlopt.opt. *)

module Int64_u = struct
  type t = int64_u

  external to_int64 : t -> (int64[@local_opt]) @@ portable = "%box_int64"
  external of_int64 : (int64[@local_opt]) -> t @@ portable = "%unbox_int64"

  let[@inline always] add x y = of_int64 (Int64.add (to_int64 x) (to_int64 y))
end

external atomic_load_ext_ptr :
  ('a : value_or_null).
  int64_u @ local -> 'a = "%unsafe_atomic_load_ext_ptr"

external atomic_set_ext_ptr :
  ('a : value_or_null).
  (int64_u[@local_opt]) -> 'a -> unit = "%unsafe_atomic_set_ext_ptr"

external atomic_exchange_ext_ptr :
  ('a : value_or_null).
  (int64_u[@local_opt]) -> 'a -> 'a = "%unsafe_atomic_exchange_ext_ptr"

external atomic_cas_ext_ptr :
  ('a : value_or_null).
  (int64_u[@local_opt]) -> 'a -> 'a -> bool = "%unsafe_atomic_cas_ext_ptr"

external atomic_fetch_add_ext_ptr :
  int64_u @ local -> int -> int = "%unsafe_atomic_fetch_add_ext_ptr"

external addr_of_value :
  ('a : value_or_null).
  'a @ local -> int64_u
  = "" "caml_native_pointer_of_value"

(*******************************************************)
(* Test 1: int field (immediate), heap-allocated block *)

type pt_int = { x : int; mutable y : int }

(* [y_addr] is recomputed before every access because the GC may move [pt]
   between accesses. *)
let[@inline never] y_addr pt = Int64_u.add (addr_of_value pt) #8L

(********************************************************)
(* Test 3: int field (immediate), stack-allocated block *)

let () =
  print_endline "Test 3: int field (immediate), stack block";
  let pt : pt_int = stack_ { x = 10; y = 20 } in
  Printf.printf "  load: expected 20, got %d\n"
    (atomic_load_ext_ptr (y_addr pt) : int);
  atomic_set_ext_ptr (y_addr pt) 30;
  Printf.printf "  exchange 40: expected 30, got %d\n"
    (atomic_exchange_ext_ptr (y_addr pt) 40 : int);
  Printf.printf "  fetch_add 5: expected 40, got %d\n"
    (atomic_fetch_add_ext_ptr (y_addr pt) 5);
  let pt = Sys.opaque_identity pt in
  Printf.printf "  final: expected (10, 45), got (%d, %d)\n" pt.x pt.y;
  ()
