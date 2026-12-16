(* TEST
 modules = "replace_caml_modify.c pinned_ptr_stubs.c";
 {
   not-macos;
   (* Remove layout_beta here when block indices are out of beta *)
   flags = "-extension layouts_beta -extension layout_poly_alpha \
            -cclib -Xlinker -cclib --wrap -cclib -Xlinker -cclib caml_modify \
            -cclib -Xlinker -cclib --wrap -cclib -Xlinker -cclib caml_modify_local";
   native;
 }
*)

(* This test is heavily based off of [ext_ptr.ml]. *)

(* This test verifies that %unsafe_set_pinned_ptr calls caml_modify once per
   scannable value stored. Like basics.ml, it uses the --wrap argument to the C
   compiler to wrap caml_modify and caml_modify_local (defined in
   replace_caml_modify.c) and track whether they have been called, plus
   pinned_ptr_stubs.c to place each block in a heap extent.

   Note: caml_modify is always called in bytecode, so this test is only
   performed on native. *)

external called_caml_modify : unit -> int = "replace_caml_modify_called_modify" [@@noalloc]
external reset : unit -> unit = "replace_caml_modify_reset" [@@noalloc]

(* Test whether executing f results in caml_modify being called *)
let test ~(call_pos : [%call_pos]) ~expect_caml_modifies f =
  reset ();
  f ();
  let actual_modifies = called_caml_modify () in
  if not (expect_caml_modifies = actual_modifies) then
    failwith @@
      Format.sprintf
        "On line %d, expected %d calls to caml_modify, but saw %d"
        call_pos.pos_lnum expect_caml_modifies actual_modifies

module Int64_u = struct
  external to_int64 : int64_u -> (int64[@local_opt]) = "%box_int64"
  external of_int64 : (int64[@local_opt]) -> int64_u = "%unbox_int64"
  let[@inline always] add x y = of_int64 (Int64.add (to_int64 x) (to_int64 y))
end

external addr_of_value : ('a : value_or_null). 'a -> int64_u
  = "" "caml_native_pointer_of_value"

external unsafe_set_pinned_ptr : ('b : any).
  int64_u -> 'b -> unit = "%unsafe_set_pinned_ptr"
[@@layout_poly]

external pinned : 'a -> 'a = "pinned_ptr_copy_into_extent"

(* Immediates still don't need a caml_modify. *)
let () =
  let open struct
    type t = { x : string; mutable y : int }
  end in
  let t = pinned { x = "x"; y = Sys.opaque_identity 0 } in
  let y_addr = Int64_u.add (addr_of_value t) #8L in
  test ~expect_caml_modifies:0 (fun () -> unsafe_set_pinned_ptr y_addr 1);
  assert (t.y = 1)

(* Non-ignorable pointers need a caml_modify. *)
let () =
  let open struct
    type t = { x : int; mutable y : string }
  end in
  let t = pinned { x = 0; y = Sys.opaque_identity "a" } in
  let y_addr = Int64_u.add (addr_of_value t) #8L in
  test ~expect_caml_modifies:1 (fun () -> unsafe_set_pinned_ptr y_addr "b");
  assert (t.y = "b")

(* Mixed product with no gap between its value and flat halves. *)
let () =
  let open struct
    type mixed = #{ v : string; f : int64_u }
    type t = { x : int; mutable y : mixed }
  end in
  let t = pinned { x = 0; y = Sys.opaque_identity #{ v = "a"; f = #1L } } in
  let y_addr = Int64_u.add (addr_of_value t) #8L in
  test ~expect_caml_modifies:1
    (fun () -> unsafe_set_pinned_ptr y_addr #{ v = "b"; f = #2L });
  let #{ v; f } = t.y in
  assert (v = "b" && Int64_u.to_int64 f = 2L)

(* Mixed product with a gap, which is stored in the upper 12 bits of the
   address, like in a block index. *)
let () =
  let open struct
    type mixed = #{ v : string; f : int64_u }
    type t = { x : int; mutable y : mixed; mutable z : string }
    external idx_to_int64 : (t, mixed) idx_mut -> int64_u = "%obj_magic"
  end in
  let t =
    pinned { x = 0; y = Sys.opaque_identity #{ v = "a"; f = #1L }; z = "z" }
  in
  let y_idx = idx_to_int64 (.y) in
  assert (Int64.shift_right_logical (Int64_u.to_int64 y_idx) 52 <> 0L);
  let y_addr = Int64_u.add (addr_of_value t) y_idx in
  test ~expect_caml_modifies:1
    (fun () -> unsafe_set_pinned_ptr y_addr #{ v = "b"; f = #2L });
  let #{ v; f } = t.y in
  assert (v = "b" && Int64_u.to_int64 f = 2L && t.z = "z")
