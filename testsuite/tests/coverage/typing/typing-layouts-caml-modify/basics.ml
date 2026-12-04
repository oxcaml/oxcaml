(* TEST
 flags = "-extension layouts_beta -extension layout_poly_alpha";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-layouts-caml-modify/basics.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, compiled
   with ocamlopt.opt. *)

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

(* Record modification with nested mixed product *)
let () =
  let open struct
    type outer =
      { mutable x : #(int * #(int * #(string * bool) * #(bool option * char))) }
  end in
  test ~expect_caml_modifies:2
  (fun () ->
    let outer = { x = #(1, #(2, #("a", true), #(Some true, 'a'))) } in
    outer.x <- #(3, #(4, #("b", false), #(None, 'b')));
    ignore (Sys.opaque_identity outer)
  )

type ('a : value & (value & (value & value) & (value & value)))
       not_a_box_record_2 = { u : 'a } [@@unboxed]
type ('a : value & (value & (value & value) & (value & value)))
       not_a_box_variant_2 = U of 'a [@@unboxed]

let () =
  let open struct
    type inner1 = { a : string; b : bool }
    type inner2 = { c : bool option; d : char }
    type inner3 = { e : int; f : inner1#; g : inner2# }
    type inner4 = { h : int; i : inner3# }
    type outer = { mutable x : inner4# not_a_box_record_2;
                   mutable y : inner4# not_a_box_variant_2; }
  end in
  test ~expect_caml_modifies:4
  (fun () ->
    let inner4_1 =
      #{ h = 1; i = #{ e = 2;
                       f = #{ a = "a"; b = true };
                       g = #{ c = Some true; d = 'a' } } }
    in
    let inner4_2 =
      #{ h = 3; i = #{ e = 4;
                       f = #{ a = "b"; b = false };
                       g = #{ c = None; d = 'b' } } }
    in
    let outer =
      { x = { u = inner4_1 }; y = U inner4_1 }
    in
    outer.x <- { u = inner4_2 };
    outer.y <- U inner4_2;
    ignore (Sys.opaque_identity outer)
  )

(* Records with fields of kind [any] *)

let () =
  let open struct
    type ('a : any) singleton_any = { mutable a : 'a }
    type ('b : any, 'c : any) pair_any_any = { mutable b : 'b; mutable c : 'c }
    type ('d : any) pair_any_int = { mutable d : 'd; mutable i : int }
    type ('e : any, 'v : value) pair_any_value = { mutable e : 'e;
                                                   mutable v : 'v; }
  end in

  test ~expect_caml_modifies:0
  (fun () ->
    let sa_int = { a = 1 } in
    sa_int.a <- 2;
    ignore (Sys.opaque_identity sa_int);

    let sa_int64u = { a = #1L } in
    sa_int64u.a <- #2L;
    ignore (Sys.opaque_identity sa_int64u);

    let paa_array_int = { b = [| 1 |]; c = 2 } in
    paa_array_int.c <- 3;
    ignore (Sys.opaque_identity paa_array_int);

    let paa_array_int64u = { b = [| 1 |]; c = #2L } in
    paa_array_int64u.c <- #3L;
    ignore (Sys.opaque_identity paa_array_int64u);

    let pai_array = { d = [| 1 |]; i = 2 } in
    pai_array.i <- 3;
    ignore (Sys.opaque_identity paa_array_int64u);

    let pav_array_int = { e = [| 1 |]; v = 2 } in
    pav_array_int.v <- 3;
    ignore (Sys.opaque_identity pav_array_int);
  );

  test ~expect_caml_modifies:1
  (fun () ->
    let sa_array = { a = [| 1 |] } in
    sa_array.a <- [| 2 |];
    ignore (Sys.opaque_identity sa_array)
  );

  test ~expect_caml_modifies:1
  (fun () ->
    let paa_array_int = { b = [| 1 |]; c = 2 } in
    paa_array_int.b <- [| 3 |];
    ignore (Sys.opaque_identity paa_array_int);
  );

  test ~expect_caml_modifies:1
  (fun () ->
    let paa_array_int64u = { b = [| 1 |]; c = #2L } in
    paa_array_int64u.b <- [| 3 |];
    ignore (Sys.opaque_identity paa_array_int64u);
  );

  test ~expect_caml_modifies:1
  (fun () ->
    let pai_array = { d = [| 1 |]; i = 2 } in
    pai_array.d <- [| 3 |];
    ignore (Sys.opaque_identity pai_array);
  );

  test ~expect_caml_modifies:1
  (fun () ->
    let pav_array_int = { e = [| 1 |]; v = 2 } in
    pav_array_int.e <- [| 3 |];
    ignore (Sys.opaque_identity pav_array_int)
  );

  test ~expect_caml_modifies:1
  (fun () ->
    let pav_int64u_array = { e = #1L; v = [| 2 |] } in
    pav_int64u_array.v <- [| 3 |];
    ignore (Sys.opaque_identity pav_int64u_array)
  );

(* Setting an immediate or non-value block index should give only the needed
   number of caml_modifies *)

(* First layout poly versions *)
external unsafe_set : ('a : value) ('b : any).
  'a -> ('a, 'b) idx_mut -> 'b -> unit = "%set_idx"
[@@layout_poly]

(* A layout-polymorphic function calling a layout-polymorphic set primitive. *)
let () =
  let open struct
    type ('a : any) t = { mutable x : 'a }
    external box_float : float# -> float = "%box_float"
  end in
  let[@inline never] poly_ set_x r x = unsafe_set r (.x) x in
  (* both [string] and [int] share the same specialization of [set_x],
     and so we have to do the conservative thing and emit [caml_modify]
     in either case. *)
  let string_record = { x = "before" } in
  test ~expect_caml_modifies:1
    (fun () ->
      set_x string_record "after";
      assert ((Sys.opaque_identity string_record).x = "after"));
  let int_record = { x = 1 } in
  test ~expect_caml_modifies:1
    (fun () ->
      set_x int_record 2;
      assert ((Sys.opaque_identity int_record).x = 2));
  (* [float#] has a distinct layout and gets its own specialization where
     [caml_modify] is skipped. *)
  let float_record = { x = #1.5 } in
  test ~expect_caml_modifies:0
    (fun () ->
      set_x float_record #2.5;
      assert (box_float (Sys.opaque_identity float_record).x = 2.5))

let () =
  let open struct
    type t = { mutable a : #(int * #(int * int)) }
  end in
  let unsafe_set_imm_and_imm_imm (type a : immediate & (immediate & immediate)) box (idx : (_, a) idx_mut) (v : a) =
    unsafe_set box idx v
  in
  let t = { a = #(1, #(2, 3)) } in
  let idx = (.a) in
  test ~expect_caml_modifies:0
    (fun () -> unsafe_set_imm_and_imm_imm t idx #(0, #(0, 0));
               ignore (Sys.opaque_identity t))

(* Setting an immediate or non-value block index via the ptr primitives should
   give only the needed number of caml_modifies *)

(* First layout poly versions *)
external[@layout_poly] unsafe_set_ptr :
  'a ('b : any).
  (#('a * ('a, 'b) idx_mut)[@local_opt]) -> ('b[@local_opt]) -> unit
  = "%unsafe_set_ptr"

(* Same, where the parameter is instantiated to an unboxed existential *)
let () =
  let open struct
    type 'a t = { mutable x : #(string * 'a) }
    type u = U : ('a : immediate). 'a -> u [@@unboxed]
  end in
  let[@inline never] set (t : u t) v = t.x <- v in
  let t = { x = #("s", U 1) } in
  test ~expect_caml_modifies:1
    (fun () -> set t #("u", U 2); ignore (Sys.opaque_identity t))
