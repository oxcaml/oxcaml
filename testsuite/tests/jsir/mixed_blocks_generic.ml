(* TEST
 include stdlib_upstream_compatible;
 flambda2;
 {
   native;
 }{
   jsir-wasm;
 }{
   flags = "-Oclassic";
   jsir-wasm;
 }
*)

(* wasm_of_ocaml represents a mixed block as a struct. The generic operations
   of the runtime treat such a block as native code does. (js_of_ocaml
   represents a mixed block as an ordinary block, as bytecode does.) *)

module Float_u = Stdlib_upstream_compatible.Float_u
module Int64_u = Stdlib_upstream_compatible.Int64_u

type t = { name : string; other : int; mutable x : float#; mutable y : int64_u }

type variant = A of int | B of string * float# | C of { c : float#; d : string }

type node = { weight : float#; next : node }

let opaque = Sys.opaque_identity

let attempt name f =
  match f () with
  | result -> Printf.printf "%s: %s\n" name result
  | exception exn -> Printf.printf "%s: raised %s\n" name (Printexc.to_string exn)

let print_shape name x =
  match Obj.Uniform_or_mixed.repr (Obj.Uniform_or_mixed.of_block (Obj.repr x)) with
  | Uniform -> Printf.printf "%s: uniform\n" name
  | Mixed { scannable_prefix_len } ->
    Printf.printf "%s: mixed (scannable_prefix_len = %d)\n" name
      scannable_prefix_len

let () =
  let t = { name = opaque "t"; other = 1; x = #1.; y = #2L } in
  let u = { name = "t"; other = 1; x = #1.; y = #2L } in
  let rec node = { weight = #1.; next = node } in
  attempt "compare" (fun () -> string_of_int (compare t u));
  attempt "compare with itself" (fun () -> string_of_int (compare t t));
  attempt "equal" (fun () -> string_of_bool (t = u));
  attempt "less than" (fun () -> string_of_bool (t < u));
  attempt "compare in a block" (fun () -> string_of_int (compare (1, t) (1, u)));
  attempt "compare with an integer" (fun () ->
      string_of_int (compare (Obj.repr t) (Obj.repr 1)));
  attempt "compare recursive" (fun () -> string_of_int (compare node node.next));
  attempt "hash" (fun () -> string_of_int (Hashtbl.hash t));
  attempt "hash in a block" (fun () -> string_of_int (Hashtbl.hash (1, t)));
  attempt "hash recursive" (fun () -> string_of_int (Hashtbl.hash node));
  attempt "marshal" (fun () ->
      string_of_int (String.length (Marshal.to_string t [])));
  attempt "marshal in a block" (fun () ->
      string_of_int (String.length (Marshal.to_string [ t ] [])));
  (* Tags *)
  Printf.printf "tags: %d %d %d %d\n"
    (Obj.tag (Obj.repr t))
    (Obj.tag (Obj.repr (opaque (B ("b", #1.)))))
    (Obj.tag (Obj.repr (opaque (C { c = #1.; d = "d" }))))
    (Obj.tag (Obj.repr node));
  Printf.printf "sizes: %d %d %d\n"
    (Obj.size (Obj.repr t))
    (Obj.size (Obj.repr (opaque (B ("b", #1.)))))
    (Obj.size (Obj.repr node));
  (* Shapes *)
  print_shape "record" t;
  print_shape "constructor" (opaque (B ("b", #1.)));
  print_shape "inline record" (opaque (C { c = #1.; d = "d" }));
  print_shape "recursive" node;
  print_shape "uniform" (opaque (A 1));
  print_shape "tuple" (opaque (1, "a"));
  (* Copies *)
  let copy : t = Obj.obj (Obj.dup (Obj.repr t)) in
  t.x <- #10.;
  copy.y <- #20L;
  Printf.printf "dup: %s %d %g %Ld, %g %Ld, %b\n" copy.name copy.other
    (Float_u.to_float copy.x) (Int64_u.to_int64 copy.y) (Float_u.to_float t.x)
    (Int64_u.to_int64 t.y) (copy == t);
  let copy : node = Obj.obj (Obj.dup (Obj.repr node)) in
  Printf.printf "dup recursive: %g %b %b\n" (Float_u.to_float copy.weight)
    (copy == node) (copy.next == node);
  (* Ephemerons copy mixed blocks. *)
  let ephemeron_copy name (x : Obj.t) =
    let ephemeron = Obj.Ephemeron.create 1 in
    Obj.Ephemeron.set_key ephemeron 0 x;
    Obj.Ephemeron.set_data ephemeron x;
    match
      ( Obj.Ephemeron.get_key_copy ephemeron 0,
        Obj.Ephemeron.get_data_copy ephemeron )
    with
    | Some key, Some data ->
      Printf.printf "ephemeron copy %s: %b %b %b\n" name (key != x) (data != x)
        (Obj.tag key = Obj.tag x)
    | _ -> Printf.printf "ephemeron copy %s: none\n" name
  in
  ephemeron_copy "record" (Obj.repr t);
  ephemeron_copy "recursive" (Obj.repr node);
  (* Other operations which look at any value *)
  Printf.printf "is_block: %b %b\n"
    (Obj.is_block (Obj.repr t))
    (Obj.is_block (Obj.repr node));
  Printf.printf "lazy: %b %b\n"
    (Lazy.force (Obj.magic t : t Lazy.t) == t)
    (Lazy.force (Obj.magic node : node Lazy.t) == node)
