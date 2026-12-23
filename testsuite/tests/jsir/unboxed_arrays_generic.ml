(* TEST
 include stdlib_stable;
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

(* wasm_of_ocaml stores the elements of an array of unboxed numbers unboxed.
   The generic operations of the runtime treat such an array as native code
   does, where it is a mixed block. (js_of_ocaml represents such an array as
   an ordinary array, as bytecode does.) *)

module Int64_u = Stdlib_upstream_compatible.Int64_u
module Int32_u = Stdlib_upstream_compatible.Int32_u
module Float32_u = Stdlib_stable.Float32_u

external[@layout_poly] length : ('a : any mod separable). 'a array -> int
  = "%array_length"

external[@layout_poly] get : ('a : any mod separable). 'a array -> int -> 'a
  = "%array_safe_get"

external[@layout_poly] set :
  ('a : any mod separable). 'a array -> int -> 'a -> unit = "%array_safe_set"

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
  let a : int64_u array = [| Int64_u.of_int (opaque 1); #2L; #3L |] in
  let b : int64_u array = [| #1L; #2L; #3L |] in
  let c : int32_u array = [| Int32_u.of_int (opaque 1); #2l; #3l |] in
  let d : float32_u array = [| Float32_u.of_int (opaque 1); #2.s |] in
  let e : int8# array = [| #1s; #2s; #3s |] in
  attempt "compare" (fun () -> string_of_int (compare a b));
  attempt "compare with itself" (fun () -> string_of_int (compare a a));
  attempt "equal" (fun () -> string_of_bool (a = b));
  attempt "compare in a block" (fun () -> string_of_int (compare (1, c) (1, c)));
  attempt "compare int8#" (fun () -> string_of_int (compare e (Obj.magic "abc")));
  attempt "hash" (fun () -> string_of_int (Hashtbl.hash a));
  attempt "hash float32#" (fun () -> string_of_int (Hashtbl.hash d));
  attempt "hash int8#" (fun () -> string_of_int (Hashtbl.hash e));
  attempt "marshal" (fun () ->
      string_of_int (String.length (Marshal.to_string a [])));
  attempt "marshal int8#" (fun () ->
      string_of_int (String.length (Marshal.to_string e [])));
  Printf.printf "tags: %d %d %d %d\n"
    (Obj.tag (Obj.repr a))
    (Obj.tag (Obj.repr c))
    (Obj.tag (Obj.repr d))
    (Obj.tag (Obj.repr e));
  Printf.printf "size: %d\n" (Obj.size (Obj.repr a));
  print_shape "int64#" a;
  print_shape "int32#" c;
  print_shape "float32#" d;
  print_shape "int8#" e;
  let copy : int64_u array = Obj.obj (Obj.dup (Obj.repr a)) in
  set copy 0 #10L;
  Printf.printf "dup: %Ld %Ld %Ld, %Ld, %b\n"
    (Int64_u.to_int64 (get copy 0))
    (Int64_u.to_int64 (get copy 1))
    (Int64_u.to_int64 (get copy 2))
    (Int64_u.to_int64 (get a 0))
    (copy == a);
  let copy : int8# array = Obj.obj (Obj.dup (Obj.repr e)) in
  Printf.printf "dup int8#: %d %d\n" (length copy)
    (Stdlib_stable.Int8_u.to_int (get copy 2));
  (* Ephemerons copy these arrays. *)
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
  ephemeron_copy "int64#" (Obj.repr a);
  ephemeron_copy "int8#" (Obj.repr e);
  (* Other operations which look at any value *)
  Printf.printf "is_block: %b %b\n"
    (Obj.is_block (Obj.repr a))
    (Obj.is_block (Obj.repr e));
  Printf.printf "lazy: %b\n" (Lazy.force (Obj.magic a : int64_u array Lazy.t) == a)
