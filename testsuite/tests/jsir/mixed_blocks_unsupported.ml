(* TEST
 include stdlib_upstream_compatible;
 flambda2;
 jsir-wasm;
*)

(* The operations of [Obj] which wasm_of_ocaml does not support on mixed
   blocks and on arrays of unboxed numbers fail, instead of giving a wrong
   result. ([Obj.reachable_words] is 0 for every value.) *)

type t = { name : string; mutable x : float#; mutable y : int64_u }

type node = { weight : float#; next : node }

external truncate : Obj.t -> int -> unit = "caml_obj_truncate"

let opaque = Sys.opaque_identity

let mixed = opaque { name = "m"; x = #1.5; y = #2L }

let array : int64_u array = opaque [| #1L; #2L; #3L |]

let recursive =
  let rec node = { weight = #1.; next = node } in
  opaque node

let attempt name f =
  List.iter
    (fun (kind, x) ->
      match f x with
      | result -> Printf.printf "%s, %s: %s\n" name kind result
      | exception exn ->
        Printf.printf "%s, %s: raised %s\n" name kind (Printexc.to_string exn))
    [ "mixed block", Obj.repr mixed;
      "array", Obj.repr array;
      "recursive mixed block", Obj.repr recursive ]

let () =
  attempt "with_tag" (fun x -> string_of_int (Obj.tag (Obj.with_tag 3 x)));
  attempt "raw_field" (fun x -> Nativeint.to_string (Obj.raw_field x 1));
  attempt "set_raw_field" (fun x ->
      Obj.set_raw_field x 1 5n;
      "done");
  attempt "truncate" (fun x ->
      truncate x 1;
      "done");
  attempt "double_field" (fun x -> string_of_float (Obj.double_field x 1));
  attempt "reachable_words" (fun x -> string_of_int (Obj.reachable_words x))
