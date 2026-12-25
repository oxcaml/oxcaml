(* TEST
 flambda2;
 {
   native;
 }{
   jsir;
 }{
   ocamlopt_flags = "-O3";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -link-jsir";
   jsir-wasm;
 }{
   ocamlopt_flags = "-O3 -inline 2000 -flambda2-inline-max-depth 5 \
     -flambda2-reaper";
   jsir-wasm;
 }
*)

(* Test runtime generic operations on closures produced by inlining:
   polymorphic comparison, physical equality, hashing, marshalling, [Obj],
   weak pointers, and [List.assq]. *)

let[@inline never] opaque x = Sys.opaque_identity x

let[@inline always] make k =
  let[@inline never] f x = x + k in
  f

let rec even n = if n = 0 then true else odd (n - 1)

and odd n = if n = 0 then false else even (n - 1)

let static_closure x = x + 1

let result f =
  match f () with
  | (v : string) -> v
  | exception (Invalid_argument _ | Failure _) -> "exception"
  | exception _ -> "other exception"

let closures : (string * (int -> int)) list =
  [ "static", static_closure;
    "dynamic", make (opaque 1);
    "inlined", make 2;
    "partial", ( + ) (opaque 1) ]

let bool_closures = ["even", even; "odd", odd]

let () =
  List.iter
    (fun (name, f) ->
      Printf.printf "compare %s: %s %s %s\n" name
        (result (fun () -> string_of_int (compare f f)))
        (result (fun () -> string_of_bool (f = f)))
        (result (fun () -> string_of_bool (opaque f = opaque (make 3)))))
    closures;
  List.iter
    (fun (name, f) ->
      Printf.printf "compare %s: %s\n" name
        (result (fun () -> string_of_int (compare f (opaque even)))))
    bool_closures;
  Printf.printf "compare in block: %s %s %s\n"
    (result (fun () ->
         string_of_bool ((1, static_closure) = (2, static_closure))))
    (result (fun () -> string_of_bool ((1, static_closure) = (1, make 1))))
    (result (fun () -> string_of_bool ([even] == [even])))

let () =
  let f = make (opaque 1) in
  Printf.printf "physical: %b %b %b %b %b\n" (f == f)
    (f == make (opaque 1))
    (even == even)
    (opaque even == opaque odd)
    (static_closure == opaque static_closure)

(* [Hashtbl.hash] must succeed and be deterministic on closures. *)
let () =
  List.iter
    (fun (name, f) ->
      Printf.printf "hash %s: %s\n" name
        (result (fun () ->
             let h1 = Hashtbl.hash f and h2 = Hashtbl.hash f in
             string_of_bool (h1 = h2))))
    closures;
  Printf.printf "hash in block: %b\n"
    (Hashtbl.hash (1, static_closure, "a")
    = Hashtbl.hash (1, static_closure, "a"))

let () =
  List.iter
    (fun (name, f) ->
      Printf.printf "marshal %s: %s\n" name
        (result (fun () ->
             ignore (Marshal.to_string f []);
             "no exception")))
    closures;
  Printf.printf "marshal in block: %s\n"
    (result (fun () ->
         ignore (Marshal.to_string (1, even) []);
         "no exception"))

(* [Obj.tag] is [Obj.closure_tag] (or [Obj.infix_tag] for some recursive
   closures in native code); [Obj.size] is backend-specific and not checked. *)
let show_obj name f =
  let o = Obj.repr f in
  let tag = Obj.tag o in
  Printf.printf "obj %s: %b %b %b\n" name (Obj.is_block o) (Obj.is_int o)
    (tag = Obj.closure_tag || tag = Obj.infix_tag)

let () =
  List.iter (fun (name, f) -> show_obj name f) closures;
  List.iter (fun (name, f) -> show_obj name f) bool_closures;
  let f : int -> int = Obj.obj (Obj.repr (make (opaque 1))) in
  Printf.printf "obj round trip: %d\n" (f 1)

let () =
  let f = make (opaque 5) in
  let w = Weak.create 1 in
  Weak.set w 0 (Some f);
  Printf.printf "weak: %b\n"
    (match Weak.get w 0 with Some g -> g 1 = 6 | None -> false);
  Printf.printf "still alive: %d\n" (f 0)

let () =
  let f = make (opaque 1) in
  let g = make (opaque 1) in
  Printf.printf "assq: %s\n" (List.assq f [g, "g"; f, "f"])
