(* TEST
 flambda2;
 {
   ocamlopt_flags = "-O3";
   jsir-wasm;
 }{
   ocamlopt_flags = "-Oclassic";
   jsir-wasm;
 }
*)

(* In WebAssembly, a value of an immediate type might not be an integer (the
   [undefined] that a JavaScript function returns for [unit], for instance).
   Passing such a value around must preserve it. Operations that untag it,
   including specialised integer equality, require an actual integer. *)

let not_an_integer : int = Obj.magic (Sys.opaque_identity (ref 42))

let another : int = Obj.magic (Sys.opaque_identity (ref 43))

let not_a_bool : bool = Obj.magic (Sys.opaque_identity (ref 44))

let not_a_unit : unit = Obj.magic (Sys.opaque_identity (ref 45))

let contents (x : int) = !(Obj.magic (Sys.opaque_identity x) : int ref)

let[@inline never] id (x : int) = x

let[@inline never] id_bool (x : bool) = x

let[@inline never] id_unit (x : unit) = x

let[@inline never] pair (x : int) = x, x

let[@inline never] succ (x : int) = x + 1

let[@inline never] last (x : int) n =
  let last = ref 0 in
  for _ = 1 to n do
    last := id x
  done;
  !last

external bigstring_get16 :
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int ->
  int = "%caml_bigstring_get16"

let[@inline never] phys_equal (x : 'a) (y : 'a) = x == y

let[@inline never] is_none (x : int option) = x = None

let () =
  (* Direct calls, closures and blocks. *)
  Printf.printf "%d\n" (contents (id not_an_integer));
  Printf.printf "%d\n" (contents ((Sys.opaque_identity id) not_an_integer));
  Printf.printf "%d\n" (contents (fst (pair not_an_integer)));
  (* Control flow. *)
  let joined = if Sys.opaque_identity true then not_an_integer else 0 in
  Printf.printf "%d\n" (contents joined);
  Printf.printf "%d\n" (contents (last not_an_integer 3));
  (* Integer operations. *)
  let one = Sys.opaque_identity 1 in
  Printf.printf "%d\n" (succ one);
  Printf.printf "%b\n" (id one < id 2);
  Printf.printf "%.1f\n" (float_of_int (id one));
  Printf.printf "%ld\n" (Int32.of_int (id one));
  Printf.printf "%Ld\n" (Int64.of_int (id one));
  (* Indices, with and without a bounds check. *)
  let array = [| 10; 20; 30 |] in
  Printf.printf "%d\n" array.(id one);
  Printf.printf "%d\n" (Array.unsafe_get array (id one));
  Printf.printf "%c\n" "abc".[id one];
  Printf.printf "%c\n" (String.unsafe_get "abc" (id one));
  let bytes = Bytes.of_string "abc" in
  Bytes.set bytes (id one) 'x';
  Printf.printf "%c\n" (Bytes.get bytes (id one));
  let bigstring = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 4 in
  Bigarray.Array1.fill bigstring 'a';
  Printf.printf "%d\n" (bigstring_get16 bigstring (id one));
  (* Equality of two values which are known to be immediates. *)
  Printf.printf "%b\n" (id one = id one);
  Printf.printf "%b\n" (id one = id 2);
  Printf.printf "%b\n" (id one <> id 2);
  Printf.printf "%b\n" (id one = id 1);
  Printf.printf "%b\n" (id one = id 0);
  Printf.printf "%b\n" (id_bool true = true);
  Printf.printf "%b\n" (id_bool true = false);
  Printf.printf "%b\n" (id_unit () = ());
  (* Equality of values which are not known to be immediates. *)
  Printf.printf "%b\n" (phys_equal not_an_integer not_an_integer);
  Printf.printf "%b\n" (phys_equal not_an_integer another);
  Printf.printf "%b\n" (phys_equal not_an_integer 1);
  Printf.printf "%b\n" (phys_equal not_a_bool true);
  Printf.printf "%b\n" (phys_equal not_a_unit ());
  Printf.printf "%b\n" (is_none (Obj.magic not_an_integer))
