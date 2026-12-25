(* TEST
 {
   native;
 } {
   flags = "-O3";
   native;
 } {
   flags = "-Oclassic";
   native;
 }
*)

(* [%peek] and [%poke] at a type whose values are tagged integers or null. The
   value read must not be taken for a tagged integer that is never null. *)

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

type ('a : any) ptr = nativeint_u

external read : ('a : any mod external_). 'a ptr -> 'a = "%peek"
  [@@layout_poly]

external write : ('a : any mod external_). 'a ptr -> 'a -> unit = "%poke"
  [@@layout_poly]

external calloc
  :  count:(int[@untagged])
  -> size:(int[@untagged])
  -> nativeint_u
  = "caml_no_bytecode_impl" "calloc"
[@@noalloc]

let[@inline never] get (p : Int_or_null.t ptr) : Int_or_null.t = read p
let[@inline never] set (p : Int_or_null.t ptr) (v : Int_or_null.t) = write p v

let[@inline never] read_and_test (p : Int_or_null.t ptr) =
  Int_or_null.to_string (read p : Int_or_null.t)

let[@inline never] read_in_local_function (p : Int_or_null.t ptr) b =
  let[@local] f () : Int_or_null.t = read p in
  let v = if b then f () else f () in
  Int_or_null.to_string v

let[@inline never] read_into_closure (p : Int_or_null.t ptr) =
  let v : Int_or_null.t = read p in
  fun () -> Int_or_null.to_string v

let[@inline never] read_as_argument (p : Int_or_null.t ptr) =
  Int_or_null.to_string (Sys.opaque_identity (read p : Int_or_null.t))

let () =
  let p = calloc ~count:1 ~size:8 in
  let test v =
    set p v;
    print_endline (Int_or_null.to_string (get p));
    print_endline (read_and_test p);
    print_endline (read_in_local_function p true);
    let closure = read_into_closure p in
    Gc.full_major ();
    print_endline (closure ());
    print_endline (read_as_argument p)
  in
  test Int_or_null.null;
  test (Int_or_null.of_int 42)
