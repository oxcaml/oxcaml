(* TEST *)

(* The index of a bigstring access must be evaluated before the data pointer is
   read. If evaluating it allocates, a GC may free the bigstring's data, if the
   access is the last use of the bigstring. *)

open Bigarray

type bigstring = (char, int8_unsigned_elt, c_layout) Array1.t

external get64 : bigstring -> int -> int64 = "%caml_bigstring_get64u"

external set64 : bigstring -> int -> int64 -> unit = "%caml_bigstring_set64u"

external phys_equal : 'a -> 'a -> bool = "%eq"

external int_of_bool : bool -> int = "%identity"

let size = 1000

let create c : bigstring =
  let a = Array1.create char c_layout size in
  Array1.fill a c;
  a

(* The index is always 0, but computing it allocates. *)

let[@inline never] load a (x : int) y =
  get64 a (int_of_bool (phys_equal [: x; x :] y))

let[@inline never] store a (x : int) y v =
  set64 a (int_of_bool (phys_equal [: x; x :] y)) v

(* Run a full collection at each allocation, then reuse any freed memory. *)

let others = ref []

let collect _ =
  Gc.full_major ();
  for _ = 1 to 8 do
    others := create 'z' :: !others
  done;
  None

let is_intact a =
  let rec loop i = i = size || (a.{i} = 'z' && loop (i + 1)) in
  loop 0

let () =
  let tracker = { Gc.Memprof.null_tracker with alloc_minor = collect } in
  let y = Sys.opaque_identity [: 1; 2 :] in
  let (_ : Gc.Memprof.t) = Gc.Memprof.start ~sampling_rate:1. tracker in
  let loaded = load (create 'A') 1 y in
  store (create 'A') 1 y 0L;
  Gc.Memprof.stop ();
  Printf.printf "loaded: %Lx\n" loaded;
  Printf.printf "other bigstrings intact: %b\n" (List.for_all is_intact !others)
