(* TEST
 include stdlib_stable;
 include stdlib_upstream_compatible;
 flambda2;
 {
   native;
 }{
   flags = "-O3";
   native;
 }{
   jsir;
 }{
   flags = "-O3";
   jsir;
 }
*)

(* wasm_of_ocaml stores the elements of an array of unboxed numbers unboxed.
   This checks that such arrays behave as in native code. *)

module Int32_u = Stdlib_upstream_compatible.Int32_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Nativeint_u = Stdlib_upstream_compatible.Nativeint_u
module Float32_u = Stdlib_stable.Float32_u
module Int8_u = Stdlib_stable.Int8_u
module Int16_u = Stdlib_stable.Int16_u
module Int_u = Stdlib_stable.Int_u

external[@layout_poly] length : ('a : any mod separable). 'a array -> int
  = "%array_length"

external[@layout_poly] get : ('a : any mod separable). 'a array -> int -> 'a
  = "%array_safe_get"

external[@layout_poly] set :
  ('a : any mod separable). 'a array -> int -> 'a -> unit = "%array_safe_set"

external[@layout_poly] unsafe_get :
  ('a : any mod separable). 'a array -> int -> 'a = "%array_unsafe_get"

external[@layout_poly] unsafe_set :
  ('a : any mod separable). 'a array -> int -> 'a -> unit = "%array_unsafe_set"

external[@layout_poly] make : ('a : any mod separable). int -> 'a -> 'a array
  = "%makearray_dynamic"

external[@layout_poly] make_uninit : ('a : any mod separable). int -> 'a array
  = "%makearray_dynamic_uninit"

external[@layout_poly] blit :
  ('a : any mod separable). 'a array -> int -> 'a array -> int -> int -> unit
  = "%arrayblit"

(* An array of unboxed numbers of some kind, whose elements are given as
   integers. *)
module type Unboxed_array = sig
  type t

  val name : string

  val make : int -> int -> t

  val make_uninit : int -> t

  (* The allocation and the blit of the runtime, as libraries declare them. *)
  val runtime_make_uninit : int -> t

  val runtime_blit : t -> int -> t -> int -> int -> unit

  val literal : int -> int -> int -> t

  val static : t

  val empty : t

  val length : t -> int

  val get : t -> int -> int

  val set : t -> int -> int -> unit

  val unsafe_get : t -> int -> int

  val unsafe_set : t -> int -> int -> unit

  val blit : t -> int -> t -> int -> int -> unit

  val sum_of_literal_pattern : t -> int
end

module Int64_array : Unboxed_array = struct
  type t = int64_u array

  let name = "int64#"

  let of_int = Int64_u.of_int

  let to_int = Int64_u.to_int

  let make n x : t = make n (of_int x)

  let literal x y z : t = [| of_int x; of_int y; of_int z |]

  let static : t = [| #1L; #2L; #3L |]

  let empty : t = [||]

  let length (t : t) = length t

  let get (t : t) i = to_int (get t i)

  let set (t : t) i x = set t i (of_int x)

  let unsafe_get (t : t) i = to_int (unsafe_get t i)

  let unsafe_set (t : t) i x = unsafe_set t i (of_int x)

  let blit (a : t) i (b : t) j n = blit a i b j n

  external runtime_blit : t -> int -> t -> int -> int -> unit
    = "caml_array_blit" "caml_unboxed_int64_vect_blit"

  external runtime_make_uninit : int -> t
    = "caml_make_unboxed_int64_vect_bytecode" "caml_make_unboxed_int64_vect"

  let make_uninit n : t = make_uninit n

  let sum_of_literal_pattern (t : t) =
    match t with [| x; y; z |] -> to_int x + to_int y + to_int z | _ -> -1
end

module Nativeint_array : Unboxed_array = struct
  type t = nativeint_u array

  let name = "nativeint#"

  let of_int = Nativeint_u.of_int

  let to_int = Nativeint_u.to_int

  let make n x : t = make n (of_int x)

  let literal x y z : t = [| of_int x; of_int y; of_int z |]

  let static : t = [| #1n; #2n; #3n |]

  let empty : t = [||]

  let length (t : t) = length t

  let get (t : t) i = to_int (get t i)

  let set (t : t) i x = set t i (of_int x)

  let unsafe_get (t : t) i = to_int (unsafe_get t i)

  let unsafe_set (t : t) i x = unsafe_set t i (of_int x)

  let blit (a : t) i (b : t) j n = blit a i b j n

  external runtime_blit : t -> int -> t -> int -> int -> unit
    = "caml_array_blit" "caml_unboxed_nativeint_vect_blit"

  external runtime_make_uninit : int -> t
    = "caml_make_unboxed_nativeint_vect_bytecode" "caml_make_unboxed_nativeint_vect"

  let make_uninit n : t = make_uninit n

  let sum_of_literal_pattern (t : t) =
    match t with [| x; y; z |] -> to_int x + to_int y + to_int z | _ -> -1
end

module Int32_array : Unboxed_array = struct
  type t = int32_u array

  let name = "int32#"

  let of_int = Int32_u.of_int

  let to_int = Int32_u.to_int

  let make n x : t = make n (of_int x)

  let literal x y z : t = [| of_int x; of_int y; of_int z |]

  let static : t = [| #1l; #2l; #3l |]

  let empty : t = [||]

  let length (t : t) = length t

  let get (t : t) i = to_int (get t i)

  let set (t : t) i x = set t i (of_int x)

  let unsafe_get (t : t) i = to_int (unsafe_get t i)

  let unsafe_set (t : t) i x = unsafe_set t i (of_int x)

  let blit (a : t) i (b : t) j n = blit a i b j n

  external runtime_blit : t -> int -> t -> int -> int -> unit
    = "caml_array_blit" "caml_unboxed_int32_vect_blit"

  external runtime_make_uninit : int -> t
    = "caml_make_unboxed_int32_vect_bytecode" "caml_make_unboxed_int32_vect"

  let make_uninit n : t = make_uninit n

  let sum_of_literal_pattern (t : t) =
    match t with [| x; y; z |] -> to_int x + to_int y + to_int z | _ -> -1
end

module Float32_array : Unboxed_array = struct
  type t = float32_u array

  let name = "float32#"

  let of_int = Float32_u.of_int

  let to_int = Float32_u.to_int

  let make n x : t = make n (of_int x)

  let literal x y z : t = [| of_int x; of_int y; of_int z |]

  let static : t = [| #1.s; #2.s; #3.s |]

  let empty : t = [||]

  let length (t : t) = length t

  let get (t : t) i = to_int (get t i)

  let set (t : t) i x = set t i (of_int x)

  let unsafe_get (t : t) i = to_int (unsafe_get t i)

  let unsafe_set (t : t) i x = unsafe_set t i (of_int x)

  let blit (a : t) i (b : t) j n = blit a i b j n

  external runtime_blit : t -> int -> t -> int -> int -> unit
    = "caml_array_blit" "caml_unboxed_float32_vect_blit"

  external runtime_make_uninit : int -> t
    = "caml_make_unboxed_float32_vect_bytecode" "caml_make_unboxed_float32_vect"

  let make_uninit n : t = make_uninit n

  let sum_of_literal_pattern (t : t) =
    match t with [| x; y; z |] -> to_int x + to_int y + to_int z | _ -> -1
end

module Int_array : Unboxed_array = struct
  type t = int# array

  let name = "int#"

  let of_int = Int_u.of_int

  let to_int = Int_u.to_int

  let make n x : t = make n (of_int x)

  let literal x y z : t = [| of_int x; of_int y; of_int z |]

  let static : t = [| #1m; #2m; #3m |]

  let empty : t = [||]

  let length (t : t) = length t

  let get (t : t) i = to_int (get t i)

  let set (t : t) i x = set t i (of_int x)

  let unsafe_get (t : t) i = to_int (unsafe_get t i)

  let unsafe_set (t : t) i x = unsafe_set t i (of_int x)

  let blit (a : t) i (b : t) j n = blit a i b j n

  external runtime_blit : t -> int -> t -> int -> int -> unit
    = "caml_array_blit" "caml_untagged_int_vect_blit"

  external runtime_make_uninit : int -> t
    = "caml_make_untagged_int_vect_bytecode" "caml_make_untagged_int_vect"

  let make_uninit n : t = make_uninit n

  let sum_of_literal_pattern (t : t) =
    match t with [| x; y; z |] -> to_int x + to_int y + to_int z | _ -> -1
end

module Int16_array : Unboxed_array = struct
  type t = int16# array

  let name = "int16#"

  let of_int = Int16_u.of_int

  let to_int = Int16_u.to_int

  let make n x : t = make n (of_int x)

  let literal x y z : t = [| of_int x; of_int y; of_int z |]

  let static : t = [| #1S; #2S; #3S |]

  let empty : t = [||]

  let length (t : t) = length t

  let get (t : t) i = to_int (get t i)

  let set (t : t) i x = set t i (of_int x)

  let unsafe_get (t : t) i = to_int (unsafe_get t i)

  let unsafe_set (t : t) i x = unsafe_set t i (of_int x)

  let blit (a : t) i (b : t) j n = blit a i b j n

  external runtime_blit : t -> int -> t -> int -> int -> unit
    = "caml_array_blit" "caml_untagged_int16_vect_blit"

  external runtime_make_uninit : int -> t
    = "caml_make_untagged_int16_vect_bytecode" "caml_make_untagged_int16_vect"

  let make_uninit n : t = make_uninit n

  let sum_of_literal_pattern (t : t) =
    match t with [| x; y; z |] -> to_int x + to_int y + to_int z | _ -> -1
end

module Int8_array : Unboxed_array = struct
  type t = int8# array

  let name = "int8#"

  let of_int = Int8_u.of_int

  let to_int = Int8_u.to_int

  let make n x : t = make n (of_int x)

  let literal x y z : t = [| of_int x; of_int y; of_int z |]

  let static : t = [| #1s; #2s; #3s |]

  let empty : t = [||]

  let length (t : t) = length t

  let get (t : t) i = to_int (get t i)

  let set (t : t) i x = set t i (of_int x)

  let unsafe_get (t : t) i = to_int (unsafe_get t i)

  let unsafe_set (t : t) i x = unsafe_set t i (of_int x)

  let blit (a : t) i (b : t) j n = blit a i b j n

  external runtime_blit : t -> int -> t -> int -> int -> unit
    = "caml_array_blit" "caml_untagged_int8_vect_blit"

  external runtime_make_uninit : int -> t
    = "caml_make_untagged_int8_vect_bytecode" "caml_make_untagged_int8_vect"

  let make_uninit n : t = make_uninit n

  let sum_of_literal_pattern (t : t) =
    match t with [| x; y; z |] -> to_int x + to_int y + to_int z | _ -> -1
end

module Test (A : Unboxed_array) = struct
  let opaque = Sys.opaque_identity

  let print name (a : A.t) =
    Printf.printf "%s %s:" A.name name;
    for i = 0 to A.length a - 1 do
      Printf.printf " %d" (A.get a i)
    done;
    print_newline ()

  let out_of_bounds f =
    match f () with
    | exception Invalid_argument msg -> Printf.printf "%s: %s\n" A.name msg
    | _ -> Printf.printf "%s: no bounds check\n" A.name

  let () =
    let a = A.make (opaque 5) (opaque 7) in
    print "make" a;
    for i = 0 to A.length a - 1 do
      A.set a i (i - 2)
    done;
    A.unsafe_set a 4 (A.unsafe_get a 3 + 100);
    print "set" a;
    (* An integer which does not fit in the smaller kinds *)
    A.set a 0 (opaque 0x1234_f6f8);
    print "large" a;
    out_of_bounds (fun () -> A.get a (opaque 5));
    out_of_bounds (fun () -> A.get a (opaque (-1)));
    out_of_bounds (fun () -> A.set a (opaque 5) 0);
    let l = A.literal (opaque 10) 20 30 in
    print "literal" l;
    print "static" A.static;
    print "empty" A.empty;
    Printf.printf "%s lengths: %d %d %d %d\n" A.name (A.length a) (A.length l)
      (A.length A.static) (A.length A.empty);
    Printf.printf "%s patterns: %d %d %d\n" A.name (A.sum_of_literal_pattern l)
      (A.sum_of_literal_pattern A.static) (A.sum_of_literal_pattern a);
    A.blit l 0 a 1 3;
    print "blit" a;
    (* Overlapping blits *)
    A.blit a 0 a 1 4;
    print "blit forwards" a;
    A.blit a 2 a 0 3;
    print "blit backwards" a;
    A.runtime_blit l 1 a 3 2;
    print "runtime blit" a;
    A.runtime_blit a 1 a 0 4;
    print "runtime blit backwards" a;
    A.runtime_blit a 0 a 1 4;
    print "runtime blit forwards" a;
    A.runtime_blit a 0 a 1 0;
    A.runtime_blit A.empty 0 a 5 0;
    print "runtime blit of nothing" a;
    (* The functions that libraries write with these *)
    let sub a ofs len =
      let result = A.runtime_make_uninit len in
      A.runtime_blit a ofs result 0 len;
      result
    in
    let copy a = sub a 0 (A.length a) in
    let append a b =
      let result = A.make_uninit (A.length a + A.length b) in
      A.runtime_blit a 0 result 0 (A.length a);
      A.runtime_blit b 0 result (A.length a) (A.length b);
      result
    in
    let concat arrays =
      let length = List.fold_left (fun n a -> n + A.length a) 0 arrays in
      let result = A.runtime_make_uninit length in
      let _ : int =
        List.fold_left
          (fun i a ->
            A.runtime_blit a 0 result i (A.length a);
            i + A.length a)
          0 arrays
      in
      result
    in
    print "sub" (sub a 1 3);
    print "sub of nothing" (sub a 5 0);
    let c = copy a in
    A.set c 0 77;
    print "copy" c;
    print "copied" a;
    print "append" (append l a);
    print "append to a literal" (append A.static (sub l 2 1));
    print "append nothing" (append A.empty A.empty);
    print "concat" (concat [ l; A.empty; a; A.static ]);
    let b = A.make (opaque 0) 1 in
    print "make empty" b;
    (* A large array *)
    let n = opaque 100_000 in
    let big = A.make n 1 in
    let sum = ref 0 in
    for i = 0 to n - 1 do
      A.unsafe_set big i (i land 63)
    done;
    for i = 0 to n - 1 do
      sum := !sum + A.unsafe_get big i
    done;
    Printf.printf "%s sum: %d\n" A.name !sum
end

module _ = Test (Int64_array)
module _ = Test (Nativeint_array)
module _ = Test (Int32_array)
module _ = Test (Float32_array)
module _ = Test (Int_array)
module _ = Test (Int16_array)
module _ = Test (Int8_array)
