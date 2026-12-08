(* Values that the GC must find and relocate, live across calls that collect *)


module Roots = struct
  (* Heap values live across calls that move them. *)

  type t =
    { mutable ints : int list;
      str : string;
      floats : float array
    }

  let[@inline never] [@local never] check ~(gc : unit -> unit) n =
    let ints = List.init n (fun i -> i) in
    let t = { ints; str = String.make n 'x' ^ "y"; floats = Array.make n 1.5 } in
    gc ();
    t.ints <- List.map (fun x -> x * 2) t.ints;
    gc ();
    List.fold_left ( + ) 0 t.ints
    + String.length t.str
    + int_of_float (Array.fold_left ( +. ) 0. t.floats)
end

module Derived_ptrs = struct
  (* Loops over arrays with calls that move them: LLVM keeps pointers into the
     arrays live across the calls. *)

  let[@inline never] [@local never] sum_ints ~(gc : unit -> unit) (a : int array)
      =
    let sum = ref 0 in
    for i = 0 to Array.length a - 1 do
      gc ();
      sum := !sum + Array.unsafe_get a i
    done;
    !sum

  let[@inline never] [@local never] sum_strings ~(gc : unit -> unit)
      (a : string array) =
    let sum = ref 0 in
    for i = 0 to Array.length a - 1 do
      let s = Array.unsafe_get a i in
      gc ();
      sum := !sum + String.length s
    done;
    !sum

  (* [acc] is either a static constant or a heap block. RS4GC gives constants a
     null base, so the base of [acc] is a phi of null and the heap block, and
     [acc] itself is recomputed from that base and an offset (the address of the
     constant, or 0) after each call. *)
  let[@inline never] [@local never] static_or_heap ~(gc : unit -> unit) n =
    let acc = ref [1; 2; 3] in
    let sum = ref 0 in
    for i = 1 to n do
      gc ();
      (match !acc with x :: _ -> sum := !sum + x | [] -> ());
      if i mod 3 = 0 then acc := [1; 2; 3] else acc := i :: !acc
    done;
    !sum
end

module Vector = struct
  (* Vectors of GC pointers live across calls. *)

  type r =
    { mutable a : int ref;
      mutable b : int ref
    }

  (* The two loads are vectorised into one [<2 x ptr addrspace(1)>] load that is
     live across the collection: both lanes must be GC roots. The stores have no
     write barrier, so that they are vectorised too. *)
  let[@inline never] [@local never] f (s : r) (dst : int array) =
    let a = s.a and b = s.b in
    Gc.minor ();
    Array.unsafe_set dst 0 (Obj.magic a : int);
    Array.unsafe_set dst 1 (Obj.magic b : int)
end

module Xmm = struct
  (* Unboxed floats live in XMM registers across calls to the GC, which must
     preserve them. The memprof callback runs OCaml code that clobbers them. *)

  external box_float : float# -> float = "%box_float"

  (* [x] and [y] are live across the allocation of both boxes. Callers live in
     another module so that LLVM can't inline this. *)
  let[@inline never] [@local never] box_both (x : float#) (y : float#) =
    let x = Sys.opaque_identity (box_float x) in
    let y = Sys.opaque_identity (box_float y) in
    x, y

  let sink = ref 0.

  let clobber _ =
    sink := Float.of_int (Random.int 1000) *. 3.5;
    None

  let with_clobbering_gc f =
    let tracker = { Gc.Memprof.null_tracker with alloc_minor = clobber } in
    let profile = Gc.Memprof.start ~sampling_rate:1. tracker in
    let result = f () in
    Gc.Memprof.stop ();
    Gc.Memprof.discard profile;
    result
end

module Infix_across_call = struct
  (* An infix pointer to a closure of a recursive set, (+v my_closure ofs), bound
     before a call that may collect and used after it on one path only: LLVM must
     not move the address arithmetic past the call (it would use the address from
     before the call), so it is a GEP on the closure, which RS4GC relocates. *)
  let[@inline never] [@local never] parse (p @ local) =
    let a, b = p in
    let a = a + 0 and b = b + 0 in
    (* Allocates, so may move the young closures *)
    let l = List.init ((a land 7) + 1) (fun i -> Some (i + b)) in
    Sys.opaque_identity
      (match l with
      | Some y :: _ -> if y land 1 = 0 then Ok y else Error "odd"
      | _ -> Error "e")

  let[@inline always] bind r ~f = match r with Ok x -> f x | Error e -> Error e

  let[@inline never] [@local never] make (tbl : int array) (salt : string) =
    let rec lookup n =
      if n <= 0
      then Ok (Array.length tbl + String.length salt)
      else
        let p = stack_ (n, n + 1) in
        bind (parse p) ~f:(fun y -> gen (y - 1))
    and gen n =
      if n land 3 = 0
      then lookup (n / 2)
      else match lookup (n - 1) with Ok v -> Ok (tbl.(n land 7) + v) | e -> e
    in
    lookup
end

module Comballoc_across_call = struct
  (* Two allocations combined into one: the second block is computed from the
     first one's pointer, but it is another object, which the GC moves on its own
     when both are live across a collection. *)
  let r1 = ref (0, 0)

  let r2 = ref (0, 0)

  let[@inline never] [@local never] f x y =
    let a = x, 1 in
    let b = y, 2 in
    r1 := a;
    r2 := b;
    Gc.minor ();
    let p, q = Sys.opaque_identity a and r, s = Sys.opaque_identity b in
    p + q + r + s
end

module Raw_int = struct
  (* Raw integers stored into blocks must not become GC roots. *)

  let d = ref 0n

  (* The result is boxed with an initialising store of an integer register. The
     integer is computed on two paths (division by -1 is special), and is live
     across the call to the GC of the boxing allocation. *)
  let[@inline never] [@local never] rem n = Nativeint.rem n !d
end

module Ptrtoint = struct
  (* Integers taken from GC pointers must not be reused after calls that move the
     pointers. *)

  (* The initialising stores into [x] compute addresses from [x]. The address
     stored into [dst] after the collection must be the new one. *)
  let[@inline never] [@local never] count_stale ~(gc : unit -> unit) n =
    let bad = ref 0 in
    let dst = [| 0 |] in
    let refs = (Obj.magic dst : int ref array) in
    for i = 1 to n do
      let x = ref i in
      gc ();
      Array.unsafe_set dst 0 (Obj.magic x : int);
      if Array.unsafe_get refs 0 != x then incr bad;
      dst.(0) <- 0
    done;
    !bad

  external seventh : int -> int -> int -> int -> int -> int -> 'a -> 'a
    = "gc_ptrtoint_seventh_byte" "gc_ptrtoint_seventh"
  [@@noalloc]

  (* [x] is passed on the C stack after a collection. *)
  let[@inline never] [@local never] count_stale_stack_args ~(gc : unit -> unit) n
      =
    let bad = ref 0 in
    for i = 1 to n do
      let x = ref i in
      gc ();
      if seventh 1 2 3 4 5 6 x != x then incr bad
    done;
    !bad

  (* GVN-PRE can turn the address of [p] after the collection into a phi of
     addresses taken before it: one on the [then] path, and a new one on the
     [else] path. *)
  let[@inline never] [@local never] stale_phi ~(gc : unit -> unit) c
      (x : int ref ref) (y : int ref ref) (dst : int array) =
    let p =
      if c
      then (
        let pa = !x in
        Array.unsafe_set dst 0 (Obj.magic pa : int);
        pa)
      else !y
    in
    gc ();
    Array.unsafe_set dst 1 (Obj.magic p : int);
    p

  let count_stale_phi ~gc n =
    let bad = ref 0 in
    let dst = [| 0; 0 |] in
    let refs = (Obj.magic dst : int ref array) in
    for i = 1 to n do
      let x = ref (ref i) and y = ref (ref (-i)) in
      let p = stale_phi ~gc (i land 1 = 0) x y dst in
      if Array.unsafe_get refs 1 != p then incr bad;
      dst.(0) <- 0;
      dst.(1) <- 0
    done;
    !bad

  (* The same, with [p] passed to C on the stack. *)
  let[@inline never] [@local never] stale_phi_stack_args ~(gc : unit -> unit) c
      (x : int ref ref) (y : int ref ref) =
    let p =
      if c
      then (
        let pa = !x in
        ignore (Sys.opaque_identity (seventh 1 2 3 4 5 6 pa));
        pa)
      else !y
    in
    gc ();
    seventh 1 2 3 4 5 6 p, p

  let count_stale_phi_stack_args ~gc n =
    let bad = ref 0 in
    for i = 1 to n do
      let x = ref (ref i) and y = ref (ref (-i)) in
      let q, p = stale_phi_stack_args ~gc (i land 1 = 0) x y in
      if q != p then incr bad
    done;
    !bad
end

module Bigarray_addr = struct
  (* Addresses into the data of a bigarray are offsets from its data pointer,
     which is outside the heap, so they are plain pointers rather than GC
     pointers. The loops read and write through them, with collections in the
     loop of [sum], which the addresses are never live across. *)

  open Bigarray

  let[@inline never] [@local never] sum ~(gc : unit -> unit)
      (a : (int, int_elt, c_layout) Array1.t) =
    let s = ref 0 in
    for i = 0 to Array1.dim a - 1 do
      gc ();
      s := !s + Array1.unsafe_get a i
    done;
    !s

  let[@inline never] [@local never] fill (a : (int, int_elt, c_layout) Array1.t) =
    for i = 0 to Array1.dim a - 1 do
      Array1.unsafe_set a i i
    done
end

module Dead_args = struct
  (* Arguments of a call are not GC roots of the caller unless it uses them after
     the call: as with the native backend, the callee decides how long they
     live. *)

  let[@inline never] [@local never] make w =
    let a = Array.make 1000 0 in
    Weak.set w 0 (Some a);
    a

  (* Not a tail call, so that this frame is live during the call. *)
  let[@inline never] [@local never] test () =
    let w = Weak.create 1 in
    let alive = Gc_roots_lib.drop_and_check (make w) w in
    Sys.opaque_identity alive
end
