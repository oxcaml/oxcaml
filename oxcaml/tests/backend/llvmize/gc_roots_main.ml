module Roots = struct
  let () = print_endline "== roots"

  module Gc_roots = Gc_roots.Roots

  let () =
    Printf.printf "minor: %d\n" (Gc_roots.check ~gc:Gc.minor 100);
    Printf.printf "major: %d\n" (Gc_roots.check ~gc:Gc.full_major 100);
    Printf.printf "compact: %d\n" (Gc_roots.check ~gc:Gc.compact 1000)
end

module Derived_ptrs = struct
  let () = print_endline "== derived_ptrs"

  module Derived_ptrs = Gc_roots.Derived_ptrs

  let every n f =
    let count = ref 0 in
    fun () ->
      incr count;
      if !count mod n = 0 then f ()

  (* The arrays are small enough to be allocated in the minor heap, so that minor
     collections move them. *)
  let () =
    let ints = Array.init 200 (fun i -> i) in
    let strings = Array.init 200 (fun i -> String.make (i mod 10) 'x') in
    Printf.printf "ints: %d\n"
      (Derived_ptrs.sum_ints ~gc:(every 20 Gc.minor) ints);
    Printf.printf "ints (compact): %d\n"
      (Derived_ptrs.sum_ints ~gc:(every 50 Gc.compact) ints);
    Printf.printf "strings: %d\n"
      (Derived_ptrs.sum_strings ~gc:(every 20 Gc.minor) strings);
    Printf.printf "strings (compact): %d\n"
      (Derived_ptrs.sum_strings ~gc:(every 50 Gc.compact) strings);
    Printf.printf "static or heap: %d\n"
      (Derived_ptrs.static_or_heap ~gc:(every 5 Gc.minor) 300);
    Printf.printf "static or heap (compact): %d\n"
      (Derived_ptrs.static_or_heap ~gc:(every 25 Gc.compact) 300)
end

module Vector = struct
  let () = print_endline "== vector"

  module Gc_vector = Gc_roots.Vector

  let () =
    let bad = ref 0 in
    let dst = [| 0; 0 |] in
    let refs = (Obj.magic dst : int ref array) in
    for i = 1 to 1000 do
      let x = ref i and y = ref (-i) in
      Gc_vector.f { a = x; b = y } dst;
      if Array.unsafe_get refs 0 != x || Array.unsafe_get refs 1 != y
      then incr bad;
      dst.(0) <- 0;
      dst.(1) <- 0
    done;
    Printf.printf "bad: %d\n" !bad
end

module Xmm = struct
  let () = print_endline "== xmm"

  module Gc_xmm = Gc_roots.Xmm

  external unbox_float : float -> float# = "%unbox_float"

  let count_wrong n =
    let wrong = ref 0 in
    for i = 1 to n do
      let x = Float.of_int i in
      let y = Float.of_int (-i) in
      let x', y' = Gc_xmm.box_both (unbox_float x) (unbox_float y) in
      if x' <> x || y' <> y then incr wrong
    done;
    !wrong

  let () =
    let wrong = Gc_xmm.with_clobbering_gc (fun () -> count_wrong 1000) in
    Printf.printf "wrong: %d\n" wrong
end

module Infix_across_call = struct
  let () = print_endline "== infix_across_call"

  module Infix_across_call = Gc_roots.Infix_across_call

  let () =
    (* A minor collection at sampled allocations, so that the allocations in
       [parse] move the young closures *)
    let tracker =
      { Gc.Memprof.null_tracker with
        alloc_minor =
          (fun _ ->
            Gc.minor ();
            None)
      }
    in
    let profile = Gc.Memprof.start ~sampling_rate:0.05 tracker in
    let acc = ref 0 in
    for i = 1 to 20000 do
      let f =
        Infix_across_call.make
          (Array.init 8 (fun j -> i + j))
          (String.make (i land 15) 'x')
      in
      match f (i land 1023) with
      | Ok v -> acc := !acc + v
      | Error s -> acc := !acc + String.length s
    done;
    Gc.Memprof.stop ();
    Gc.Memprof.discard profile;
    Printf.printf "%d\n" !acc
end

module Comballoc_across_call = struct
  let () = print_endline "== comballoc_across_call"

  module Comballoc_across_call = Gc_roots.Comballoc_across_call

  let () =
    let t = ref 0 in
    for i = 1 to 1000 do
      t := !t + Comballoc_across_call.f i (2 * i)
    done;
    Printf.printf "%d\n" !t
end

module Raw_int = struct
  let () = print_endline "== raw_int"

  module Gc_raw_int = Gc_roots.Raw_int

  let () =
    let sum = ref 0n in
    for i = 1 to 2_000_000 do
      Gc_raw_int.d := if i land 1 = 0 then -1n else 7n;
      sum := Nativeint.add !sum (Gc_raw_int.rem (Nativeint.of_int (i * 2)))
    done;
    Printf.printf "%nd\n" !sum
end

module Ptrtoint = struct
  let () = print_endline "== ptrtoint"

  module Gc_ptrtoint = Gc_roots.Ptrtoint

  let gc () = Gc.minor ()

  let () =
    Printf.printf "stale: %d\n" (Gc_ptrtoint.count_stale ~gc 1000);
    Printf.printf "stale stack args: %d\n"
      (Gc_ptrtoint.count_stale_stack_args ~gc 1000);
    Printf.printf "stale phi: %d\n" (Gc_ptrtoint.count_stale_phi ~gc 1000);
    Printf.printf "stale phi stack args: %d\n"
      (Gc_ptrtoint.count_stale_phi_stack_args ~gc 1000)
end

module Bigarray_addr = struct
  let () = print_endline "== bigarray_addr"

  module Bigarray_addr = Gc_roots.Bigarray_addr

  let () =
    let a = Bigarray.(Array1.create int c_layout 100) in
    let count = ref 0 in
    let gc () =
      incr count;
      if !count mod 25 = 0 then Gc.full_major ()
    in
    Bigarray_addr.fill a;
    Gc.full_major ();
    Printf.printf "%d\n" (Bigarray_addr.sum ~gc a)
end

module Dead_args = struct
  let () = print_endline "== dead_args"

  module Gc_dead_args = Gc_roots.Dead_args

  let () =
    Printf.printf "argument alive during the call: %b\n" (Gc_dead_args.test ())
end
