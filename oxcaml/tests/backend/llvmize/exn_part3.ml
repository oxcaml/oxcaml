open Exn_part1
open Exn_part2

let round_trip () =
  try
    raise_exn1_catch_exn2_from_llvm ();
    -1
  with Exn1 n -> n

let () =
  print_endline "catch_exn1_from_llvm";
  catch_exn1_from_llvm ();
  print_endline "catch_exn1_nested_from_llvm";
  catch_exn1_nested_from_llvm ();
  Format.printf "complicated (raise_1 100) %d\n" (complicated (raise_1 100));
  Format.printf "complicated (raise_2): %d\n" (complicated raise_2);
  Format.printf "complicated (raise_3): %d\n" (complicated raise_3);
  Format.printf "round_trip: %d\n" (round_trip ());
  print_endline "raise_in_loop";
  raise_in_loop ();
  print_endline "catch_wildcard";
  catch_wildcard ()

module Exn_gc_main = struct
  let () = print_endline "== exn_gc"

  module Exn_gc = Exn_part2.Exn_gc

  let () =
    let check name f =
      Printf.printf "%s: minor %d, compact %d\n" name (f ~gc:Gc.minor)
        (f ~gc:Gc.compact)
    in
    check "live_in_handler" (fun ~gc -> Exn_gc.live_in_handler ~gc 100);
    check "mutable_in_handler" (fun ~gc -> Exn_gc.mutable_in_handler ~gc 100);
    check "nested" (fun ~gc -> Exn_gc.nested ~gc 10);
    check "loop" (fun ~gc -> Exn_gc.loop ~gc 30);
    Printf.printf "notrace: %d\n" (Exn_gc.notrace 5);
    Printf.printf "from_c: %d %d\n" (Exn_gc.from_c "42") (Exn_gc.from_c "abc")
end

module Raise_young_main = struct
  let () = print_endline "== raise_young"

  module Raise_young = Exn_part2.Raise_young

  let () =
    match Raise_young.raise_fresh 1 with
    | () -> print_endline "no exception"
    | exception Raise_young.E r ->
      let a = Sys.opaque_identity (ref 100) in
      let b = Sys.opaque_identity (ref 200) in
      Printf.printf "%d %d %d\n" !r !a !b

  let () = Printf.printf "%d\n" (Raise_young.catch_local 2)
end

module Raise_ds_main = struct
  let () = print_endline "== raise_ds"

  module Raise_ds = Exn_part2.Raise_ds

  (* Native handlers of raises in LLVM code, including the runtime's for
     [Fun.protect] and effect handlers *)

  let allocate () =
    let l = List.init 10_000 (fun i -> Sys.opaque_identity (ref i)) in
    Gc.minor ();
    List.length l

  let () =
    match Raise_ds.f 1 with
    | _ -> print_endline "no exception"
    | exception Raise_ds.E t ->
      let s = Raise_ds.sum t in
      Printf.printf "caught %d %d\n" s (allocate ())

  let () =
    match
      Fun.protect
        ~finally:(fun () -> Printf.printf "finally %d\n" (allocate ()))
        (fun () -> Raise_ds.f 2)
    with
    | _ -> print_endline "no exception"
    | exception Raise_ds.E t ->
      let s = Raise_ds.sum t in
      Printf.printf "caught %d %d\n" s (allocate ())

  let () =
    match Effect.Deep.try_with Raise_ds.f 3 { effc = (fun _ -> None) } with
    | _ -> print_endline "no exception"
    | exception Raise_ds.E t ->
      let s = Raise_ds.sum t in
      Printf.printf "caught %d %d\n" s (allocate ())
end
