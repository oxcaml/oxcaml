module Float32_bits = struct
  let () = print_endline "== float32_bits"

  module Float32_bits = Prims.Float32_bits

  external to_float : float32 -> float = "%floatoffloat32"

  let () =
    Printf.printf "%lx\n" (Float32_bits.to_bits 1.5s);
    Printf.printf "%lx\n" (Float32_bits.to_bits (-1.0s));
    Printf.printf "%f\n" (to_float (Float32_bits.of_bits 0x40490fdbl));
    Printf.printf "%f\n" (to_float (Float32_bits.select true 2.5s 3.5s));
    Printf.printf "%f\n" (to_float (Float32_bits.select false 2.5s 3.5s))
end

module Nothing_return = struct
  let () = print_endline "== nothing_return"

  module Nothing_return = Prims.Nothing_return

  let () =
    Printf.printf "%f\n" (Nothing_return.get_boxed (Some 1.5));
    match Nothing_return.get_boxed None with
    | _ -> print_endline "returned"
    | exception Failure msg -> print_endline msg
end

module Domain_state = struct
  let () = print_endline "== domain_state"

  module Domain_state = Prims.Domain_state

  (* Compares the fields of the domain state read by LLVM code with those read
     natively *)

  external dls_get : unit -> Obj.t = "%dls_get"

  external tls_get : unit -> Obj.t = "%tls_get"

  external thread_self_id : unit -> int = "%thread_self_id"

  let dls_key = Domain.Safe.DLS.new_key (fun () -> 0)

  let tls_key = Domain.Safe.TLS.new_key (fun () -> 0)

  let () =
    (* So that the DLS and TLS states are blocks *)
    Domain.Safe.DLS.set dls_key 1;
    Domain.Safe.TLS.set tls_key 2;
    Printf.printf "dls: %b %b\n"
      (Obj.is_block (dls_get ()))
      (Domain_state.dls () == dls_get ());
    Printf.printf "tls: %b %b\n"
      (Obj.is_block (tls_get ()))
      (Domain_state.tls () == tls_get ());
    Printf.printf "domain index: %b\n"
      (Domain_state.index () = Domain.self_index ());
    Printf.printf "thread id: %b\n" (Domain_state.self_id () = thread_self_id ())
end

module Noalloc = struct
  let () = print_endline "== noalloc"

  module Noalloc = Prims.Noalloc

  let () =
    Printf.printf "add: %d\n" (Noalloc.call_add 20 22);
    Printf.printf "scale: %.1f\n" (Noalloc.call_scale 1.5 4);
    Printf.printf "sum8: %d\n" (Noalloc.call_sum8 ());
    let b = Bytes.make 4 '.' in
    Noalloc.call_fill b;
    Printf.printf "fill: %s\n" (Bytes.to_string b);
    let p = Bytes.of_string "\001\002\003" in
    let q = Bytes.of_string "\010\020\030" in
    let r = Bytes.of_string "\100\200\250" in
    Printf.printf "sum3: %d\n" (Noalloc.call_sum3 p q r);
    let b = Bytes.make 4 '.' in
    Noalloc.fill_loop b;
    Printf.printf "fill_loop: %s\n" (Bytes.to_string b)
end
