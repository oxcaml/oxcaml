(* TEST
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/effects/dynamic_async_exn.ml: the items of it that
   reach code in typing/ that no other coverage test reaches, compiled with
   ocamlopt.opt. *)

let[@inline never] allocate_bytes finished =
  let b = Bytes.create 42 in
  Gc.finalise_last (fun () ->
      finished := true;
      raise Sys.Break)
    b;
  ref (Some b)

let print_null = function
  | This x -> x
  | Null -> "null"

let print_dyn d = print_null (Dynamic.get d)

let () =
  let d = Dynamic.make () in
  let parent = (Bytes.unsafe_to_string (Bytes.make 4 'x')) in
  Dynamic.with_temporarily d parent ~f:(fun () -> exclave_
    let finished = ref false in
    let r = allocate_bytes finished in
    (try
      Sys.with_async_exns (fun () ->
        r := None;
        (* Bind [d] to [child] and read it so the cache holds
          [d -> child], then allocate until the finaliser raises [Sys.Break]
          asynchronously, unwinding out of this async exn handler. *)
        let child = (Bytes.unsafe_to_string (Bytes.make 4 'y')) in
        Dynamic.with_temporarily d child ~f:(fun () -> exclave_
          Printf.printf "in fiber [expect %s]: %s\n%!" child (print_dyn d);
          while true do
            let _ @ global = Sys.opaque_identity (42, Random.int 42) in
            ()
          done;
          ()) [@nontail])
    with
    | Sys.Break -> assert !finished
    | _ -> assert false);
    (* The bound fiber is gone; [d] must read as [parent] again. *)
    Printf.printf "after async unwind [expect %s]: %s\n%!" parent (print_dyn d))
