(* TEST
 readonly_files = "lib.mli lib.ml wrapped.mli wrapped.ml";
 setup-ocamlopt.byte-build-env;
 module = "lib.mli";
 ocamlopt.byte;
 module = "lib.ml";
 ocamlopt.byte;
 flags = "-upstream-source";
 module = "wrapped.mli";
 ocamlopt.byte;
 module = "wrapped.ml";
 ocamlopt.byte;
 module = "run.ml";
 ocamlopt.byte;
 unset module;
 program = "${test_build_directory}/run.exe";
 all_modules = "lib.cmx wrapped.cmx run.cmx";
 ocamlopt.byte;
 run;
 check-program-output;
*)

(* Partial applications of functions with local parameters are heap-allocated
   closures, whether the function is used directly or through a coerced
   module: they outlive the frame that made them. *)

let acc = Lib.create ()

let counter = Atomic.make 0

let strings : (string -> unit) list ref = ref []

let ints : (int -> unit) list ref = ref []

let subs : (int -> Wrapped.Sub.t) list ref = ref []

let[@inline never] stash () =
  strings :=
    [ Lib.add acc;
      Wrapped.add acc;
      (fun s -> Wrapped.add_sub acc s 0 1);
      Buffer.add_string (Buffer.create 1) ];
  ints := [ Lib.atomic_add counter; Wrapped.atomic_add counter ];
  subs := [ Wrapped.Sub.make "abc" ]

let[@inline never] rec clobber n =
  if n = 0 then 0 else 1 + clobber (n - 1) + String.length (string_of_int n)

let table = [ "add", Wrapped.add; "sub", (fun b s -> Wrapped.add_sub b s 1 1) ]

let () =
  stash ();
  ignore (Sys.opaque_identity (clobber 10_000));
  Gc.full_major ();
  List.iter (fun f -> f "ab") !strings;
  List.iter (fun f -> f 20) !ints;
  (List.assoc "sub" table) acc "xyz";
  List.iter (Lib.add acc) [ "c"; "d" ];
  Lib.protect ~finally:(fun () -> Lib.add acc "!") (fun () -> ());
  Printf.printf "%d %d %d\n" (Lib.sum acc) (Atomic.get counter)
    (List.fold_left (fun n f -> n + Wrapped.Sub.get (f 1)) 0 !subs)

(* A known change of behavior. [Lib.staged] counts the times that it receives
   its first argument, as [fun s -> incr calls; fun () -> !calls] would.
   Without the flag, [next] is the result of one such call and returns the
   same number each time. Here [next] is a partial application of the
   eta-expansion of [Lib.staged], so each call of [next] counts again. *)

let () =
  let next = Lib.staged "x" in
  let first = next () in
  let second = next () in
  Printf.printf "%d %d\n" first second

let () =
  let next = Wrapped.staged "x" in
  let first = next () in
  let second = next () in
  Printf.printf "%d %d\n" first second
