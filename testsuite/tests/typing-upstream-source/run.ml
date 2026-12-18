(* TEST
 readonly_files = "lib.mli lib.ml wrapped.mli wrapped.ml";
 {
   setup-ocamlopt.byte-build-env;
   flags = "-extension layout_poly_alpha";
   module = "lib.mli";
   ocamlopt.byte;
   module = "lib.ml";
   ocamlopt.byte;
   flags = "-extension-universe no_extensions";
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
 }{
   setup-ocamlc.byte-build-env;
   flags = "-extension layout_poly_alpha";
   module = "lib.mli";
   ocamlc.byte;
   module = "lib.ml";
   ocamlc.byte;
   flags = "-extension-universe no_extensions";
   module = "wrapped.mli";
   ocamlc.byte;
   module = "wrapped.ml";
   ocamlc.byte;
   module = "run.ml";
   ocamlc.byte;
   unset module;
   program = "${test_build_directory}/run.byte";
   all_modules = "lib.cmo wrapped.cmo run.cmo";
   ocamlc.byte;
   run;
   check-program-output;
 }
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

(* Coercions compose, and apply to the argument and to the result of a
   functor, and to a value defined in this file. *)

module type Plain = sig
  val add : Lib.acc -> string -> unit

  val atomic_add : int Atomic.t -> int -> unit
end

module Composed = ((Lib : Lib.Adder) : Plain)

module Id (X : Plain) : Plain = X

module Argument = Id (Lib)

module Adder (X : sig end) : Lib.Adder = Lib

module Result : Plain = Adder (struct end)

module Functor : functor (X : sig end) -> Plain = Adder

module Functor_result = Functor (struct end)

module Field : sig
  val write : Lib.acc -> string -> unit
end = struct
  let write = Lib.sink.write
end

(* [module type of] gives [wide] the type of its expansion, which takes more
   parameters than a native-code function can. *)

module Typeof : module type of Lib = Lib

let wide : (int -> int) ref = ref (fun n -> n)

let[@inline never] stash_more () =
  strings :=
    [ Composed.add acc;
      Argument.add acc;
      Result.add acc;
      Functor_result.add acc;
      Field.write acc ];
  ints :=
    [ Composed.atomic_add counter;
      Argument.atomic_add counter;
      Result.atomic_add counter;
      Functor_result.atomic_add counter ];
  wide :=
    Typeof.wide (Typeof.create ())
      1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27
      28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48 49 50 51
      52 53 54 55 56 57 58 59 60 61 62 63 64 65 66 67 68 69 70 71 72 73 74 75
      76 77 78 79 80 81 82 83 84 85 86 87 88 89 90 91 92 93 94 95 96 97 98 99
      100 101 102 103 104 105 106 107 108 109 110 111 112 113 114 115 116 117
      118 119 120 121 122 123 124 125 126 127

let () =
  let acc_before = Lib.sum acc in
  let counter_before = Atomic.get counter in
  stash_more ();
  ignore (Sys.opaque_identity (clobber 10_000));
  Gc.full_major ();
  List.iter (fun f -> f "abc") !strings;
  List.iter (fun f -> f 1) !ints;
  Printf.printf "%d %d %d\n"
    (Lib.sum acc - acc_before)
    (Atomic.get counter - counter_before)
    (!wide 128)

(* A known change of behavior. [Lib.staged] counts the times that it receives
   its first argument, as [fun s -> incr calls; fun () -> !calls] would.
   In an OxCaml file, [next] is the result of one such call and returns the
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
