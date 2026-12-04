(* TEST
 include eval;
 flags = "-extension runtime_metaprogramming";
 split [
 | codegen_variant = "base";
 | codegen_variant = "fp";
 | codegen_variant = "sc";
 | codegen_variant = "poll";
 | codegen_variant = "fp-sc";
 | codegen_variant = "fp-poll";
 | codegen_variant = "poll-sc";
 | codegen_variant = "fp-poll-sc";
 | codegen_variant = "asan-fp";
 | codegen_variant = "asan-fp-poll";
 ]
 variant_available;
 compiler_directory_suffix = ".${codegen_variant}";
 native;
*)

#syntax quotations on

(* Like include_ocamlcommon.ml, for [include eval]: a program built for a
   codegen variant is linked with that variant's build of eval and of the
   compiler's libraries, and the code that it compiles in process is code
   for that variant, like the program itself. *)

let () =
  let fib : int -> int =
    Eval.eval
      <[ let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2) in
         fib ]>
  in
  Printf.printf "fib 20 = %d\n" (fib 20)
