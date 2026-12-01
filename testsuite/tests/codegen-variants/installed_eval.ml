(* TEST
 flags = "-extension runtime_metaprogramming -uses-metaprogramming";
 libraries = "eval";
 split [
 | codegen_variant = "base"; arguments = "unpolled";
 | codegen_variant = "fp"; arguments = "unpolled";
 | codegen_variant = "sc"; arguments = "unpolled";
 | codegen_variant = "fp-sc"; arguments = "unpolled";
 | codegen_variant = "asan-fp"; arguments = "unpolled";
 | codegen_variant = "poll"; arguments = "polled"; multicore;
 | codegen_variant = "fp-poll"; arguments = "polled"; multicore;
 | codegen_variant = "poll-sc"; arguments = "polled"; multicore;
 | codegen_variant = "fp-poll-sc"; arguments = "polled"; multicore;
 | codegen_variant = "asan-fp-poll"; arguments = "polled"; multicore;
 ]
 variant_available;
 file = "${stdlib}/eval.cmxa";
 file-exists;
 compiler_directory_suffix = ".${codegen_variant}";
 native;
*)

#syntax quotations on

(* A program that uses eval can be built for every codegen variant of one
   installation: the linker takes eval's support libraries from the library
   tree of the selected variant, and the code that eval compiles is code for
   that variant. A program built with poll insertion may have several
   domains and still evaluates code, which is compiled with poll insertion
   too. *)

let () =
  if String.equal Sys.argv.(1) "polled"
  then Domain.join (Domain.spawn (fun () -> ()));
  let sum : int -> int =
    Eval.eval <[ fun n -> List.fold_left ( + ) 0 (List.init n succ) ]>
  in
  Printf.printf "sum 100 = %d\n" (sum 100)
