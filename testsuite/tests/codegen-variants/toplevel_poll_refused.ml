(* TEST
 codegen_variant = "base";
 variant_available;
 flags = "-enable-poll-insertion";
 ocamlnat_exit_status = "2";
 toplevel.opt;
*)

(* A native toplevel compiles its phrases for the codegen variant that it
   was built for, and loads them into its own image: it refuses flags that
   select another variant, here one with poll insertion for the toplevel
   of base, and names both. *)
1 + 1;;
