(* TEST
 split [
 | host = "base"; flags = "-enable-poll-insertion";
 | host = "poll"; flags = "-disable-poll-insertion";
 ]
 codegen_variant = "${host}";
 variant_available;
 compiler_reference2 =
   "${test_source_directory}/toplevel_poll_refused.${host}.reference";
 ocamlnat_exit_status = "2";
 toplevel.opt;
*)

(* A native toplevel compiles its phrases for the codegen variant that it
   was built for, and loads them into its own image: it refuses flags that
   select another variant, and names both.  Here the toplevel of base is
   asked for poll insertion, and the toplevel of the variant with poll
   insertion is asked to leave it out. *)
1 + 1;;
