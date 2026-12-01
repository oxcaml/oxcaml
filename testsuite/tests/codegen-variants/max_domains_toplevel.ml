(* TEST
 codegen_variant = "+poll";
 variant_available;
 ocamlrunparam = "d=2";
 flags = "-max-domains 1";
 ocamlnat_exit_status = "2";
 toplevel.opt;
*)

(* A native toplevel loads the phrases that it compiles into its own image,
   whose number of domains is fixed when it starts: it does not start with
   a lower limit for the phrases (-max-domains), and names both numbers.
   Here a toplevel with poll insertion is started for two domains. *)
1 + 1;;
