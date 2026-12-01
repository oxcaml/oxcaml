(* TEST
 readonly_files = "link_guard_main.c max_domains_host.ml";
 limits = "sh ${test_source_directory}/max_domains.sh";
 {
   codegen_variant = "+poll";
   variant_available;
   compiler_directory_suffix = ".polled";
   setup-ocamlopt.byte-build-env;
   module = "max_domains.ml";
   ocamlopt.byte;
   {
     file = "${ocamlsrcdir}/tools/ocamlobjinfo";
     file-exists;
     script = "${limits} polled";
     script;
     reference = "${test_source_directory}/max_domains.polled.reference";
     check-program-output;
   }{
     no-tsan;
     output = "by-hand.output";
     script = "${limits} by-hand";
     script;
     reference = "${test_source_directory}/max_domains.by-hand.reference";
     check-program-output;
   }{
     shared-libraries;
     native-dynlink;
     file = "${ocamlsrcdir}/tools/ocamlobjinfo";
     file-exists;
     output = "plugin.output";
     script = "${limits} plugin";
     script;
     reference = "${test_source_directory}/max_domains.plugin.reference";
     check-program-output;
   }
 }{
   codegen_variant = "-poll";
   variant_available;
   compiler_directory_suffix = ".unpolled";
   setup-ocamlopt.byte-build-env;
   module = "max_domains.ml";
   ocamlopt.byte;
   script = "${limits} unpolled";
   script;
   reference = "${test_source_directory}/max_domains.unpolled.reference";
   check-program-output;
 }
*)

(* ocamlopt -max-domains <n> says that the code it compiles must not run in
   a program with more than n domains. The limit is recorded with each
   unit, and the limit of a program is the lowest one of the units linked
   into it and of the link itself: through an archive, a pack, the
   OCAMLPARAM key, and an object file that -output-obj writes for a link
   by hand. The runtime never gives the program more domains than that:
   the limit lowers the default of a program with poll insertion, and
   replaces a larger d= of OCAMLRUNPARAM, with a warning. It raises
   nothing: without poll insertion a program still has one domain unless
   OCAMLRUNPARAM gives it more.

   Dynlink refuses a plugin with a unit whose limit, or the limit of the
   link that made the plugin, is lower than the number of domains that the
   program started with.

   This file is the unit that reports, at the end of each program that the
   script links. *)

let () =
  let spawn =
    match Domain.spawn (fun () -> ()) with
    | domain ->
      Domain.join domain;
      "a domain was spawned"
    | exception Failure message -> message
  in
  Printf.printf "%d (%s)\n%!" Domain.max_domain_count spawn
