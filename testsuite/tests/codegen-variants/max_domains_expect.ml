(* TEST
 flags = "-I ${ocamlsrcdir}/utils";
 codegen_variant = "+poll";
 variant_available;
 ocamlrunparam = "d=2";
 expect.opt;
*)

(* The number of domains that a program may have is fixed when it starts.
   A program that compiles code and loads it into its own image refuses to
   compile under a lower limit (-max-domains), and names both numbers.  The
   native toplevel checks this when it starts (max_domains_toplevel.ml);
   this test goes through the check of each phrase, which eval and the JIT
   share, in an expect.opt with poll insertion that is started for two
   domains.  A limit of two is accepted, and the phrase that sets the
   lower limit is compiled before it. *)

let () = Clflags.max_domains := Some 2
[%%expect{|
|}]

let () = Clflags.max_domains := Some 1
[%%expect{|
|}]

let refused = ()
[%%expect{|
Uncaught exception: Failure("this executable allows 2 domains and cannot compile and load phrases with -max-domains 1 into its own image")

|}]
