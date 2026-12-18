(* TEST
 script = "sh ${test_source_directory}/shell-env.sh ${ocamlsrcdir}/ocamltest/ocamltest";
 output = "shell-env.output";
 script;
 check-program-output;
*)

(* The shell script that "ocamltest -shell" prints for a test gives the
   commands of the test their environment: it removes a variable that the
   test unsets, and it exports the value of a variable as it is, whatever
   characters the value has. It sends the standard error of a command to
   the file that the test names for it. *)
