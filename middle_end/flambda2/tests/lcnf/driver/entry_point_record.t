The way in which a program runs the main of a Lean module is recorded
together with the digests of the .cmx and object files produced by the
compilation. Both digests are checked when the files are linked. Under
-opaque, modules with different mains can have the same .cmx, and the
check stops the files of one being linked as the program of the other. No
other file is needed to run main.

  $ echo 'def main : IO Unit := IO.println "first"' > Record.lean
  $ ocamlopt_lean -O3 -I _lean -c -opaque Record.lean
  $ mkdir saved
  $ cp Record.cmx Record.cmi Record.o saved/
  $ echo 'def Main : IO Unit := IO.println "second"' > Record.lean
  $ ocamlopt_lean -O3 -I _lean -c -opaque Record.lean
  $ ocamlopt_lean -O3 -I _lean -I saved saved/Record.cmx -o record.exe \
  >   > second.log 2>&1
  [2]
  $ grep -o 'are not the files produced by that compilation' second.log
  are not the files produced by that compilation
  $ cp Record.cmx Record.cmi Record.o saved/
  $ echo 'def main : IO Unit := IO.println "third"' > Record.lean
  $ ocamlopt_lean -O3 -I _lean -c -opaque Record.lean
  $ ocamlopt_lean -O3 -I _lean -I saved saved/Record.cmx -o record.exe \
  >   > third.log 2>&1
  [2]
  $ grep -o 'are not the files produced by that compilation' third.log
  are not the files produced by that compilation
  $ rm _lean/Record.lean-main
  $ ocamlopt_lean -O3 -I _lean Record.cmx -o record.exe
  $ ./record.exe
  third
  $ echo 'cmx 0' > _lean/Record.lean-user
  $ ocamlopt_lean -O3 -I _lean Record.cmx -o record.exe > user.log 2>&1
  [2]
  $ grep -o 'Record.lean-user: unexpected contents' user.log
  Record.lean-user: unexpected contents
