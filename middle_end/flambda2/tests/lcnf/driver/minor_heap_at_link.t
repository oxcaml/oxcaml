The link of a program whose entry point the driver generates gives every
domain, from its start, the minor heap that the runtime chooses, unless
-ocamlrunparam sets the size. A domain would otherwise run a collection to
enlarge its minor heap as it starts. The link of a program whose entry
point is OxCaml code does not set the size.

  $ echo 'def main : IO Unit := IO.println "heap"' > Heapmain.lean
  $ echo 'def heapGreeting : String := "host"' > Heaplib.lean
  $ cat > heap_host.ml <<END
  > let () =
  >   Lean_program.start_in_host ();
  >   print_endline Heaplib.heap_greeting
  > END
  $ ocamlopt_lean -O3 -I _lean Heapmain.lean -o heapmain.exe
  $ ocamlopt_lean -O3 -I _lean -ocamlrunparam s=4M Heapmain.cmx -o heapset.exe
  $ ocamlopt_lean -O3 -I _lean Heaplib.lean heap_host.ml -o heaphost.exe
  $ ./heapmain.exe
  heap
  $ ./heapset.exe
  heap
  $ ./heaphost.exe
  host

The parameters of the runtime that the link records in each program:

  $ grep -q -a 'Xfiber_stack_size=1M,s=8M' heapmain.exe
  $ grep -q -a 's=4M,Xfiber_stack_size=1M' heapset.exe
  $ grep -q -a ',s=8M' heapset.exe
  [1]
  $ grep -q -a ',s=8M' heaphost.exe
  [1]
