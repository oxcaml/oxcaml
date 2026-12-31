An option that does not apply to the command is rejected before anything
is written. -lean-task-fibers is accepted by the link of a program whose
Lean code is in an archive, as by any link.

  $ echo 'def lateGreet (s : String) : String := s!"hi {s}"' > Late.lean
  $ ocamlopt_lean -O3 -I _lean -c -no-lean-task-fibers Late.lean > late.log 2>&1
  [2]
  $ grep -o 'only apply when a program is linked' late.log
  only apply when a program is linked
  $ ocamlopt_lean -O3 -I _lean -c -as-parameter Late.lean > late.log 2>&1
  [2]
  $ grep -o -e '-as-parameter, -parameter and -as-argument-for are not' late.log
  -as-parameter, -parameter and -as-argument-for are not
  $ ocamlopt_lean -O3 -I _lean -c -parameter Nowhere Late.lean > late.log 2>&1
  [2]
  $ grep -o -e '-as-parameter, -parameter and -as-argument-for are not' late.log
  -as-parameter, -parameter and -as-argument-for are not
  $ find . -name 'Late.*' | sort
  ./Late.lean
  $ ocamlopt_lean -Oclassic -lean-make-library latelibrary \
  >   -lean-modules Init.Prelude > late.log 2>&1
  [2]
  $ grep -o 'Lean files cannot be compiled in classic mode' late.log
  Lean files cannot be compiled in classic mode
  $ test ! -e latelibrary
  $ cat > lateclient.ml <<END
  > let () =
  >   Lean_program.start ();
  >   print_endline (Late.late_greet "archive")
  > END
  $ ocamlopt_lean -O3 -I _lean -a Late.lean -o late.cmxa
  $ ocamlopt_lean -O3 -I _lean -lean-task-fibers unix.cmxa lean_runtime.cmxa \
  >   _lean/lean_lib.cmxa late.cmxa lateclient.ml -o late.exe
  $ grep -q -a Xfiber_stack_size late.exe
  $ ./late.exe
  hi archive
