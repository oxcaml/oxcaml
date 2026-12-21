The units of Lean's libraries that a command compiles stay compiled when a
later compilation of the same command fails. The next command would
otherwise compile all of them again.

  $ mkdir kept
  $ cat > kept/Kept.lean <<END
  > prelude
  > import Init.Data.Repr
  > def kept (n : Nat) : String := (repr n).pretty
  > END
  $ echo 'let () = print_endline (1 + 1)' > kept/bad.ml
  $ (cd kept && ocamlopt_lean -O3 Kept.lean bad.ml -o kept.exe) > kept.log 2>&1
  [2]
  $ grep -o 'This expression has type int' kept.log
  This expression has type int
  $ ls kept/_lean/Init__Prelude.cmx
  kept/_lean/Init__Prelude.cmx
