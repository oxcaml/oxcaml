An argument of -leanopt must be one argument of the form -Dname=value,
which sets an option of Lean. A command that is given a .lean file is
rejected for any other argument, wherever the argument is on the command
line, before Lean runs and before anything is written. The second command
below names a Lean executable that does not exist, and the error is the
same.

  $ echo 'def firstOf (x y : Nat) : Nat := x' > Picks.lean
  $ echo 'let twice x = 2 * x' > plain.ml
  $ printf '%s\n' -leanopt --json - Picks.lean > arguments
  $ printf '%s\0' -leanopt --setup=setup.json Picks.lean > arguments0
  $ touch refused.log before after
  $ find . | sort > before
  $ ocamlopt_lean -O3 -I _lean -c -leanopt --deps Picks.lean > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only an argument' refused.log
  -leanopt --deps: -leanopt accepts only an argument
  $ grep -o 'of the form -Dname=value, which sets an option of Lean' refused.log
  of the form -Dname=value, which sets an option of Lean
  $ grep -o -e '-lean-allow-unsupported-options passes every argument' \
  >   refused.log
  -lean-allow-unsupported-options passes every argument
  $ grep -o 'no longer tell which compilation of a module a unit contains' \
  >   refused.log
  no longer tell which compilation of a module a unit contains
  $ ocamlopt_lean -O3 -I _lean -c Picks.lean -leanopt --setup=setup.json \
  >   -lean /nonexistent/lean > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt --setup=setup.json: -leanopt accepts only
  $ ocamlopt_lean -O3 -I _lean -c -leanopt -D \
  >   -leanopt linter.unusedVariables=false Picks.lean > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt -D: -leanopt accepts only
  $ ocamlopt_lean -O3 -I _lean -c -leanopt -Dlinter.unusedVariables \
  >   Picks.lean > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt -Dlinter.unusedVariables: -leanopt accepts only
  $ ocamlopt_lean -O3 -I _lean -c -leanopt -D=false Picks.lean \
  >   > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt -D=false: -leanopt accepts only

The first argument that is not of the form is the one that is named. An
OxCaml file that comes before the Lean file is not compiled.

  $ ocamlopt_lean -O3 -I _lean -c -leanopt -Dlinter.unusedVariables=false \
  >   -leanopt --json -leanopt --deps plain.ml Picks.lean > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt --json: -leanopt accepts only

-lean-deps is given .lean files, so the rule applies to it.

  $ ocamlopt_lean -lean-deps -leanopt --deps Picks.lean > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt --deps: -leanopt accepts only

The rule applies however the .lean file is given: after -, which makes
the next argument a file, or in a file of arguments of -args or -args0.

  $ ocamlopt_lean -O3 -I _lean -c -leanopt --deps - Picks.lean \
  >   > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt --deps: -leanopt accepts only
  $ ocamlopt_lean -O3 -I _lean -c plain.ml -args arguments > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt --json: -leanopt accepts only
  $ ocamlopt_lean -O3 -I _lean -c plain.ml -args0 arguments0 \
  >   > refused.log 2>&1
  [2]
  $ grep -o -e '-leanopt [^ ]*: -leanopt accepts only' refused.log
  -leanopt --setup=setup.json: -leanopt accepts only
  $ find . | sort > after
  $ cmp before after

A command without a .lean file passes no option to Lean, and is not
rejected for the arguments of -leanopt.

  $ ocamlopt_lean -O3 -c -leanopt --deps plain.ml
  $ ls plain.cmx
  plain.cmx

A file given with -impl is compiled as OxCaml code, whatever its name.
Lean does not run for it, so the command is not one with a .lean file.

  $ cp plain.ml Twice.lean
  $ ocamlopt_lean -O3 -c -leanopt --deps -lean /nonexistent/lean \
  >   -impl Twice.lean
  $ ls Twice.cmx
  Twice.cmx

An argument of the form reaches Lean. Lean warns of the variable of the
module that is not used, and names the linter that reports it, unless
the option disables that linter. The
value can be empty: Lean accepts any value for an option that starts with
weak and that it does not know.

  $ ocamlopt_lean -O3 -I _lean -c Picks.lean > default.log 2>&1
  $ grep -c 'linter.unusedVariables' default.log
  1
  $ ocamlopt_lean -O3 -I _lean -c -leanopt -Dlinter.unusedVariables=false \
  >   -leanopt -Dweak.arguments.of.leanopt= Picks.lean > accepted.log 2>&1
  $ grep -c 'linter.unusedVariables' accepted.log
  0
  [1]

The same holds for a .lean file given after -.

  $ rm Picks.cmx
  $ ocamlopt_lean -O3 -I _lean -c -leanopt -DautoImplicit=false \
  >   -leanopt -Dlinter.unusedVariables=false - Picks.lean > dash.log 2>&1
  $ grep -c 'linter.unusedVariables' dash.log
  0
  [1]
  $ ls Picks.cmx
  Picks.cmx

With -lean-allow-unsupported-options, every argument is passed to Lean,
whether the flag comes before or after it. The two arguments -D and
name=value set the option, and --json makes Lean print the warning as
JSON.

  $ ocamlopt_lean -O3 -I _lean -c -leanopt -D \
  >   -leanopt linter.unusedVariables=false -lean-allow-unsupported-options \
  >   Picks.lean > allowed.log 2>&1
  $ grep -c 'linter.unusedVariables' allowed.log
  0
  [1]
  $ ocamlopt_lean -O3 -I _lean -c -lean-allow-unsupported-options \
  >   -leanopt --json Picks.lean > json.log 2>&1
  $ grep -o '"severity":"warning"' json.log
  "severity":"warning"

The unit of the last compilation links and runs.

  $ cat > picks_client.ml <<END
  > let () =
  >   Lean_program.start ();
  >   let nat = Lean_types.Nat.of_int in
  >   print_endline (Lean_types.Nat.to_string (Picks.first_of (nat 3) (nat 4)))
  > END
  $ ocamlopt_lean -O3 -I _lean Picks.cmx picks_client.ml -o picks.exe
  $ ./picks.exe
  3
