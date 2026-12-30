The commands of the quick start of the user guide, exactly as given there,
both with the Lean directory and with a library. They build a Lean program,
and Lean code called from OxCaml, both with a single command and with -c.
The compiler is run as an installed one (see installed_compiler.sh).

  $ . ./installed_compiler.sh
  $ mkdir -p quick/cache quick/library

The Lean directory starts as a copy of lean_seed, so that the modules of
Lean's libraries are not compiled again. The commands are those of the
guide.

  $ cp -R -L ../lean_seed quick/cache/_lean
  $ chmod -R u+w quick/cache/_lean
  $ cat > quick/cache/Hello.lean <<'END'
  > def main (args : List String) : IO UInt32 := do
  >   IO.println s!"hello, {args}"
  >   return 0
  > END
  $ cat > quick/cache/Hi.lean <<'END'
  > def fib : Nat → Nat
  >   | 0 => 0
  >   | 1 => 1
  >   | n + 2 => fib n + fib (n + 1)
  > def greet (name : String) : String := s!"hello, {name}"
  > END

The library of the checks contains Init.Data.Repr but not the whole of
Init, which provides string interpolation.

  $ { printf 'prelude\nimport Init.Data.Repr\n'
  >   sed 's/s!"hello, {name}"/Std.Format.pretty (repr name)/' \
  >     quick/cache/Hi.lean; } > quick/library/Hi.lean
  $ for dir in cache library; do
  >   cat > "quick/$dir/main.ml" <<'END'
  > let () =
  >   Lean_program.start ();
  >   print_endline (Hi.greet "OxCaml");
  >   let n = Hi.fib (Lean_types.Nat.of_int 30) in
  >   print_endline (Lean_types.Nat.to_string n)
  > END
  > done
  $ cd quick/cache
  $ ocamlopt -experimental-lean -O3 Hello.lean -o hello
  $ ./hello world
  hello, [world]
  $ ocamlopt -experimental-lean -O3 Hi.lean main.ml -o hi
  $ ./hi
  hello, OxCaml
  832040
  $ rm Hi.cm* Hi.o main.cm* main.o hi
  $ ocamlopt -experimental-lean -c Hi.lean
  $ ocamlopt -c -I +lean_runtime -I _lean main.ml
  $ ocamlopt -experimental-lean Hi.cmx main.cmx -o hi
  $ ./hi
  hello, OxCaml
  832040

The archive of the Lean directory is found without the current directory
in the search path.

  $ ocamlopt -experimental-lean -nocwd ./Hi.cmx ./main.cmx -o hi_nocwd
  $ ./hi_nocwd
  hello, OxCaml
  832040
  $ cd ../library
  $ lib=../../small_library
  $ ocamlopt -experimental-lean -O3 -lean-library "$lib" Hi.lean main.ml -o hi
  $ ./hi
  "OxCaml"
  832040
  $ rm Hi.cm* Hi.o main.cm* main.o hi
  $ ocamlopt -experimental-lean -O3 -c -lean-library "$lib" Hi.lean
  $ ocamlopt -c -I +lean_runtime -I "$lib" main.ml
  $ ocamlopt -experimental-lean -lean-library "$lib" Hi.cmx main.cmx -o hi
  $ ./hi
  "OxCaml"
  832040
