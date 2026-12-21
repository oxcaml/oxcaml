The position preceding a given position in a string is found by moving
back to the first byte of a character, stopping at the start of the
string. OxCaml code can pass a string that contains no such byte. Each
byte of such a string is read as a character of its own. The program
prints the position before 3 in a string of three continuation bytes.

  $ cat > scan_bound.ml <<END
  > let () =
  >   let three = Lean_nat.nat_of_int 3 in
  >   let before = Lean_runtime.lean_string_utf8_prev "\\x80\\x80\\x80" three in
  >   print_endline
  >     (match Lean_nat.nat_to_int_opt before with
  >      | Some n -> string_of_int n
  >      | None -> "big")
  > END
  $ ocamlopt_lean -O3 -I _lean unix.cmxa lean_runtime.cmxa scan_bound.ml \
  >   -o scan_bound.exe
  $ ./scan_bound.exe
  2
