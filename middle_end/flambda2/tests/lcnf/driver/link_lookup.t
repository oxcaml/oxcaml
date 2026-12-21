When linking, a unit compiled from Lean is looked up in the load path, as
the linker does. The libraries that Lean code needs are placed before the
OxCaml code that precedes the first such unit, so that this code can use
them too.

  $ mkdir lookup
  $ echo 'def main : IO Unit := IO.println "looked up"' > lookup/Lookup.lean
  $ ocamlopt_lean -O3 -I _lean -c lookup/Lookup.lean
  $ echo 'let () = ignore (Lean_types.Nat.of_int 1)' > early.ml
  $ ocamlopt_lean -O3 -I _lean -I lookup early.ml Lookup.cmx -o lookup.exe
  $ ./lookup.exe
  looked up

Likewise when the current directory is not searched.

  $ ocamlopt_lean -O3 -I _lean -nocwd -I lookup Lookup.cmx -o lookup_nocwd.exe
  $ ./lookup_nocwd.exe
  looked up

The entry point is compiled against the interface beside the unit, not
against one of the same name in the current directory.

  $ mkdir lookup_cwd
  $ cd lookup_cwd
  $ echo 'val unrelated : int' > Lookup.mli
  $ ocamlopt_lean -c Lookup.mli
  $ ocamlopt_lean -O3 -I ../_lean -lean-dir ../_lean ../lookup/Lookup.cmx \
  >   -o lookup_entry.exe
  $ ./lookup_entry.exe
  looked up

Likewise, an interface in a directory given by OCAMLPARAM is not used.

  $ OCAMLPARAM=I=.,_ ocamlopt_lean -O3 -I ../_lean -lean-dir ../_lean \
  >   ../lookup/Lookup.cmx -o lookup_param.exe
  $ ./lookup_param.exe
  looked up
