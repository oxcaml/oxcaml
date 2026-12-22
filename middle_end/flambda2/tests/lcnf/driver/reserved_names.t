The interface of a module whose declarations are named after the keywords
of OxCaml, and after the types of its initial environment, compiles. The
compiler gives such a declaration another name (see Lean_interface): a
keyword is not an identifier, and a type named after a predefined type
would replace that type in the rest of the interface. The names come from
the compiler. The keywords are the string literals in the source of the
lexer that Lexer.is_keyword accepts, and the types are those that Predef
enumerates. One module has the types and the fields, and another has the
values and the type variables: a Lean module cannot have a type and a value
of the same name.

The program that prints the two modules is reserved_names.ml, which dune
builds with the libraries of the compiler.

  $ ./reserved_names.exe ../../../../../parsing/lexer.mll types \
  >   > Reservedtypes.lean
  $ ./reserved_names.exe ../../../../../parsing/lexer.mll values \
  >   > Reservedvalues.lean
  $ ocamlopt_lean -O3 -I _lean -c Reservedtypes.lean
  $ ocamlopt_lean -O3 -I _lean -c Reservedvalues.lean

The module declares a type for the Lean type STRING, which is not the type
of text.

  $ echo 'let (_ : string) = Reservedtypes.text' > reserved_client.ml
  $ ocamlopt_lean -O3 -I _lean -c reserved_client.ml
