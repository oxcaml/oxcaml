-lean-deps writes a space in the name of a file as ocamldep does, preceded
by a backslash.

  $ mkdir 'deps space'
  $ printf 'def x : Nat := 1\n' > 'deps space/My File.lean'
  $ ocamlopt_lean -lean-deps 'deps space/My File.lean' 2> deps_space.log
  deps\ space/My\ File.lean: Init
