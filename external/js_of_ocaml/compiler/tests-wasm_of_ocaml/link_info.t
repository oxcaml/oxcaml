With separate compilation, the linker emits the _link_info module, used by
Dynlink and the toplevel, unless linking with --no-dynlink. It holds an array
with an entry per compilation unit, which large programs can make exceed the
size limit of array.new_fixed.

  $ echo 'let () = try raise Not_found with Not_found -> print_endline "ok"' > prog.ml
  $ ocamlc -c prog.ml
  $ wasm_of_ocaml build-runtime -o runtime.wasma
  $ wasm_of_ocaml compile "$(ocamlc -where)/stdlib.cma" -o stdlib.wasma
  $ wasm_of_ocaml compile "$(ocamlc -where)/std_exit.cmo" -o std_exit.wasmo
  $ wasm_of_ocaml compile prog.cmo -o prog.wasmo

  $ wasm_of_ocaml link runtime.wasma stdlib.wasma prog.wasmo std_exit.wasmo -o prog.js
  $ test -f prog.assets/_link_info.wasm && echo present || echo absent
  present
  $ node prog.js
  ok

  $ wasm_of_ocaml link --dynlink runtime.wasma stdlib.wasma prog.wasmo std_exit.wasmo -o prog.js
  $ test -f prog.assets/_link_info.wasm && echo present || echo absent
  present
  $ node prog.js
  ok

  $ rm -rf prog.assets
  $ wasm_of_ocaml link --no-dynlink runtime.wasma stdlib.wasma prog.wasmo std_exit.wasmo -o prog.js
  $ test -f prog.assets/_link_info.wasm && echo present || echo absent
  absent
  $ node prog.js
  ok
