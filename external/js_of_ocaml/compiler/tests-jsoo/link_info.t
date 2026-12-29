With separate compilation, the linker emits the call to caml_set_link_info,
used by Dynlink and the toplevel, unless linking with --no-dynlink, as
wasm_of_ocaml does for its _link_info module.

  $ echo 'let () = try raise Not_found with Not_found -> print_endline "ok"' > prog.ml
  $ ocamlc -c prog.ml
  $ js_of_ocaml build-runtime -o runtime.js
  $ js_of_ocaml compile "$(ocamlc -where)/stdlib.cma" -o stdlib.cma.js
  $ js_of_ocaml compile "$(ocamlc -where)/std_exit.cmo" -o std_exit.js
  $ js_of_ocaml compile prog.cmo -o prog.cmo.js

  $ js_of_ocaml link runtime.js stdlib.cma.js prog.cmo.js std_exit.js -o prog.js
  $ grep -q 'caml_set_link_info(\[' prog.js && echo present || echo absent
  present
  $ node prog.js
  ok

  $ js_of_ocaml link --dynlink runtime.js stdlib.cma.js prog.cmo.js std_exit.js -o prog.js
  $ grep -q 'caml_set_link_info(\[' prog.js && echo present || echo absent
  present
  $ node prog.js
  ok

  $ js_of_ocaml link --no-dynlink runtime.js stdlib.cma.js prog.cmo.js std_exit.js -o prog.js
  $ grep -q 'caml_set_link_info(\[' prog.js && echo present || echo absent
  absent
  $ node prog.js
  ok
