open Js_of_ocaml

let () =
  let message = Js.string "js_of_ocaml for JSIR from the compiler package" in
  let length : int = Js.Unsafe.get message (Js.string "length") in
  assert (length = 46);
  print_endline (Js.to_string message)
