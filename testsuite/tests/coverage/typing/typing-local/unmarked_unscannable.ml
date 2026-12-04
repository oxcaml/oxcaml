(* TEST
 flags = "-runtime-variant=d";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-local/unmarked_unscannable.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, compiled
   with ocamlopt.opt. *)

module Mem = struct
  type t : bits64 mod external_ many stateless unyielding

  external create_bytes : nativeint_u -> bytes @ local
    = "" "caml_alloc_local_string"
    [@@noalloc]

  external of_bytes : bytes @ local -> t @ local
    = "" "caml_native_pointer_of_value"
    [@@noalloc] [@@builtin] [@@no_effects] [@@no_coeffects]

  let[@inline] alloc_stack ~len = exclave_
    let bytes = create_bytes len in
    of_bytes bytes

  external get : t @ local -> int64_u = "%unsafe_get_ext_ptr"
  external set : t @ local -> int64_u -> unit = "%unsafe_set_ext_ptr"
end
