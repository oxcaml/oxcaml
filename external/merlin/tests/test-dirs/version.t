  $ $MERLIN single version | revert-newlines | jq .value.magicNumbers
  {
    "cmi_magic_number": "Caml1999I596",
    "ast_intf_magic_number": "Caml1999N596",
    "ast_impl_magic_number": "Caml1999M596",
    "cmt_magic_number": "Caml1999T596",
    "cms_magic_number": "Caml1999S596",
    "index_magic_number": "Merl2023I596"
  }

  $ ocaml-index magic-numbers | jq
  {
    "cmi_magic_number": "Caml1999I596",
    "ast_intf_magic_number": "Caml1999N596",
    "ast_impl_magic_number": "Caml1999M596",
    "cmt_magic_number": "Caml1999T596",
    "cms_magic_number": "Caml1999S596",
    "index_magic_number": "Merl2023I596"
  }

Verify there is no difference between Merlin and Ocaml-index
  $ $MERLIN single version | revert-newlines | jq --sort-keys .value.magicNumbers > merlin-magic-numbers.json
  $ ocaml-index magic-numbers | jq --sort-keys > ocaml-index-magic-numbers.json
  $ diff merlin-magic-numbers.json ocaml-index-magic-numbers.json
