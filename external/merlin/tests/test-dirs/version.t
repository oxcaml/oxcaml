  $ $MERLIN single version | revert-newlines | jq .value.magicNumbers
  {
    "cmi_magic_number": "Caml1999I597",
    "ast_intf_magic_number": "Caml1999N597",
    "ast_impl_magic_number": "Caml1999M597",
    "cmt_magic_number": "Caml1999T597",
    "cms_magic_number": "Caml1999S597",
    "index_magic_number": "Merl2023I597"
  }

  $ ocaml-index magic-numbers | jq
  {
    "cmi_magic_number": "Caml1999I597",
    "ast_intf_magic_number": "Caml1999N597",
    "ast_impl_magic_number": "Caml1999M597",
    "cmt_magic_number": "Caml1999T597",
    "cms_magic_number": "Caml1999S597",
    "index_magic_number": "Merl2023I597"
  }

Verify there is no difference between Merlin and Ocaml-index
  $ $MERLIN single version | revert-newlines | jq --sort-keys .value.magicNumbers > merlin-magic-numbers.json
  $ ocaml-index magic-numbers | jq --sort-keys > ocaml-index-magic-numbers.json
  $ diff merlin-magic-numbers.json ocaml-index-magic-numbers.json
