(* TEST
 flags = "-kind-verbosity 2";
 oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/verbosity/verbosity2.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t : any
[%%expect.type {|
type t
  : any
      mod local
          unforkable
          yielding
          once
          unique
          stateful
          read_write
          nonportable
          uncontended
          static
          internal
|}]

type 'a t : value mod portable external_ with 'a @@ external_
[%%expect.type {|
type 'a t
  : value separable non_null
      mod portable
          external_
          local
          unforkable
          yielding
          once
          unique
          stateful
          read_write
          uncontended
          static
      with 'a @@ external_
|}]
