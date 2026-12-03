(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/any_in_variant.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module All_void_in_module = struct
  type (_ : any, _ : any) type_equal =
    | T : ('a : any). ('a, 'a) type_equal

  module M : sig
    type v : any
    (* annotate [v] as [void] and the program works *)
    type t = A of v | B
    (* outside the module, [A] is a block *)
    val a : t
    val expose : (v, unit#) type_equal
  end = struct
    type v = unit#
    (* inside the module, [A] is an immediate *)
    type t = A of v [@immediate_all_void_constructor] | B
    let a = A #()
    let expose = T
  end

  let () =
    let T = M.expose in
    match M.a with
    | A _ -> print_endline "ok"
    | B -> assert false
end
[%%expect.error {|
File "_", lines 11-17, characters 8-5:
Error: Signature mismatch:
       Modules do not match:
         sig
           type v = unit#
           type t = A of v [@immediate_all_void_constructor] | B
           val a : t
           val expose : ('a : any). ('a, 'a) type_equal
         end
       is not included in
         sig
           type v : any
           type t = A of v | B
           val a : t
           val expose : (v, unit#) type_equal
         end
       Type declarations do not match:
         type t = A of v [@immediate_all_void_constructor] | B
       is not included in
         type t = A of v | B
       Constructors do not match:
         A of v
       is not the same as:
         A of v
       The first has a fixed representation and the second doesn't.
       Hint: Is there a type that has a representable layout in the first
         but has layout any in the second?
       File "<phrase_0>", line 7, characters 4-23: Expected declaration
       File "<phrase_0>", line 14, characters 4-57: Actual declaration
|}]
