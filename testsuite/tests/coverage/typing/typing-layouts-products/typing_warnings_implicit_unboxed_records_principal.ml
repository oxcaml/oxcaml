(* TEST
 flags = " -w +A -strict-sequence";
 flags += " -w -70";
 flags += " -principal";
 oxpect;
*)

(* From
   testsuite/tests/typing-layouts-products/typing_warnings_implicit_unboxed_records.ml
   (expect test), with -principal, as the expect tool also runs it: the items of
   it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

(* PR#6235 *)

module P6235' = struct
  type t = { loc : string; }
  type v = { loc : string; x : int; }
  type u = [ `Key of t# ]
  let f = function
    | (_ : u) when false -> ""
    |`Key #{loc} -> loc
end
[%%expect.warn {|
File "_", line 6, characters 12-15:
Warning 42 [disambiguated-name]: this use of loc relies on type-directed
  disambiguation, it will not compile with OCaml 4.00 or earlier.
File "_", line 6, characters 10-16:
Warning 18 [not-principal]: this type-based unboxed record disambiguation is
  not principal.
|}]
