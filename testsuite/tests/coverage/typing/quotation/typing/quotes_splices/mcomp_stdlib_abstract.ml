(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quotes_splices/mcomp_stdlib_abstract.ml, an expect test. *)

#syntax quotations on

(** Compatibility ([mcomp]) of a quoted abstract type with another type.
    [_ Queue.t] is from the standard library, so it can be used inside
    quotations; it has a parameter, so it is not instantiable, and a GADT
    match only checks that the two sides may be equal. An abstract type may
    be equal to anything, so all these patterns are accepted. **)

(* CR quoted-kinds: the kinds of quoted types are not checked yet, so these
   compare a quote-kinded type with a value-kinded one. *)

let f = fun (Type.Equal : (<[int Queue.t]>, int -> int) Type.eq) -> ()
[%%expect.type {|
val f : (<[int Queue.t]>, int -> int) Type.eq -> unit
|}]

let f = fun (Type.Equal : (int -> int, <[int Queue.t]>) Type.eq) -> ()
[%%expect.type {|
val f : (int -> int, <[int Queue.t]>) Type.eq -> unit
|}]

let f = fun (Type.Equal : (<[int Queue.t]>, int Queue.t) Type.eq) -> ()
[%%expect.type {|
val f : (<[int Queue.t]>, int Queue.t) Type.eq -> unit
|}]

