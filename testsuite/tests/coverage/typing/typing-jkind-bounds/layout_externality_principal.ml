(* TEST
 flags = "-extension small_numbers -no-ikinds -w -181-220";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/layout_externality.ml (expect test,
   the variant with flags "-extension small_numbers -no-ikinds -w -181-220"),
   with -principal, as the expect tool also runs it: the items of it that reach
   code that no other test in stage 1 reaches, converted to oxpect. *)

(* Values are actually treated as having a kind that's [mod external_] *)

module M : sig
  type 'a f : float64 with 'a
  val mk : unit -> string f
end = struct
  type 'a f = #{ x : float# }
  let mk () = #{ x = #1. }
end
[%%expect.type {|
module M : sig type 'a f : float64 with 'a val mk : unit -> string f end
|}]
