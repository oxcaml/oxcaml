(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds/recursive_module_kinds.ml, an expect test. *)

(* A kind defined by a layout in a recursive module is not cyclic. *)
module rec K : sig
  kind_ k = value & float64
end = K
[%%expect.type {|
module rec K : sig kind_ k = value & float64 end
|}]


(* The kind operators and scannable axes applied to a kind are shown in the
   path of a cycle. *)
module rec M : sig
  kind_ k = M.k addressable
end = M
[%%expect.error {|
File "_", lines 1-2, characters 0-7:
Error: The kind M.k is cyclic:
         M.k = M.k addressable
|}]


module rec M : sig
  kind_ k = M.k non_null
end = M
[%%expect.error {|
File "_", lines 1-2, characters 0-7:
Error: The kind M.k is cyclic:
         M.k = M.k non_null
|}]

