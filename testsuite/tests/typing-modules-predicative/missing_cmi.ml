(* TEST
 flags = "-no-alias-deps -w -49";
 expect;
*)

(* The type of an alias to a unit whose .cmi is missing is unknown, so a
   module type containing the alias may be large. *)
module type T = sig module X = Missing_unit end
module I : sig module type U end = struct module type U = T end
[%%expect{|
module type T = sig module X = Missing_unit end
module I : sig module type U end
|}]
