(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(*****************************)
(* Immediate64 layout errors *)

(* Separability_check *)
(* Only used within [Result.is_ok] and not thrown as an exception *)
