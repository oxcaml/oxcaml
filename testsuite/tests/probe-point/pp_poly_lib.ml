(* A layout-polymorphic function containing a probe point, instantiated in
   another compilation unit. *)

let poly_ hit x =
  [%probe_point "poly" 2];
  x

let counts () = [%probe_point_counts "poly"]
