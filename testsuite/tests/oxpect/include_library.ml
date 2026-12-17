(* TEST
 include stdlib_stable;
 oxpect;
*)

(* The libraries of [include LIB;] are on the load path and linked. *)

let l = Stdlib_stable.Iarray.to_list (Stdlib_stable.Iarray.init 3 Fun.id)
[%%expect.type {|
val l : int list
|}]

let () = List.iter print_int l
[%%expect.output {|
012
|}]
