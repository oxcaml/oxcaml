(* TEST
 flags = "-extension laws -allow-laws -dlaws -stop-after typing";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* A test refers to the items of a compiled file through its unit. The export
   prefixes each item with the name of the unit, here [Export_unit]. *)

let rev = List.rev
let same_list (xs : int list) ys = xs = ys
law_? rev_rev (xs : int list) : same_list (rev (rev xs)) xs

(* A test also applies a functor of the file through the unit, so the scope of
   the law names the functor with the unit ([Export_unit.Make]). *)

module Make (Key : sig type t val equal : t -> t -> bool end) = struct
  type 'a t = (Key.t * 'a) list
  let add k v (m : 'a t) : 'a t = (k, v) :: m
  let mem k (m : 'a t) = List.exists (fun (k', _) -> Key.equal k k') m
  law_? mem_add (k : Key.t) (v : 'a) (m : 'a t) : mem k (add k v m)
end
