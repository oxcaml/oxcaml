(* The payload defines [t]; [id] is in scope in it, and [ts] and [S], which
   mention [t], follow it. *)
include [%intf
  type t = { id : id; name : string }

  let to_string t = Printf.sprintf "%d:%s" t.id t.name]

module Make (X : S) = struct
  let total (l : ts) = List.fold_left (fun a t -> a + X.weight t) 0 l
end
