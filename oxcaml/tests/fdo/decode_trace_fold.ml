(* The fold of [Decode_trace.callback], compiled without FDO metadata. *)

let rec fold_left f acc = function
  | [] -> acc
  | x :: l -> fold_left f (f acc x) l
