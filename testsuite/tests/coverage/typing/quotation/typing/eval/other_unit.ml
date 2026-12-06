(* Used by [other_unit_types.ml]: values whose types can't be written
   inside quotations. *)

class c = object method m = 1 end

let id_c (x : #c) = x

let apply_to_unit : ((repr_ 'a). 'a -> unit) -> unit = fun _ -> ()
