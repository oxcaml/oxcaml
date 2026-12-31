(* TEST *)

let rec x = let _y = [| |] in ();;

type 'a mlist = Nil | Cons of { hd : 'a; mutable tl : 'a mlist }

(* Local, since [mlist] is invariant: at toplevel, [x]'s type would have a
   non-generalizable type variable. *)
let () =
  let rec x = let y = [| |] in Cons { hd = y; tl = x } in
  ignore x
;;
