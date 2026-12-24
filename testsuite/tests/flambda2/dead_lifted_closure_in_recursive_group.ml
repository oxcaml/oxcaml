(* TEST
 flambda2;
 native;
*)

[@@@ocaml.flambda_o3]

(* From issue #8820.

   The closure for [fun k -> k v] is lifted, with the variable for [v] bound
   by a symbol projection from the closure symbol of [f]. After inlining, this
   closure is dead: only older versions of the code of [fun x -> b ...], which
   get deleted, refer to it.

   Lifted constants are sorted into strongly connected components, using
   their free names. The dead closure is in the same component as [f]: it
   depends on the closure symbol of [f] via the symbol projection, and the
   code of [f] depends on it via the code that gets deleted. Previously the
   whole component was placed, so the dead closure was defined, but its code
   was not live and was deleted. This caused a fatal error in [To_cmm]: "code
   ID ... not bound". *)

let v = Sys.opaque_identity 0

let f () =
  let map m f = fun k -> m (fun x -> k (f x)) in
  let both a b = fun k -> a (fun x -> b (fun y -> k (x, y))) in
  let m =
    map
      (both
         (if Sys.opaque_identity true then fun _ -> 'c' else fun k -> k 0)
         (fun k -> k v))
      (fun _ -> 'a')
  in
  m (fun c -> c)

let () = print_char (f ())
