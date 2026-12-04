(* TEST *)

open Effect
open Effect.Deep

type _ t += F : string t

let handle comp =
  Gc.compact ();
  try_with comp ()
    { effc = fun (type a) (e : a t) ->
      Gc.compact ();
      match e with
      | F -> This (fun (k : (a,_) continuation) ->
        Gc.compact (); continue k "Hello, world!")
      | _ -> Null }

let () = handle (fun () ->
  Gc.compact (); print_endline (perform F ^ (" " ^ perform F)))
