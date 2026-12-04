(* TEST *)

open Effect
open Effect.Deep
open Effect.Deep.Safe

type _ t += E : unit t

let () =
  try_with (fun h eff -> Effect.Safe.perform h eff [@nontail]) E
  { effc = fun (type a) (e : a t) ->
      match e with
      | E -> This (fun k ->
          begin match k = k with
          | _ -> assert false
          | exception (Invalid_argument _) -> print_endline "ok"
          end;
          begin match Hashtbl.hash k with
          | _ -> print_endline "ok"
          end)
      | e -> Null }
