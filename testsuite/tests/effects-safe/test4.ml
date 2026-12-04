(* TEST *)

open Effect
open Effect.Deep
open Effect.Deep.Safe

type _ t += Foo : int -> int t

let r =
  try_with (fun h eff -> Effect.Safe.perform h eff [@nontail]) (Foo 3)
  { effc = fun (type a) (e : a t) ->
      match e with
      | Foo i -> This (fun (k : (a,_) continuation) ->
          try_with (fun _h x -> continue (Obj.magic_unique k) x) (i+1)
          { effc = fun (type a) (e : a t) ->
              match e with
              | Foo i -> This (fun k -> failwith "NO")
              | e -> Null })
      | e -> Null }

let () = Printf.printf "%d\n" r
