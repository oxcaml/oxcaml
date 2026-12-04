(* TEST *)

open Effect
open Effect.Deep

type _ t += Foo : int -> int t

let r =
  try_with perform (Foo 3)
  { effc = fun (type a) (e : a t) ->
      match e with
      | Foo i -> This (fun (k : (a,_) continuation) ->
          try_with (Obj.magic_many (fun x -> continue k x)) (i+1)
          { effc = fun (type a) (e : a t) ->
              match e with
              | Foo i -> This (fun k -> failwith "NO")
              | e -> Null })
      | e -> Null }

let () = Printf.printf "%d\n" r
