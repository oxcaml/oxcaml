(* TEST *)

open Effect
open Effect.Deep

type _ t += Foo : int -> int t

let f () = (perform (Foo 3)) (* 3 + 1 *)
         + (perform (Foo 3)) (* 3 + 1 *)

let r =
  try_with f ()
  { effc = fun (type a) (e : a t) ->
      match e with
      | Foo i -> This (fun (k : (a, _) continuation) ->
          try_with (Obj.magic_many (fun x -> continue k x)) (i + 1)
          { effc = fun (type a) (e : a t) ->
              match e with
              | Foo i -> This (fun k -> failwith "NO")
              | _ -> Null })
      | e -> Null }

let () = Printf.printf "%d\n" r
