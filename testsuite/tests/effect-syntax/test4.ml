(* TEST
  flags += "-keywords 5.3";
*)

open Effect
open Effect.Deep

type _ eff += Foo : int -> int eff

let r =
  match (perform (Foo 3)) with
  | v -> v
  | effect (Foo i), k ->
      begin match continue (Obj.magic_unique k) (i + 1) with
      | v -> v
      | effect (Foo i), k -> failwith "NO"
      end

let () = Printf.printf "%d\n" r
