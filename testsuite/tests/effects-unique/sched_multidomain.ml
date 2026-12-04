(* TEST
   { bytecode; }
   { native; }
*)

open Effect
open Effect.Deep

type _ t +=
  | Yield : unit t
  | Fork : (unit -> unit) -> unit t

(* Minimal uniqueness-preserving FIFO queue for continuations *)
type 'a uqueue = { mutable items : 'a list }

let uq_create () = { items = [] }

let uq_push (q : 'a uqueue) (x : 'a @ unique) =
  q.items <- q.items @ [x]

let uq_pop (q : 'a uqueue) : 'a option @ unique =
  match q.items with
  | [] -> None
  | x :: xs ->
    q.items <- xs;
    Some (Obj.magic_unique x)

let test_sched () =
  let q = uq_create () in
  let log = Buffer.create 32 in
  let say s = Buffer.add_string log s in
  let rec dequeue () =
    match uq_pop q with
    | None -> ()
    | Some k -> continue k ()
  and spawn f =
    match_with f ()
      { retc = (fun () -> say "."; dequeue ());
        exnc = raise;
        effc = fun (type a) (e : a t) ->
          match e with
          | Yield -> This (fun (k : (a, _) continuation @ unique) ->
              say ","; uq_push q k; dequeue ())
          | Fork g -> This (fun (k : (a, _) continuation @ unique) ->
              say "+"; uq_push q k; spawn g)
          | _ -> Null }
  in
  spawn (fun () ->
    say "A";
    perform (Fork (fun () -> say "B"; perform Yield; say "D"));
    perform Yield;
    say "C");
  assert (Buffer.contents log = "A+B,,D.C.");
  print_endline "sched ok"

let () = test_sched ()
