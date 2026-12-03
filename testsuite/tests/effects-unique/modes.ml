(* TEST
   expect;
*)

open Effect
open Effect.Deep

type _ t += E : unit t
[%%expect {|
type _ Stdlib.Effect.t += E : unit Effect.t
|}]

(* Double resumption is rejected at compile time *)
let () =
  try_with (fun () -> perform E) ()
    { effc = fun (type a) (e : a t) ->
        match e with
        | E -> This (fun (k : (a, _) continuation @ unique) ->
            continue k ();
            continue k ())
        | _ -> Null }
[%%expect {|
Line 7, characters 21-22:
7 |             continue k ())
                         ^
Error: This value is used here, but it has already been used as unique at:
Line 6, characters 21-22:
6 |             continue k ();
                         ^

|}]

(* Borrowing with get_callstack followed by continue is accepted *)
let borrow_then_continue () =
  try_with (fun () -> perform E) ()
    { effc = fun (type a) (e : a t) ->
        match e with
        | E -> This (fun (k : (a, _) continuation @ unique) ->
            let _bt = get_callstack (borrow_ k) 10 in
            continue k ())
        | _ -> Null }
[%%expect {|
val borrow_then_continue : unit -> unit = <fun>
|}]

(* Shallow double continue_with is rejected at compile time *)
let () =
  let k = Shallow.fiber (fun () -> ()) in
  let h = { Shallow.retc = (fun x -> x); exnc = raise; effc = fun _ -> Null } in
  Shallow.continue_with k () h;
  Shallow.continue_with k () h
[%%expect {|
Line 5, characters 24-25:
5 |   Shallow.continue_with k () h
                            ^
Error: This value is used here, but it has already been used as unique at:
Line 4, characters 24-25:
4 |   Shallow.continue_with k () h;
                            ^

|}]
