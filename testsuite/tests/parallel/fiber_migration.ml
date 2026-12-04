(* TEST
 multicore;
 {
   bytecode;
 }{
   native;
 }
*)

type _ Effect.t += Migrate : unit Effect.t

let rec push stack item =
  let before = Atomic.get stack in
  let after = item :: before in
  if not (Atomic.compare_and_set stack before after) then
    push stack item

let main () =
  let fibers_in = Atomic.make [] in
  let completed = Atomic.make 0 in
  let receiving_domain = Domain.spawn begin fun () ->
    try
      let rec loop = function
        | fiber :: fibers ->
          fiber ();
          Atomic.incr completed;
          loop fibers
        | [] ->
          while Atomic.get fibers_in == [] do
            Domain.cpu_relax ()
          done;
          loop (List.rev (Atomic.exchange fibers_in []))
      in
      loop []
    with Exit -> ()
  end in
  let finally () =
    push fibers_in (fun () -> raise Exit);
    Domain.join receiving_domain
  in
  Fun.protect ~finally begin fun () ->
    let effc (type a) (e : a Effect.t) =
      match e with
      | Migrate ->
        This (fun (k : (a, unit) Effect.Deep.continuation) ->
          push fibers_in (fun () -> Effect.Deep.continue (Obj.magic_unique k) ()))
      | _ ->
        Null
    in
    let handler = { Effect.Deep.retc = Fun.id; exnc = raise; effc } in
    (* Bound the number of in-flight fibers, to prevent running out of
       mappings when stacks have guard pages. *)
    for i = 1 to 1_000_000 do
      while i - Atomic.get completed > 1_000 do
        Domain.cpu_relax ()
      done;
      Effect.Deep.match_with (fun () -> Effect.perform Migrate) () handler
    done;
    Printf.printf "OK\n%!"
  end

let () = main ()
