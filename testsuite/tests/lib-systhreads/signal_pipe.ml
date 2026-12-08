(* TEST
 include systhreads;
 hassysthreads;
 native *)

let count = Atomic.make 0

let pipe_fd =
  let rd, wr = Unix.pipe () in
  Sys.set_signal Sys.sigalrm (Signal_handle (fun _ ->
    Unix.write wr (Bytes.make 1 '?') 0 1 |> ignore))
  |> ignore;
  let interval = 0.001 in
  Unix.setitimer ITIMER_REAL
    { it_interval = interval; it_value = interval }
  |> ignore;
  rd

let mutex = Mutex.create ()
let cond_done = ref false
let cond = Condition.create ()
let wait () =
  Mutex.protect mutex (fun () ->
    while not !cond_done do Condition.wait cond mutex done)
let wake () =
  Mutex.protect mutex (fun () ->
    cond_done := true; Condition.broadcast cond)

let sleeping_threads =
  List.init 10 (fun _ -> Thread.create wait ())

let working_thread =
  Thread.create (fun () ->
    let count = ref 0 in
    while !count < 100 do
      match
        Unix.read pipe_fd (Bytes.make 1 '_') 0 1
      with
      | _ ->
         incr count
      | exception Unix.Unix_error(EINTR, _, _) ->
         ()
    done;
    Printf.printf "count: %d\n" !count;
    wake ()) ()

let () =
  List.iter Thread.join (working_thread :: sleeping_threads)
