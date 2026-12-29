(* -afl-instrument increments a byte counter per branch: the incremented byte is
   in an Addr register, which the store truncates. Without AFL, the counters go
   to a dummy area and the program runs normally. *)
let[@inline never] f x = if x > 3 then x + 1 else x * 2

let () =
  let r = ref 0 in
  for i = 0 to 9 do
    r := !r + f i
  done;
  Printf.printf "%d\n" !r
