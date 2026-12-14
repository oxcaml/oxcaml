let () =
  let r = Atomic.make 0 in
  Printf.printf "sum of previous contents: %d\n"
    (Atomics.sum_of_previous_contents r 10);
  Printf.printf "contents: %d\n" (Atomic.get r);
  Printf.printf "exchange that does not happen returns: %d\n"
    (Atomics.compare_exchange r 3 0);
  Printf.printf "contents: %d\n" (Atomic.get r);
  Printf.printf "exchange that happens returns: %d\n"
    (Atomics.compare_exchange r 10 0);
  Printf.printf "contents: %d\n" (Atomic.get r);
  (match Atomics.contents (Atomic.make (Some 7)) with
  | Some x -> Printf.printf "pointer contents: Some %d\n" x
  | None -> print_endline "pointer contents: None");
  Printf.printf "compare-and-set that does not happen returns: %b\n"
    (Atomics.compare_and_set r 3 5);
  Printf.printf "contents: %d\n" (Atomic.get r);
  Printf.printf "compare-and-set that happens returns: %b\n"
    (Atomics.compare_and_set r 0 5);
  Printf.printf "contents: %d\n" (Atomic.get r)
