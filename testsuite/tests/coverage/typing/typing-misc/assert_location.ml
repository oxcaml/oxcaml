(* TEST *)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/assert_location.ml. *)

(* [Assert_failure] carries the location of the [assert] expression itself,
   without the parentheses around it. *)

let show f =
  try f () with Assert_failure (_, line, col) -> Printf.printf "%d:%d\n" line col

let () = show (fun () -> ((assert false)))
let () = show (fun () -> (((assert (1 = 2)))))
