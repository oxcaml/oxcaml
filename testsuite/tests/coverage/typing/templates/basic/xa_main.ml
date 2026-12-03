module U = Xa_user(Xa_q)(Xa_q_int) [@jane.non_erasable.instances]

let () = print_endline (U.a ^ " " ^ U.b)
