(* TEST
   flambda2;
   flags += "-O3 -flambda2-reaper -reaper-debug-flags=nostamps";
   native with dump-simplify;
   (* no dump-reaper, because fexpr doesn't yet support it *)
   check-fexpr-dump;
*)

let[@inline always] make k =
  let rec g x = if x > 10 then x + k else g (x + 1)
  (* [j] is inlined,, leaving its code dead, but which isn't
     deleted by simplify, as the code ends inside [g]'s closure.
     Its code then does not use my_closure and has no parameter
     at all which would end up without a source, so we must
     make sure not to rebuild it, as it would create a corrupt
     state with stray usages of never-used primitives, causing
     unbound names in the result. *)
  and j #() = print_string "j"; ()
  in
  g, j

let () =
  let g, j = make 100 in
  let () = (j [@inlined]) #() in
  print_int ((g [@inlined never]) 1)