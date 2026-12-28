(* TEST
 flags += " -regalloc irc -regalloc-validate";
 flags += " -regalloc-param SPLIT_REMATERIALIZE:on";
 {
   native;
 }
 {
   flags += " -regalloc ls";
   native;
 }
 {
   flags += " -regalloc gi";
   native;
 }
*)

(* [n] is live across the call to [h], and can be rematerialized after it by
   loading the first field of [x] again. With AddressSanitizer, a load destroys
   [%rdi], which holds the third result of [h] at the beginning of the block
   following the call: [n] must be reloaded rather than rematerialized there. *)

let[@inline never] f (x : int * int) (h : int -> #(int * int * int)) =
  let n = fst x in
  let #(a, b, c) = h n in
  a, b, c, n, x

let[@inline never] h n = #(n + 1, n + 2, n + 3)

let () =
  let a, b, c, n, (x0, x1) = f (10, 20) h in
  Printf.printf "%d %d %d %d %d %d\n" a b c n x0 x1
