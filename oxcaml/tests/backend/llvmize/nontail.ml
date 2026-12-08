(* [@nontail] self calls must stay calls, like in native code: LLVM's tail call
   elimination turned them into loops, so frames went missing from backtraces
   and stack overflows became infinite loops. *)

exception E

let[@inline never] [@loop never] rec f n =
  if n = 0 then raise E else f (n - 1) [@nontail]

let[@loop never] rec stack_overflow () = stack_overflow () [@nontail]
