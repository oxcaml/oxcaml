[@@@zero_alloc check]

let[@inline never] f x y = x + y

(* The partial application [f x] allocates a closure, which the middle end
   builds. A [@zero_alloc assume] on the application covers that allocation, so
   this compiles. *)
let[@zero_alloc] assumed x = (f [@zero_alloc assume]) x

(* fails to compile: the same partial application without the assumption. *)
let[@zero_alloc] not_assumed x = f x
