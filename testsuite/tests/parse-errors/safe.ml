(* TEST
 toplevel;
*)

let infix x = f assume_safe_ x;;

let operator x y = x (assume_safe_ *) y;;

let parenthesized x = (assume_safe_) x;;

let labeled x = let f ~x = x in f ~x:assume_safe_ x;;

let on_cons head tail = head assume_safe_ :: tail;;

let on_cons_parenthesized head tail = head (assume_safe_ ::) tail;;
