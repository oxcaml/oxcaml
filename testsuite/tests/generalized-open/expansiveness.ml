(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module Fn = struct
  let id x = x
end
;;

let f = fun x -> Fn.id x
;;

let g = Fn.(fun x -> id x)
let h = let open Fn in fun x -> id x
;;

let i =
  let open struct
    let id x = x
  end in
  fun x -> id x

let iM =
  let module M = struct
    let id x = x
  end in
  fun x -> M.id x
;;

let j =
  let open struct
    exception E
    let id x = x
  end in
  fun x -> id x

let jM =
  let module M = struct
    exception E
    let id x = x
  end in
  fun x -> M.id x
;;
[%%expect.error {|
Line 28, characters 4-5:
28 | let j =
         ^
Error: The type of this expression, "'_weak1 -> '_weak1",
       contains the non-generalizable type variable(s): "'_weak1".
       (see manual section 6.1.2)
|}]

module Square(X : sig val x : int end) = struct
  let result = X.x * X.x
end
;;

let k =
  let open Square(struct let x = 3 end) in
  fun x -> x

let kM =
  let module M = Square(struct let x = 3 end) in
  fun x -> x
;;

let op =
  let module M = struct
      open struct let r = ref [] end
      let s = r
  end in
  M.s
;;
