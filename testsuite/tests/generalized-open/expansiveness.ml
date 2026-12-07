(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module Fn = struct
  let id x = x
end
;;
[%%expect.type {|
module Fn : sig val id : 'a -> 'a end
|}]

let f = fun x -> Fn.id x
;;
[%%expect.type {|
val f : 'a -> 'a
|}]

let g = Fn.(fun x -> id x)
let h = let open Fn in fun x -> id x
;;
[%%expect.type {|
val g : 'a -> 'a
val h : 'a -> 'a
|}]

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
[%%expect.type {|
val i : 'a -> 'a
val iM : 'a -> 'a
|}]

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
[%%expect.type {|
val j : '_weak1 -> '_weak1
val jM : '_weak2 -> '_weak2
|}]

module Square(X : sig val x : int end) = struct
  let result = X.x * X.x
end
;;
[%%expect.type {|
module Square : functor (X : sig val x : int end) -> sig val result : int end
|}]

let k =
  let open Square(struct let x = 3 end) in
  fun x -> x

let kM =
  let module M = Square(struct let x = 3 end) in
  fun x -> x
;;
[%%expect.type {|
val k : '_weak3 -> '_weak3
val kM : '_weak4 -> '_weak4
|}]

let op =
  let module M = struct
      open struct let r = ref [] end
      let s = r
  end in
  M.s
;;
[%%expect.type {|
val op : '_weak5 list ref
|}]
