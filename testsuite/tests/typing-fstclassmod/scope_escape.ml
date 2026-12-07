(* TEST
 oxpect;
*)

(* Typing for recursive modules checks scope escape *)
module type S = sig
  type t
end;;

let rec (module M : S) =
  (module struct
    type t = M.t
  end : S
    with type t = M.t)
in
();;
[%%expect.error {|
File "_", lines 1-4, characters 2-22:
Error: This expression has type (module S with type t = M.t)
       but an expression was expected of type (module S)
|}]
[%%expect.warn {|
File "_", line 1, characters 16-17:
Warning 26 [unused-var]: unused variable M.
|}]
[%%expect.type {|
|}];;

let rec k =
  let (module K : S with type t = A.t) = k in
  (module struct
    type t = K.t
  end : S
    with type t = K.t)
and (module A : S) =
  (module struct
    type t = unit

    let x = ()
  end)
in
();;
[%%expect.error {|
File "_", lines 1-5, characters 2-22:
Error: This expression has type (module S with type t = A.t)
       but an expression was expected of type 'a
       The type constructor A.t would escape its scope
|}]
[%%expect.warn {|
File "_", line 1, characters 8-9:
Warning 26 [unused-var]: unused variable k.
|}]
[%%expect.type {|
|}];;

(* The locally abstract type lets us check the module's type
   without scope escape. *)
let f (type a) () =
  let rec (module M : S with type t = a) =
    (module struct
      type t = M.t
    end : S with type t = M.t)
  in
  ()
;;
[%%expect.type {|
val f : unit -> unit
|}];;

let f (type a) () =
  let rec (module M : S with type t = a) =
    (module struct
      type t = M.t
    end : S with type t = a)
  in
  ();;
[%%expect.type {|
val f : unit -> unit
|}];;

(* Reject scope escape via unification *)

module type S = sig
  type t
  val x : t
end;;

let f () =
  let (module M : S) =
    (module struct
      type t = unit

      let x = ()
    end)
  in
  let unify x = if true then M.x else x in
  unify ()
;;
[%%expect.error {|
File "_", line 9, characters 8-10:
Error: The constructor () has type unit
       but an expression was expected of type M.t
|}]
[%%expect.type {|
|}];;
