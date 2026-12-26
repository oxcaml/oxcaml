(* TEST
 flags = "-pure-app-funct";
 expect;
*)

module type S = sig
  type t
  val x : t
  val r : int ref
end
[%%expect{|
module type S = sig type t val x : t val r : int ref end
|}]

module Id (X : S) = X
[%%expect{|
module Id :
  functor [@pure] (X : S) -> sig type t = X.t val x : t val r : int ref end
|}]

(* Pure values are allowed *)
module F (X : S) = struct
  type t = X.t list
  let x = [X.x]
  let f y = y :: x
  let g = X.r
  let h = Some (fun () -> !X.r)
  let l = lazy (X.x, 3)
  external id : 'a -> 'a = "%identity"
  module M = struct let y = x end
  module N = Id (X)
  exception E = Not_found
  let () = X.r := 3
  let _ = print_endline "hello"
  let (_ : int) = !X.r
end
[%%expect{|
module F :
  functor (X : S) ->
    sig
      type t = X.t list
      val x : X.t list
      val f : X.t -> X.t list
      val g : int ref
      val h : (unit -> int) option
      val l : (X.t * int) lazy_t
      external id : 'a -> 'a = "%identity"
      module M : sig val y : X.t list end
      module N : sig type t = X.t val x : t val r : int ref end
      exception E
    end
|}]

(* Function applications are not pure values *)
module F (X : S) = struct
  let y = succ !X.r
end
[%%expect{|
Line 2, characters 10-19:
2 |   let y = succ !X.r
              ^^^^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

(* Reading mutable fields is not pure *)
module F (X : S) = struct
  let y = X.r.contents
end
[%%expect{|
Line 2, characters 10-22:
2 |   let y = X.r.contents
              ^^^^^^^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

(* The condition of an if is evaluated *)
module F (X : S) = struct
  let y = if !X.r > 0 then 1 else 2
end
[%%expect{|
Line 2, characters 10-35:
2 |   let y = if !X.r > 0 then 1 else 2
              ^^^^^^^^^^^^^^^^^^^^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

module F (X : S) = struct
  let y = lazy (!X.r)
end
[%%expect{|
Line 2, characters 10-21:
2 |   let y = lazy (!X.r)
              ^^^^^^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

(* Nested modules are checked *)
module F (X : S) = struct
  module M = struct
    let y = ref 0
  end
end
[%%expect{|
Line 3, characters 12-17:
3 |     let y = ref 0
                ^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

(* Exceptions are generative *)
module F (X : S) = struct
  exception E
end
[%%expect{|
Line 2, characters 2-13:
2 |   exception E
      ^^^^^^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This defines a fresh extension constructor.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

type ext = ..
[%%expect{|
type ext = ..
|}]

module F (X : S) = struct
  type ext += A
end
[%%expect{|
Line 2, characters 14-15:
2 |   type ext += A
                  ^
Error (warning 223 [impure-applicative-functor-body]): This defines a fresh extension constructor.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

(* Generative functor applications are not pure *)
module G () = struct end
[%%expect{|
module G : functor () -> sig end
|}]

module F (X : S) = struct
  module M = G ()
end
[%%expect{|
Line 2, characters 13-17:
2 |   module M = G ()
                 ^^^^
Error (warning 223 [impure-applicative-functor-body]): This applies a generative functor.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

(* Generative functors are not checked, so impure functors can be split *)
module F (X : S) () = struct
  let y = ref 0
  exception E
end
[%%expect{|
module F : functor [@pure] (X : S) () -> sig val y : int ref exception E end
|}]

module F (X : S) = struct
  type t = X.t list
  module Make () = struct
    let tbl : t list ref = ref []
  end
end
[%%expect{|
module F :
  functor [@pure] (X : S) ->
    sig
      type t = X.t list
      module Make : functor () -> sig val tbl : t list ref end
    end
|}]

(* Code inside functions is not checked *)
module F (X : S) = struct
  let f () =
    let module M = struct let y = ref 0 end in
    M.y
end
[%%expect{|
module F : functor [@pure] (X : S) -> sig val f : unit -> int ref end
|}]

(* First-class modules *)
module type T = sig val y : int end
[%%expect{|
module type T = sig val y : int end
|}]

module F (X : sig val m : (module T) end) = struct
  module M = (val X.m)
end
[%%expect{|
module F :
  functor [@pure] (X : sig val m : (module T) end) -> sig module M : T end
|}]

module F (X : sig val m : unit -> (module T) end) = struct
  module M = (val X.m ())
end
[%%expect{|
Line 2, characters 18-24:
2 |   module M = (val X.m ())
                      ^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This unpacks an expression that is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

module F (X : S) = struct
  let m = (module struct let y = !X.r end : T)
end
[%%expect{|
Line 2, characters 10-46:
2 |   let m = (module struct let y = !X.r end : T)
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

(* Stateless computations are allowed, and the results are immutable *)
module F (X : sig val f : int -> int @@ stateless end) = struct
  let y = X.f 3
end
[%%expect{|
module F :
  functor (X : sig val f : int -> int @@ stateless end) ->
    sig val y : int @@ immutable uncontended end
|}]

module F (X : sig val mk : unit -> int ref @@ stateless end) = struct
  let r = X.mk ()
  let get () = !r
end
[%%expect{|
Line 3, characters 16-17:
3 |   let get () = !r
                    ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

module F (X : sig val mk : unit -> int ref @@ stateless end) = struct
  let r = X.mk ()
  let () = r := 1
end
[%%expect{|
Line 3, characters 11-12:
3 |   let () = r := 1
               ^
Error: This value is "immutable" but is expected to be "read_write".
|}]

module F (X : sig val mk : unit -> (unit -> unit) @@ stateless end) = struct
  let f = X.mk ()
end
[%%expect{|
Line 2, characters 10-17:
2 |   let f = X.mk ()
              ^^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

module F (X : sig val r : int ref val mk : unit -> int @@ stateless end) =
struct
  let y = X.mk (ignore X.r)
end
[%%expect{|
Line 3, characters 10-27:
3 |   let y = X.mk (ignore X.r)
              ^^^^^^^^^^^^^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

module F (X : sig val r : int ref end) = struct
  let r = ref 0
end
[%%expect{|
Line 2, characters 10-15:
2 |   let r = ref 0
              ^^^^^
Error (warning 223 [impure-applicative-functor-body]): This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).
|}]

(* The check is a warning, so it can be made non-fatal *)
[@@@warnerror "-223"]
module F (X : S) = struct
  let r = ref 0
  module M = G ()
end
[%%expect{|
Line 3, characters 10-15:
3 |   let r = ref 0
              ^^^^^
Warning 223 [impure-applicative-functor-body]: This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).

Line 4, characters 13-17:
4 |   module M = G ()
                 ^^^^
Warning 223 [impure-applicative-functor-body]: This applies a generative functor.
  The bodies of applicative functors must be pure (-pure-app-funct).

module F : functor (X : S) -> sig val r : int ref module M : sig end end
|}]

(* Retyping does not produce spurious unused warnings *)
[@@@warning "+32"]
module F (X : S) : sig val y : int end = struct
  let y = 1
  let r = ref 0
end
[%%expect{|
Line 4, characters 10-15:
4 |   let r = ref 0
              ^^^^^
Warning 223 [impure-applicative-functor-body]: This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).

Line 4, characters 6-7:
4 |   let r = ref 0
          ^
Warning 32 [unused-value-declaration]: unused value "r".

module F : functor (X : S) -> sig val y : int end
|}]

(* Arithmetic and other stateless stdlib functions are allowed *)
module F (X : sig val n : int val x : float val s : string end) = struct
  let a = X.n + 1
  let b = (X.n * 2) mod 7 lsl 1 land 0xff
  let c = max a b - abs (min X.n 0)
  let d = float_of_int X.n *. X.x +. 1.
  let e = X.s ^ string_of_int a
  let f = X.n = 3 && not (X.n < 0) || X.n >= 10
  let g = fst (a, b) + snd (c, a) + succ (pred X.n)
end
[%%expect{|
module F :
  functor (X : sig val n : int val x : float val s : string end) ->
    sig
      val a : int @@ immutable uncontended
      val b : int @@ immutable uncontended
      val c : int @@ immutable uncontended
      val d : float @@ immutable uncontended
      val e : string @@ immutable uncontended
      val f : bool @@ immutable uncontended
      val g : int @@ immutable uncontended
    end
|}]

module F (X : sig val n : int end) = struct
  let bad = X.n + Random.int 10
end
[%%expect{|
Line 2, characters 12-31:
2 |   let bad = X.n + Random.int 10
                ^^^^^^^^^^^^^^^^^^^
Warning 223 [impure-applicative-functor-body]: This expression is neither a pure value nor stateless.
  The bodies of applicative functors must be pure (-pure-app-funct).

module F : functor (X : sig val n : int end) -> sig val bad : int end
|}]
