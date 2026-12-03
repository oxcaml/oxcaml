(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/pr7851.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Leo's version *)
module F(X : sig type t end) = struct
  type x = X.t
  type y = X.t
  type t = E of x
  type u = t = E of y
end
[%%expect.type {|
module F :
  functor (X : sig type t end) ->
    sig type x = X.t type y = X.t type t = E of x type u = t = E of y end
|}]

module M = F(struct type t end)
[%%expect.type {|
module M : sig type x type y type t = E of x type u = t = E of y end
|}]

module type S = module type of M
[%%expect.type {|
module type S = sig type x type y type t = E of x type u = t = E of y end
|}]


module rec M1 : S with type x = int and type y = bool = M1
[%%expect.error {|
File "_", line 1, characters 0-58:
Error: This variant or record definition does not match that of type M1.t
       Constructors do not match:
         E of M1.x
       is not the same as:
         E of M1.y
       The type M1.x = int is not equal to the type M1.y = bool
|}]


