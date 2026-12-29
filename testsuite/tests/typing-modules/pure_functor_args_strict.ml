(* TEST
 flags = "-pure-functor-args -pure-functor-args-strict";
 expect;
*)

(* -pure-functor-args-strict: the result of an impure functor must not apply
   functors to its own modules, since applying the functor in a path [F(A)]
   would put [F(A)] in the argument of those applications. *)

module type S = sig type t end
module B = struct type t = int end
module G (X : S) = struct type t end [@@pure]
[%%expect{|
module type S = sig type t end
module B : sig type t = int end
module G : functor [@pure] (X : S) -> sig type t end
|}]

module H2 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  type u = G(N).t
end
[%%expect{|
Lines 1-4, characters 10-3:
1 | ..........(X : S) = struct
2 |   module N = struct type t = X.t let r = ref 0 end
3 |   type u = G(N).t
4 | end
Error: This functor is not pure, and its result mentions "G(N)", which applies
       a functor to one of the result's own modules
       (because -pure-functor-args-strict is enabled). Applying this functor
       in a path would make it appear in the functor argument of that
       application.
|}]

(* Naming the application does not help, since it is strengthened *)
module H3 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module GN = G (N)
end
[%%expect{|
Lines 1-4, characters 10-3:
1 | ..........(X : S) = struct
2 |   module N = struct type t = X.t let r = ref 0 end
3 |   module GN = G (N)
4 | end
Error: This functor is not pure, and its result mentions "G(N)", which applies
       a functor to one of the result's own modules
       (because -pure-functor-args-strict is enabled). Applying this functor
       in a path would make it appear in the functor argument of that
       application.
|}]

(* Hiding it does *)
module H4 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module GN : S = G (N)
end
[%%expect{|
module H4 :
  functor (X : S) ->
    sig module N : sig type t = X.t val r : int ref end module GN : S end
|}]

(* Applications to the parameter are fine *)
module H5 (X : S) = struct
  let r = ref 0
  type u = G(X).t
end
[%%expect{|
module H5 : functor (X : S) -> sig val r : int ref type u = G(X).t end
|}]

(* Pure functors are fine *)
module H6 (X : S) = struct
  module N = struct type t = X.t end
  type u = G(N).t
end
[%%expect{|
module H6 :
  functor [@pure] (X : S) ->
    sig module N : sig type t = X.t end type u = G(N).t end
|}]

(* Functor types *)
module type F = functor (X : S) -> sig module N : S type u = G(N).t end
[%%expect{|
Line 1, characters 24-71:
1 | module type F = functor (X : S) -> sig module N : S type u = G(N).t end
                            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This functor is not pure, and its result mentions "G(N)", which applies
       a functor to one of the result's own modules
       (because -pure-functor-args-strict is enabled). Applying this functor
       in a path would make it appear in the functor argument of that
       application.
|}]

module type F' =
  functor [@pure] (X : S) -> sig module N : S type u = G(N).t end
[%%expect{|
module type F' =
  functor [@pure] (X : S) -> sig module N : S type u = G(N).t end
|}]

module type R = sig module N : S type u = G(N).t end
module type F'' = functor (X : S) -> R
[%%expect{|
module type R = sig module N : S type u = G(N).t end
Line 2, characters 26-38:
2 | module type F'' = functor (X : S) -> R
                              ^^^^^^^^^^^^
Error: This functor is not pure, and its result mentions "G(N)", which applies
       a functor to one of the result's own modules
       (because -pure-functor-args-strict is enabled). Applying this functor
       in a path would make it appear in the functor argument of that
       application.
|}]
