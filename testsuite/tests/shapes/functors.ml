(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module type S = sig
  type t
  val x : t
end
[%%expect.dump {|
{
 "S"[module type] -> <.2>;
 }
|}]
[%%expect.type {|
module type S = sig type t val x : t end
|}]

module Falias (X : S) = X
[%%expect.dump {|
{
 "Falias"[module] -> Abs<.4>(X, X<.3>);
 }
|}]
[%%expect.type {|
module Falias : functor (X : S) -> sig type t = X.t val x : t end
|}]

module Finclude (X : S) = struct
  include X
end
[%%expect.dump {|
{
 "Finclude"[module] ->
   Abs<.6>
      (X,
       {
        "t"[type] -> X<.5> . "t"[type];
        "x"[value] -> X<.5> . "x"[value];
        });
 }
|}]
[%%expect.type {|
module Finclude : functor (X : S) -> sig type t = X.t val x : t end
|}]

module Fredef (X : S) = struct
  type t = X.t
  let x = X.x
end
[%%expect.dump {|
{
 "Fredef"[module] ->
   Abs<.10>(X, {
                       "t"[type] -> <.8>;
                       "x"[value] -> <.9>;
                       });
 }
|}]
[%%expect.type {|
module Fredef : functor (X : S) -> sig type t = X.t val x : X.t end
|}]

module Fignore (_ : S) = struct
  type t = Fresh
  let x = Fresh
end
[%%expect.dump {|
{
 "Fignore"[module] ->
   Abs<.14>
      ((),
       {
        "t"[type] -> {<.11>
                      "Fresh"[constructor] -> {<.12>};
                      };
        "x"[value] -> <.13>;
        });
 }
|}]
[%%expect.type {|
module Fignore : S -> sig type t = Fresh val x : t end
|}]

module Arg : S = struct
  type t = T
  let x = T
end
[%%expect.dump {|
{
 "Arg"[module] ->
   {<.18>
    "t"[type] -> {<.15>
                  "T"[constructor] -> {<.16>};
                  };
    "x"[value] -> <.17>;
    };
 }
|}]
[%%expect.type {|
module Arg : S
|}]

include Falias(Arg)
[%%expect.dump {|
{
 "t"[type] -> {<.15>
               "T"[constructor] -> {<.16>};
               };
 "x"[value] -> <.17>;
 }
|}]
[%%expect.type {|
type t = Arg.t
val x : t
|}]

include Finclude(Arg)
[%%expect.dump {|
{
 "t"[type] -> {<.15>
               "T"[constructor] -> {<.16>};
               };
 "x"[value] -> <.17>;
 }
|}]
[%%expect.type {|
type t = Arg.t
val x : t
|}]

include Fredef(Arg)
[%%expect.dump {|
{
 "t"[type] -> <.8>;
 "x"[value] -> <.9>;
 }
|}]
[%%expect.type {|
type t = Arg.t
val x : Arg.t
|}]

include Fignore(Arg)
[%%expect.dump {|
{
 "t"[type] -> {<.11>
               "Fresh"[constructor] -> {<.12>};
               };
 "x"[value] -> <.13>;
 }
|}]
[%%expect.type {|
type t = Fignore(Arg).t = Fresh
val x : t
|}]

include Falias(struct type t = int let x = 0 end)
[%%expect.dump {|
{
 "t"[type] -> <.19>;
 "x"[value] -> <.20>;
 }
|}]
[%%expect.type {|
type t = int
val x : t
|}]

include Finclude(struct type t = int let x = 0 end)
[%%expect.dump {|
{
 "t"[type] -> <.21>;
 "x"[value] -> <.22>;
 }
|}]
[%%expect.type {|
type t = int
val x : t
|}]

include Fredef(struct type t = int let x = 0 end)
[%%expect.dump {|
{
 "t"[type] -> <.8>;
 "x"[value] -> <.9>;
 }
|}]
[%%expect.type {|
type t = int
val x : int
|}]

include Fignore(struct type t = int let x = 0 end)
[%%expect.dump {|
{
 "t"[type] -> {<.11>
               "Fresh"[constructor] -> {<.12>};
               };
 "x"[value] -> <.13>;
 }
|}]
[%%expect.type {|
type t = Fresh
val x : t
|}]

module Fgen () = struct
  type t = Fresher
  let x = Fresher
end
[%%expect.dump {|
{
 "Fgen"[module] ->
   Abs<.30>
      ((),
       {
        "t"[type] -> {<.27>
                      "Fresher"[constructor] -> {<.28>};
                      };
        "x"[value] -> <.29>;
        });
 }
|}]
[%%expect.type {|
module Fgen : functor () -> sig type t = Fresher val x : t end
|}]

include Fgen ()
[%%expect.dump {|
{
 "t"[type] -> {<.27>
               "Fresher"[constructor] -> {<.28>};
               };
 "x"[value] -> <.29>;
 }
|}]
[%%expect.type {|
type t = Fresher
val x : t
|}]

(***************************************************************************)
(* Make sure we restrict shapes even when constraints imply [Tcoerce_none] *)
(***************************************************************************)

module type Small = sig
  type t
end
[%%expect.dump {|
{
 "Small"[module type] -> <.32>;
 }
|}]
[%%expect.type {|
module type Small = sig type t end
|}]

module type Big = sig
  type t
  type u
end
[%%expect.dump {|
{
 "Big"[module type] -> <.35>;
 }
|}]
[%%expect.type {|
module type Big = sig type t type u end
|}]

module type B2S = functor (X : Big) -> Small with type t = X.t
[%%expect.dump {|
{
 "B2S"[module type] -> <.39>;
 }
|}]
[%%expect.type {|
module type B2S = functor (X : Big) -> sig type t = X.t end
|}]

module Big_to_small1 : B2S = functor (X : Big) -> X
[%%expect.dump {|
{
 "Big_to_small1"[module] ->
   Abs<.41>(X, {<.40>
                       "t"[type] -> X<.40> . "t"[type];
                       });
 }
|}]
[%%expect.type {|
module Big_to_small1 : B2S
|}]

module Big_to_small2 : B2S = functor (X : Big) -> struct include X end
[%%expect.dump {|
{
 "Big_to_small2"[module] ->
   Abs<.43>(X, {
                       "t"[type] -> X<.42> . "t"[type];
                       });
 }
|}]
[%%expect.type {|
module Big_to_small2 : B2S
|}]
