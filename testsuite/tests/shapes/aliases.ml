(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
module A = struct type t end
module B = A
[%%expect.dump {|
{
 "A"[module] -> {<.1>
                 "t"[type] -> <.0>;
                 };
 }
{
 "B"[module] -> Alias(<.2>
                      {<.1>
                       "t"[type] -> <.0>;
                       });
 }
|}]
[%%expect.type {|
module A : sig type t end
module B = A
|}]

type u = B.t

[%%expect.dump {|
{
 "u"[type] -> <.3>;
 }
|}]
[%%expect.type {|
type u = B.t
|}]

module F (X : sig type t end) = X
module F' = F
[%%expect.dump {|
{
 "F"[module] -> Abs<.6>(X, X<.5>);
 }
{
 "F'"[module] -> Alias(<.7>
                       Abs<.6>(X, X<.5>));
 }
|}]
[%%expect.type {|
module F : functor (X : sig type t end) -> sig type t = X.t end
module F' = F
|}]

module C = F'(A)
[%%expect.dump {|
{
 "C"[module] -> {<.8>
                 "t"[type] -> <.0>;
                 };
 }
|}]
[%%expect.type {|
module C : sig type t = A.t end
|}]


module C = F(B)

[%%expect.dump {|
{
 "C"[module] -> Alias(<.9>
                      {<.1>
                       "t"[type] -> <.0>;
                       });
 }
|}]
[%%expect.type {|
module C : sig type t = B.t end
|}]

module D = C

[%%expect.dump {|
{
 "D"[module] ->
   Alias(<.10>
         Alias(<.9>
               {<.1>
                "t"[type] -> <.0>;
                }));
 }
|}]
[%%expect.type {|
module D = C
|}]

module G (X : sig type t end) = struct include X end
[%%expect.dump {|
{
 "G"[module] ->
   Abs<.13>(X, {
                       "t"[type] -> X<.12> . "t"[type];
                       });
 }
|}]
[%%expect.type {|
module G : functor (X : sig type t end) -> sig type t = X.t end
|}]

module E = G(B)
[%%expect.dump {|
{
 "E"[module] -> {<.14>
                 "t"[type] -> <.0>;
                 };
 }
|}]
[%%expect.type {|
module E : sig type t = B.t end
|}]

module M = struct type t let x = 1 end
module N : sig type t end = M
module O = N
[%%expect.dump {|
{
 "M"[module] ->
   {<.17>
    "t"[type] -> <.15>;
    "x"[value] -> <.16>;
    };
 }
{
 "N"[module] -> {<.19>
                 "t"[type] -> <.15>;
                 };
 }
{
 "O"[module] -> Alias(<.20>
                      {<.19>
                       "t"[type] -> <.15>;
                       });
 }
|}]
[%%expect.type {|
module M : sig type t val x : int end
module N : sig type t end
module O = N
|}]
