(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
module M = struct end (* uid 0 *)
module F(X : sig end) = M
module App = F(List)
[%%expect.dump {|
{
 "M"[module] -> {<.0>};
 }
{
 "F"[module] -> Abs<.2>(X, {<.0>});
 }
{
 "App"[module] -> {<.3>};
 }
|}]
[%%expect.type {|
module M : sig end
module F : functor (X : sig end) -> sig end
module App : sig end
|}]


module M = struct end (* uid 4 *)
module F(X : sig end) = struct include M type t end
module App = F(List)
[%%expect.dump {|
{
 "M"[module] -> {<.4>};
 }
{
 "F"[module] -> Abs<.7>(X, {
                                   "t"[type] -> <.6>;
                                   });
 }
{
 "App"[module] -> {<.8>
                   "t"[type] -> <.6>;
                   };
 }
|}]
[%%expect.type {|
module M : sig end
module F : functor (X : sig end) -> sig type t end
module App : sig type t = F(List).t end
|}]

module M = struct end (* uid 9 *)
module F(X : sig end) = X
module App = F(M)
[%%expect.dump {|
{
 "M"[module] -> {<.9>};
 }
{
 "F"[module] -> Abs<.11>(X, X<.10>);
 }
{
 "App"[module] -> {<.12>};
 }
|}]
[%%expect.type {|
module M : sig end
module F : functor (X : sig end) -> sig end
module App : sig end
|}]

module Id(X : sig end) = X
module Struct = struct
  module L = List
end
[%%expect.dump {|
{
 "Id"[module] -> Abs<.14>(X, X<.13>);
 }
{
 "Struct"[module] ->
   {<.16>
    "L"[module] -> Alias(<.15>
                         CU Stdlib . "List"[module]);
    };
 }
|}]
[%%expect.type {|
module Id : functor (X : sig end) -> sig end
module Struct : sig module L = List end
|}]

module App = Id(List) (* this should have the App uid *)
module Proj = Struct.L
  (* this should have the Proj uid and be an alias to Struct.L *)
[%%expect.dump {|
{
 "App"[module] -> (CU Stdlib . "List"[module])<.17>;
 }
{
 "Proj"[module] ->
   Alias(<.18>
         Alias(<.15>
               CU Stdlib . "List"[module]));
 }
|}]
[%%expect.type {|
module App : sig end
module Proj = Struct.L
|}]

module F (X :sig end ) = struct module M = X end
module N = F(struct end)
module O = N.M
[%%expect.dump {|
{
 "F"[module] -> Abs<.21>(X, {
                                    "M"[module] -> X<.19>;
                                    });
 }
{
 "N"[module] -> {<.22>
                 "M"[module] -> {<.19>};
                 };
 }
{
 "O"[module] -> Alias(<.23>
                      {<.19>});
 }
|}]
[%%expect.type {|
module F : functor (X : sig end) -> sig module M : sig end end
module N : sig module M : sig end end
module O = N.M
|}]
