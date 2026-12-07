(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
module M = struct end
[%%expect.dump {|
{
 "M"[module] -> {<.0>};
 }
|}] (* uid 0 *)
module F(X : sig end) = M
[%%expect.dump {|
{
 "F"[module] -> Abs<.2>(X, {<.0>});
 }
|}]
module App = F(List)
[%%expect.dump {|
{
 "App"[module] -> {<.3>};
 }
|}]
[%%expect.type {|
module App : sig end
|}]


module M = struct end
[%%expect.dump {|
{
 "M"[module] -> {<.4>};
 }
|}] (* uid 4 *)
module F(X : sig end) = struct include M type t end
[%%expect.dump {|
{
 "F"[module] -> Abs<.7>(X, {
                                   "t"[type] -> <.6>;
                                   });
 }
|}]
module App = F(List)
[%%expect.dump {|
{
 "App"[module] -> {<.8>
                   "t"[type] -> <.6>;
                   };
 }
|}]
[%%expect.type {|
module App : sig type t = F(List).t end
|}]

module M = struct end
[%%expect.dump {|
{
 "M"[module] -> {<.9>};
 }
|}] (* uid 9 *)
module F(X : sig end) = X
[%%expect.dump {|
{
 "F"[module] -> Abs<.11>(X, X<.10>);
 }
|}]
module App = F(M)
[%%expect.dump {|
{
 "App"[module] -> {<.12>};
 }
|}]
[%%expect.type {|
module App : sig end
|}]

module Id(X : sig end) = X
[%%expect.dump {|
{
 "Id"[module] -> Abs<.14>(X, X<.13>);
 }
|}]
module Struct = struct
  module L = List
end
[%%expect.dump {|
{
 "Struct"[module] ->
   {<.16>
    "L"[module] -> Alias(<.15>
                         CU Stdlib . "List"[module]);
    };
 }
|}]
[%%expect.type {|
module Struct : sig module L = List end
|}]

module App = Id(List)
[%%expect.dump {|
{
 "App"[module] -> (CU Stdlib . "List"[module])<.17>;
 }
|}] (* this should have the App uid *)
module Proj = Struct.L
  (* this should have the Proj uid and be an alias to Struct.L *)
[%%expect.dump {|
{
 "Proj"[module] ->
   Alias(<.18>
         Alias(<.15>
               CU Stdlib . "List"[module]));
 }
|}]
[%%expect.type {|
module Proj = Struct.L
|}]

module F (X :sig end ) = struct module M = X end
[%%expect.dump {|
{
 "F"[module] -> Abs<.21>(X, {
                                    "M"[module] -> X<.19>;
                                    });
 }
|}]
module N = F(struct end)
[%%expect.dump {|
{
 "N"[module] -> {<.22>
                 "M"[module] -> {<.19>};
                 };
 }
|}]
module O = N.M
[%%expect.dump {|
{
 "O"[module] -> Alias(<.23>
                      {<.19>});
 }
|}]
[%%expect.type {|
module O = N.M
|}]
