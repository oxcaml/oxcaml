(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Everything that couldn't go anywhere else. *)

open struct
  module M = struct
    type t = A
  end
end
[%%expect.type {|
|}]

include M
[%%expect.error {|
Line 1, characters 8-9:
1 | include M
            ^
Error: Unbound module "M"
|}]
[%%expect.type {|
|}]

module N = M
[%%expect.error {|
Line 1, characters 11-12:
1 | module N = M
               ^
Error: Unbound module "M"
|}]
[%%expect.type {|
|}]

(* Not open structs, but the code handling the following is currently very
   similar to the one for open struct (i.e. calls [Env.enter_signature]), and
   so we are likely to encounter the same bugs, if any. *)

include struct
  module M' = struct
    type t = A
  end
end
[%%expect.dump {|
{
 "M'"[module] ->
   {<.5>
    "t"[type] -> {<.3>
                  "A"[constructor] -> {<.4>};
                  };
    };
 }
|}]
[%%expect.type {|
module M' : sig type t = A end
|}]

module N' = M'
[%%expect.dump {|
{
 "N'"[module] ->
   Alias(<.6>
         {<.5>
          "t"[type] -> {<.3>
                        "A"[constructor] -> {<.4>};
                        };
          });
 }
|}]
[%%expect.type {|
module N' = M'
|}]

module Test = struct
  module M = struct
    type t = A
  end
end
[%%expect.dump {|
{
 "Test"[module] ->
   {<.10>
    "M"[module] ->
      {<.9>
       "t"[type] -> {<.7>
                     "A"[constructor] -> {<.8>};
                     };
       };
    };
 }
|}]
[%%expect.type {|
module Test : sig module M : sig type t = A end end
|}]

include Test
[%%expect.dump {|
{
 "M"[module] ->
   {<.9>
    "t"[type] -> {<.7>
                  "A"[constructor] -> {<.8>};
                  };
    };
 }
|}]
[%%expect.type {|
module M = Test.M
|}]

module N = M
[%%expect.dump {|
{
 "N"[module] ->
   Alias(<.11>
         {<.9>
          "t"[type] -> {<.7>
                        "A"[constructor] -> {<.8>};
                        };
          });
 }
|}]
[%%expect.type {|
module N = M
|}]
