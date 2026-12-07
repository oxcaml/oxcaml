(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module Foo : sig
  module Bar : sig
  end
end = struct
  module Bar = struct
  end
end
;;
[%%expect.dump {|
{
 "Foo"[module] -> {<.2>
                   "Bar"[module] -> {<.0>};
                   };
 }
|}]
[%%expect.type {|
module Foo : sig module Bar : sig end end
|}]

module type Extended = sig
  include module type of struct include Foo end
  module Bar : sig
    include module type of struct include Bar end
  end
end
;;
[%%expect.dump {|
{
 "Extended"[module type] -> <.4>;
 }
|}]
[%%expect.type {|
module type Extended = sig module Bar : sig end end
|}]

module E : Extended = struct
  module Bar = struct end
end

[%%expect.dump {|
{
 "E"[module] -> {<.6>
                 "Bar"[module] -> {<.5>};
                 };
 }
|}]
[%%expect.type {|
module E : Extended
|}]
