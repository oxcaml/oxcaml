(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module Foo : sig
  module Bar : sig
  end
end = struct
  module Bar = struct
  end
end
;;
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
[%%expect.type {|
module type Extended = sig module Bar : sig end end
|}]

module E : Extended = struct
  module Bar = struct end
end
[%%expect.type {|
module E : Extended
|}]
