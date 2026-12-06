(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/pr8548.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type Endpoint_intf = sig
  type t
end
[%%expect.type {|
module type Endpoint_intf = sig type t end
|}]
;;


module type S = sig
  module Endpoint : Endpoint_intf

  type finite = [ `Before of Endpoint.t ]
  type infinite = [ `Until_infinity ]

  type +'a range = private { until : 'a } constraint 'a = [< finite | infinite ]

  val until : 'a range -> 'a
end
[%%expect.type {|
module type S =
  sig
    module Endpoint : Endpoint_intf
    type finite = [ `Before of Endpoint.t ]
    type infinite = [ `Until_infinity ]
    type +'a range = private { until : 'a; }
      constraint 'a = [< `Before of Endpoint.t | `Until_infinity ]
    val until :
      ([< `Before of Endpoint.t | `Until_infinity ] as 'a) range -> 'a
  end
|}]
;;


