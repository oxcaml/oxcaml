(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]
module Ext (X : sig type 'a t end) = struct
  type t = T : 'a X.t -> t
end;;

let foo (x : Ext(List).t) =
  match x with
  | T l ->
    let open Ext(Array) in
    T (Array.of_list l);;
[%%expect.type {|
val foo : Ext(List).t -> Ext(Array).t
|}]
