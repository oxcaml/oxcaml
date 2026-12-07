(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

#syntax quotations on

(* Locally abstract types cannot cross quotation boundaries *)

let variable_eval (type a) (x : <[a]> expr) : a = Eval.eval x
[%%expect.error {|
Line 7, characters 34-35:
7 | let variable_eval (type a) (x : <[a]> expr) : a = Eval.eval x
                                      ^
Error: Identifier "a" is used at line 7, characters 34-35,
       inside a quotation (<[ ... ]>);
       it is introduced at line 7, characters 24-25, outside any quotations.
|}]
[%%expect.type {|

|}]
