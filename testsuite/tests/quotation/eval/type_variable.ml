(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

#syntax quotations on

(* Locally abstract types cannot cross quotation boundaries *)

let variable_eval (type a) (x : <[a]> expr) : a = Eval.eval x
[%%expect.error {|
File "_", line 1, characters 34-35:
Error: Identifier a is used at file "<phrase_0>", line 1, characters 34-35,
       inside a quotation (<[ ... ]>);
       it is introduced at file "<phrase_0>", line 1, characters 24-25,
       outside any quotations.
|}]
[%%expect.type {|
|}]
