(* TEST
 toplevel;
*)

(* [&^] binds more tightly than constructor application (technically, because it
   takes a simple pattern), so the following (mis-)parses as [(&^Some) x]. *)
let f = function &^Some x -> () | _ -> ();;

(* [&^] and an operator character directly after it are lexed as one
   operator. *)
let f (&^&^x) = x;;
let f = function &^-1 -> true | _ -> false;;
let f (&^!^a) = a;;

(* So are [!^] and an operator character directly before or after it. *)
let f { contents=!^a } = a;;
let f (!^!a, _) = a;;
let f ((_ as !^!a), _) = a;;

(* An attribute can't go between [&^] or [!^] and its argument. *)
let f = function &^[@foo] x -> x;;
let f (!^[@foo] a, _) = a;;
