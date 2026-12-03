(* TEST
 flags = "-nolabels";
 oxpect;
*)

(* From testsuite/tests/typing-misc/typecore_nolabel_errors.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)


let f ?x ~a ?y ~z () = ()
[%%expect.type {|
val f :
  ('a : any) 'b ('c : any) 'd. ?x:'a -> a:'b -> ?y:'c -> z:'d -> unit -> unit
|}]
let g = f ?y:None ?x:None ~a:()
[%%expect.error {|
File "_", line 1, characters 13-17:
Error: The function applied to this argument has type
         ?x:'a -> a:'b -> ?y:'c -> z:'d -> unit -> unit
This argument cannot be applied with label ?y
Since OCaml 4.11, optional arguments do not commute when -nolabels is given
|}]


