(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/Exemples.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(*******************************************************************)
class ['a] link (x : 'a) = object (self : 'b)
  val mutable x = x
  val mutable next = (None : 'b option)
  method x = x
  method  next = next
  method  set_x y = x <- y
  method  set_next l = next <- l
  method  append l =
    match next with
      None ->
        self#set_next l
    | Some l' ->
        l'#append l
end
[%%expect.type {|
class ['a] link :
  'a ->
  object ('b)
    val mutable next : 'b option
    val mutable x : 'a
    method append : 'b option -> unit
    method next : 'b option
    method set_next : 'b option -> unit
    method set_x : 'a -> unit
    method x : 'a
  end
|}]
;;
