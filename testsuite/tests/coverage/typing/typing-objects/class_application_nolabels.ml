(* TEST
 flags = "-nolabels";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_application_nolabels.ml, an expect test. *)

(* With -nolabels, class arguments are matched to parameters by position,
   except that an optional parameter is omitted when no argument has its
   label, and that an argument with a label must have the label of its
   parameter. *)
class c ?(x = 0) ~y () = object method v = x + y end
[%%expect.type {|
class c : ?x:int -> y:int -> unit -> object method v : int end
|}]


let o = new c 1 ()
[%%expect.type {|
val o : c
|}]


class d = c 1 ()
[%%expect.type {|
class d : c
|}]


class e = c ~x:1 2 ()
[%%expect.type {|
class e : c
|}]


class f = c ~z:1 2 ()
[%%expect.error {|
File "_", line 1, characters 15-16:
Error: This argument cannot be applied with label ~z
|}]


class g = c 1 ~x:2 ()
[%%expect.error {|
File "_", line 1, characters 12-13:
Error: This argument cannot be applied without label
|}]


(* A [%call_pos] parameter is also omitted when no argument has its label. *)
class h ~(pos : [%call_pos]) ~y () = object end
[%%expect.type {|
class h : pos:[%call_pos] -> y:'a -> unit -> object  end
|}]
class i = h ~y:1 ()
[%%expect.type {|
class i : h
|}]

