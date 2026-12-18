(* TEST
 flags = "-dlambda -dno-unique-ids";
 expect;
*)

(* The arms of the matches below read or write one field at two types that
   differ only in whether the value may be null. A field access does not
   record that, so the arms are the same code and the match disappears. The
   arms would stay apart if a field access recorded more about its field. *)

type ('a : value_or_null) box = { mutable contents : 'a }

type (_ : value_or_null) int_witness =
  | Int : int int_witness
  | Int_or_null : int or_null int_witness

type (_ : value_or_null) string_witness =
  | String : string string_witness
  | String_or_null : string or_null string_witness
[%%expect{|
0
type ('a : value_or_null) box = { mutable contents : 'a; }
0
type (_ : value_or_null) int_witness =
    Int : int int_witness
  | Int_or_null : int or_null int_witness
0
type (_ : value_or_null) string_witness =
    String : string string_witness
  | String_or_null : string or_null string_witness
|}]

let set_int (type a : value_or_null) (w : a int_witness) (b : a box) (v : a) =
  match w with
  | Int -> b.contents <- v
  | Int_or_null -> b.contents <- v
[%%expect{|
(let
  (set_int =
     (function {nlocal = 0} w[value<int>] b v? : int (setfield_imm 0 b v)))
  (apply (field_imm 1 (global Toploop!)) "set_int" set_int))
val set_int : 'a int_witness -> 'a box -> 'a -> unit = <fun>
|}]

let get_int (type a : value_or_null) (w : a int_witness) (b : a box) : a =
  match w with
  | Int -> b.contents
  | Int_or_null -> b.contents
[%%expect{|
(let (get_int = (function {nlocal = 0} w[value<int>] b (field_int 0 b)))
  (apply (field_imm 1 (global Toploop!)) "get_int" get_int))
val get_int : 'a int_witness -> 'a box -> 'a = <fun>
|}]

let set_string (type a : value_or_null) (w : a string_witness) (b : a box)
    (v : a) =
  match w with
  | String -> b.contents <- v
  | String_or_null -> b.contents <- v
[%%expect{|
(let
  (set_string =
     (function {nlocal = 0} w[value<int>] b v? : int (setfield_ptr 0 b v)))
  (apply (field_imm 1 (global Toploop!)) "set_string" set_string))
val set_string : 'a string_witness -> 'a box -> 'a -> unit = <fun>
|}]

let get_string (type a : value_or_null) (w : a string_witness) (b : a box) : a
    =
  match w with
  | String -> b.contents
  | String_or_null -> b.contents
[%%expect{|
(let (get_string = (function {nlocal = 0} w[value<int>] b (field_mut 0 b)))
  (apply (field_imm 1 (global Toploop!)) "get_string" get_string))
val get_string : 'a string_witness -> 'a box -> 'a = <fun>
|}]

external atomic_set : ('a : value_or_null). 'a Atomic.t -> 'a -> unit
  = "%atomic_set"

let set_atomic_int (type a : value_or_null) (w : a int_witness)
    (b : a Atomic.t) (v : a) =
  match w with
  | Int -> atomic_set b v
  | Int_or_null -> atomic_set b v
[%%expect{|
0
external atomic_set : 'a Atomic.t -> 'a -> unit = "%atomic_set"
(let
  (set_atomic_int =
     (function {nlocal = 0} w[value<int>] b v? : int
       (atomic_set_field_imm b 0 v)))
  (apply (field_imm 1 (global Toploop!)) "set_atomic_int" set_atomic_int))
val set_atomic_int : 'a int_witness -> 'a Atomic.t -> 'a -> unit = <fun>
|}]
