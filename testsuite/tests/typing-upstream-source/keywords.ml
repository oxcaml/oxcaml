(* TEST
 flags = "-extension-universe no_extensions";
 expect;
*)

(* The keywords that only OxCaml has are identifiers. *)

let local_ = 1
let stack_ x = x
let f ~global_ ?(exclave_ = 0) () = global_ + exclave_ + local_
[%%expect{|
val local_ : int = 1
val stack_ : 'a -> 'a = <fun>
val f : global_:int -> ?exclave_:int -> unit -> int = <fun>
|}]

type kind_ = { layout_ : int; mutable poly_ : int }
[%%expect{|
type kind_ = { layout_ : int; mutable poly_ : int; }
|}]

let addr_, addr_imm_, borrow_, deref_, implies_, kind_of_ = 1, 2, 3, 4, 5, 6
let law_, overwrite_, repr_ = 7, 8, 9
[%%expect{|
val addr_ : int = 1
val addr_imm_ : int = 2
val borrow_ : int = 3
val deref_ : int = 4
val implies_ : int = 5
val kind_of_ : int = 6
val law_ : int = 7
val overwrite_ : int = 8
val repr_ : int = 9
|}]

type t = C of { global_ : int; mutable local_ : int }
let \#stack_ = C { global_ = 1; local_ = 2 }
[%%expect{|
type t = C of { global_ : int; mutable local_ : int; }
val stack_ : t = C {global_ = 1; local_ = 2}
|}]
