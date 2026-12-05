(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-misc/wrong_kind.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module Constr = struct
  type t = A | B | C

  let get _ _ = A

  let put f = ignore (f () : t)
end
[%%expect.type {|
module Constr :
  sig
    type t = A | B | C
    val get : 'a -> 'b -> t
    val put : (unit -> t) -> unit
  end
|}]

module Record = struct
  type t = { a : int; b : int; c : int }

  let get _ _ = { a = 0; b = 0; c = 0 }

  let put f = ignore (f () : t)
end
[%%expect.type {|
module Record :
  sig
    type t = { a : int; b : int; c : int; }
    val get : 'a -> 'b -> t
    val put : (unit -> t) -> unit
  end
|}]

module Bool = struct
  type t = true | false

  let get _ _ = true

  let put f = ignore (f () : t)
end
[%%expect.type {|
module Bool :
  sig
    type t = true | false
    val get : 'a -> 'b -> t
    val put : (unit -> t) -> unit
  end
|}]

module List = struct
  type 'a t = [] | (::) of 'a * 'a t

  let get _ _ = []

  let put f = ignore (f () : int t)
end
[%%expect.type {|
module List :
  sig
    type 'a t = [] | (::) of 'a * 'a t
    val get : 'a -> 'b -> 'c t
    val put : (unit -> int t) -> unit
  end
|}]

module Unit = struct
  [@@@warning "-redefining-unit"]
  type t = ()

  let get _ _ = ()

  let put f = ignore (f (() : unit) : t)
end
[%%expect.type {|
module Unit :
  sig type t = () val get : 'a -> 'b -> t val put : (unit -> t) -> unit end
|}]


let () =
  match Constr.get () with
  | A | B | C -> ()
[%%expect.error {|
File "_", line 2, characters 4-5:
Error: This pattern should not be a constructor, the expected type is
       'a -> Constr.t
|}]


let () =
  match Record.get () with
  | { a; _ } -> ()
[%%expect.error {|
File "_", line 2, characters 4-12:
Error: This pattern should not be a record, the expected type is
       'a -> Record.t
|}]


let () =
  match Bool.get () with
  | true -> ()
[%%expect.error {|
File "_", line 2, characters 4-8:
Error: This pattern should not be a boolean literal, the expected type is
       'a -> Bool.t
|}]


let () =
  match List.get () with
  | [] -> ()
[%%expect.error {|
File "_", line 2, characters 4-6:
Error: This pattern should not be a list literal, the expected type is
       'a -> 'b List.t
|}]


let () = Unit.put ()
[%%expect.error {|
File "_", line 1, characters 18-20:
Error: This expression should not be a unit literal, the expected type is
       unit -> Unit.t
|}]


let () =
  ignore ((Record.get ()).a)
[%%expect.error {|
File "_", line 1, characters 10-25:
Error: This expression has type 'a -> Record.t which is not a record type.
|}]


