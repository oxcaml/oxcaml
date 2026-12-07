(* TEST
 oxpect;
*)

module Constr = struct
  type t = A | B | C

  let get _ _ = A

  let put f = ignore (f () : t)
end

module Record = struct
  type t = { a : int; b : int; c : int }

  let get _ _ = { a = 0; b = 0; c = 0 }

  let put f = ignore (f () : t)
end

module Bool = struct
  type t = true | false

  let get _ _ = true

  let put f = ignore (f () : t)
end

module List = struct
  type 'a t = [] | (::) of 'a * 'a t

  let get _ _ = []

  let put f = ignore (f () : int t)
end

module Unit = struct
  [@@@warning "-redefining-unit"]
  type t = ()

  let get _ _ = ()

  let put f = ignore (f (() : unit) : t)
end;;
[%%expect.type {|
module Unit :
  sig type t = () val get : 'a -> 'b -> t val put : (unit -> t) -> unit end
|}]

let () =
  match Constr.get () with
  | A | B | C -> ();;
[%%expect.error {|
File "_", line 2, characters 4-5:
Error: This pattern should not be a constructor, the expected type is
       'a -> Constr.t
|}]
[%%expect.type {|
|}]

let () =
  match Record.get () with
  | { a; _ } -> ();;
[%%expect.error {|
File "_", line 2, characters 4-12:
Error: This pattern should not be a record, the expected type is
       'a -> Record.t
|}]
[%%expect.type {|
|}]

let () =
  match Bool.get () with
  | true -> ();;
[%%expect.error {|
File "_", line 2, characters 4-8:
Error: This pattern should not be a boolean literal, the expected type is
       'a -> Bool.t
|}]
[%%expect.type {|
|}]

let () =
  match Bool.get () with
  | false -> ();;
[%%expect.error {|
File "_", line 2, characters 4-9:
Error: This pattern should not be a boolean literal, the expected type is
       'a -> Bool.t
|}]
[%%expect.type {|
|}]

let () =
  match List.get () with
  | [] -> ();;
[%%expect.error {|
File "_", line 2, characters 4-6:
Error: This pattern should not be a list literal, the expected type is
       'a -> 'b List.t
|}]
[%%expect.type {|
|}]

let () =
  match List.get () with
  | _ :: _ -> ();;
[%%expect.error {|
File "_", line 2, characters 4-10:
Error: This pattern should not be a list literal, the expected type is
       'a -> 'b List.t
|}]
[%%expect.type {|
|}]

let () =
  match Unit.get () with
  | () -> ();;
[%%expect.error {|
File "_", line 2, characters 4-6:
Error: This pattern should not be a unit literal, the expected type is
       'a -> Unit.t
|}]
[%%expect.type {|
|}]

let () = Constr.put A;;
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: This expression should not be a constructor, the expected type is
       unit -> Constr.t
|}]
[%%expect.type {|
|}]

let () = Record.put { a = 0; b = 0; c = 0 };;
[%%expect.error {|
File "_", line 1, characters 20-43:
Error: This expression should not be a record, the expected type is
       unit -> Record.t
|}]
[%%expect.type {|
|}]

let () = Bool.put true;;
[%%expect.error {|
File "_", line 1, characters 18-22:
Error: This expression should not be a boolean literal, the expected type is
       unit -> Bool.t
|}]
[%%expect.type {|
|}]

let () = Bool.put false;;
[%%expect.error {|
File "_", line 1, characters 18-23:
Error: This expression should not be a boolean literal, the expected type is
       unit -> Bool.t
|}]
[%%expect.type {|
|}]

let () = List.put [];;
[%%expect.error {|
File "_", line 1, characters 18-20:
Error: This expression should not be a list literal, the expected type is
       unit -> int List.t
|}]
[%%expect.type {|
|}]

let () = List.put (1 :: 2);;
[%%expect.error {|
File "_", line 1, characters 18-26:
Error: This expression should not be a list literal, the expected type is
       unit -> int List.t
|}]
[%%expect.type {|
|}]

let () = Unit.put ();;
[%%expect.error {|
File "_", line 1, characters 18-20:
Error: This expression should not be a unit literal, the expected type is
       unit -> Unit.t
|}]
[%%expect.type {|
|}]

let () =
  ignore ((Record.get ()).a);;
[%%expect.error {|
File "_", line 1, characters 10-25:
Error: This expression has type 'a -> Record.t which is not a record type.
|}]
[%%expect.type {|
|}]

let () =
  (Record.get ()).a <- 5;;
[%%expect.error {|
File "_", line 1, characters 2-17:
Error: This expression has type 'a -> Record.t which is not a record type.
|}]
[%%expect.type {|
|}]

let () =
  ignore { (Record.get ()) with a = 5 };;
[%%expect.error {|
File "_", line 1, characters 9-39:
Error: This expression has type 'a -> Record.t which is not a record type.
|}]
[%%expect.type {|
|}]

let foo x =
  Record.put { x with a = 5 };;
[%%expect.error {|
File "_", line 1, characters 13-29:
Error: This expression should not be a record, the expected type is
       unit -> Record.t
|}]
[%%expect.type {|
|}]
