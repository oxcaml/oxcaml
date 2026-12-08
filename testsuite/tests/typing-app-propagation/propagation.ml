(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* Tests for propagation of the expected type into function applications
   (imported from https://github.com/ocaml/ocaml/pull/285). *)

(* Constructor disambiguation through a polymorphic function. *)

type t = A | B
type s = A | C

let id x = x

let _ = (id A : t), (id A : s)
[%%expect.principal {|
type t = A | B

type s = A | C

val id : 'a -> 'a

Line 13, characters 9-13:
13 | let _ = (id A : t), (id A : s)
              ^^^^
Error: This expression has type "s" but an expression was expected of type "t"
|}]
[%%expect.type {|
type t = A | B
type s = A | C
val id : 'a -> 'a
- : t * s
|}]

(* Constructor disambiguation into the argument of a higher-order
   function. *)

type bar = Bar of int
type baz = Bar of string

let bars (xs : int list) : bar list = List.map (fun x -> Bar x) xs
[%%expect.principal {|
type bar = Bar of int

type baz = Bar of string

Line 4, characters 64-66:
4 | let bars (xs : int list) : bar list = List.map (fun x -> Bar x) xs
                                                                    ^^
Error: The value "xs" has type "int list" but an expression was expected of type
         "string list"
       Type "int" is not compatible with type "string"
|}]
[%%expect.type {|
type bar = Bar of int
type baz = Bar of string
val bars : int list -> bar list
|}]

(* The same, through [|>] and [@@]. *)

let bars_rev_app (xs : int list) : bar list =
  xs |> List.map (fun x -> Bar x)
[%%expect.principal {|
Line 2, characters 2-4:
2 |   xs |> List.map (fun x -> Bar x)
      ^^
Error: The value "xs" has type "int list" but an expression was expected of type
         "string list"
       Type "int" is not compatible with type "string"
|}]
[%%expect.type {|
val bars_rev_app : int list -> bar list
|}]

let bars_app (xs : int list) : bar list =
  List.map (fun x -> Bar x) @@ xs
[%%expect.principal {|
Line 2, characters 31-33:
2 |   List.map (fun x -> Bar x) @@ xs
                                   ^^
Error: The value "xs" has type "int list" but an expression was expected of type
         "string list"
       Type "int" is not compatible with type "string"
|}]
[%%expect.type {|
val bars_app : int list -> bar list
|}]

(* Record field disambiguation: arguments are still typed left to right, so
   [r.x] is resolved before [l] is seen and the propagated [int] can only
   move the error onto the field access. *)

type t1 = {x: int}
type t2 = {x: bool}

let f (l : t1 list) : int list = List.map (fun r -> r.x) l
[%%expect.error {|
Line 4, characters 52-55:
4 | let f (l : t1 list) : int list = List.map (fun r -> r.x) l
                                                        ^^^
Error: The field access "r.x" has type "bool"
       but an expression was expected of type "int"
|}]
[%%expect.principal {|
type t1 = { x : int; }

type t2 = { x : bool; }

Line 4, characters 57-58:
4 | let f (l : t1 list) : int list = List.map (fun r -> r.x) l
                                                             ^
Error: The value "l" has type "t1 list" but an expression was expected of type
         "t2 list"
       Type "t1" is not compatible with type "t2"
|}]
[%%expect.type {|
type t1 = { x : int; }
type t2 = { x : bool; }
|}]

(* Record literal disambiguated by the expected result type. *)

let recs (xs : int list) : t1 list = List.map (fun x -> {x}) xs
[%%expect.principal {|
Line 1, characters 61-63:
1 | let recs (xs : int list) : t1 list = List.map (fun x -> {x}) xs
                                                                 ^^
Error: The value "xs" has type "int list" but an expression was expected of type
         "bool list"
       Type "int" is not compatible with type "bool"
|}]
[%%expect.type {|
val recs : int list -> t1 list
|}]

(* Propagation into a partial application: the expected type includes
   the arrows for the remaining arguments. *)

let const x ~y:_ = x

let g : y:unit -> t = const A
[%%expect.principal {|
val const : 'a -> y:'b -> 'a

Line 3, characters 22-29:
3 | let g : y:unit -> t = const A
                          ^^^^^^^
Error: This expression has type "y:unit -> s"
       but an expression was expected of type "y:unit -> t"
       Type "s" is not compatible with type "t"
|}]
[%%expect.type {|
val const : 'a -> y:'b -> 'a
val g : y:unit -> t
|}]

(* Omit a labelled argument before a supplied argument. *)

let const_omitted ~y:_ x = x
let g : y:unit -> t = const_omitted A
[%%expect.principal {|
val const_omitted : y:'a -> 'b -> 'b

Line 2, characters 22-37:
2 | let g : y:unit -> t = const_omitted A
                          ^^^^^^^^^^^^^^^
Error: This expression has type "y:unit -> s"
       but an expression was expected of type "y:unit -> t"
       Type "s" is not compatible with type "t"
|}]
[%%expect.type {|
val const_omitted : y:'a -> 'b -> 'b
val g : y:unit -> t
|}]

(* An expected unlabelled arrow still takes the inference path, which must
   allow optional-argument elimination before checking the result type. *)

let const_unlabelled x () = x
let h : unit -> t = const_unlabelled A
[%%expect.error {|
Line 2, characters 20-38:
2 | let h : unit -> t = const_unlabelled A
                        ^^^^^^^^^^^^^^^^^^
Error: This expression has type "unit -> s"
       but an expression was expected of type "unit -> t"
       Type "s" is not compatible with type "t"
|}]
[%%expect.type {|
val const_unlabelled : 'a -> unit -> 'a
|}]

let with_optional x ?(opt = 0) () = x + opt
let h : unit -> int = with_optional 1
let () = assert (h () = 1)
[%%expect.type {|
val with_optional : int -> ?opt:int -> unit -> int
val h : unit -> int
|}]

(* An omitted optional parameter is part of the propagated result type. *)

let const_optional ?x ~y () = y
let h : ?x:int -> unit -> t = const_optional ~y:A
[%%expect.principal {|
val const_optional : ('a : any) 'b. ?x:'a -> y:'b -> unit -> 'b

Line 2, characters 30-49:
2 | let h : ?x:int -> unit -> t = const_optional ~y:A
                                  ^^^^^^^^^^^^^^^^^^^
Error: This expression has type "?x:int -> unit -> s"
       but an expression was expected of type "?x:int -> unit -> t"
       Type "s" is not compatible with type "t"
|}]
[%%expect.type {|
val const_optional : ('a : any) 'b. ?x:'a -> y:'b -> unit -> 'b
val h : ?x:int -> unit -> t
|}]

(* Several omitted arguments must be propagated in order. *)

let const_two_omitted ~a:_ ~b:_ x = x
let g : a:int -> b:bool -> t = const_two_omitted A
[%%expect.principal {|
val const_two_omitted : a:'a -> b:'b -> 'c -> 'c

Line 2, characters 31-50:
2 | let g : a:int -> b:bool -> t = const_two_omitted A
                                   ^^^^^^^^^^^^^^^^^^^
Error: This expression has type "a:int -> b:bool -> s"
       but an expression was expected of type "a:int -> b:bool -> t"
       Type "s" is not compatible with type "t"
|}]
[%%expect.type {|
val const_two_omitted : a:'a -> b:'b -> 'c -> 'c
val g : a:int -> b:bool -> t
|}]

(* Propagating through a pair can expose an expected arrow for an argument,
   allowing the usual optional-argument coercion. *)

let with_default ?(opt = 0) x = opt + x
[%%expect.type {|
val with_default : ?opt:int -> int -> int
|}]

let h : (int -> int) * int = (fun x -> x, 0) with_default
let () = assert (fst h 2 = 2)
[%%expect.principal {|
Line 1, characters 29-57:
1 | let h : (int -> int) * int = (fun x -> x, 0) with_default
                                 ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "(?opt:int -> int -> int) * int"
       but an expression was expected of type "(int -> int) * int"
       The first argument is labeled "?opt",
       but an unlabeled argument was expected
Hint: This function application is partial, maybe some arguments are missing.

Line 2, characters 21-22:
2 | let () = assert (fst h 2 = 2)
                         ^
Error: The value "h" has type "unit -> int"
       but an expression was expected of type "('a -> 'b) * 'c"
|}]
[%%expect.type {|
val h : (int -> int) * int
|}]

(* Propagation from a function's result type is not principal: [k] admits
   both ['a -> 'a -> 'a] and ['a -> 'b -> 'a]
   (garrigue's example from the upstream discussion). *)

let f =
  let k x _ = x in
  fun a b -> (k {x=a} {x=b} : t1)
[%%expect.principal {|
Line 3, characters 14-27:
3 |   fun a b -> (k {x=a} {x=b} : t1)
                  ^^^^^^^^^^^^^
Error: This expression has type "t2" but an expression was expected of type "t1"
|}]
[%%expect.type {|
val f : int -> bool -> t1
|}]

(* Object-typed arguments (let-def's js_of_ocaml-style example): the method
   is resolved through the propagated type, and when it is missing the error
   should point at the argument rather than the whole application. *)

type 'a signal = Signal of 'a
let signal a = Signal a

class type showable = object
  method show : string
end

class type container = object
  method on_update : (showable -> unit) signal -> unit
end

let f (c : container) =
  c#on_update (signal (fun x -> print_endline x#show))
[%%expect.type {|
type 'a signal = Signal of 'a
val signal : 'a -> 'a signal
class type showable = object method show : string end
class type container =
  object method on_update : (showable -> unit) signal -> unit end
val f : container -> unit
|}]

let f (c : container) =
  c#on_update (signal (fun x -> print_endline x#to_string))
[%%expect.error {|
Line 2, characters 46-47:
2 |   c#on_update (signal (fun x -> print_endline x#to_string))
                                                  ^
Error: This expression has type "showable"
       It has no method "to_string"
|}]
[%%expect.principal {|
Line 2, characters 14-59:
2 |   c#on_update (signal (fun x -> print_endline x#to_string))
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "(< to_string : string; .. > -> unit) signal"
       but an expression was expected of type "(showable -> unit) signal"
       Type "< to_string : string; .. >" is not compatible with type
         "showable" = "< show : string >"
       The second object type has no method "to_string"
|}]

(* Kind constraints propagate through the result before typing [Box x]. *)

type 'a box = Box of 'a
let require_portable : ('a : value mod portable). 'a -> unit = fun _ -> ()

let f (x : int) = require_portable (id (Box x))
[%%expect.principal {|
type 'a box = Box of 'a

val require_portable : ('a : value mod portable). 'a -> unit

Line 4, characters 35-47:
4 | let f (x : int) = require_portable (id (Box x))
                                       ^^^^^^^^^^^^
Error: This expression has type "int box"
       but an expression was expected of type "('a : value mod portable)"
       The kind of int box is immutable_data with int
         because of the definition of box at line 1, characters 0-23.
       But the kind of int box must be a subkind of value mod portable
         because of the definition of require_portable at line 2, characters 4-20.
|}]
[%%expect.type {|
type 'a box = Box of 'a
val require_portable : ('a : value mod portable). 'a -> unit
val f : int -> unit
|}]

(* The expected variable can also be hidden behind a type abbreviation. *)

type 'a identity = 'a
let require_portable_alias : ('a : value mod portable).
    'a identity -> unit = fun _ -> ()

let f (x : int) = require_portable_alias (id (Box x))
[%%expect.principal {|
type 'a identity = 'a

val require_portable_alias : ('a : value mod portable). 'a identity -> unit

Line 5, characters 41-53:
5 | let f (x : int) = require_portable_alias (id (Box x))
                                             ^^^^^^^^^^^^
Error: This expression has type "int box"
       but an expression was expected of type
         "'a identity" = "('a : value mod portable)"
       The kind of int box is immutable_data with int
         because of the definition of box at line 1, characters 0-23.
       But the kind of int box must be a subkind of value mod portable
         because of the definition of require_portable_alias at line 2, characters 4-26.
|}]
[%%expect.type {|
type 'a identity = 'a
val require_portable_alias : ('a : value mod portable). 'a identity -> unit
val f : int -> unit
|}]

(* Propagation also reaches constraints nested under lists and tuples. *)

let require_portable_list : ('a : value mod portable).
    'a list -> unit = fun _ -> ()

let f (x : int) = require_portable_list (id [Box x])
[%%expect.principal {|
val require_portable_list : ('a : value mod portable). 'a list -> unit

Line 4, characters 40-52:
4 | let f (x : int) = require_portable_list (id [Box x])
                                            ^^^^^^^^^^^^
Error: This expression has type "int box list"
       but an expression was expected of type "'a list"
       The kind of int box is immutable_data with int
         because of the definition of box at line 1, characters 0-23.
       But the kind of int box must be a subkind of value mod portable
         because of the definition of require_portable_list at line 1, characters 4-25.
|}]
[%%expect.type {|
val require_portable_list : ('a : value mod portable). 'a list -> unit
val f : int -> unit
|}]

let require_portable_fst : ('a : value mod portable). 'a * 'b -> unit = fun _ -> ()

let f (x : int) = require_portable_fst (id (Box x, ()))
[%%expect.principal {|
val require_portable_fst :
  ('a : value mod portable) ('b : any). 'a * 'b -> unit

Line 3, characters 39-55:
3 | let f (x : int) = require_portable_fst (id (Box x, ()))
                                           ^^^^^^^^^^^^^^^^
Error: This expression has type "int box * unit"
       but an expression was expected of type "'a * 'b"
       The kind of int box is immutable_data with int
         because of the definition of box at line 1, characters 0-23.
       But the kind of int box must be a subkind of value mod portable
         because of the definition of require_portable_fst at line 1, characters 4-24.
|}]
[%%expect.type {|
val require_portable_fst :
  ('a : value mod portable) ('b : any). 'a * 'b -> unit
val f : int -> unit
|}]

(* GADT equation scoping (trefis's example): the result must not retain
   the local equation introduced by matching [Int]. *)

type _ g = Int : int g
let ky x y = ignore (x = y); x

let test : type a. a g -> _ = function Int -> ky (1 : a) 1
[%%expect.error {|
Line 4, characters 57-58:
4 | let test : type a. a g -> _ = function Int -> ky (1 : a) 1
                                                             ^
Error: The constant "1" has type "int" but an expression was expected of type
         "a" = "int"
       This instance of "int" is ambiguous:
       it would escape the scope of its equation
|}]
[%%expect.principal {|
type _ g = Int : int g

val ky : 'a -> 'a -> 'a

Line 4, characters 46-58:
4 | let test : type a. a g -> _ = function Int -> ky (1 : a) 1
                                                  ^^^^^^^^^^^^
Error: This expression has type "a" = "int"
       but an expression was expected of type "'a"
       This instance of "int" is ambiguous:
       it would escape the scope of its equation
|}]
[%%expect.type {|
type _ g = Int : int g
val ky : 'a -> 'a -> 'a
|}]

let test2 : type a. a g -> _ = function Int -> if true then (1 : a) else 1
[%%expect.error {|
Line 1, characters 73-74:
1 | let test2 : type a. a g -> _ = function Int -> if true then (1 : a) else 1
                                                                             ^
Error: The constant "1" has type "int" but an expression was expected of type
         "a" = "int"
       This instance of "int" is ambiguous:
       it would escape the scope of its equation
|}]

(* A phantom alias exported by an abstract functor can discard the existential
   parameter of an argument. A result that depends on it must still be rejected. *)

module type Field = sig type 'a t end
module type Data = sig type 'a t end
module type Map = sig
  module Make (F : Field) (D : Data) : sig
    type t
    module Data : Data with type 'a t = 'a D.t
    val find : t -> 'a F.t -> 'a Data.t
  end
end
[%%expect.type {|
module type Field = sig type 'a t end
module type Data = sig type 'a t end
module type Map =
  sig
    module Make :
      functor (F : Field) (D : Data) ->
        sig
          type t
          module Data : sig type 'a t = 'a D.t end
          val find : t -> 'a F.t -> 'a Data.t
        end
  end
|}]

module Phantom_result (M : Map) = struct
  module Field = struct
    type _ t = Int : int t
    type packed = T : 'a t -> packed
  end
  module Sql = M.Make (Field) (struct type 'a t = string end)
  let select columns packed =
    let premium c = Sql.find columns c in
    List.map (fun (Field.T col) -> premium col) packed
end
[%%expect.error {|
Line 9, characters 43-46:
9 |     List.map (fun (Field.T col) -> premium col) packed
                                               ^^^
Error: The value "col" has type "$a Field.t"
       but an expression was expected of type "'a Field.t"
       The type constructor "$a" would escape its scope
       Hint: "$a" is an existential type bound by the constructor "T".
|}]
[%%expect.principal {|
module Phantom_result :
  functor (M : Map) ->
    sig
      module Field :
        sig type _ t = Int : int t type packed = T : 'a t -> packed end
      module Sql :
        sig
          type t
          module Data : sig type 'a t = string end
          val find : t -> 'a Field.t -> 'a Data.t
        end
      val select : Sql.t -> Field.packed list -> string list
    end
|}]

module Escape (M : Map) = struct
  module Field = struct
    type _ t = Int : int t
    type packed = T : 'a t -> packed
  end
  module Sql = M.Make (Field) (struct type 'a t = 'a end)
  let select columns packed =
    let premium c = Sql.find columns c in
    List.map (fun (Field.T col) -> premium col) packed
end
[%%expect.error {|
Line 9, characters 43-46:
9 |     List.map (fun (Field.T col) -> premium col) packed
                                               ^^^
Error: The value "col" has type "$a Field.t"
       but an expression was expected of type "'a Field.t"
       The type constructor "$a" would escape its scope
       Hint: "$a" is an existential type bound by the constructor "T".
|}]
[%%expect.principal {|
Line 9, characters 35-46:
9 |     List.map (fun (Field.T col) -> premium col) packed
                                       ^^^^^^^^^^^
Error: This expression has type "$a" but an expression was expected of type "'a"
       The type constructor "$a" would escape its scope
       Hint: "$a" is an existential type bound by the constructor "T".
|}]

let fold : init:'a -> f:('a -> 'a) -> 'a = fun ~init ~f -> f init
let portable : ('a : value mod portable contended). (unit -> 'a) -> unit =
  fun _ -> ()
[%%expect.type {|
val fold : init:'a -> f:('a -> 'a) -> 'a
val portable : ('a : value mod portable contended). (unit -> 'a) -> unit
|}]

let fold_portable () =
  portable (fun () ->
    fold ~init:(Ok []) ~f:(fun _ -> if true then Ok [1] else Error 0))
[%%expect.principal {|
Line 3, characters 4-69:
3 |     fold ~init:(Ok []) ~f:(fun _ -> if true then Ok [1] else Error 0))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "(int list, int) result"
       but an expression was expected of type
         "('a : value mod portable contended)"
       The kind of (int list, int) result is
           immutable_data with int with int list.
       But the kind of (int list, int) result must be a subkind of
           value mod portable contended
         because of the definition of portable at line 2, characters 4-12.
|}]
[%%expect.type {|
val fold_portable : unit -> unit
|}]

let fold_nonportable (f : int -> int) =
  portable (fun () ->
    fold ~init:(Ok []) ~f:(fun _ -> if true then Ok [f] else Error 0))
[%%expect.error {|
Line 3, characters 53-54:
3 |     fold ~init:(Ok []) ~f:(fun _ -> if true then Ok [f] else Error 0))
                                                         ^
Error: The value "f" has type "int -> int" but an expression was expected of type
         "('a : any mod portable contended)"
       The kind of int -> int is value non_float mod aliased immutable
         because it's a function type.
       But the kind of int -> int must be a subkind of
           any mod portable contended
         because of the definition of portable at line 2, characters 4-12.
|}]
[%%expect.principal {|
Line 3, characters 4-69:
3 |     fold ~init:(Ok []) ~f:(fun _ -> if true then Ok [f] else Error 0))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "((int -> int) list, int) result"
       but an expression was expected of type
         "('a : value mod portable contended)"
       The kind of ((int -> int) list, int) result is
           immutable_data with (int -> int) list with int.
       But the kind of ((int -> int) list, int) result must be a subkind of
           value mod portable contended
         because of the definition of portable at line 2, characters 4-12.
|}]


(* Argument order and a nested expected result exercise the same constraints. *)

let fold_reversed : f:('a -> 'a) -> init:'a -> 'a =
  fun ~f ~init -> f init
let portable_pair : ('a : value mod portable contended).
  (unit -> 'a * unit) -> unit = fun _ -> ()

let fold_reversed_portable () =
  portable (fun () ->
    fold_reversed ~f:(fun _ -> if true then Ok [1] else Error 0) ~init:(Ok []))

let fold_nested_portable () =
  portable_pair (fun () ->
    fold ~init:(Ok [], ())
      ~f:(fun _ -> ((if true then Ok [1] else Error 0), ())))
[%%expect.principal {|
val fold_reversed : f:('a -> 'a) -> init:'a -> 'a

val portable_pair :
  ('a : value mod portable contended). (unit -> 'a * unit) -> unit

Line 8, characters 4-78:
8 |     fold_reversed ~f:(fun _ -> if true then Ok [1] else Error 0) ~init:(Ok []))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "(int list, int) result"
       but an expression was expected of type
         "('a : value mod portable contended)"
       The kind of (int list, int) result is
           immutable_data with int with int list.
       But the kind of (int list, int) result must be a subkind of
           value mod portable contended
         because of the definition of portable at line 2, characters 4-12.

Lines 12-13, characters 4-60:
12 | ....fold ~init:(Ok [], ())
13 |       ~f:(fun _ -> ((if true then Ok [1] else Error 0), ())).
Error: This expression has type "(int list, int) result * unit"
       but an expression was expected of type "'a * unit"
       The kind of (int list, int) result is
           immutable_data with int with int list.
       But the kind of (int list, int) result must be a subkind of
           value mod portable contended
         because of the definition of portable_pair at line 3, characters 4-17.
|}]
[%%expect.type {|
val fold_reversed : f:('a -> 'a) -> init:'a -> 'a
val portable_pair :
  ('a : value mod portable contended). (unit -> 'a * unit) -> unit
val fold_reversed_portable : unit -> unit
val fold_nested_portable : unit -> unit
|}]
