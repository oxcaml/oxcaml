(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module Hidden_string : sig
  type t
  val hide : string -> t
end = struct
  type t = string
  let hide x = x
end

module Hidden_int : sig
  type t : immediate
  val hide : int -> t
end = struct
  type t = int
  let hide x = x
end

module Hidden_float_u : sig
  type t : float64 mod global many
  val hide : float# -> t
end = struct
  type t = float#
  let hide x = x
end

module Hidden_int64_u : sig
  type t : bits64 mod global many
  val hide : int64_u -> t
end = struct
  type t = int64_u
  let hide x = x
end

[%%expect.type {|
module Hidden_string : sig type t val hide : string -> t end
module Hidden_int : sig type t : immediate val hide : int -> t end
module Hidden_float_u :
  sig type t : float64 mod global many val hide : float# -> t end
module Hidden_int64_u :
  sig type t : bits64 mod global many val hide : int64_u -> t end
|}]

module Immediate : sig
  val id : ('a : immediate). 'a -> 'a
  val ignore : ('a : immediate). 'a -> unit
  val unique : ('a : immediate). 'a @ unique -> 'a
end = struct
  let id x = x
  let ignore _ = ()
  let unique (x @ unique) = x
end

[%%expect.type {|
module Immediate :
  sig
    val id : ('a : immediate). 'a -> 'a
    val ignore : ('a : immediate). 'a -> unit
    val unique : ('a : immediate). 'a @ unique -> 'a
  end
|}]

module Float_u : sig
  val id : ('a : float64). 'a -> 'a
  val ignore : ('a : float64). 'a -> unit
  val unique : ('a : float64). 'a @ unique -> 'a
end = struct
  let id x = x
  let ignore _ = ()
  let unique (x @ unique) = x
end

[%%expect.type {|
module Float_u :
  sig
    val id : ('a : float64). 'a -> 'a
    val ignore : ('a : float64). 'a -> unit
    val unique : ('a : float64). 'a @ unique -> 'a
  end
|}]

module Int64_u : sig
  val id : ('a : bits64). 'a -> 'a
  val ignore : ('a : bits64). 'a -> unit
  val unique : ('a : bits64). 'a @ unique -> 'a
end = struct
  let id x = x
  let ignore _ = ()
  let unique (x @ unique) = x
end

[%%expect.type {|
module Int64_u :
  sig
    val id : ('a : bits64). 'a -> 'a
    val ignore : ('a : bits64). 'a -> unit
    val unique : ('a : bits64). 'a @ unique -> 'a
  end
|}]

type float_u_record = { x : float#; y : float# }

[%%expect.type {|
type float_u_record = { x : float#; y : float#; }
|}]

let string_escape = let x : string @ local = "hello" in x

[%%expect.error {|
Line 1, characters 4-17:
1 | let string_escape = let x : string @ local = "hello" in x
        ^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "string_escape" in the structure at line 1, characters 0-57
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let int_escape = let x : int @ local = 5 in x

[%%expect.type {|
val int_escape : int
|}]

let string_list_escape = let x : string list @ local = ["hi";"bye"] in x

[%%expect.error {|
Line 1, characters 4-22:
1 | let string_list_escape = let x : string list @ local = ["hi";"bye"] in x
        ^^^^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "string_list_escape" in the structure at line 1, characters 0-72
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let int_list_escape = let x : int list @ local = [4;5] in x

[%%expect.error {|
Line 1, characters 4-19:
1 | let int_list_escape = let x : int list @ local = [4;5] in x
        ^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "int_list_escape" in the structure at line 1, characters 0-59
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let hidden_string_escape =
  let x : Hidden_string.t @ local = Hidden_string.hide "hello" in x

[%%expect.error {|
Line 1, characters 4-24:
1 | let hidden_string_escape =
        ^^^^^^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "hidden_string_escape" in the structure at lines 1-2, characters 0-67
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let hidden_int_escape =
  let x : Hidden_int.t @ local = Hidden_int.hide 42 in x

[%%expect.type {|
val hidden_int_escape : Hidden_int.t
|}]

let hidden_string_list_escape =
  let x : Hidden_string.t list @ local =
    [Hidden_string.hide "hi"; Hidden_string.hide "bye"]
  in x

[%%expect.error {|
Line 1, characters 4-29:
1 | let hidden_string_list_escape =
        ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "hidden_string_list_escape" in the structure at lines 1-4, characters 0-6
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let hidden_int_list_escape =
  let x : Hidden_int.t list @ local =
    [Hidden_int.hide 2; Hidden_int.hide 3]
  in x

[%%expect.error {|
Line 1, characters 4-26:
1 | let hidden_int_list_escape =
        ^^^^^^^^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "hidden_int_list_escape" in the structure at lines 1-4, characters 0-6
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let float_escape = let x : float @ local = 3.14 in x

[%%expect.error {|
Line 1, characters 4-16:
1 | let float_escape = let x : float @ local = 3.14 in x
        ^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "float_escape" in the structure at line 1, characters 0-52
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let float_u_escape () = let x : float# @ local = #3.14 in x

[%%expect.type {|
val float_u_escape : unit -> float#
|}]

let int64_u_escape () = let x : int64_u @ local = #314L in x

[%%expect.type {|
val int64_u_escape : unit -> int64_u
|}]

let hidden_float_u_escape () =
  let x : Hidden_float_u.t @ local = Hidden_float_u.hide #3.14 in x

[%%expect.type {|
val hidden_float_u_escape : unit -> Hidden_float_u.t
|}]

let hidden_int64_u_escape () =
  let x : Hidden_int64_u.t @ local = Hidden_int64_u.hide #314L in x

[%%expect.type {|
val hidden_int64_u_escape : unit -> Hidden_int64_u.t
|}]

let float_u_record_escape =
  let x : float_u_record @ local = { x = #3.14; y = #2.718 } in x

[%%expect.error {|
Line 1, characters 4-25:
1 | let float_u_record_escape =
        ^^^^^^^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "float_u_record_escape" in the structure at lines 1-2, characters 0-65
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let float_u_record_list_escape =
  let x : float_u_record list @ local = [] in x

[%%expect.error {|
Line 1, characters 4-30:
1 | let float_u_record_list_escape =
        ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "float_u_record_list_escape" in the structure at lines 1-2, characters 0-47
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

type r = {x : float; y : float}

let foo () =
  let r @ local = {x = 3.0; y = 4.0} in
  (* [r.x] is allocated global and can escape. *)
  r.x

[%%expect.type {|
type r = { x : float; y : float; }
val foo : unit -> float
|}]

let function_escape = let (x @ local) : int -> int = fun y -> y in x

[%%expect.error {|
Line 1, characters 4-19:
1 | let function_escape = let (x @ local) : int -> int = fun y -> y in x
        ^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "function_escape" in the structure at line 1, characters 0-68
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let function_list_escape =
  let (x @ local) : (int -> int) list = [(fun y -> y); fun z -> z + 1] in x

[%%expect.error {|
Line 1, characters 4-24:
1 | let function_list_escape =
        ^^^^^^^^^^^^^^^^^^^^
Error: The expression is "local"
       but is expected to be "global"
         because it is the value "function_list_escape" in the structure at lines 1-2, characters 0-75
         which is expected to be "global"
         because modules always need to be allocated on the heap.
|}]
[%%expect.type {|
|}]

let string_duplicate = let (x @ once) : string = "hello" in Fun.id x

[%%expect.type {|
val string_duplicate : string
|}]

let int_duplicate = let (x @ once) : int = 5 in Fun.id x

[%%expect.type {|
val int_duplicate : int
|}]

let string_list_duplicate = let (x @ once) : string list = ["hi";"bye"] in Fun.id x

[%%expect.type {|
val string_list_duplicate : string list
|}]

let int_list_duplicate = let (x @ once) : int list = [4;5] in Fun.id x

[%%expect.type {|
val int_list_duplicate : int list
|}]

let hidden_string_duplicate =
  let (x @ once) : Hidden_string.t = Hidden_string.hide "hello" in Fun.id x

[%%expect.error {|
Line 2, characters 74-75:
2 |   let (x @ once) : Hidden_string.t = Hidden_string.hide "hello" in Fun.id x
                                                                              ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let hidden_int_duplicate =
  let (x @ once) : Hidden_int.t = Hidden_int.hide 42 in Fun.id x

[%%expect.type {|
val hidden_int_duplicate : Hidden_int.t
|}]

let hidden_string_list_duplicate =
  let (x @ once) : Hidden_string.t list =
    [Hidden_string.hide "hi"; Hidden_string.hide "bye"]
  in Fun.id x

[%%expect.error {|
Line 4, characters 12-13:
4 |   in Fun.id x
                ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let hidden_int_list_duplicate =
  let (x @ once) : Hidden_int.t list =
    [Hidden_int.hide 2; Hidden_int.hide 3]
  in Fun.id x

[%%expect.type {|
val hidden_int_list_duplicate : Hidden_int.t list
|}]

let float_duplicate = let (x @ once) : float = 3.14 in Fun.id x

[%%expect.type {|
val float_duplicate : float
|}]

let float_u_duplicate () = let (x @ once) : float# = #3.14 in Float_u.id x

[%%expect.type {|
val float_u_duplicate : unit -> float#
|}]

let int64_u_duplicate () = let (x @ once) : int64_u = #314L in Int64_u.id x

[%%expect.type {|
val int64_u_duplicate : unit -> int64_u
|}]

let hidden_float_u_duplicate () =
  let (x @ once) : Hidden_float_u.t = Hidden_float_u.hide #3.14 in Float_u.id x

[%%expect.type {|
val hidden_float_u_duplicate : unit -> Hidden_float_u.t
|}]

let hidden_int64_u_duplicate () =
  let (x @ once) : Hidden_int64_u.t = Hidden_int64_u.hide #314L in Int64_u.id x

[%%expect.type {|
val hidden_int64_u_duplicate : unit -> Hidden_int64_u.t
|}]

let float_u_record_duplicate =
  let (x @ once) : float_u_record = { x = #3.14; y = #2.718 } in Fun.id x

[%%expect.type {|
val float_u_record_duplicate : float_u_record
|}]

let float_u_record_list_duplicate =
  let (x @ once) : float_u_record list = [] in Fun.id x

[%%expect.type {|
val float_u_record_list_duplicate : float_u_record list
|}]

let function_duplicate = let (x @ once) : int -> int = fun y -> y in Fun.id x

[%%expect.error {|
Line 1, characters 76-77:
1 | let function_duplicate = let (x @ once) : int -> int = fun y -> y in Fun.id x
                                                                                ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let function_list_duplicate =
  let (x @ once) : (int -> int) list = [(fun y -> y); fun z -> z + 1] in Fun.id x

[%%expect.error {|
Line 2, characters 80-81:
2 |   let (x @ once) : (int -> int) list = [(fun y -> y); fun z -> z + 1] in Fun.id x
                                                                                    ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let unique (x @ unique) = x

[%%expect.type {|
val unique : 'a @ unique -> 'a
|}]

let string_unshare = let x : string = "hello" in ignore x; unique x

[%%expect.error {|
Line 1, characters 66-67:
1 | let string_unshare = let x : string = "hello" in ignore x; unique x
                                                                      ^
Error: This value is used here as unique, but it has already been used at:
Line 1, characters 56-57:
1 | let string_unshare = let x : string = "hello" in ignore x; unique x
                                                            ^

|}]
[%%expect.type {|
|}]

let int_unshare = let x : int = 5 in ignore x; unique x

(* CR layouts v2.8: this should succeed. Internal ticket 5124. *)
[%%expect.error {|
Line 1, characters 54-55:
1 | let int_unshare = let x : int = 5 in ignore x; unique x
                                                          ^
Error: This value is used here as unique, but it has already been used at:
Line 1, characters 44-45:
1 | let int_unshare = let x : int = 5 in ignore x; unique x
                                                ^

|}]
[%%expect.type {|
|}]

let string_list_unshare =
  let x : string list = ["hi";"bye"] in ignore x; unique x

[%%expect.error {|
Line 2, characters 57-58:
2 |   let x : string list = ["hi";"bye"] in ignore x; unique x
                                                             ^
Error: This value is used here as unique, but it has already been used at:
Line 2, characters 47-48:
2 |   let x : string list = ["hi";"bye"] in ignore x; unique x
                                                   ^

|}]
[%%expect.type {|
|}]

let int_list_unshare = let x : int list = [4;5] in ignore x; unique x

[%%expect.error {|
Line 1, characters 68-69:
1 | let int_list_unshare = let x : int list = [4;5] in ignore x; unique x
                                                                        ^
Error: This value is used here as unique, but it has already been used at:
Line 1, characters 58-59:
1 | let int_list_unshare = let x : int list = [4;5] in ignore x; unique x
                                                              ^

|}]
[%%expect.type {|
|}]

let hidden_string_unshare =
  let x : Hidden_string.t = Hidden_string.hide "hello" in ignore x; unique x

[%%expect.error {|
Line 2, characters 75-76:
2 |   let x : Hidden_string.t = Hidden_string.hide "hello" in ignore x; unique x
                                                                               ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let hidden_int_unshare =
  let x : Hidden_int.t = Hidden_int.hide 42 in ignore x; unique x

(* CR layouts v2.8: this should succeed. Internal ticket 5124 *)
[%%expect.error {|
Line 2, characters 64-65:
2 |   let x : Hidden_int.t = Hidden_int.hide 42 in ignore x; unique x
                                                                    ^
Error: This value is used here as unique, but it has already been used at:
Line 2, characters 54-55:
2 |   let x : Hidden_int.t = Hidden_int.hide 42 in ignore x; unique x
                                                          ^

|}]
[%%expect.type {|
|}]

let hidden_string_list_unshare =
  let x : Hidden_string.t list =
    [Hidden_string.hide "hi"; Hidden_string.hide "bye"]
  in ignore x; unique x

[%%expect.error {|
Line 4, characters 22-23:
4 |   in ignore x; unique x
                          ^
Error: This value is "aliased"
         because it contains (via constructor "::") the expression at line 3, characters 5-28
         which is "aliased".
       However, the highlighted expression is expected to be "unique".
|}]
[%%expect.type {|
|}]

let hidden_int_list_unshare =
  let x : Hidden_int.t list =
    [Hidden_int.hide 2; Hidden_int.hide 3]
  in ignore x; unique x

[%%expect.error {|
Line 4, characters 22-23:
4 |   in ignore x; unique x
                          ^
Error: This value is used here as unique, but it has already been used at:
Line 4, characters 12-13:
4 |   in ignore x; unique x
                ^

|}]
[%%expect.type {|
|}]

let float_unshare = let x : float = 3.14 in ignore x; unique x

(* CR layouts v2.8: this should succeed. Internal ticket 5124. *)
[%%expect.error {|
Line 1, characters 61-62:
1 | let float_unshare = let x : float = 3.14 in ignore x; unique x
                                                                 ^
Error: This value is used here as unique, but it has already been used at:
Line 1, characters 51-52:
1 | let float_unshare = let x : float = 3.14 in ignore x; unique x
                                                       ^

|}]
[%%expect.type {|
|}]

(* CR layouts v2.8: The following should pass, even in principal mode, because the
argument kind is known to cross mode. Internal ticket 5124. *)

let float_u_unshare () = let x : float# = #3.14 in Float_u.ignore x; Float_u.unique x

[%%expect.error {|
Line 1, characters 84-85:
1 | let float_u_unshare () = let x : float# = #3.14 in Float_u.ignore x; Float_u.unique x
                                                                                        ^
Error: This value is used here as unique, but it has already been used at:
Line 1, characters 66-67:
1 | let float_u_unshare () = let x : float# = #3.14 in Float_u.ignore x; Float_u.unique x
                                                                      ^

|}]
[%%expect.type {|
|}]

let int64_u_unshare () = let x : int64_u = #314L in Int64_u.ignore x; Int64_u.unique x

(* CR layouts v2.8: this should succeed in principal mode, too. Internal ticket 5124 *)
[%%expect.error {|
Line 1, characters 85-86:
1 | let int64_u_unshare () = let x : int64_u = #314L in Int64_u.ignore x; Int64_u.unique x
                                                                                         ^
Error: This value is used here as unique, but it has already been used at:
Line 1, characters 67-68:
1 | let int64_u_unshare () = let x : int64_u = #314L in Int64_u.ignore x; Int64_u.unique x
                                                                       ^

|}]
[%%expect.type {|
|}]

let imm_escape () = Immediate.id (42 : @ local) [@nontail]

[%%expect.type {|
val imm_escape : unit -> int
|}]

let hidden_float_u_unshare () =
  let x : Hidden_float_u.t = Hidden_float_u.hide #3.14 in
  Float_u.ignore x; Float_u.unique x

[%%expect.error {|
Line 3, characters 35-36:
3 |   Float_u.ignore x; Float_u.unique x
                                       ^
Error: This value is used here as unique, but it has already been used at:
Line 3, characters 17-18:
3 |   Float_u.ignore x; Float_u.unique x
                     ^

|}]
[%%expect.type {|
|}]

let hidden_int64_u_unshare () =
  let x : Hidden_int64_u.t = Hidden_int64_u.hide #314L in
  Int64_u.ignore x; Int64_u.unique x

[%%expect.error {|
Line 3, characters 35-36:
3 |   Int64_u.ignore x; Int64_u.unique x
                                       ^
Error: This value is used here as unique, but it has already been used at:
Line 3, characters 17-18:
3 |   Int64_u.ignore x; Int64_u.unique x
                     ^

|}]
[%%expect.type {|
|}]

let float_u_record_unshare =
  let x : float_u_record = { x = #3.14; y = #2.718 } in ignore x; unique x

[%%expect.error {|
Line 2, characters 73-74:
2 |   let x : float_u_record = { x = #3.14; y = #2.718 } in ignore x; unique x
                                                                             ^
Error: This value is used here as unique, but it has already been used at:
Line 2, characters 63-64:
2 |   let x : float_u_record = { x = #3.14; y = #2.718 } in ignore x; unique x
                                                                   ^

|}]
[%%expect.type {|
|}]

let float_u_record_list_unshare =
  let x : float_u_record list = [] in ignore x; unique x

[%%expect.error {|
Line 2, characters 55-56:
2 |   let x : float_u_record list = [] in ignore x; unique x
                                                           ^
Error: This value is used here as unique, but it has already been used at:
Line 2, characters 45-46:
2 |   let x : float_u_record list = [] in ignore x; unique x
                                                 ^

|}]
[%%expect.type {|
|}]

let function_unshare = let x : int -> int = fun y -> y in ignore x; unique x

(* CR layouts v2.8: this should succeed. Internal ticket 5124 *)
[%%expect.error {|
Line 1, characters 75-76:
1 | let function_unshare = let x : int -> int = fun y -> y in ignore x; unique x
                                                                               ^
Error: This value is used here as unique, but it has already been used at:
Line 1, characters 65-66:
1 | let function_unshare = let x : int -> int = fun y -> y in ignore x; unique x
                                                                     ^

|}]
[%%expect.type {|
|}]

let function_list_unshare =
  let x : (int -> int) list = [(fun y -> y); fun z -> z + 1] in ignore x; unique x

[%%expect.error {|
Line 2, characters 81-82:
2 |   let x : (int -> int) list = [(fun y -> y); fun z -> z + 1] in ignore x; unique x
                                                                                     ^
Error: This value is used here as unique, but it has already been used at:
Line 2, characters 71-72:
2 |   let x : (int -> int) list = [(fun y -> y); fun z -> z + 1] in ignore x; unique x
                                                                           ^

|}]
[%%expect.type {|
|}]

let foo : (string -> string) -> (string -> string) @ unique
  = fun f -> f
[%%expect.type {|
val foo : (string -> string) -> (string -> string) @ unique
|}]

let weaken_immutable_data : 'a -> 'a @ contended once nonportable =
  fun a -> a

let take_strong_immutable_data (x @ uncontended many portable) = ()
[%%expect.type {|
val weaken_immutable_data : 'a -> 'a @ once contended
val take_strong_immutable_data : 'a @ portable -> unit
|}]

let weaken_mutable_data : 'a -> 'a @ once nonportable =
  fun a -> a

let take_strong_mutable_data (x @ many portable) = ()
[%%expect.type {|
val weaken_mutable_data : 'a -> 'a @ once
val take_strong_mutable_data : 'a @ portable -> unit
|}]

(* mode crossing on the right *)
let ref_immutable_data_right x =
  take_strong_immutable_data (weaken_immutable_data x : float ref);
[%%expect.error {|
Line 2, characters 30-53:
2 |   take_strong_immutable_data (weaken_immutable_data x : float ref);
                                  ^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

let ref_immutable_data_left x =
  let x : float ref = weaken_immutable_data x in
  take_strong_immutable_data x
[%%expect.error {|
Line 3, characters 29-30:
3 |   take_strong_immutable_data x
                                 ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

let float_immutable_data_right x =
  take_strong_immutable_data (weaken_immutable_data x : float);
[%%expect.type {|
val float_immutable_data_right : float -> unit
|}]

let int32_immutable_data_right x =
  take_strong_immutable_data (weaken_immutable_data x : int32)
[%%expect.type {|
val int32_immutable_data_right : int32 -> unit
|}]

let int64_immutable_data_right x =
  take_strong_immutable_data (weaken_immutable_data x : int64)
[%%expect.type {|
val int64_immutable_data_right : int64 -> unit
|}]

let nativeint_immutable_data_right x =
  take_strong_immutable_data (weaken_immutable_data x : nativeint)
[%%expect.type {|
val nativeint_immutable_data_right : nativeint -> unit
|}]

let string_immutable_data_right x =
  take_strong_immutable_data (weaken_immutable_data x : string)
[%%expect.type {|
val string_immutable_data_right : string -> unit
|}]

let float32_immutable_data_right x =
  take_strong_immutable_data (weaken_immutable_data x : float32)
[%%expect.type {|
val float32_immutable_data_right : float32 -> unit
|}]

let int64x2_immutable_data_right x =
  take_strong_immutable_data (weaken_immutable_data x : int64x2)
[%%expect.type {|
val int64x2_immutable_data_right : int64x2 -> unit
|}]

let floatarray_mutable_data_right x =
  take_strong_mutable_data (weaken_mutable_data x : floatarray)
[%%expect.type {|
val floatarray_mutable_data_right : floatarray -> unit
|}]

let bytes_mutable_data_right x =
  take_strong_mutable_data (weaken_mutable_data x : bytes)
[%%expect.type {|
val bytes_mutable_data_right : bytes -> unit
|}]

(* mode crossing on the left *)
let float_immutable_data_left x =
  let x : float = weaken_immutable_data x in
  take_strong_immutable_data x
[%%expect.type {|
val float_immutable_data_left : float -> unit
|}]

let int32_immutable_data_left x =
  let x : int32 = weaken_immutable_data x in
  take_strong_immutable_data x
[%%expect.type {|
val int32_immutable_data_left : int32 -> unit
|}]

let int64_immutable_data_left x =
  let x : int64 = weaken_immutable_data x in
  take_strong_immutable_data x
[%%expect.type {|
val int64_immutable_data_left : int64 -> unit
|}]

let nativeint_immutable_data_left x =
  let x : nativeint = weaken_immutable_data x in
  take_strong_immutable_data x
[%%expect.type {|
val nativeint_immutable_data_left : nativeint -> unit
|}]

let string_immutable_data_left x =
  let x : string = weaken_immutable_data x in
  take_strong_immutable_data x
[%%expect.type {|
val string_immutable_data_left : string -> unit
|}]

let float32_immutable_data_left x =
  let x : float32 = weaken_immutable_data x in
  take_strong_immutable_data x
[%%expect.type {|
val float32_immutable_data_left : float32 -> unit
|}]

let int64x2_immutable_data_left x =
  let x : int64x2 = weaken_immutable_data x in
  take_strong_immutable_data x
[%%expect.type {|
val int64x2_immutable_data_left : int64x2 -> unit
|}]

let floatarray_mutable_data_left x =
  let x : floatarray = weaken_mutable_data x in
  take_strong_mutable_data x
[%%expect.type {|
val floatarray_mutable_data_left : floatarray -> unit
|}]

let bytes_mutable_data_left x =
  let x : bytes = weaken_mutable_data x in
  take_strong_mutable_data x
[%%expect.type {|
val bytes_mutable_data_left : bytes -> unit
|}]

let use_uncontended_arrow : ('a -> 'a) @ uncontended -> unit = fun _ -> ()
[%%expect.type {|
val use_uncontended_arrow : ('a : any). ('a -> 'a) -> unit
|}]

let arrow_as_argument (f @ contended) = use_uncontended_arrow f
[%%expect.type {|
val arrow_as_argument : ('a : any). ('a -> 'a) @ contended -> unit
|}]

(* f is added to environment as uncontended *)
let arrow_left () =
  let (f @ contended) () = () in
  f
[%%expect.type {|
val arrow_left : unit -> unit -> unit
|}]

(*******************)
(* shared modality *)

type t = { x : int ref @@ shared }

[%%expect.type {|
type t = { x : int ref @@ shared; }
|}]

type t : value mod contended = { x : int ref @@ shared }

[%%expect.error {|
Line 1, characters 0-56:
1 | type t : value mod contended = { x : int ref @@ shared }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This type definition does not satisfy its kind annotation
         value mod contended,
       because ref is not mod corrupted.
|}]
[%%expect.type {|
|}]

type ('a : value mod contended) require_contended

[%%expect.type {|
type ('a : value mod contended) require_contended
|}]

type t2 = t require_contended

[%%expect.error {|
Line 1, characters 10-11:
1 | type t2 = t require_contended
              ^
Error: This type "t" should be an instance of type "('a : value mod contended)"
       The kind of t is mutable_data mod shared
         because of the definition of t at line 1, characters 0-34.
       But the kind of t must be a subkind of value mod contended
         because of the definition of require_contended at line 1, characters 0-49.
|}]
[%%expect.type {|
|}]

type 'a t = { x : 'a @@ shared }

[%%expect.type {|
type 'a t = { x : 'a @@ shared; }
|}]

type t2 = int t require_contended

[%%expect.type {|
type t2 = int t require_contended
|}]
(* CR layouts v2.8: fix principal mode. Internal ticket 5111 *)

type t2 = int ref t require_contended

[%%expect.error {|
Line 1, characters 10-19:
1 | type t2 = int ref t require_contended
              ^^^^^^^^^
Error: This type "int ref t" should be an instance of type
         "('a : value mod contended)"
       The kind of int ref t is mutable_data mod shared
         because of the definition of t at line 1, characters 0-32.
       But the kind of int ref t must be a subkind of value mod contended
         because of the definition of require_contended at line 1, characters 0-49.
|}]
[%%expect.type {|
|}]

type t2 = int t ref require_contended

[%%expect.error {|
Line 1, characters 10-19:
1 | type t2 = int t ref require_contended
              ^^^^^^^^^
Error: This type "int t ref" should be an instance of type
         "('a : value mod contended)"
       The kind of int t ref is mutable_data.
       But the kind of int t ref must be a subkind of value mod contended
         because of the definition of require_contended at line 1, characters 0-49.
|}]
[%%expect.type {|
|}]
