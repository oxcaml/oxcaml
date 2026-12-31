(* TEST
 expect;
*)

let poly1 (id : 'a. 'a -> 'a) = id 3, id "three"
[%%expect {|
val poly1 : ('a. 'a -> 'a) -> int * string = <fun>
|}];;

let _ = poly1 (fun x -> x)
[%%expect {|
- : int * string = (3, "three")
|}];;

let _ = poly1 (fun x -> x + 1)
[%%expect {|
Line 1, characters 14-30:
1 | let _ = poly1 (fun x -> x + 1)
                  ^^^^^^^^^^^^^^^^
Error: This argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;

let id x = x
let _ = poly1 id
[%%expect {|
val id : 'a -> 'a = <fun>
- : int * string = (3, "three")
|}];;

let _ = poly1 (id (fun x -> x))
[%%expect {|
Line 1, characters 14-31:
1 | let _ = poly1 (id (fun x -> x))
                  ^^^^^^^^^^^^^^^^^
Error: This argument has type "'b -> 'b" which is less general than
         "'a. 'a -> 'a"
|}];;

let _ = poly1 (let r = ref None in fun x -> r := Some x; x)
[%%expect {|
Line 1, characters 14-59:
1 | let _ = poly1 (let r = ref None in fun x -> r := Some x; x)
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This argument has type "'b -> 'b" which is less general than
         "'a. 'a -> 'a"
|}];;

let escape f = poly1 (fun x -> f x; x)
[%%expect {|
Line 1, characters 21-38:
1 | let escape f = poly1 (fun x -> f x; x)
                         ^^^^^^^^^^^^^^^^^
Error: This argument has type "'b -> 'b" which is less general than
         "'a. 'a -> 'a"
|}];;

let poly2 : ('a. 'a -> 'a) -> int * string =
  fun id -> id 3, id "three"
[%%expect {|
val poly2 : ('a. 'a -> 'a) -> int * string = <fun>
|}];;

let _ = poly2 (fun x -> x)
[%%expect {|
- : int * string = (3, "three")
|}];;

let _ = poly2 (fun x -> x + 1)
[%%expect {|
Line 1, characters 14-30:
1 | let _ = poly2 (fun x -> x + 1)
                  ^^^^^^^^^^^^^^^^
Error: This argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;

let poly3 : 'b. ('a. 'a -> 'a) -> 'b -> 'b * 'b option =
  fun id x -> id x, id (Some x)
[%%expect {|
val poly3 : ('a. 'a -> 'a) -> 'b -> 'b * 'b option = <fun>
|}];;

let _ = poly3 (fun x -> x) 8
[%%expect {|
- : int * int option = (8, Some 8)
|}];;

let _ = poly3 (fun x -> x + 1) 8
[%%expect {|
Line 1, characters 14-30:
1 | let _ = poly3 (fun x -> x + 1) 8
                  ^^^^^^^^^^^^^^^^
Error: This argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;

let rec poly4 p (id : 'a. 'a -> 'a) =
  if p then poly4 false id else id 4, id "four"
[%%expect {|
val poly4 : bool -> ('a. 'a -> 'a) -> int * string = <fun>
|}];;

let _ = poly4 true (fun x -> x)
[%%expect {|
- : int * string = (4, "four")
|}];;

let _ = poly4 true (fun x -> x + 1)
[%%expect {|
Line 1, characters 19-35:
1 | let _ = poly4 true (fun x -> x + 1)
                       ^^^^^^^^^^^^^^^^
Error: This argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;

let rec poly5 : bool -> ('a. 'a -> 'a) -> int * string =
  fun p id ->
    if p then poly5 false id else id 5, id "five"
[%%expect {|
val poly5 : bool -> ('a. 'a -> 'a) -> int * string = <fun>
|}];;

let _ = poly5 true (fun x -> x)
[%%expect {|
- : int * string = (5, "five")
|}];;

let _ = poly5 true (fun x -> x + 1)
[%%expect {|
Line 1, characters 19-35:
1 | let _ = poly5 true (fun x -> x + 1)
                       ^^^^^^^^^^^^^^^^
Error: This argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;


let rec poly6 : 'b. bool -> ('a. 'a -> 'a) -> 'b -> 'b * 'b option =
  fun p id x ->
    if p then poly6 false id x else id x, id (Some x)
[%%expect {|
val poly6 : bool -> ('a. 'a -> 'a) -> 'b -> 'b * 'b option = <fun>
|}];;

let _ = poly6 true (fun x -> x) 8
[%%expect {|
- : int * int option = (8, Some 8)
|}];;

let _ = poly6 true (fun x -> x + 1) 8
[%%expect {|
Line 1, characters 19-35:
1 | let _ = poly6 true (fun x -> x + 1) 8
                       ^^^^^^^^^^^^^^^^
Error: This argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;

let needs_magic (magic : 'a 'b. 'a -> 'b) = (magic 5 : string)
let _ = needs_magic (fun x -> x)
[%%expect {|
val needs_magic : ('a 'b. 'a -> 'b) -> string = <fun>
Line 2, characters 20-32:
2 | let _ = needs_magic (fun x -> x)
                        ^^^^^^^^^^^^
Error: This argument has type "'c. 'c -> 'c" which is less general than
         "'a 'b. 'a -> 'b"
|}];;

let with_id (f : ('a. 'a -> 'a) -> 'b) = f (fun x -> x)
[%%expect {|
val with_id : (('a. 'a -> 'a) -> 'b) -> 'b = <fun>
|}];;

let _ = with_id (fun id -> id 4, id "four")
[%%expect {|
- : int * string = (4, "four")
|}];;

let non_principal1 p f =
  if p then with_id f
  else f (fun x -> x)
[%%expect {|
val non_principal1 : bool -> (('a. 'a -> 'a) -> 'b) -> 'b = <fun>
|}, Principal{|
Line 3, characters 7-21:
3 |   else f (fun x -> x)
           ^^^^^^^^^^^^^^
Warning 18 [not-principal]: applying a higher-rank function here is not
  principal.

val non_principal1 : bool -> (('a. 'a -> 'a) -> 'b) -> 'b = <fun>
|}];;

let non_principal2 p f =
  if p then f (fun x -> x)
  else with_id f
[%%expect {|
Line 3, characters 15-16:
3 |   else with_id f
                   ^
Error: The value "f" has type "('b -> 'b) -> 'c"
       but an expression was expected of type "('a. 'a -> 'a) -> 'c"
       The universal variable "'a" would escape its scope
|}, Principal{|
Line 3, characters 15-16:
3 |   else with_id f
                   ^
Error: The value "f" has type "('b -> 'b) -> 'c"
       but an expression was expected of type "('a. 'a -> 'a) -> 'd"
       The universal variable "'a" would escape its scope
|}];;

let principal1 p (f : ('a. 'a -> 'a) -> 'b) =
  if p then f (fun x -> x)
  else with_id f
[%%expect {|
val principal1 : bool -> (('a. 'a -> 'a) -> 'b) -> 'b = <fun>
|}];;

let principal2 : bool -> (('a. 'a -> 'a) -> 'b) -> 'b =
  fun p f ->
    if p then f (fun x -> x)
    else with_id f
[%%expect {|
val principal2 : bool -> (('a. 'a -> 'a) -> 'b) -> 'b = <fun>
|}];;

type poly = ('a. 'a -> 'a) -> int * string

let principal3 : poly option list = [ None; Some (fun x -> x 5, x "hello") ]
[%%expect {|
type poly = ('a. 'a -> 'a) -> int * string
val principal3 : poly option list = [None; Some <fun>]
|}];;

let non_principal3 =
  [ (Some (fun x -> x 5, x "hello") : poly option);
    Some (fun y -> y 6, y "goodbye") ]
[%%expect {|
val non_principal3 : poly option list = [Some <fun>; Some <fun>]
|}, Principal{|
Line 3, characters 9-36:
3 |     Some (fun y -> y 6, y "goodbye") ]
             ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 18 [not-principal]: this higher-rank function is not principal.

val non_principal3 : poly option list = [Some <fun>; Some <fun>]
|}];;

let non_principal4 =
  [ Some (fun y -> y 6, y "goodbye");
    (Some (fun x -> x 5, x "hello") : poly option) ]
[%%expect {|
Line 2, characters 26-35:
2 |   [ Some (fun y -> y 6, y "goodbye");
                              ^^^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "int"
|}];;

(* These examples are similar to the above, but demonstrate we only issue
   principality warnings for types that are genuinely polymorphic. Because,
   e.g., explicit quantification over a phantom parameter doesn't rely on
   inference order. *)
type 'a phantom_int = int

let use_phantom_int (f : ('a. 'a phantom_int) -> int) = f 42

let phantom_principal1 p f =
  if p then use_phantom_int f else f 42
[%%expect {|
type 'a phantom_int = int
val use_phantom_int : (('a. int) -> int) -> int = <fun>
val phantom_principal1 : bool -> (('a. int) -> int) -> int = <fun>
|}];;

let phantom_principal2 p f =
  if p then f 42 else use_phantom_int f
[%%expect {|
val phantom_principal2 : bool -> (('a. int) -> int) -> int = <fun>
|}];;

type phantom_poly = ('a . 'a phantom_int) -> int

let phantom_principle3 =
  [ (Some (fun x -> x) : phantom_poly option);
    Some (fun y -> y) ]
[%%expect {|
type phantom_poly = ('a. int) -> int
val phantom_principle3 : phantom_poly option list = [Some <fun>; Some <fun>]
|}];;

let phantom_principle4 =
  [ Some (fun x -> x);
    (Some (fun y -> y) : phantom_poly option)]
[%%expect {|
val phantom_principle4 : phantom_poly option list = [Some <fun>; Some <fun>]
|}];;

(* Functions with polymorphic parameters are separate from other functions *)
type 'a arg = 'b
  constraint 'a = 'b -> 'c
type really_poly = (('a. 'a -> 'a) -> string) arg
[%%expect {|
type 'a arg = 'b constraint 'a = 'b -> 'c
Line 3, characters 20-44:
3 | type really_poly = (('a. 'a -> 'a) -> string) arg
                        ^^^^^^^^^^^^^^^^^^^^^^^^
Error: This type "('a. 'a -> 'a) -> string" should be an instance of type
         "'b -> 'c"
       The universal variable "'a" would escape its scope
|}];;

(* Polymorphic parameters are (mostly) treated as invariant *)
type p1 = ('a. 'a -> 'a) -> int
type p2 = ('a 'b. 'a -> 'b) -> int
[%%expect {|
type p1 = ('a. 'a -> 'a) -> int
type p2 = ('a 'b. 'a -> 'b) -> int
|}];;

let foo (f : p1) : p2 = f
[%%expect {|
Line 1, characters 24-25:
1 | let foo (f : p1) : p2 = f
                            ^
Error: The value "f" has type "p1" = "('a. 'a -> 'a) -> int"
       but an expression was expected of type "('a 'b. 'a -> 'b) -> int"
       Type "'a" is not compatible with type "'b"
|}];;

let foo f = (f : p1 :> p2)
[%%expect {|
Line 1, characters 12-26:
1 | let foo f = (f : p1 :> p2)
                ^^^^^^^^^^^^^^
Error: Type "p1" = "('a. 'a -> 'a) -> int" is not a subtype of
         "p2" = "('a 'b. 'a -> 'b) -> int"
       Type "'b" is not a subtype of "'a"
|}];;

module Foo (X : sig val f : p1 end) : sig val f : p2 end = X
[%%expect {|
Line 1, characters 59-60:
1 | module Foo (X : sig val f : p1 end) : sig val f : p2 end = X
                                                               ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : p1 end
       is not included in
         sig val f : p2 end
       Values do not match: val f : p1 is not included in val f : p2
       The type "p1" = "('a. 'a -> 'a) -> int" is not compatible with the type
         "p2" = "('a 'b. 'a -> 'b) -> int"
       Type "'a" is not compatible with type "'b"
|}];;

let foo (f : p1) : p2 = (fun id -> f id)
[%%expect {|
val foo : p1 -> p2 = <fun>
|}];;

(* Following the existing behaviour for polymorphic methods, you can
   subtype from a polymorphic parameter to a monomorphic
   parameter. Elsewhere it still behaves as invariant. *)
type p1 = (bool -> bool) -> int
type p2 = ('a. 'a -> 'a) -> int

let foo (x : p1) : p2 = x
[%%expect {|
type p1 = (bool -> bool) -> int
type p2 = ('a. 'a -> 'a) -> int
Line 4, characters 24-25:
4 | let foo (x : p1) : p2 = x
                            ^
Error: The value "x" has type "p1" = "(bool -> bool) -> int"
       but an expression was expected of type "('a. 'a -> 'a) -> int"
       Type "bool" is not compatible with type "'a"
|}];;

let foo x = (x : p1 :> p2)
[%%expect {|
val foo : ((bool -> bool) -> int) -> p2 = <fun>
|}];;

module Foo (X : sig val f : p1 end) : sig val f : p2 end = X
[%%expect {|
Line 1, characters 59-60:
1 | module Foo (X : sig val f : p1 end) : sig val f : p2 end = X
                                                               ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : p1 end
       is not included in
         sig val f : p2 end
       Values do not match: val f : p1 is not included in val f : p2
       The type "p1" = "(bool -> bool) -> int" is not compatible with the type
         "p2" = "('a. 'a -> 'a) -> int"
       Type "bool" is not compatible with type "'a"
|}];;

let foo (f : p1) : p2 = (fun id -> f id)
[%%expect {|
val foo : p1 -> p2 = <fun>
|}];;

(* The typing of functions involves an extra step when
   any parameter includes a GADT pattern. The below tests make sure
   that this extra step is compatible with polymorphic
   parameters. *)

type ('a, 'b) eq = Eq : ('a, 'a) eq

[%%expect {|
type ('a, 'b) eq = Eq : ('a, 'a) eq
|}];;

let test_gadt1 (type b c) ~(run : 'a. 'a -> b -> b) (Eq : (b, c) eq) (b : b) : c =
  run () b

[%%expect {|
val test_gadt1 : run:('a. 'a -> 'b -> 'b) -> ('b, 'c) eq -> 'b -> 'c = <fun>
|}];;

let test_gadt2 : type b c. run:('a. 'a -> b -> b) -> (b, c) eq -> b -> c =
  fun ~run Eq b -> run () b

[%%expect {|
val test_gadt2 : run:('a. 'a -> 'b -> 'b) -> ('b, 'c) eq -> 'b -> 'c = <fun>
|}];;

let test_gadt_expected_fail : type a. ?eq:(a, int -> int) eq -> ('b. 'b -> 'b) -> a =
  fun ?eq:(Eq : (a, int -> int) eq = assert false) id x -> id x

[%%expect {|
Line 2, characters 2-63:
2 |   fun ?eq:(Eq : (a, int -> int) eq = assert false) id x -> id x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The syntactic arity of the function doesn't match the type constraint:
       This function has 3 syntactic arguments, but its type is constrained to
         "?eq:(a, int -> int) eq -> ('b. 'b -> 'b) -> a".
        Hint: consider splitting the function definition into
          "fun ... gadt_pat -> fun ..."
          where "gadt_pat" is the pattern with the GADT constructor that
          introduces the local type equation on "a".
|}];;

(* Check that we are getting the right behaviour for polymorphic variants
   in polymorphic parameters. *)

let poly_poly_var : [< `A | `B ] -> unit = function  | `A -> () | `B -> ()

let accept_poly_poly_var (g : 'a. ([< `A | `B ] as 'a) -> unit) = g `A

let () = accept_poly_poly_var poly_poly_var
[%%expect {|
val poly_poly_var : [< `A | `B ] -> unit = <fun>
val accept_poly_poly_var : ('a. ([< `A | `B ] as 'a) -> unit) -> unit = <fun>
|}]

(* Optional polymorphic parameters *)

let polyo ?(id : 'a. 'a -> 'a = fun x -> x) () = id 3, id "three"
[%%expect {|
val polyo : ?id:('a. 'a -> 'a) -> unit -> int * string = <fun>
|}];;

let _ = polyo ()
let _ = polyo ~id:(fun x -> x) ()
[%%expect {|
- : int * string = (3, "three")
- : int * string = (3, "three")
|}];;

let polyochoose ?(choose : 'a. 'a -> 'a -> 'a = fun x _ -> x) () = choose 6 7
[%%expect {|
val polyochoose : ?choose:('a. 'a -> 'a -> 'a) -> unit -> int = <fun>
|}]

(* 'a -> 'b -> 'a and 'a -> 'b -> 'b are more general than 'a -> 'a -> 'a *)
let _ = polyochoose ~choose:(fun x y -> x) ()
let _ = polyochoose ~choose:(fun x y -> y) ()
[%%expect {|
- : int = 6
- : int = 7
|}];;


let polyomap ?(bad_map : 'a. ('a -> 'a) -> 'a list -> 'a list = List.map) () = bad_map (fun x -> x + 1) [ 5; 6 ]
[%%expect {|
val polyomap :
  ?bad_map:('a. ('a -> 'a) -> 'a list -> 'a list) -> unit -> int list = <fun>
|}];;

(* ('a -> 'b) -> 'a list -> 'b list is more general than [bad_map]'s type *)
let _ = polyomap ~bad_map:List.map ()
[%%expect {|
- : int list = [6; 7]
|}]

let _ = polyo ~id:(fun x -> x + 1) ()
[%%expect {|
Line 1, characters 18-34:
1 | let _ = polyo ~id:(fun x -> x + 1) ()
                      ^^^^^^^^^^^^^^^^
Error: This argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;

let polyo' ?(id : 'a. ('a -> 'a) option) () =
  match id with
  | None -> 4, "four"
  | Some id -> id 3, id "three"

[%%expect {|
val polyo' : ?id:('a. 'a -> 'a) -> unit -> int * string = <fun>
|}];;

let _ = polyo' ()
let _ = polyo' ~id:(fun x -> x) ()
let _ = polyo' ?id:(Some (fun x -> x)) ()
[%%expect {|
- : int * string = (4, "four")
- : int * string = (3, "three")
- : int * string = (3, "three")
|}];;

(* Check forwarding of optional params *)
let forward_polyo' ?(id : 'a. ('a -> 'a) option) () = polyo' ?id ()

let _ = forward_polyo' ()
let _ = forward_polyo' ~id:(fun x -> x) ()
[%%expect {|
val forward_polyo' : ?id:('a. 'a -> 'a) -> unit -> int * string = <fun>
- : int * string = (4, "four")
- : int * string = (3, "three")
|}];;

(* https://discuss.ocaml.org/t/ocaml-5-5-polymorphic-functions-as-function-arguments *)

type 'a observer = (unit -> 'a) -> 'a
let blind f = f ()

module Observe : sig
  val run : ?observer:('a. 'a observer) -> (unit -> 'a) -> 'a
end = struct
  let run ?(observer : 'a. 'a observer = blind) f = observer f
end
[%%expect {|
type 'a observer = (unit -> 'a) -> 'a
val blind : (unit -> 'a) -> 'a = <fun>
module Observe :
  sig val run : ?observer:('a. 'a observer) -> (unit -> 'a) -> 'a end
|}];;

let polyosingleton ?(r:'a. 'a -> 'a list = List.singleton) () = r 0, r "A"
let app f () = f ()
let x = app polyosingleton
[%%expect {|
val polyosingleton : ?r:('a. 'a -> 'a list) -> unit -> int list * string list =
  <fun>
val app : (unit -> 'a) -> unit -> 'a = <fun>
val x : unit -> int list * string list = <fun>
|}]

(* Defaults must be as general as the annotation *)
let polyo_bad_default ?(id : 'a. 'a -> 'a = fun x -> x + 1) () = id 3
[%%expect {|
Line 1, characters 44-58:
1 | let polyo_bad_default ?(id : 'a. 'a -> 'a = fun x -> x + 1) () = id 3
                                                ^^^^^^^^^^^^^^
Error: This default argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;

(* Value restriction *)
let polyo_expansive_default ?(x : 'a. 'a -> 'a = !(ref Fun.id)) () = ()
[%%expect {|
Line 1, characters 49-62:
1 | let polyo_expansive_default ?(x : 'a. 'a -> 'a = !(ref Fun.id)) () = ()
                                                     ^^^^^^^^^^^^^
Error: This default argument has type "'a -> 'a" which is less general than
         "'a0. 'a0 -> 'a0"
|}];;

(* An unannotated default must be as general as the expected type *)
let polyo_unannotated : ?id:('a. 'a -> 'a) -> unit -> int * string =
  fun ?(id = fun x -> x) () -> id 3, id "three"
let _ = polyo_unannotated ()
[%%expect {|
val polyo_unannotated : ?id:('a. 'a -> 'a) -> unit -> int * string = <fun>
- : int * string = (3, "three")
|}];;

let polyo_unannotated_bad : ?id:('a. 'a -> 'a) -> unit -> string =
  fun ?(id = fun x -> x + 1) () -> id "three"
[%%expect {|
Line 2, characters 13-27:
2 |   fun ?(id = fun x -> x + 1) () -> id "three"
                 ^^^^^^^^^^^^^^
Error: This default argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;

(* Recursive functions *)
let rec polyo_rec ?(id : 'a. 'a -> 'a = fun x -> x) n =
  if n = 0 then id 3, id "three" else polyo_rec ~id (n - 1)
let _ = polyo_rec 2
[%%expect {|
val polyo_rec : ?id:('a. 'a -> 'a) -> int -> int * string = <fun>
- : int * string = (3, "three")
|}];;

let rec polyo_rec' ?(id : 'a. ('a -> 'a) option) n =
  if n = 0 then
    match id with
    | None -> 4, "four"
    | Some id -> id 3, id "three"
  else polyo_rec' ?id (n - 1)
let _ = polyo_rec' ~id:(fun x -> x) 2
[%%expect {|
val polyo_rec' : ?id:('a. 'a -> 'a) -> int -> int * string = <fun>
- : int * string = (3, "three")
|}];;

let rec polyo_rec_g () = polyo_rec_f ~id:(fun x -> x) ()
and polyo_rec_f ?(id : 'a. 'a -> 'a = fun x -> x) () = id 3, id "three"
let _ = polyo_rec_g ()
[%%expect {|
val polyo_rec_g : unit -> int * string = <fun>
val polyo_rec_f : ?id:('a. 'a -> 'a) -> unit -> int * string = <fun>
- : int * string = (3, "three")
|}];;

let rec polyo_rec_bad () = polyo_rec_bad_f ~id:(fun x -> x + 1) ()
and polyo_rec_bad_f ?(id : 'a. 'a -> 'a = fun x -> x) () = id 3
[%%expect {|
Line 1, characters 47-63:
1 | let rec polyo_rec_bad () = polyo_rec_bad_f ~id:(fun x -> x + 1) ()
                                                   ^^^^^^^^^^^^^^^^
Error: This argument has type "int -> int" which is less general than
         "'a. 'a -> 'a"
|}];;
