(* TEST
 expect;
*)

(** Test that as-patterns let us re-specialize the type of a constructor packing an existential *)

(* No payload *)
type 'a t =
  | Left : [> `Left ] t
  | Right : [> `Right ] t
[%%expect {|
type 'a t = Left : [> `Left ] t | Right : [> `Right ] t
|}]

let left : [ `Left | `Right ] t -> [ `Left ] t = function
  | Left as t -> t
  | Right -> assert false
[%%expect {|
val left : [ `Left | `Right ] t -> [ `Left ] t = <fun>
|}]

(* Concrete payload *)
type ('a, 'e) t =
  | Left : 'e -> ([> `Left ], 'e) t
  | Right : 'e -> ([> `Right ], 'e) t
[%%expect {|
type ('a, 'e) t =
    Left : 'e -> ([> `Left ], 'e) t
  | Right : 'e -> ([> `Right ], 'e) t
|}]

let left : ([ `Left | `Right ], 'e) t -> ([ `Left ], 'e) t = function
  | Left _ as t -> t
  | Right _ -> assert false
[%%expect {|
val left : ([ `Left | `Right ], 'e) t -> ([ `Left ], 'e) t = <fun>
|}]

(* Pack payload *)
type 'a t2 = P : ('a, 'e) t -> 'a t2 [@@unboxed]
[%%expect {|
type 'a t2 = P : ('a, 'e) t -> 'a t2 [@@unboxed]
|}]

let left : [ `Left | `Right ] t2 -> [ `Left ] t2 = function
  | P (Left _ as t) -> P t
  | P (Right _) -> assert false
[%%expect {|
val left : [ `Left | `Right ] t2 -> [ `Left ] t2 = <fun>
|}]

(* Existential payload - equivalent to packed concrete payload *)
type 'a t =
  | Left : 'e -> [> `Left ] t
  | Right : 'e -> [> `Right ] t
[%%expect {|
type 'a t = Left : 'e -> [> `Left ] t | Right : 'e -> [> `Right ] t
|}]

let left : [ `Left | `Right ] t -> [ `Left ] t = function
  | Left _ as t -> t
  | Right _ -> assert false
[%%expect {|
val left : [ `Left | `Right ] t -> [ `Left ] t = <fun>
|}]

(* An existential under an or-pattern is local to its side of the or-pattern,
   so the alias keeps the type of the pattern. *)
type d = A | B : 'a -> d
[%%expect {|
type d = A | B : 'a -> d
|}]

let f (x : d) = match x with (A | B _) as d -> d
[%%expect {|
Line 1, characters 36-37:
1 | let f (x : d) = match x with (A | B _) as d -> d
                                        ^
Error: This pattern matches values of type "$a"
       but a pattern was expected which matches values of type "('a : value)"
       The layout of $a is any
         because the .cmi file for $a is missing.
       But the layout of $a must be a value layout
         because of the definition of d at line 1, characters 0-24.
       No .cmi file found containing $a.
|}]

(* Nested alias patterns *)
let f (x : d) = match x with ((B _ as y) | (A as y)) as d -> (d, y)
[%%expect {|
Line 1, characters 33-34:
1 | let f (x : d) = match x with ((B _ as y) | (A as y)) as d -> (d, y)
                                     ^
Error: This pattern matches values of type "$a"
       but a pattern was expected which matches values of type "('a : value)"
       The layout of $a is any
         because the .cmi file for $a is missing.
       But the layout of $a must be a value layout
         because of the definition of d at line 1, characters 0-24.
       No .cmi file found containing $a.
|}]

type 'a w = WL : d -> [> `Left ] w | WR : d -> [> `Right ] w
[%%expect {|
type 'a w = WL : d -> [> `Left ] w | WR : d -> [> `Right ] w
|}]

(* Constructors without existentials still get refined *)
let left : [ `Left | `Right ] w -> [ `Left ] w = function
  | (WL A | WL (B _)) as w -> w
  | WR _ -> assert false
[%%expect {|
Line 2, characters 18-19:
2 |   | (WL A | WL (B _)) as w -> w
                      ^
Error: This pattern matches values of type "$a"
       but a pattern was expected which matches values of type "('a : value)"
       The layout of $a is any
         because the .cmi file for $a is missing.
       But the layout of $a must be a value layout
         because of the definition of d at line 1, characters 0-24.
       No .cmi file found containing $a.
|}]

type 'a t =
  | Left : 'e option -> [> `Left ] t
  | Right : 'e option -> [> `Right ] t
  | Other : [> `Other ] t
[%%expect {|
type 'a t =
    Left : 'e option -> [> `Left ] t
  | Right : 'e option -> [> `Right ] t
  | Other : [> `Other ] t
|}]

(* Even when a constructor has existentials, patterns whose type can be written
   without them could still be refined, but we don't do this yet. See
   oxcaml/oxcaml#8797. *)
let left_or_right : [ `Left | `Right | `Other ] t -> [ `Left | `Right ] t =
  function
  | (Left None | Right None) as t -> t
  | _ -> assert false
[%%expect {|
val left_or_right : [ `Left | `Other | `Right ] t -> [ `Left | `Right ] t =
  <fun>
|}]
