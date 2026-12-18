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
val f : d -> d = <fun>
|}]

(* Nested alias patterns *)
let f (x : d) = match x with ((B _ as y) | (A as y)) as d -> (d, y)
[%%expect {|
val f : d -> d * d = <fun>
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
val left : [ `Left | `Right ] w -> [ `Left ] w = <fun>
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
Line 3, characters 37-38:
3 |   | (Left None | Right None) as t -> t
                                         ^
Error: The value "t" has type "[ `Left | `Other | `Right ] t"
       but an expression was expected of type "[ `Left | `Right ] t"
       The second variant type does not allow tag(s) "`Other"
|}]
