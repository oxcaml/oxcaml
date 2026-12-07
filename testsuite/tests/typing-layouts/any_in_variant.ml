(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a : any) t = Nope | Yeah of 'a
[%%expect.type {|
type ('a : any) t = Nope | Yeah of 'a
|}]

let to_option t = match t with Yeah a -> Some a | Nope -> None
[%%expect.type {|
val to_option : 'a t -> 'a option
|}]

(* CR-someday: Actually this one would be reasonable to allow, since we need
   only check the tag. *)
let is_yeah (type a : any) (t : a t) =
  match t with Yeah _ -> true | Nope -> false
[%%expect.error {|
Line 2, characters 20-21:
2 |   match t with Yeah _ -> true | Nope -> false
                        ^
Error: Constructor arguments being projected must be representable.
       The layout of a is any
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be representable
         because it's the type of a constructor argument being projected.
|}]
[%%expect.type {|
|}]

let to_option (t : int t) = match t with Yeah a -> Some a | Nope -> None
[%%expect.type {|
val to_option : int t -> int option
|}]

let to_option (type a : value) (t : a t) =
  match t with Yeah a -> Some a | Nope -> None
[%%expect.type {|
val to_option : 'a t -> 'a option
|}]

let is_yeah (t : int64_u t) = match t with Yeah a -> true | Nope -> false
[%%expect.type {|
val is_yeah : int64_u t -> bool
|}]

let is_yeah (type a : bits64) (t : a t) =
  match t with Yeah _ -> true | Nope -> false
[%%expect.type {|
val is_yeah : ('a : bits64). 'a t -> bool
|}]

let of_option o =
  match o with Some a -> Yeah a | None -> Nope
[%%expect.type {|
val of_option : 'a option -> 'a t
|}]

let nope = Nope
[%%expect.type {|
val nope : ('a : any). 'a t
|}]

let nope : 'a. 'a t = Nope
[%%expect.type {|
val nope : 'a t
|}]

let yeah a = Yeah a
[%%expect.type {|
val yeah : 'a -> 'a t
|}]

let yeah (a : int) = Yeah a
[%%expect.type {|
val yeah : int -> int t
|}]

let yeah a : int t = Yeah a
[%%expect.type {|
val yeah : int -> int t
|}]

let yeah (type a : value) (a : a) = Yeah a
[%%expect.type {|
val yeah : 'a -> 'a t
|}]

let yeah (type a : value) a : a t = Yeah a
[%%expect.type {|
val yeah : 'a -> 'a t
|}]

let yeah (a : int64_u) = Yeah a
[%%expect.type {|
val yeah : int64_u -> int64_u t
|}]

let yeah (type a : bits64) (a : a) = Yeah a
[%%expect.type {|
val yeah : ('a : bits64). 'a -> 'a t
|}]

let yeah (type a : bits64) a : a t = Yeah a
[%%expect.type {|
val yeah : ('a : bits64). 'a -> 'a t
|}]

(* Test that typing and genprintval work when the actual type has kind value *)
let test_block_with_value = Yeah 1
[%%expect.type {|
val test_block_with_value : int t
|}]

let test_block = Yeah #1L
[%%expect.type {|
val test_block : int64_u t
|}]

type ('a : any) any_list = [] | (::) of 'a * 'a any_list

let rec map_unboxed_pair
          (l : #('a * 'b) any_list)
          ~(f : #('a * 'b) -> #('c * 'd)) =
  match l with
  | [] -> []
  | a :: l' -> f a :: map_unboxed_pair l' ~f

let rec box_all (l : #('a * 'b) any_list) : ('a * 'b) any_list =
  match l with
  | [] -> []
  | #(a, b) :: l' -> (a, b) :: box_all l'

let test =
  [#(1, 2); #(3, 4); #(5, 6)]
  |> map_unboxed_pair ~f:(fun #(a, b) -> #(a + 1, b + 2))
  |> box_all

[%%expect.type {|
type ('a : any) any_list = [] | (::) of 'a * 'a any_list
val map_unboxed_pair :
  #('a * 'b) any_list -> f:(#('a * 'b) -> #('c * 'd)) -> #('c * 'd) any_list
val box_all : #('a * 'b) any_list -> ('a * 'b) any_list
val test : (int * int) any_list
|}]

module All_void_in_module = struct
  type (_ : any, _ : any) type_equal =
    | T : ('a : any). ('a, 'a) type_equal

  module M : sig
    type v : any
    (* annotate [v] as [void] and the program works *)
    type t = A of v | B
    (* outside the module, [A] is a block *)
    val a : t
    val expose : (v, unit#) type_equal
  end = struct
    type v = unit#
    (* inside the module, [A] is an immediate *)
    type t = A of v [@immediate_all_void_constructor] | B
    let a = A #()
    let expose = T
  end

  let () =
    let T = M.expose in
    match M.a with
    | A _ -> print_endline "ok"
    | B -> assert false
end

(* CR rtjoa for lmaurer: tweaked this wording *)
[%%expect.error {|
Lines 12-18, characters 8-5:
12 | ........struct
13 |     type v = unit#
14 |     (* inside the module, [A] is an immediate *)
15 |     type t = A of v [@immediate_all_void_constructor] | B
16 |     let a = A #()
17 |     let expose = T
18 |   end
Error: Signature mismatch:
       Modules do not match:
         sig
           type v = unit#
           type t = A of v [@immediate_all_void_constructor] | B
           val a : t
           val expose : ('a : any). ('a, 'a) type_equal
         end
       is not included in
         sig
           type v : any
           type t = A of v | B
           val a : t
           val expose : (v, unit#) type_equal
         end
       Type declarations do not match:
         type t = A of v [@immediate_all_void_constructor] | B
       is not included in
         type t = A of v | B
       Constructors do not match:
         "A of v"
       is not the same as:
         "A of v"
       The first has a fixed representation and the second doesn't.
       Hint: Is there a type that has a representable layout in the first
         but has layout any in the second?
|}]
[%%expect.type {|
|}]


module M : sig
  type pt = #{ x : int; y : int }
  and t = A of pt
end = struct
  type pt = #{ x : int; y : int }
  type t = A of pt
end
[%%expect.type {|
module M : sig type pt = #{ x : int; y : int; } and t = A of pt end
|}]

module M : sig
  type pt = #{ x : unit#; y : unit# }
  and t = A of pt [@immediate_all_void_constructor]
end = struct
  type pt = #{ x : unit#; y : unit# }
  type t = A of pt [@immediate_all_void_constructor]
end
[%%expect.type {|
module M :
  sig
    type pt = #{ x : unit#; y : unit#; }
    and t = A of pt [@immediate_all_void_constructor]
  end
|}]

(* The contained type may also be the unboxed version of a boxed record. *)
module M : sig
  type pt = { x : int; y : int }
  and t = A of pt#
end = struct
  type pt = { x : int; y : int }
  type t = A of pt#
end
[%%expect.type {|
module M : sig type pt = { x : int; y : int; } and t = A of pt# end
|}]
