include [%intf]

type tree = Leaf | Node of tree * tree
type shape = Circle of float | Square of float
type secret = unit
type priv = int
type shapes = shape list
module type Shape_printer = sig val print : shape -> string end

module Show_id = struct
  type t = id
  let to_string = string_of_int
end

module I = [%intf]
module type Intf = module type of [%ocaml.intf]
module Check : Intf = I

let show_named : named -> string =
  let open [%intf] in
  fun ((id, name) : named) -> Show_id.to_string id ^ ":" ^ name

let area = function
  | Circle r -> 3. *. r *. r
  | Square s -> s *. s

let rec count = function
  | Leaf -> 0
  | Node (l, r) -> 1 + count l + count r

let names : I.Types.Inner.names = L.map Fun.id ["a"; "b"]
