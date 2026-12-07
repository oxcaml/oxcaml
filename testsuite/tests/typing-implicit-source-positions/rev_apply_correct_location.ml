(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let f ~(here : [%call_pos]) x = here, x

[%%expect.type {|
val f : here:[%call_pos] -> 'a -> lexing_position * 'a
|}]

let result = () |> f |> f

(* Importantly, these locations are different. *)
[%%expect.type {|
val result : lexing_position * (lexing_position * unit)
|}]

class ['a] c : here:[%call_pos] -> 'a -> object
    method here : lexing_position * 'a
  end = fun ~(here : [%call_pos]) a -> object
    method here = here, a
  end

[%%expect.type {|
class ['a] c :
  here:[%call_pos] -> 'a -> object method here : lexing_position * 'a end
|}]

let obj = (() |> new c |> new c)

let second_here = fst obj#here
let first_here = fst (snd obj#here)#here


[%%expect.type {|
val obj : unit c c
val second_here : lexing_position
val first_here : lexing_position
|}]
