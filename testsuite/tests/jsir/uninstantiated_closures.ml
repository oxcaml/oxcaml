(* TEST
 flambda2;
 {
   native;
 }{
   jsir;
 }
*)


(* Same [Uninstantiated] code instantiated into two closures with different
   value slots. *)
let[@inline never] make_adder k = fun x -> x + k

let () =
  let add1 = make_adder 1 in
  let add2 = make_adder 2 in
  Printf.printf "%d %d\n" (add1 10) (add2 10)

(* Mutually recursive closures instantiated twice with different
   environments. *)
let[@inline never] parity k =
  let rec even n = if n = k then true else odd (n - 1)
  and odd n = if n = k then false else even (n - 1) in
  even, odd

let () =
  let even, odd = parity 0 in
  let even', odd' = parity 1 in
  Printf.printf "%b %b %b %b\n" (even 10) (odd 10) (even' 10) (odd' 10)

(* A statically allocated set of closures containing the wrapper of a function
   with an optional argument, which projects the function it wraps. *)
let rec sum ?(acc = 0) l =
  match l with [] -> acc | x :: l -> sum_opaque (acc + x) l

and sum_opaque acc l = (Sys.opaque_identity (sum ~acc)) l

let () = Printf.printf "%d\n" (sum [1; 2; 3; 4])

(* Recursive static group with a deferred value slot: the lifted partial
   application [List.map print_item] captures [print_item] from the same
   recursive group. *)
type tree =
  | Leaf of int
  | Node of tree list

let[@inline never] apply f x = f x

let rec print t =
  let rec aux t =
    match t with
    | Leaf n -> string_of_int n
    | Node l -> "(" ^ String.concat " " (apply (List.map print_item) l) ^ ")"
  in
  aux t

and print_item t = print t ^ ";"

let () = print_endline (print (Node [Leaf 1; Node [Leaf 2; Leaf 3]; Leaf 4]))
