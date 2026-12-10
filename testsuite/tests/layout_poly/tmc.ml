(* TEST
 flags = "-extension layout_poly_alpha -extension layouts_beta";
 { expect; }
 { expect.opt; }
*)

external to_float : float# -> float = "%box_float"
[%%expect{|
external to_float : float# -> float = "%box_float"
|}]

(* poly_ functions that are tail_mod_cons *)

(* [rec] prevents layout polymorphism, so [go] is not poly_ itself, but its
   TMC code is part of the layout-poly template for [repeat]. *)
let _ =
  let poly_ repeat n x =
    let[@tail_mod_cons] rec go n =
      if n = 0 then [] else x :: (go [@tailcall]) (n - 1)
    in
    go n
  in
  let a, b, c, d =
    match repeat 2 #(11, 22) with
    | [#(a, b); #(c, d)] -> a, b, c, d
    | _ -> failwith "expected two elements"
  in
  let e =
    match repeat 1 #1.5 with
    | [x] -> to_float x
    | _ -> failwith "expected one element"
  in
  a, b, c, d, e
[%%expect{|
- : int * int * int * int * float = (11, 22, 11, 22, 1.5)
|}]

let _ =
  let poly_ map f xs =
    let[@tail_mod_cons] rec go xs =
      match xs with
      | [] -> []
      | x :: xs -> f x :: (go [@tailcall]) xs
    in
    go xs
  in
  let a, b, c, d =
    match map (fun #(a, b) -> #(b, a)) [#(1, 2); #(3, 4)] with
    | [#(a, b); #(c, d)] -> a, b, c, d
    | _ -> failwith "expected two elements"
  in
  a, b, c, d, map (fun x -> x + 1) [1]
[%%expect{|
- : int * int * int * int * int list = (2, 1, 4, 3, [2])
|}]

let[@tail_mod_cons] rec poly_ copy xs =
  match xs with
  | [] -> []
  | x :: xs -> x :: (copy [@tailcall]) xs
[%%expect{|
Line 1, characters 30-34:
1 | let[@tail_mod_cons] rec poly_ copy xs =
                                  ^^^^
Warning 218: poly_ has no effect in recursive bindings, which do not support layout polymorphism. Consider using a regular let rec instead.

val copy : 'a list -> 'a list = <fun>
|}]

(* tail_mod_cons functions containing lpoly functions *)

let _ =
  let poly_ id x = x in
  let[@tail_mod_cons] rec copy_float (xs : float# list) =
    match xs with
    | [] -> []
    | x :: xs -> id x :: (copy_float [@tailcall]) xs
  in
  match copy_float [#1.5; #2.5] with
  | [x; y] -> to_float x, to_float y
  | _ -> failwith "expected two elements"
[%%expect{|
Line 6, characters 25-52:
6 |     | x :: xs -> id x :: (copy_float [@tailcall]) xs
                             ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 222 [tmc-breaks-tailcall-region]: This call is in tail-modulo-cons
  position in a TMC function, but it is enclosed in a local-allocation region
  that cannot be closed prior to the call, preventing the function from
  running in constant stack space.
  This happens when either the callee or an argument is at the "local" mode and
  may point to a value allocated in the surrounding region. Recursive calls,
  parameters, non-allocating projections of parameters, immediates, and
  values at the "global" mode are allowed.

- : float * float = (1.5, 2.5)
|}]

(* The local poly_ function is duplicated into the direct and
   destination-passing versions of [swap_all]. *)
let[@tail_mod_cons] rec swap_all (xs : #(int * int) list) =
  let poly_ swap #(a, b) = #(b, a) in
  match xs with
  | [] -> []
  | x :: xs -> swap x :: (swap_all [@tailcall]) xs

let _ =
  match swap_all [#(1, 2); #(3, 4)] with
  | [#(a, b); #(c, d)] -> a, b, c, d
  | _ -> failwith "expected two elements"
[%%expect{|
val swap_all : #(int * int) list -> #(int * int) list = <fun>
- : int * int * int * int = (2, 1, 4, 3)
|}]

(* The local poly_ function is used at two layouts. *)
let[@tail_mod_cons] rec pairs (xs : float# list) =
  let poly_ pair x y = #(x, y) in
  match xs with
  | [] -> []
  | x :: xs ->
    let #(_, s) = pair 0 "unused" in
    ignore (Sys.opaque_identity s);
    pair x x :: (pairs [@tailcall]) xs

let _ =
  match pairs [#1.5] with
  | [#(x, y)] -> to_float x, to_float y
  | _ -> failwith "expected one element"
[%%expect{|
val pairs : float# list -> #(float# * float#) list = <fun>
- : float * float = (1.5, 1.5)
|}]
