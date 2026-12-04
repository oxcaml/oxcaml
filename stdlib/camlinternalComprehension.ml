open! Stdlib

type 'a rev_list =
  | Nil
  | Snoc of { init : 'a rev_list; last : 'a @@ global }

type 'a rev_dlist = 'a rev_list @ local -> 'a rev_list @ local

let rec rev_list_to_list' acc = function
  | Nil                 -> acc
  | Snoc { init; last } -> rev_list_to_list' (last :: acc) init
;;

let rev_list_to_list rl = rev_list_to_list' [] rl

(* Can be thought of as the combination of [map] and composition *)
let rec rev_dlist_concat_map l f acc = exclave_
  (* [List.fold_left (fun acc el -> f el acc) acc l], but more [local_] *)
  match l with
  | []      -> acc
  | el :: l -> rev_dlist_concat_map l f (f el acc)
;;

(* In the two functions below, we test [from = to_] before incrementing or
   decrementing [from], as otherwise [from + 1] (resp. [from - 1]) would wrap
   around when [to_] is [max_int] (resp. [min_int]) and the loop would never
   terminate. *)

let rec rev_dlist_concat_iterate_up from to_ f acc = exclave_
  if to_ < from
  then acc
  else begin
    let acc = f from acc in
    if from = to_
    then acc
    else rev_dlist_concat_iterate_up (from + 1) to_ f acc
  end
;;

let rec rev_dlist_concat_iterate_down from to_ f acc = exclave_
  if to_ > from
  then acc
  else begin
    let acc = f from acc in
    if from = to_
    then acc
    else rev_dlist_concat_iterate_down (from - 1) to_ f acc
  end
;;
