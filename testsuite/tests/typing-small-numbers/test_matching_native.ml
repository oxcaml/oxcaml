(* TEST
 {
   toplevel;
 }{
   flambda2;
   toplevel.opt;
 }
*)

(* int8 *)

let zero =
  match 3s with
  | _ -> 0
;;

let one =
  match 3s with
  | 3s -> 1
  | _ -> 2
;;

let three_redundant =
  match 3s with
  | 3s -> 3
  | 3s -> 4
  | _ -> 5

let thirty =
  match 10s with
  | 0s -> 10
  | 5s -> 20
  | 10s -> 30
  | _ -> 40
;;

let forty =
  match 11s with
  | 0s -> 10
  | 5s -> 20
  | 10s -> 30
  | _ -> 40
;;

let five_hundred_partial =
  match 6s with
  | 0s | 1s | 2s | 3s | 4s | 5s | 6s | 7s | 8s | 9s | 10s -> 500
;;

(* untagged int8 *)

let zero =
  match #3s with
  | _ -> 0
;;

let one =
  match #3s with
  | #3s -> 1
  | _ -> 2
;;

let three_redundant =
  match #3s with
  | #3s -> 3
  | #3s -> 4
  | _ -> 5

let thirty =
  match #10s with
  | #0s -> 10
  | #5s -> 20
  | #10s -> 30
  | _ -> 40
;;

let forty =
  match #11s with
  | #0s -> 10
  | #5s -> 20
  | #10s -> 30
  | _ -> 40
;;

let five_hundred_partial =
  match #6s with
  | #0s | #1s | #2s | #3s | #4s | #5s | #6s | #7s | #8s | #9s | #10s -> 500
;;

(* int16 *)

let zero =
  match 3S with
  | _ -> 0
;;

let one =
  match 3S with
  | 3S -> 1
  | _ -> 2
;;

let three_redundant =
  match 3S with
  | 3S -> 3
  | 3S -> 4
  | _ -> 5

let thirty =
  match 10S with
  | 0S -> 10
  | 5S -> 20
  | 10S -> 30
  | _ -> 40
;;

let forty =
  match 11S with
  | 0S -> 10
  | 5S -> 20
  | 10S -> 30
  | _ -> 40
;;

let five_hundred_partial =
  match 6S with
  | 0S | 1S | 2S | 3S | 4S | 5S | 6S | 7S | 8S | 9S | 10S -> 500
;;

(* untagged int16 *)

let zero =
  match #3S with
  | _ -> 0
;;

let one =
  match #3S with
  | #3S -> 1
  | _ -> 2
;;

let three_redundant =
  match #3S with
  | #3S -> 3
  | #3S -> 4
  | _ -> 5

let thirty =
  match #10S with
  | #0S -> 10
  | #5S -> 20
  | #10S -> 30
  | _ -> 40
;;

let forty =
  match #11S with
  | #0S -> 10
  | #5S -> 20
  | #10S -> 30
  | _ -> 40
;;

let five_hundred_partial =
  match #6S with
  | #0S | #1S | #2S | #3S | #4S | #5S | #6S | #7S | #8S | #9S | #10S -> 500
;;
