(* Comparison operators of [Scalar], through its interface: [negate] gives the
   complementary comparison and [swap] the one with the arguments exchanged,
   [create] builds the comparison from its result on each ordering, and
   signedness prints as in primitive names. The laws are checked on every
   comparison and a few arguments; only failures are printed, then a summary. *)

open Scalar

let failures = ref 0

let check name ok =
  if not ok
  then (
    incr failures;
    Printf.printf "FAILED: %s\n" name)

module I = Integer_comparison

let int_comparisons : I.t list =
  [Ceq; Cne; Clt; Cgt; Cle; Cge; Cult; Cugt; Cule; Cuge]

let unsigned_compare x y = Int.compare (x - min_int) (y - min_int)

(* The meaning of each integer comparison, on OCaml integers. *)
let eval_int (c : I.t) x y =
  let s = Int.compare x y and u = unsigned_compare x y in
  match c with
  | Ceq -> s = 0
  | Cne -> s <> 0
  | Clt -> s < 0
  | Cgt -> s > 0
  | Cle -> s <= 0
  | Cge -> s >= 0
  | Cult -> u < 0
  | Cugt -> u > 0
  | Cule -> u <= 0
  | Cuge -> u >= 0

(* -1 is the largest unsigned integer. *)
let int_args = [-1; 0; 1]

let () =
  List.iter
    (fun c ->
      List.iter
        (fun x ->
          List.iter
            (fun y ->
              let name = Printf.sprintf "%s %d %d" (I.to_string c) x y in
              check ("negate " ^ name)
                (eval_int (I.negate c) x y = not (eval_int c x y));
              check ("swap " ^ name) (eval_int (I.swap c) x y = eval_int c y x))
            int_args)
        int_args)
    int_comparisons

let () =
  List.iter
    (fun (signedness : Signedness.t) ->
      List.iter
        (fun (lt, eq, gt) ->
          let name =
            Printf.sprintf "create %s lt:%b eq:%b gt:%b"
              (Format.asprintf "%a" Signedness.print signedness)
              lt eq gt
          in
          match I.create signedness ~lt ~eq ~gt with
          | Ok c ->
            (* [c] holds on [x, y] exactly when the ordering of [x] and [y]
               (with [signedness]) is one of those asked for. *)
            List.iter
              (fun x ->
                List.iter
                  (fun y ->
                    let o =
                      match signedness with
                      | Signed -> Int.compare x y
                      | Unsigned -> unsigned_compare x y
                    in
                    let expected =
                      if o < 0 then lt else if o = 0 then eq else gt
                    in
                    check
                      (Printf.sprintf "%s on %d %d" name x y)
                      (eval_int c x y = expected))
                  int_args)
              int_args
          | Error constant ->
            (* Only the constant comparisons can't be built, and the error says
               which constant. *)
            check name (lt = eq && eq = gt && constant = lt))
        [ true, true, true;
          false, false, false;
          true, false, false;
          false, true, false;
          false, false, true;
          true, true, false;
          false, true, true;
          true, false, true ])
    [Signedness.Signed; Signedness.Unsigned]

module F = Float_comparison

let float_comparisons : F.t list =
  [CFeq; CFneq; CFlt; CFnlt; CFgt; CFngt; CFle; CFnle; CFge; CFnge]

(* The meaning of each float comparison: the "n" ones are the negations, so they
   hold on unordered (nan) arguments. *)
let eval_float (c : F.t) (x : float) y =
  match c with
  | CFeq -> x = y
  | CFneq -> not (x = y)
  | CFlt -> x < y
  | CFnlt -> not (x < y)
  | CFgt -> x > y
  | CFngt -> not (x > y)
  | CFle -> x <= y
  | CFnle -> not (x <= y)
  | CFge -> x >= y
  | CFnge -> not (x >= y)

let float_args = [0.; 1.; Float.nan]

let () =
  List.iter
    (fun c ->
      List.iter
        (fun x ->
          List.iter
            (fun y ->
              let name = Printf.sprintf "%s %h %h" (F.to_string c) x y in
              check ("negate " ^ name)
                (eval_float (F.negate c) x y = not (eval_float c x y));
              check ("swap " ^ name)
                (eval_float (F.swap c) x y = eval_float c y x))
            float_args)
        float_args)
    float_comparisons

let () =
  Printf.printf "signedness prints as: %s, %s\n"
    (Format.asprintf "%a" Signedness.print Signedness.Signed)
    (Format.asprintf "%a" Signedness.print Signedness.Unsigned);
  Printf.printf "comparison laws: %s\n"
    (if !failures = 0 then "ok" else Printf.sprintf "%d failures" !failures)
