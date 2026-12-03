(* TEST
 flags = " -w +A -strict-sequence ";
 flags += " -w -70";
 oxpect;
*)

(* From testsuite/tests/typing-warnings/ambiguous_guarded_disjunction.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type expr = Val of int | Rest
[%%expect.type {|
type expr = Val of int | Rest
|}]

let not_ambiguous__several_orpats = function
  | `A ((`B (x, Some _, _) | `B (x, _, Some _)),
        (`C (y, Some _, _) | `C (y, _, Some _)),
        (`D1 (_, z, Some _, _) | `D2 (_, z, _, Some _))) when x < y && x < z ->
      ()
  | _ -> ()
[%%expect.type {|
val not_ambiguous__several_orpats :
  [> `A of
       [> `B of 'a * 'b option * 'c option ] *
       [> `C of 'a * 'd option * 'e option ] *
       [> `D1 of 'f * 'a * 'g option * 'h | `D2 of 'i * 'a * 'j * 'k option ]
  ] -> unit
|}]
;;

let not_ambiguous__lazy = function
  | (([], _), lazy x) | ((_, []), lazy x) when x -> ()
  | _ -> ()
[%%expect.type {|
val not_ambiguous__lazy :
  ('a : any) ('b : any). ('a list * 'b list) * bool lazy_t -> unit
|}]
;;

(* Mixed case *)
type t2 = A of int * int | B of int * int
[%%expect.type {|
type t2 = A of int * int | B of int * int
|}]
;;

let ambiguous_xy_but_not_ambiguous_z g = function
  | A (x as z,(0 as y))|A (0 as y as z,x)|B (x,(y as z)) when g x (y+z) -> 1
  | _ -> 2
[%%expect.warn {|
File "_", lines 1-2, characters 41-10:
Warning 4 [fragile-match]: this pattern-matching is fragile.
  It will remain exhaustive when constructors are added to type t2.
File "_", line 1, characters 4-56:
Warning 57 [ambiguous-var-in-pattern-guard]: Ambiguous or-pattern variables under
  guard; variables x, y appear in different places in different or-pattern
  alternatives.
  Only the first match will be used to evaluate the guard expression.
  (see manual section 13.5.4)
|}]
[%%expect.type {|
val ambiguous_xy_but_not_ambiguous_z : (int -> int -> bool) -> t2 -> int
|}]
;;

(* if the check for the ambiguous case is guarded,
   there is still a warning *)
let guarded_ambiguity = function
  | (Val x, Val y) when x < 0 || y < 0 -> ()
  | ((Val y, _) | (_, Val y)) when y < 0 -> ()
  | (_, Rest) -> ()
  | (_, Val x) ->
      (* the reader can expect *)
      assert (x >= 0);
      (* to hold here. *)
      ()
[%%expect.warn {|
File "_", line 2, characters 4-29:
Warning 57 [ambiguous-var-in-pattern-guard]: Ambiguous or-pattern variables under
  guard; variable y appears in different places in different or-pattern
  alternatives.
  Only the first match will be used to evaluate the guard expression.
  (see manual section 13.5.4)
|}]
[%%expect.type {|
val guarded_ambiguity : expr * expr -> unit
|}]
;;

(* see GPR#1552 *)
type a = A1 | A2
[%%expect.type {|
type a = A1 | A2
|}]

type 'a alg =
  | Val of 'a
  | Binop of 'a alg * 'a alg
[%%expect.type {|
type 'a alg = Val of 'a | Binop of 'a alg * 'a alg
|}]

let cmp (pred : a -> bool) (x : a alg) (y : a alg) =
  match x, y with
  | Val A1, Val A1 -> ()
  | ((Val x, _) | (_, Val x)) when pred x -> ()
  (* below: silence exhaustiveness/fragility warnings *)
  | (Val (A1 | A2) | Binop _), _ -> ()
[%%expect.warn {|
File "_", line 3, characters 4-29:
Warning 57 [ambiguous-var-in-pattern-guard]: Ambiguous or-pattern variables under
  guard; variable x appears in different places in different or-pattern
  alternatives.
  Only the first match will be used to evaluate the guard expression.
  (see manual section 13.5.4)
|}]
[%%expect.type {|
val cmp : (a -> bool) -> a alg -> a alg -> unit
|}]
;;
