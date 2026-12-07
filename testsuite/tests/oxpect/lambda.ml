(* TEST
 oxpect;
*)

(* [%%expect.lambda] shows the item's Lambda code, [%%expect.rawlambda] the
   Lambda code before simplification. *)

let add3 a b c = a + b + c
[%%expect.lambda {|
add3 =
  (function {nlocal = 0} a[value<int>] b[value<int>] c[value<int>] : int
    (%int_add (%int_add a b) c))
|}]

let f (Some x) = x + 10
[%%expect.warn {|
Line 1, characters 6-14:
1 | let f (Some x) = x + 10
          ^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "None"
|}]
[%%expect.lambda {|
f =
  (function {nlocal = 0}
    param[value<(consts (0)) (non_consts ([0: value<int>]))>] : int
    (if (isint param)
      (raise (makeblock 0 (getpredef Match_failure!!) [0: "" 1 6]))
      (%int_add (field_imm 0 param) 10)))
|}]

let k x = let y = x * 2 in y
[%%expect.rawlambda {|
k =
  (function {nlocal = 0} x[value<int>] : int
    (let (y =[value<int>] (%int_mul x 2)) y))
k = (field_imm 0 include)
|}]
