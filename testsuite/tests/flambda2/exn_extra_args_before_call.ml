(* TEST
 flambda;
 flags = "-extension let_mutable";
 native;
*)

(* The extra arguments of an exception continuation (the values of the mutable
   variables in scope) are evaluated before the call that may raise, not in
   the handler. See GitHub issue #8109. *)

type t = { mutable m : int }

let[@inline never] bump_and_raise q : unit =
  q.m <- q.m + 100;
  raise Exit

let[@inline never] field q =
  let r = ref 0 in
  try
    r := q.m;
    bump_and_raise q;
    !r
  with Exit -> !r

let[@inline never] bump_ref_and_raise s : unit =
  s := !s + 100;
  raise Exit

let[@inline never] reference s =
  let r = ref 0 in
  try
    r := !s;
    bump_ref_and_raise s;
    !r
  with Exit -> !r

let[@inline never] bump_array_and_raise a : unit =
  a.(0) <- a.(0) + 100;
  raise Exit

let[@inline never] array_element a =
  let r = ref 0 in
  try
    r := a.(0);
    bump_array_and_raise a;
    !r
  with Exit -> !r

let[@inline never] let_mutable q =
  let mutable r = 0 in
  try
    r <- q.m;
    bump_and_raise q;
    r
  with Exit -> r

let[@inline never] two_variables q s =
  let r1 = ref 0 in
  let r2 = ref 0 in
  try
    r1 := q.m;
    r2 := !s;
    bump_and_raise q;
    !r1 + !r2
  with Exit -> !r1 + !r2

let () =
  Printf.printf "field: %d\n" (field { m = 5 });
  Printf.printf "reference: %d\n" (reference (ref 6));
  Printf.printf "array element: %d\n" (array_element [| 7 |]);
  Printf.printf "let mutable: %d\n" (let_mutable { m = 8 });
  Printf.printf "two variables: %d\n" (two_variables { m = 9 } (ref 10))
