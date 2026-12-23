(* TEST
 flambda2;
 {
   native;
 }{
   flags = "-O3";
   native;
 }{
   jsir-wasm;
 }{
   flags = "-O3";
   jsir-wasm;
 }{
   flags = "-Oclassic";
   jsir-wasm;
 }
*)

(* For WebAssembly, the tagging of an integer which is used once is delayed
   until its use. Checks the uses which are not next to the tagging: in the arm
   of a switch, in an exception handler, after a loop, in a closure, and
   through an alias. *)

let[@inline never] opaque x = Sys.opaque_identity x

let cell = ref 0

(* Neither branch can reuse the other's untagging of [x]. *)
let[@inline never] choose b x = if b then x + 1 else x - 1

(* The arm of a switch passes the integer to a continuation. *)
let[@inline never] switch_arm a b =
  let s = a + b in
  let t = match opaque a with 0 -> s | 1 -> s * 2 | 2 -> s - 1 | _ -> 7 in
  s = t, s == t, t

let[@inline never] switch_arm_once a b =
  let s = a + b in
  match opaque a with 0 -> s | 1 -> 10 | 2 -> 20 | _ -> 30

(* An exception handler uses integers computed before the [try]. *)
let[@inline never] handler n =
  let x = n * 2 in
  let y = n + 1 in
  match
    if opaque true
    then (
      cell := x + y;
      raise Exit)
    else x
  with
  | v -> v + y
  | exception Exit -> !cell + x + y

let[@inline never] handler_once n =
  let x = n * 3 in
  try if opaque true then raise Not_found else 0 with Not_found -> x

let[@inline never] handler_in_loop n =
  let r = ref 0 in
  (try
     for i = 0 to n do
       let j = i * 2 in
       if j > 10
       then (
         cell := j;
         raise Exit);
       r := !r + j
     done
   with Exit -> r := !r + (!cell * 100));
  !r

let[@inline never] nested_handlers n =
  let x = n * 3 in
  let y = try if n > 0 then x + 1 else raise Not_found with Not_found -> x - 1 in
  let z =
    try
      if y > 5 then raise Exit;
      y
    with Exit -> x
  in
  x, y, z

(* The integer is used after a loop, and in it. *)
let[@inline never] loop n =
  let acc = ref 0 and l = ref [] in
  for i = 0 to n do
    acc := !acc + i;
    if i mod 3 = 0 then l := !acc :: !l
  done;
  !acc, !l

let[@inline never] loop_result n =
  let t = n + 7 in
  let p = t, t in
  let q = if opaque true then fst p else 0 in
  let r = ref t in
  for _ = 1 to 3 do
    r := !r + q
  done;
  !r, q, t

(* Tagging [y] on entry to the loop does not define it on the other path. *)
let[@inline never] loop_and_join b x =
  let y = x + 3 in
  (if b then
     for _i = 1 to 2 do
       ignore (Sys.opaque_identity x : int)
     done);
  y

(* The integer is used in closures. *)
let[@inline never] closures n =
  let x = n + 1 in
  let g () = x + 1 in
  let h y = x + y in
  g (), h 3, x

let[@inline never] recursive_closure n =
  let x = n + 1 in
  let res = ref 0 in
  let rec go i =
    if i > 0
    then (
      res := !res + x;
      go (i - 1))
  in
  go 3;
  !res, x

(* An alias of the integer is used several times. *)
let[@inline never] alias a b =
  let x = a + b in
  let y = x in
  y, y, [y; y]

let[@inline never] alias_of_large a =
  let x = a + 1 in
  let y = x in
  let z = y in
  z == z, [z; z]

let print_list l = String.concat ";" (List.map string_of_int l)

let () =
  assert (choose true 42 = 43);
  assert (choose false 42 = 41);
  assert (loop_and_join true 42 = 45);
  assert (loop_and_join false 42 = 45);
  let a, b, c = switch_arm (opaque 1) (opaque 2) in
  Printf.printf "switch_arm %b %b %d\n" a b c;
  let a, b, c = switch_arm (opaque 3) (opaque 4) in
  Printf.printf "switch_arm %b %b %d\n" a b c;
  let a, b, c = switch_arm (opaque 0) (opaque max_int) in
  Printf.printf "switch_arm %b %b %d\n" a b c;
  Printf.printf "switch_arm_once %d %d %d\n"
    (switch_arm_once (opaque 0) (opaque max_int))
    (switch_arm_once (opaque 1) (opaque 2))
    (switch_arm_once (opaque 5) (opaque 2));
  Printf.printf "handler %d %d\n" (handler (opaque 5)) (handler (opaque max_int));
  Printf.printf "handler_once %d %d\n" (handler_once (opaque 5))
    (handler_once (opaque max_int));
  Printf.printf "handler_in_loop %d %d\n" (handler_in_loop (opaque 3))
    (handler_in_loop (opaque 20));
  let a, b, c = nested_handlers (opaque 2) in
  Printf.printf "nested_handlers %d %d %d\n" a b c;
  let a, b, c = nested_handlers (opaque 0) in
  Printf.printf "nested_handlers %d %d %d\n" a b c;
  let a, l = loop (opaque 10) in
  Printf.printf "loop %d [%s]\n" a (print_list l);
  let a, b, c = loop_result (opaque 1) in
  Printf.printf "loop_result %d %d %d\n" a b c;
  let a, b, c = closures (opaque 41) in
  Printf.printf "closures %d %d %d\n" a b c;
  let a, b = recursive_closure (opaque 4) in
  Printf.printf "recursive_closure %d %d\n" a b;
  let a, b, l = alias (opaque 1) (opaque 2) in
  Printf.printf "alias %d %d [%s]\n" a b (print_list l);
  let a, b, l = alias (opaque max_int) (opaque (-5)) in
  Printf.printf "alias %d %d [%s]\n" a b (print_list l);
  let a, l = alias_of_large (opaque (max_int - 1)) in
  Printf.printf "alias_of_large %b [%s]\n" a (print_list l)
