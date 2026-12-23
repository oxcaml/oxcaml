(* TEST
 reference = "${test_source_directory}/exn_extra_args_from_operands.reference";
 flambda2;
 {
   flags = "-extension let_mutable";
   native;
 } {
   flags = "-extension let_mutable -O3";
   native;
 } {
   flags = "-extension let_mutable -Oclassic";
   native;
 } {
   flags = "-extension let_mutable";
   bytecode;
 }
*)

(* Assignments to mutable variables made while evaluating the operands of a
   raising primitive must be visible in the exception handler. Operands are
   evaluated right to left, which the cases with two operands rely on. *)

let opaque = Sys.opaque_identity

let show name n = Printf.printf "%s: %d\n" name n

let arr = opaque [| 10; 20; 30 |]

let str = opaque "abc"

let[@inline never] fail (_ : int) = raise Exit

(* The program from issue 8838. *)
let () =
  let r = ref 0 in
  (try raise (r := 1; Exit) with Exit -> ());
  show "raise" !r

let () =
  let mutable r = 0 in
  (try raise (r <- 1; Exit) with Exit -> ());
  show "raise, let mutable" r

let () =
  let r = ref 0 in
  (try raise_notrace (r := 1; Exit) with Exit -> ());
  show "raise_notrace" !r

let () =
  let r = ref 0 in
  let n = try raise (r := 1; Exit) with Exit -> !r + 10 in
  show "raise, read in handler" n

let () =
  let r = ref 0 in
  (try
     let x = arr.((r := 1; opaque 3)) in
     r := x
   with Invalid_argument _ -> ());
  show "array get, let-bound" !r

let () =
  let r = ref 0 in
  let n = try arr.((r := 1; opaque 3)) with Invalid_argument _ -> !r + 10 in
  show "array get, not let-bound" n

let () =
  let r = ref 1 in
  (try arr.((r := !r + 1; opaque 3)) <- (r := !r * 10; 0)
   with Invalid_argument _ -> ());
  show "array set, two operands" !r

let () =
  let r = ref 0 in
  (try
     let c = str.[(r := 1; opaque 3)] in
     r := Char.code c
   with Invalid_argument _ -> ());
  show "string get" !r

let () =
  let r = ref 0 in
  (try
     let x = (r := !r + 2; opaque 1) / (r := 1; opaque 0) in
     r := x
   with Division_by_zero -> ());
  show "division" !r

let () =
  let r = ref 0 in
  (try
     let x = (r := !r + 2; opaque 1) mod (r := 1; opaque 0) in
     r := x
   with Division_by_zero -> ());
  show "modulo" !r

let () =
  let r = ref 0 in
  (try
     let x = int_of_string (r := 1; opaque "x") in
     r := x
   with Failure _ -> ());
  show "external" !r

let () =
  let mutable r = #(0, 0) in
  (try raise (r <- #(1, 2); Exit) with Exit -> ());
  let #(a, b) = r in
  show "raise, unboxed product" ((10 * a) + b);
  let mutable s = #(0, 0) in
  (try
     let x = arr.((s <- #(3, 4); opaque 3)) in
     s <- #(x, x)
   with Invalid_argument _ -> ());
  let #(a, b) = s in
  show "array get, unboxed product" ((10 * a) + b)

let () =
  let r = ref 0 in
  let s = ref 0 in
  (try
     (try raise (r := 1; s := 2; Exit) with Not_found -> r := 100);
     s := 200
   with Exit -> ());
  show "nested try" ((10 * !r) + !s);
  let r = ref 0 in
  let s = ref 0 in
  (try
     try
       let x = arr.((r := 1; opaque 3)) in
       r := x
     with Invalid_argument _ -> s := !r + 1; raise (r := !r + 2; Exit)
   with Exit -> ());
  show "nested try, raise in handler" ((10 * !r) + !s)

let () =
  let r = ref 0 in
  for i = 1 to 3 do
    try raise (r := !r + i; Exit) with Exit -> ()
  done;
  show "loop" !r

let () =
  let r = ref 0 in
  (try raise (if opaque true then (r := 1; Exit) else (r := 2; Not_found))
   with Exit | Not_found -> ());
  show "raise, if in operand" !r

let () =
  let r = ref 0 in
  (try raise (for i = 1 to 4 do r := !r + i done; Exit) with Exit -> ());
  show "raise, loop in operand" !r

let () =
  let mutable r = 0 in
  (try raise (let mutable x = 5 in x <- x + 1; r <- x; Exit)
   with Exit -> ());
  show "raise, mutable in operand" r

let () =
  let r = ref 0 in
  (try
     let x : int = raise (r := 1; Exit) in
     r := x
   with Exit -> ());
  show "raise, let-bound" !r

let () =
  let r = ref 0 in
  let x = arr.((r := 1; opaque 2)) in
  show "no exception" (x + !r)

let () =
  let r = ref 0 in
  (try fail (r := 1; 0) with Exit -> ());
  show "function call" !r
