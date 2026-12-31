(* TEST
 arch_amd64;
 linux;
 no-address-sanitizer;
 reference = "${test_source_directory}/conditional_tailcall.reference";
 {
   flags = "-g -S -dcfg-invariants -omit-leaf-frame-pointers";
   native;
 }{
   (* The same reference: the result does not depend on the block layout. *)
   flags = "-g -S -dcfg-invariants -omit-leaf-frame-pointers";
   flags += " -reorder-blocks-random 17";
   native;
 }
*)

exception Rejected of int

let[@inline never] failure n = raise (Rejected n)
let[@inline never] increment n = Sys.opaque_identity n + 1

type t = A | B | C

let[@inline never] convert = function
  | 0 -> A
  | 1 -> B
  | 2 -> C
  | n -> failure n

(* Seed 17 separates the test block from its tail-call target. *)
let[@inline never] shuffled n (cell : int ref) =
  if n < 0 then increment n
  else if n = 0 then (cell := 10; n)
  else (cell := 20; n)

let[@inline never] prepared n =
  if n >= 0 then n else increment (n - 1)

let[@inline never] framed n =
  let n = increment n in
  if n >= 0 then n else increment n

let[@inline never] trapped n =
  try if n >= 0 then A else failure n with Rejected _ -> C

let[@inline never] combine x y = Sys.opaque_identity x - y + 7

let[@inline never] signed_regs x y =
  if x < y then combine x y else x

(* Both tests can enter the same tail-call block. *)
let[@inline never] shared x y =
  if x = 0 || y = 0 then combine x y else x

let () =
  let check n expected = assert (convert (Sys.opaque_identity n) = expected) in
  check 0 A;
  check 1 B;
  check 2 C;
  List.iter
    (fun n ->
      match convert (Sys.opaque_identity n) with
      | exception Rejected m -> assert (m = n)
      | _ -> assert false)
    [min_int; -1; 3; max_int];
  let cell = ref 0 in
  assert (shuffled (-4) cell = -3 && !cell = 0);
  assert (shuffled 0 cell = 0 && !cell = 10);
  assert (shuffled 1 cell = 1 && !cell = 20);
  assert (prepared (-4) = -4 && prepared 4 = 4);
  assert (framed (-4) = -2 && framed 4 = 5);
  assert (trapped (-1) = C && trapped 1 = A);
  assert (signed_regs (-5) 4 = -2 && signed_regs 5 4 = 5);
  assert (signed_regs 4 4 = 4);
  assert (shared 0 4 = 3 && shared 4 0 = 11 && shared 4 1 = 4)
