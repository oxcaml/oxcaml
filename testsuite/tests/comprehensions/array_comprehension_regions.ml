(* TEST
 {
   flags = "-extension comprehensions";
   stack-allocation;
   native;
 }
*)

external local_stack_offset : unit -> int = "caml_local_stack_offset"
let stack_words () = local_stack_offset () / (Sys.word_size / 8)

let[@inline never] use (p : int * int @ local) = fst p + snd p

let first_offset = ref max_int
let offset_changed = ref false

let see_offset () =
  let offset = stack_words () in
  if !first_offset = max_int then first_offset := offset
  else if offset <> !first_offset then offset_changed := true

let check what f n =
  first_offset := max_int;
  offset_changed := false;
  let result = f n in
  if !first_offset = max_int then failwith (what ^ ": no iterations");
  if !offset_changed then failwith (what ^ ": local stack offset changed");
  ignore (Sys.opaque_identity result)

let comp_range n =
  [| (see_offset (); use (stack_ (i, i + 1))) for i = 1 to n |]

let comp_in n =
  let input = Array.init n (fun i -> i) in
  [| (see_offset (); use (stack_ (i, i + 1))) for i in input |]

let comp_nested n =
  [| (see_offset (); use (stack_ (i, j)))
     for i = 1 to 10
     for j = 1 to n |]

let comp_when n =
  [| (see_offset (); use (stack_ (i, i + 1)))
     for i = 1 to n
     when Sys.opaque_identity (i mod 2 = 0) |]

let () =
  check "range" comp_range 1000;
  check "in" comp_in 1000;
  check "nested" comp_nested 100;
  check "when" comp_when 1000
