(* TEST
 {
   stack-allocation;
   reference = "${test_source_directory}/loop_control_regions.stack.reference";
   native;
 }{
   no-stack-allocation;
   reference = "${test_source_directory}/loop_control_regions.heap.reference";
   native;
 }
*)

external local_stack_offset : unit -> int = "caml_local_stack_offset"
let local_stack_offset () = local_stack_offset () / (Sys.word_size / 8)
external opaque_local : ('a[@local_opt]) -> ('a[@local_opt]) = "%opaque"

let print_offsets (name,allocs) =
  let p xs = String.concat "; " (List.map Int.to_string xs) in
  Printf.printf "%25s: [%s]\n%!"
    name (p allocs)

let break_for () =
  let offset_loop = ref (-1) in
  let offset1 = local_stack_offset () in
  for _ = 0 to 10 do
    let z = stack_ (Some (Sys.opaque_identity 42)) in
    let _ = opaque_local z in
    offset_loop := local_stack_offset ();
    if Sys.opaque_identity true then break_
  done;
  let offset2 = local_stack_offset () in
  [offset1; !offset_loop; offset2]

let break_while () =
  let offset_loop = ref (-1) in
  let offset1 = local_stack_offset () in
  while true do
    let z = stack_ (Some (Sys.opaque_identity 42)) in
    let _ = opaque_local z in
    offset_loop := local_stack_offset ();
    if Sys.opaque_identity true then break_
  done;
  let offset2 = local_stack_offset () in
  [offset1; !offset_loop; offset2]

let break_after_iterations () =
  let offset_loop = ref (-1) in
  let offset1 = local_stack_offset () in
  for i = 0 to 10 do
    let z = stack_ (Some (Sys.opaque_identity 42)) in
    let _ = opaque_local z in
    offset_loop := local_stack_offset ();
    if i > 3 then break_
  done;
  let offset2 = local_stack_offset () in
  [offset1; !offset_loop; offset2]

let break_out_of_try () =
  let offset_loop = ref (-1) in
  let offset1 = local_stack_offset () in
  for _ = 0 to 10 do
    try
      let z = stack_ (Some (Sys.opaque_identity 42)) in
      let _ = opaque_local z in
      offset_loop := local_stack_offset ();
      if Sys.opaque_identity true then break_
    with Not_found -> ()
  done;
  let offset2 = local_stack_offset () in
  [offset1; !offset_loop; offset2]

(* continue_ tests record the offset on every iteration, since a region
   leaked by continue_ would show up as growth across iterations. *)

let record r = r := local_stack_offset () :: !r
let finish offset1 r offset2 = (offset1 :: List.rev !r) @ [offset2]

let continue_while () =
  let r = ref [] in
  let i = ref 0 in
  let offset1 = local_stack_offset () in
  while !i < 5 do
    let z = stack_ (Some (Sys.opaque_identity 42)) in
    let _ = opaque_local z in
    record r;
    incr i;
    if Sys.opaque_identity true then continue_;
    r := -1 :: !r (* not reached *)
  done;
  finish offset1 r (local_stack_offset ())

let continue_some_iterations () =
  let r = ref [] in
  let offset1 = local_stack_offset () in
  for i = 0 to 4 do
    let z = stack_ (Some (Sys.opaque_identity i)) in
    let _ = opaque_local z in
    record r;
    if i mod 2 = 0 then continue_;
    (* only reached on odd iterations *)
    let w = stack_ (Some (Sys.opaque_identity i)) in
    let _ = opaque_local w in
    record r
  done;
  finish offset1 r (local_stack_offset ())

let continue_out_of_try () =
  let r = ref [] in
  let offset1 = local_stack_offset () in
  for _ = 0 to 4 do
    try
      let z = stack_ (Some (Sys.opaque_identity 42)) in
      let _ = opaque_local z in
      record r;
      if Sys.opaque_identity true then continue_;
      r := -1 :: !r (* not reached *)
    with Not_found -> ()
  done;
  finish offset1 r (local_stack_offset ())

let continue_from_inner_cond () =
  let r = ref [] in
  let offset1 = local_stack_offset () in
  for _ = 0 to 4 do
    while
      (let z = stack_ (Some (Sys.opaque_identity 42)) in
       let _ = opaque_local z in
       record r;
       if Sys.opaque_identity true then continue_;
       false)
    do () done
  done;
  finish offset1 r (local_stack_offset ())

let continue_with_outer_local () =
  let r = ref [] in
  let outer = stack_ (Some (Sys.opaque_identity 0)) in
  let _ = opaque_local outer in
  let offset1 = local_stack_offset () in
  for i = 0 to 4 do
    let z = stack_ (Some (Sys.opaque_identity i)) in
    let _ = opaque_local z in
    record r;
    if Sys.opaque_identity true then continue_;
    r := -1 :: !r (* not reached *)
  done;
  let offset2 = local_stack_offset () in
  (match outer with Some 0 -> () | _ -> failwith "outer local clobbered");
  finish offset1 r offset2

let () =
  List.iter print_offsets [
    "break for",                 break_for ();
    "break while",               break_while ();
    "break after iterations",    break_after_iterations ();
    "break out of try",          break_out_of_try ();
    "continue while",            continue_while ();
    "continue some iterations",  continue_some_iterations ();
    "continue out of try",       continue_out_of_try ();
    "continue from inner cond",  continue_from_inner_cond ();
    "continue with outer local", continue_with_outer_local ();
  ]
