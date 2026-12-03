(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension-universe alpha ";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-unique/overwriting_map.ml (expect test): an item
   of it that reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: the compiler fails after type checking
   it (Location.todo_overwrite_not_implemented). *)

(* CR uniqueness: To run this test replace 'expect' above by 'native'
   and delete the expect block. *)
let rec map f xs =
  match xs with
  | hd :: tl as xs -> overwrite_ xs with f hd :: map f tl
  | [] -> []

let () =
  let xs = [1;2;3] in

  let baseline_allocation = Gc.allocated_bytes() -. Gc.allocated_bytes() in
  let before = Gc.allocated_bytes () in
  let _ = Sys.opaque_identity (map (fun x -> x + 1) xs) in
  let after = Gc.allocated_bytes () in
  let bytes_per_word = Sys.word_size / 8 in
  let delta =
    int_of_float ((after -. before) -. baseline_allocation) / bytes_per_word
  in
  let msg =
    match delta with
    | 0 -> "No Allocation"
    | n -> "Allocated " ^ string_of_int n ^ " words"
  in
  Printf.printf "%15s: %s\n" "List.map" msg
