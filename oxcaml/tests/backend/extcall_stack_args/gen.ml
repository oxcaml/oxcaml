(* Generates a call to a C function with more than 4095 bytes of arguments on
   the stack, ending with narrow integers. Those are packed on macOS for arm64,
   so some of them are at offsets above 4095 that are not multiples of 8. The
   same narrow values are passed more than once. *)

(* At most 8 of these are in registers, leaving 512 * 8 = 4096 bytes. *)
let num_wide = 8 + 512

let narrow = [8; 8; 16; 16; 8; 32; 32; 8]

let num_args = num_wide + List.length narrow

let init sep n f = String.concat sep (List.init n f)

let generate_ml () =
  Printf.printf "external sum :\n  %s ->\n  %s ->\n  (int64[@unboxed])\n"
    (init " ->\n  " num_wide (fun _ -> "(int64[@unboxed])"))
    (String.concat " ->\n  "
       (List.map
          (fun width ->
            if width = 32
            then "(int32[@unboxed])"
            else Printf.sprintf "(int%d[@unboxed])" width)
          narrow));
  Printf.printf "  = \"sum_bytecode\" \"sum_native\" [@@noalloc]\n\n";
  Printf.printf "let[@inline never] f x a b c =\n  sum\n    %s\n    %s\n\n"
    (init "\n    " num_wide (fun i ->
         if i mod 2 = 0 then "x" else Printf.sprintf "%dL" i))
    (String.concat " "
       (List.map (function 8 -> "a" | 16 -> "b" | _ -> "c") narrow));
  Printf.printf
    "let () =\n\
    \  Printf.printf \"%%Ld\\n\"\n\
    \    (f 3L (Stdlib_stable.Int8.of_int (-5))\n\
    \       (Stdlib_stable.Int16.of_int 1234) 567890l)\n"

let generate_c () =
  let arg i =
    if i < num_wide
    then Printf.sprintf "int64_t a%d" i
    else Printf.sprintf "int%d_t a%d" (List.nth narrow (i - num_wide)) i
  in
  Printf.printf "#include <stdint.h>\n#include <stdlib.h>\n\n";
  Printf.printf "int64_t sum_native(\n  %s)\n{\n" (init ",\n  " num_args arg);
  Printf.printf "  int64_t sum = 0;\n";
  (* The weights detect arguments that have been exchanged. *)
  for i = 0 to num_args - 1 do
    Printf.printf "  sum += %d * (int64_t) a%d;\n" (i + 1) i
  done;
  Printf.printf "  return sum;\n}\n\nvoid sum_bytecode(void) { abort(); }\n"

let () =
  match Sys.argv.(1) with
  | "ml" -> generate_ml ()
  | "c" -> generate_c ()
  | arg -> failwith arg
