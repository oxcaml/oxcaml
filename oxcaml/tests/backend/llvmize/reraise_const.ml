(* The array case of an ocamllex JSON reader (reduced from Yojson): the
   accumulator starts as [] (the immediate 1) and reaches the End_of_array
   handler as an extra argument, through a reraise when "[]" ends the array
   before the first element. Compiled without -O3, the constant was read in the
   landing pad from a copy made after the call. *)
exception End_of_array

type t =
  [ `Int of int
  | `List of t list ]

type lb =
  { s : string;
    mutable pos : int
  }

let[@inline never] peek lb =
  if lb.pos < String.length lb.s then lb.s.[lb.pos] else '\000'

let[@inline never] read_space lb =
  while peek lb = ' ' do
    lb.pos <- lb.pos + 1
  done

let[@inline never] read_array_end lb =
  if peek lb = ']'
  then (
    lb.pos <- lb.pos + 1;
    raise End_of_array)

let[@inline never] read_array_sep lb =
  match peek lb with
  | ',' -> lb.pos <- lb.pos + 1
  | ']' ->
    lb.pos <- lb.pos + 1;
    raise End_of_array
  | _ -> failwith "array sep"

let rec read_json lb : t =
  match peek lb with
  | '0' .. '9' ->
    let start = lb.pos in
    while match peek lb with '0' .. '9' -> true | _ -> false do
      lb.pos <- lb.pos + 1
    done;
    `Int (int_of_string (String.sub lb.s start (lb.pos - start)))
  | '[' -> (
    lb.pos <- lb.pos + 1;
    let acc = ref [] in
    try
      read_space lb;
      read_array_end lb;
      acc := read_json lb :: !acc;
      while true do
        read_space lb;
        read_array_sep lb;
        read_space lb;
        acc := read_json lb :: !acc
      done;
      assert false
    with End_of_array -> `List (List.rev !acc))
  | ' ' ->
    lb.pos <- lb.pos + 1;
    read_json lb
  | _ -> failwith "char"

let () =
  List.iter
    (fun s ->
      match read_json { s; pos = 0 } with
      | `List l -> Printf.printf "%s: list %d\n" s (List.length l)
      | `Int n -> Printf.printf "%s: int %d\n" s n)
    ["[]"; "[ ]"; "[1,[],2]"; "[[[]],[1]]"]
