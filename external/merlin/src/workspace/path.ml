module Part = struct
  type t = string

  let of_string s =
    if s = "" || String.contains s '/' || String.contains s '\000' then
      invalid_arg "Path.Part.of_string";
    s

  let to_string t = t
  let compare = String.compare
  let equal = String.equal

  let extension name =
    match String.rindex_opt name '.' with
    | Some i -> Some (String.sub name (i + 1) (String.length name - i - 1))
    | None -> None
end

type t = string

let of_string ?cwd path =
  if String.contains path '\000' then invalid_arg "Path.of_string";
  let absolute =
    if String.starts_with ~prefix:"/" path then path
    else
      let cwd =
        match cwd with
        | Some dir -> dir
        | None -> Sys.getcwd ()
      in
      Filename.concat cwd path
  in
  let push parts = function
    | "" | "." -> parts
    | ".." -> (
      match parts with
      | [] -> []
      | _ :: rest -> rest)
    | part -> part :: parts
  in
  let parts = List.fold_left push [] (String.split_on_char '/' absolute) in
  "/" ^ String.concat "/" (List.rev parts)

let to_string t = t
let equal = String.equal
let pp = Format.pp_print_string

(* Compare by component without splitting both paths on every comparison. *)
let compare a b =
  let n = min (String.length a) (String.length b) in
  let rec loop i =
    if Int.equal i n then Int.compare (String.length a) (String.length b)
    else if Char.equal a.[i] b.[i] then loop (i + 1)
    else if Char.equal a.[i] '/' then -1
    else if Char.equal b.[i] '/' then 1
    else Char.compare a.[i] b.[i]
  in
  loop 0

let dirname = Filename.dirname
let basename t = if t = "/" then "." else Filename.basename t

let concat t ~file_name =
  match file_name with
  | "." -> t
  | ".." -> dirname t
  | file_name -> Filename.concat t file_name
