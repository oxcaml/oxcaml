(* recover.exe FILE...

   Runs the recovering parser on test cases and prints, for each case, the
   errors and the parsetree, and the violations of the properties that [Harness]
   checks (lines starting with "!!!").

   A file holds cases, each introduced by a line "(*** OPTIONS: DESCRIPTION
   ***)" or "(*** DESCRIPTION ***)". OPTIONS is a comma-separated list of: an
   entry point of [Harness.entries] (the default is given by the extension of
   the file: .impl, .intf, .top, .use or that of an entry point), and "noast" to
   print the parsetree only as source. The text before the first case is
   ignored. *)

open Harness

type case =
  { description : string;
    entry : string;
    ast : bool;
    line : int;
    input : input
  }

let marker line =
  let prefix = "(*** " and suffix = " ***)" in
  let n = String.length line
  and p = String.length prefix
  and s = String.length suffix in
  if
    n >= p + s
    && String.starts_with ~prefix line
    && String.ends_with ~suffix line
  then Some (String.sub line p (n - p - s))
  else None

let parse_marker ~default_entry contents =
  let entry = ref default_entry and ast = ref true in
  let option = function
    | "noast" ->
      ast := false;
      true
    | name when Option.is_some (find_entry name) ->
      entry := name;
      true
    | _ -> false
  in
  let description =
    match String.index_opt contents ':' with
    | Some i
      when List.for_all option
             (List.map String.trim
                (String.split_on_char ',' (String.sub contents 0 i))) ->
      String.trim (String.sub contents (i + 1) (String.length contents - i - 1))
    | _ ->
      entry := default_entry;
      ast := true;
      contents
  in
  description, !entry, !ast

let split_cases ~file text =
  let default_entry = Filename.extension file |> String.map Fun.id in
  let default_entry =
    if String.length default_entry > 1
    then String.sub default_entry 1 (String.length default_entry - 1)
    else "impl"
  in
  let cases = ref [] in
  let current = ref None in
  let finish stop =
    Option.iter
      (fun (description, entry, ast, line, start) ->
        cases
          := { description;
               entry;
               ast;
               line;
               input = { file; text; start; stop }
             }
             :: !cases)
      !current
  in
  let rec loop ~lnum ~bol =
    if bol < String.length text
    then (
      let eol =
        match String.index_from_opt text bol '\n' with
        | Some i -> i
        | None -> String.length text
      in
      let next = min (eol + 1) (String.length text) in
      (match marker (String.sub text bol (eol - bol)) with
      | Some contents ->
        finish bol;
        let description, entry, ast = parse_marker ~default_entry contents in
        let start : Lexing.position =
          { pos_fname = file;
            pos_lnum = lnum + 1;
            pos_bol = next;
            pos_cnum = next
          }
        in
        current := Some (description, entry, ast, lnum + 1, start)
      | None -> ());
      loop ~lnum:(lnum + 1) ~bol:next)
  in
  loop ~lnum:1 ~bol:0;
  finish (String.length text);
  List.rev !cases

let print_source_lines case =
  let input = case.input in
  let text =
    String.sub input.text input.start.pos_cnum
      (input.stop - input.start.pos_cnum)
  in
  let lines = String.split_on_char '\n' text in
  (* Drop the trailing empty lines *)
  let lines =
    List.rev lines
    |> List.fold_left
         (fun acc l -> if acc = [] && String.trim l = "" then [] else l :: acc)
         []
  in
  List.iteri (fun i l -> Printf.printf "%4d | %s\n" (case.line + i) l) lines

(* Pprintast loops on some parsetrees, e.g. [let () x = 1] *)
let safe_print f x =
  match with_timeout 5 (fun () -> Format.asprintf "%a" f x) with
  | s -> s
  | exception exn -> Printf.sprintf "(printer raised %s)\n" (exn_to_string exn)

let with_newline s =
  if s = "" || s.[String.length s - 1] = '\n' then s else s ^ "\n"

let violations = ref 0

let flag fmt =
  Printf.ksprintf
    (fun s ->
      incr violations;
      Printf.printf "!!! %s\n" s)
    fmt

let run_case case =
  Printf.printf "==== %s, line %d: %s [%s]\n" case.input.file case.line
    case.description case.entry;
  print_source_lines case;
  match find_entry case.entry with
  | None -> flag "unknown entry point %s" case.entry
  | Some (Entry entry) -> (
    match run_recovering entry case.input with
    | Raised exn -> flag "the recovering parser raised: %s" (exn_to_string exn)
    | Parsed (tree, errors) -> (
      (match errors with
      | [] -> Printf.printf "---- no errors\n"
      | _ ->
        Printf.printf "---- %d error%s\n" (List.length errors)
          (if List.length errors = 1 then "" else "s");
        List.iter (fun e -> print_string (error_to_string e)) errors);
      List.iter (flag "%s") (check_errors case.input errors);
      List.iter (flag "%s") (check_tree entry case.input tree);
      Printf.printf "---- as source, with holes as [%%hole]\n%s"
        (with_newline
           (safe_print entry.print_source (entry.map mark_holes tree)));
      if case.ast
      then
        Printf.printf "---- parsetree\n%s"
          (with_newline (safe_print entry.print_ast tree));
      match compare_with_strict entry case.input tree errors with
      | Same -> ()
      | Different message -> flag "%s" message
      | Both_fail exn -> (
        match errors with
        | first :: _ when error_to_string first = error_to_string exn -> ()
        | _ ->
          Printf.printf "---- the strict parser fails differently:\n%s"
            (error_to_string exn))))

let read_file file = In_channel.with_open_bin file In_channel.input_all

let () =
  setup ();
  let files = List.tl (Array.to_list Sys.argv) in
  List.iter
    (fun file ->
      let cases = split_cases ~file (read_file file) in
      violations := 0;
      List.iter
        (fun case ->
          run_case case;
          print_newline ())
        cases;
      Printf.printf "==== %d cases, %d violations\n" (List.length cases)
        !violations)
    files
