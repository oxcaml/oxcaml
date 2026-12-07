(* Extracts the FDO annotations from fexpr dumps (as written with [-fdo-counters
   -fexpr-print-fdo-counters -fexpr-print-branch-annotations -dfexpr-annot-after
   raw]), so that tests can check the counters without depending on the rest of
   the dump.

   - [list <dump>] prints every annotation of the dump, in order.

   - [compare-entries <dump a> <dump b>] prints each dump's function entry
   annotations, then those in only one of them.

   - [compare-counters <dump a> <dump b>] checks that the functions with the
   same body hash in both dumps have the same interior counters, in order.

   - [compare-sets <dump a> <dump b>] prints the counters in the annotations of
   only one of the dumps, which can also be Cmm dumps (as written with
   [-fdo-counters -dcmm]).

   - [dropped <dump>] prints the dropped counters of the dump (as written with
   [-dfdo-dropped-counters]).

   - [check <dump a> <dump b>] prints the counters of [dump a] that are neither
   in [dump b] nor dropped in it, then those of [dump b] that are not in [dump
   a]: both lists are empty when a compilation loses no counter, apart from
   those of code removed as unreachable (see [Fdo_dropped_counters]).

   - [profile <input> <profile>] writes an FDO profile ([Fdo_profile]) from
   lines of [<input>] (see [Hand_written_profile]).

   - [renumber-blocks <dump>] prints a [-dfdo] dump with the labels of each
   function numbered 1, 2, ... in increasing order, so that they do not depend
   on the labels taken by the functions compiled before (e.g. for their stack
   checks). *)

(* CR yusumez: This is done to not dump the entire fexpr. I still find this a
   bit sad. *)
(* CR yusumez: The string-wrangling here can be turned into proper parsers in
   their respective modules. Alternatively, we can use an easier-to-parse
   representation (like a sexp) *)

module Kind = struct
  type t =
    | Entry
    | Callsite
    | Branch

  let all = [Entry; Callsite; Branch]

  (* What precedes the parenthesised contents of an annotation of this kind. *)
  let keyword = function
    | Entry -> Fdo_annotation.Keyword.entry
    | Callsite -> Fdo_annotation.Keyword.callsite
    | Branch -> Fdo_annotation.Keyword.edge

  let to_string = function
    | Entry -> "entry"
    | Callsite -> "call"
    | Branch -> "branch"
end

module Annotation = struct
  type t =
    { kind : Kind.t;
      contents : string
    }

  let to_string { kind; contents } =
    let contents = if String.equal contents "" then "<none>" else contents in
    Kind.to_string kind ^ ": " ^ contents
end

(* The index just after the string literal starting at [i]. Cmm dumps print the
   string literals of data unescaped, so a literal also ends at the end of its
   line, and of the dump. *)
let end_of_string dump i =
  let rec go i =
    if i >= String.length dump
    then String.length dump
    else
      match dump.[i] with
      | '\\' -> go (i + 2)
      | '"' | '\n' -> i + 1
      | _ -> go (i + 1)
  in
  go (i + 1)

(* The index of the parenthesis closing the one just before [i]. Contents can
   contain parentheses (e.g. in specializations and module-level calls) and
   string literals (names). *)
let closing_paren dump i =
  let rec go i ~depth =
    match dump.[i] with
    | '"' -> go (end_of_string dump i) ~depth
    | '(' -> go (i + 1) ~depth:(depth + 1)
    | ')' -> if depth = 0 then i else go (i + 1) ~depth:(depth - 1)
    | _ -> go (i + 1) ~depth
  in
  go i ~depth:0

(* The dump is printed with line breaks and indentation, which can fall inside
   an annotation. *)
let normalize_spaces s =
  String.split_on_char '\n' s
  |> List.map String.trim
  |> List.filter (fun s -> not (String.equal s ""))
  |> String.concat " "

(* The annotation starting at [i], if any, with the index just after it. *)
let annotation_at dump i =
  List.find_map
    (fun kind ->
      let prefix = Kind.keyword kind ^ "(" in
      let start = i + String.length prefix in
      if
        start <= String.length dump
        && String.equal (String.sub dump i (String.length prefix)) prefix
      then
        let close = closing_paren dump start in
        let contents =
          normalize_spaces (String.sub dump start (close - start))
        in
        Some ({ Annotation.kind; contents }, close + 1)
      else None)
    Kind.all

let annotations file =
  let dump = In_channel.with_open_text file In_channel.input_all in
  let rec go i acc =
    if i >= String.length dump
    then List.rev acc
    else if Char.equal dump.[i] '"'
    then go (end_of_string dump i) acc
    else
      match annotation_at dump i with
      | Some (annotation, next) -> go next (annotation :: acc)
      | None -> go (i + 1) acc
  in
  go 0 []

let print_lines title lines =
  print_endline title;
  List.iter (fun line -> print_endline ("  " ^ line)) lines

let list file =
  annotations file |> List.map Annotation.to_string |> print_lines (file ^ ":")

let entries file =
  annotations file
  |> List.filter_map (fun ({ kind; contents } : Annotation.t) ->
      match kind with Entry -> Some contents | Callsite | Branch -> None)

let compare_entries a b =
  let la = entries a and lb = entries b in
  let only_in l1 l2 = List.filter (fun l -> not (List.mem l l2)) l1 in
  print_lines (a ^ ":") la;
  print_lines (b ^ ":") lb;
  print_lines ("only in " ^ a ^ ":") (only_in la lb);
  print_lines ("only in " ^ b ^ ":") (only_in lb la)

let suffix s i = String.sub s i (String.length s - i)

(* The index just after the function an annotation starts with (see
   [Fdo_counter_identity.Function.to_string]): its name, discriminator and
   specializations. *)
let end_of_function contents =
  let rec digits i =
    match contents.[i] with '0' .. '9' -> digits (i + 1) | _ -> i
  in
  let rec specializations i =
    if String.starts_with ~prefix:"@(" (suffix contents i)
    then specializations (closing_paren contents (i + 2) + 1)
    else i
  in
  let name_end = end_of_string contents 0 in
  specializations (digits (name_end + 1))

(* The interior counters of the functions of a dump, by function and body hash,
   in order. Module-level calls aren't guarded by body hashes (see
   [Fdo_counter_identity]), so they are left out. *)
module Interior_counters = struct
  type t =
    { function_ : string;
      positions : string list
    }

  (* The function and body hash of an annotation, and the position of its
     counter in the body if it is an interior counter. *)
  let of_annotation ({ kind; contents } : Annotation.t) =
    let function_end = end_of_function contents in
    let function_ = String.sub contents 0 function_end in
    let rest = suffix contents function_end in
    match kind with
    | Entry ->
      let prefix = " body_hash:" in
      if String.starts_with ~prefix rest
      then Some (function_ ^ ":" ^ suffix rest (String.length prefix), None)
      else None
    | Callsite | Branch ->
      let edge = suffix rest 1 in
      if String.starts_with ~prefix:"module(" edge
      then None
      else
        let hash_end = String.index edge ':' in
        Some
          ( function_ ^ ":" ^ String.sub edge 0 hash_end,
            Some (suffix edge (hash_end + 1)) )

  let of_dump file =
    let annotations = annotations file |> List.filter_map of_annotation in
    let positions function_ =
      List.filter_map
        (fun (f, position) ->
          if String.equal f function_ then position else None)
        annotations
    in
    annotations |> List.map fst
    |> List.fold_left
         (fun functions f ->
           if List.mem f functions then functions else f :: functions)
         []
    |> List.rev_map (fun function_ ->
        { function_; positions = positions function_ })
end

let compare_counters a b =
  let counters_b = Interior_counters.of_dump b in
  let find (counters : Interior_counters.t) =
    List.find_opt
      (fun (c : Interior_counters.t) ->
        String.equal c.function_ counters.function_)
      counters_b
    |> Option.map (fun c -> counters, c)
  in
  let same, different =
    Interior_counters.of_dump a
    |> List.filter_map find
    |> List.partition
         (fun ((ca : Interior_counters.t), (cb : Interior_counters.t)) ->
           List.equal String.equal ca.positions cb.positions)
  in
  let positions file (c : Interior_counters.t) =
    "  " ^ file ^ ": " ^ String.concat " " c.positions
  in
  print_lines "same body hash, same counters:"
    (List.map (fun ((ca : Interior_counters.t), _) -> ca.function_) same);
  print_lines "same body hash, different counters:"
    (List.concat_map
       (fun ((ca : Interior_counters.t), cb) ->
         [ca.function_; positions a ca; positions b cb])
       different)

(* The counters of an annotation's contents, which are separated by spaces
   outside of names and specializations. A counter in inlined code is the
   positions of its inlining stack separated by [" <- "]. *)
let counters_of_contents contents =
  let length = String.length contents in
  let rec words i ~start ~depth acc =
    let word () = String.sub contents start (i - start) :: acc in
    if i >= length
    then List.rev (word ())
    else
      match contents.[i] with
      | '"' -> words (end_of_string contents i) ~start ~depth acc
      | '(' -> words (i + 1) ~start ~depth:(depth + 1) acc
      | ')' -> words (i + 1) ~start ~depth:(depth - 1) acc
      | ' ' when depth = 0 -> words (i + 1) ~start:(i + 1) ~depth (word ())
      | _ -> words (i + 1) ~start ~depth acc
  in
  let rec join = function
    | counter :: "<-" :: position :: rest ->
      join ((counter ^ " <- " ^ position) :: rest)
    | counter :: rest -> counter :: join rest
    | [] -> []
  in
  words 0 ~start:0 ~depth:0 []
  |> List.filter (fun word ->
      not (String.equal word "" || String.starts_with ~prefix:"body_hash:" word))
  |> join

let counters file =
  annotations file
  |> List.concat_map (fun ({ contents; _ } : Annotation.t) ->
      counters_of_contents contents)
  |> List.sort_uniq String.compare

let only_in l1 l2 = List.filter (fun c -> not (List.mem c l2)) l1

let compare_sets a b =
  let ca = counters a and cb = counters b in
  print_lines ("only in " ^ a ^ ":") (only_in ca cb);
  print_lines ("only in " ^ b ^ ":") (only_in cb ca)

(* The lines of the dropped counters, [<reason>: <counter>], which are the last
   thing a compilation dumps. *)
let dropped_lines file =
  let header = Fdo_dropped_counters.dump_title in
  let rec after_header = function
    | [] -> []
    | line :: lines ->
      if String.equal line header then lines else after_header lines
  in
  In_channel.with_open_text file In_channel.input_lines |> after_header

let dropped file = dropped_lines file |> print_lines ("dropped in " ^ file ^ ":")

let check a b =
  let ca = counters a and cb = counters b in
  let dropped =
    dropped_lines b
    |> List.filter_map (fun line ->
        Option.map
          (fun i -> String.sub line (i + 2) (String.length line - i - 2))
          (String.index_opt line ':'))
  in
  print_lines ("lost from " ^ a ^ ":") (only_in (only_in ca cb) dropped);
  print_lines ("added in " ^ b ^ ":") (only_in cb ca)

(* A profile written by hand: each line that is not empty or a comment ([#]) is
   [<count> <name> <discriminator> <body hash> <position>], for the position of
   a function given by its name and discriminator and the body hash of its
   interior positions (in hexadecimal, as -dfdo prints it), where the position
   is [entry], [<index> call] or [<index> branch]. Every function named by a
   line is recorded as compiled with that body hash. *)
module Hand_written_profile = struct
  let counter ~function_ ~body_hash words =
    let position : Fdo_counter.Position.t =
      match words with
      | ["entry"] -> Fdo_counter.Position.create_function_entry function_
      | [index; "call"] ->
        Fdo_counter.Position.create_call ~function_ ~body_hash
          ~index:(int_of_string index)
      | [index; "branch"] ->
        Fdo_counter.Position.create_branch ~function_ ~body_hash
          ~index:(int_of_string index)
      | _ -> failwith ("bad position: " ^ String.concat " " words)
    in
    Fdo_counter.of_position position

  let add writer line =
    match String.split_on_char ' ' (String.trim line) with
    | [""] -> ()
    | comment :: _ when String.starts_with ~prefix:"#" comment -> ()
    | count :: name_str :: discriminator :: body_hash :: position ->
      let function_ =
        Fdo_counter.Function.create_original
          (Fdo_counter.Name.create ~name_str
             ~discriminator:(int_of_string discriminator))
      in
      let body_hash =
        Fdo_counter.Body_hash.of_int32 (Int32.of_string ("0x" ^ body_hash))
      in
      Fdo_profile.Writer.add_body writer
        (Fdo_counter.Function.entry_position_hash function_)
        body_hash;
      Fdo_profile.Writer.add_counter writer
        (counter ~function_ ~body_hash position)
        ~count:(Int64.of_string count)
    | _ -> failwith ("bad profile line: " ^ line)

  let write ~input ~output =
    let writer = Fdo_profile.Writer.create () in
    In_channel.with_open_text input In_channel.input_lines
    |> List.iter (add writer);
    Fdo_profile.Writer.write writer ~filename:output
end

module Renumber_blocks = struct
  let section_header = "*** FDO block frequencies for "

  (* The positions of the labels among the words of a line of a section. *)
  let label_positions = function
    | "block" :: _ -> [1]
    | "edge" :: _ -> [1; 3]
    | "layout:" :: labels -> List.mapi (fun i _ -> i + 1) labels
    | "call" :: "from" :: "block" :: _ -> [3]
    | _ -> []

  (* The indentation and words of a line, each with its label if it is one
     (followed by a colon in [block] and [edge] lines). The other ends of edges
     ([entry], [exit], [escape]) are not labels. *)
  let split line =
    let indent =
      String.to_seq line |> Seq.take_while (Char.equal ' ') |> Seq.length
    in
    let words =
      String.split_on_char ' '
        (String.sub line indent (String.length line - indent))
    in
    let positions = label_positions words in
    let label i word =
      let label, colon =
        match String.index_opt word ':' with
        | None -> word, ""
        | Some j ->
          String.sub word 0 j, String.sub word j (String.length word - j)
      in
      match int_of_string_opt label with
      | Some label when List.mem i positions -> Some (label, colon)
      | Some _ | None -> None
    in
    indent, List.mapi (fun i word -> word, label i word) words

  let labels line =
    snd (split line) |> List.filter_map (fun (_, label) -> Option.map fst label)

  let map_labels line ~f =
    let indent, words = split line in
    String.make indent ' '
    ^ String.concat " "
        (List.map
           (fun (word, label) ->
             match label with
             | None -> word
             | Some (label, colon) -> f label ^ colon)
           words)

  let renumber section =
    let numbers = Hashtbl.create 16 in
    List.concat_map labels section
    |> List.sort_uniq Int.compare
    |> List.iteri (fun i label -> Hashtbl.replace numbers label (i + 1));
    List.map
      (map_labels ~f:(fun label -> Int.to_string (Hashtbl.find numbers label)))
      section

  let print file =
    In_channel.with_open_text file In_channel.input_lines
    |> List.fold_left
         (fun sections line ->
           match sections with
           | section :: sections
             when not (String.starts_with ~prefix:section_header line) ->
             (line :: section) :: sections
           | _ -> [line] :: sections)
         []
    |> List.rev_map List.rev
    |> List.iter (fun section ->
        let section =
          match section with
          | header :: _ when String.starts_with ~prefix:section_header header ->
            renumber section
          | _ -> section
        in
        List.iter print_endline section)
end

let () =
  match Sys.argv with
  | [| _; "list"; file |] -> list file
  | [| _; "dropped"; file |] -> dropped file
  | [| _; "compare-entries"; a; b |] -> compare_entries a b
  | [| _; "compare-counters"; a; b |] -> compare_counters a b
  | [| _; "compare-sets"; a; b |] -> compare_sets a b
  | [| _; "check"; a; b |] -> check a b
  | [| _; "profile"; input; output |] ->
    Hand_written_profile.write ~input ~output
  | [| _; "renumber-blocks"; file |] -> Renumber_blocks.print file
  | _ ->
    failwith
      "usage: fdo_annotations ((list | dropped) <dump> | (compare-entries | \
       compare-counters | compare-sets | check) <dump a> <dump b> | profile \
       <input> <profile> | renumber-blocks <dump>)"
