(* Collecting failures, clustering them by key, minimising one example per
   cluster, and printing. *)

open Harness

type case =
  { entry : any_entry;
    config : config;
    phrases : bool;
    input : input;
    source : string;
    failure : failure
  }

type cluster =
  { first : case;
    mutable count : int;
    mutable smallest : case;
    mutable sources : string list (* a few, most recent first *)
  }

type t =
  { clusters : (string, cluster) Hashtbl.t;
    mutable order : string list; (* keys, most recent first *)
    distances : (int, int) Hashtbl.t; (* error distance -> count *)
    mutable runs : int;
    mutable accepted : int (* by Menhir *)
  }

let create () =
  { clusters = Hashtbl.create 64;
    order = [];
    distances = Hashtbl.create 16;
    runs = 0;
    accepted = 0
  }

let size = function
  | Tokens a -> Array.length a
  | Text { contents; _ } -> String.length contents / 4

let add t case =
  let key = case.failure.kind ^ " | " ^ case.failure.key in
  match Hashtbl.find_opt t.clusters key with
  | Some c ->
    c.count <- c.count + 1;
    if size case.input < size c.smallest.input then c.smallest <- case;
    if List.length c.sources < 5 && not (List.mem case.source c.sources)
    then c.sources <- case.source :: c.sources
  | None ->
    Hashtbl.add t.clusters key
      { first = case; count = 1; smallest = case; sources = [case.source] };
    t.order <- key :: t.order

let add_distance t d =
  Hashtbl.replace t.distances d
    (1 + Option.value (Hashtbl.find_opt t.distances d) ~default:0)

let failures t = Hashtbl.fold (fun _ c n -> n + c.count) t.clusters 0

(* Located tokens of a text, as the lexer produces them, if it lexes. *)
let lex_text name contents =
  Docstrings.init ();
  Lexer.init ();
  Lexer.reset_syntax_mode ();
  let lexbuf = Lexing.from_string contents in
  Location.init lexbuf name;
  let rec loop acc =
    match Lexer.token lexbuf with
    | Parser_token.EOF -> List.rev acc
    | tok ->
      loop
        ({ Tok.tok; startp = lexbuf.lex_start_p; endp = lexbuf.lex_curr_p }
        :: acc)
  in
  match loop [] with l -> Some (Array.of_list l) | exception _ -> None

let token_names toks =
  String.concat " "
    (Array.to_list
       (Array.map
          (fun { Tok.tok; _ } ->
            let n = Tok.name tok in
            if Tok.variants n > 1
            then Printf.sprintf "%s(%s)" n (Tok.text tok)
            else n)
          toks))

(* Minimise the input of a case, keeping the key of its failure. [recheck] runs
   the comparison again on another input. *)
let minimise ~recheck ~budget case =
  let same input =
    List.exists
      (fun f -> f.key = case.failure.key && f.kind = case.failure.kind)
      (recheck case input)
  in
  let shrink_tokens toks =
    let test a = same (of_tokens (Array.to_list a)) in
    let toks = Array.map (fun l -> l.Tok.tok) toks in
    let toks = Shrink.minimise ~budget ~test toks in
    let simpler t =
      let n = Tok.name t in
      if Tok.variants n > 1 then [Tok.make n 0] else []
    in
    let toks = Shrink.simplify ~simpler ~test toks in
    of_tokens (Array.to_list toks)
  in
  match case.input with
  | Tokens toks ->
    if same (of_tokens (Array.to_list (Array.map (fun l -> l.Tok.tok) toks)))
    then shrink_tokens toks
    else case.input
  | Text { name; contents } -> (
    let via_tokens =
      match lex_text name contents with
      | Some toks ->
        let laid_out =
          of_tokens (Array.to_list (Array.map (fun l -> l.Tok.tok) toks))
        in
        if same laid_out then Some (shrink_tokens toks) else None
      | None -> None
    in
    match via_tokens with
    | Some i -> i
    | None ->
      (* The failure depends on the layout (e.g. docstrings): minimise the text
         as a sequence of lexemes. *)
      let lx = Mutate.lexemes contents in
      let test a =
        same (Text { name; contents = String.concat "" (Array.to_list a) })
      in
      let lx = Shrink.minimise ~budget ~test lx in
      Text { name; contents = String.concat "" (Array.to_list lx) })

let indent s =
  String.concat "\n"
    (List.map (fun l -> "    " ^ l) (String.split_on_char '\n' s))

let print_distances ppf t =
  let l = Hashtbl.fold (fun d n acc -> (d, n) :: acc) t.distances [] in
  let l = List.sort compare l in
  let total = List.fold_left (fun s (_, n) -> s + n) 0 l in
  if total > 0
  then begin
    let later =
      List.fold_left (fun s (d, n) -> if d > 0 then s + n else s) 0 l
    in
    let earlier =
      List.fold_left (fun s (d, n) -> if d < 0 then s + n else s) 0 l
    in
    Format.fprintf ppf
      "@[<v>Both reject: %d inputs; error at the same token: %d, later: %d, \
       earlier: %d.@,\
       Distance in tokens (subject - menhir): %s@]@."
      total
      (total - later - earlier)
      later earlier
      (String.concat ", "
         (List.map (fun (d, n) -> Printf.sprintf "%+d: %d" d n) l))
  end

let print ppf ~recheck ?(budget = 2000) ?(max_clusters = 50) t =
  let keys = List.rev t.order in
  Format.fprintf ppf
    "%d runs (%d accepted by menhir), %d failures in %d clusters.@." t.runs
    t.accepted (failures t) (List.length keys);
  print_distances ppf t;
  let keys =
    List.sort
      (fun k1 k2 ->
        compare (Hashtbl.find t.clusters k2).count
          (Hashtbl.find t.clusters k1).count)
      keys
  in
  List.iteri
    (fun i key ->
      if i < max_clusters
      then begin
        let c = Hashtbl.find t.clusters key in
        let case = c.smallest in
        let input = minimise ~recheck ~budget case in
        let detail =
          match
            List.find_opt
              (fun f -> f.key = case.failure.key)
              (recheck case input)
          with
          | Some f -> f.detail
          | None -> case.failure.detail
        in
        let (E e) = case.entry in
        Format.fprintf ppf
          "@.=== Cluster %d: %d occurrence%s@.%s@.  %s@.entry: %s%s, \
           %s@.examples from: %s@.minimised input:@.%s@."
          (i + 1) c.count
          (if c.count = 1 then "" else "s")
          case.failure.kind case.failure.key (entry_name e)
          (if case.phrases then " (repeated until End_of_file)" else "")
          (config_name case.config)
          (String.concat ", " (List.rev c.sources))
          (indent (input_text input));
        (match input with
        | Tokens toks ->
          Format.fprintf ppf "tokens:@.%s@." (indent (token_names toks))
        | Text _ -> ());
        Format.fprintf ppf "details:@.%s@." (indent detail)
      end)
    keys;
  if List.length keys > max_clusters
  then
    Format.fprintf ppf "@.(%d more clusters not shown)@."
      (List.length keys - max_clusters)
