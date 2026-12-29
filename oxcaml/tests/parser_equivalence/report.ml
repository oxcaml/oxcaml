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
    mutable accepted : int; (* by Menhir *)
    known : (string * string * string, int) Hashtbl.t
        (* class of known difference, entry point, kind of source -> count *)
  }

let create () =
  { clusters = Hashtbl.create 64;
    order = [];
    distances = Hashtbl.create 16;
    runs = 0;
    accepted = 0;
    known = Hashtbl.create 16
  }

(* The class of a known difference, from the kind of its failure: "known
   difference (R3): ..." is of class R3. *)
let known_class kind =
  let prefix = "known difference (" in
  let k = String.length prefix in
  if String.length kind > k && String.sub kind 0 k = prefix
  then
    Option.map
      (fun i -> String.sub kind k (i - k))
      (String.index_from_opt kind k ')')
  else None

let size = function
  | Tokens a -> Array.length a
  | Text { contents; _ } -> String.length contents / 4

let add t case =
  let key = case.failure.kind ^ " | " ^ case.failure.key in
  Option.iter
    (fun cls ->
      let (E e) = case.entry in
      let source =
        match String.index_opt case.source ':' with
        | Some i -> String.sub case.source 0 i
        | None -> case.source
      in
      let k = cls, entry_name e, source in
      Hashtbl.replace t.known k
        (1 + Option.value (Hashtbl.find_opt t.known k) ~default:0))
    (known_class case.failure.kind);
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

(* Terminals that can stand for one another in simple expressions, patterns or
   types, for simplifying and grouping minimised inputs. *)
let atoms =
  [ "CHAR";
    "INT";
    "FLOAT";
    "STRING";
    "LIDENT";
    "TRUE";
    "FALSE";
    "HASH_INT";
    "HASH_FLOAT";
    "HASH_CHAR";
    "QUOTED_STRING_EXPR";
    "UNDERSCORE";
    "HASHTRUE";
    "HASHFALSE" ]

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

let first_lines n s =
  let l = String.split_on_char '\n' s in
  if List.length l <= n
  then s
  else
    String.concat "\n" (List.filteri (fun i _ -> i < n) l)
    ^ Printf.sprintf "\n... (%d more lines)" (List.length l - n)

(* Clusters whose minimised inputs contain the minimised input of another
   cluster most likely share its cause: they are printed as a group. *)
let group shown =
  let names (_, _, input, _) =
    match input with
    | Tokens toks ->
      let n =
        Array.to_list toks
        |> List.map (fun l ->
            let n = Tok.name l.Tok.tok in
            if List.mem n atoms then "A" else n)
      in
      Some (List.length n, " " ^ String.concat " " n ^ " ")
    | Text _ -> None
  in
  let contains s sub =
    let n = String.length s and m = String.length sub in
    let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
    go 0
  in
  let by_size =
    List.stable_sort (fun a b -> compare (names a) (names b)) shown
  in
  let groups = ref [] in
  List.iter
    (fun x ->
      let rec find = function
        | [] -> None
        | (rep, members) :: rest -> (
          match names rep, names x with
          | Some (k, r), Some (_, n) when k >= 3 && contains n r ->
            Some (rep, members)
          | _ -> find rest)
      in
      match find !groups with
      | Some (rep, members) ->
        members := x :: !members;
        ignore rep
      | None -> groups := !groups @ [x, ref []])
    by_size;
  let total (_, (c : cluster), _, _) = c.count in
  List.map (fun (rep, members) -> rep, List.rev !members) !groups
  |> List.sort (fun (r1, m1) (r2, m2) ->
      compare
        (List.fold_left (fun n x -> n + total x) (total r2) m2)
        (List.fold_left (fun n x -> n + total x) (total r1) m1))

let print ppf ~recheck ?(budget = 2000) ?(max_clusters = 50) ?(summary = true) t
    =
  let keys = List.rev t.order in
  if summary
  then begin
    Format.fprintf ppf
      "%d runs (%d accepted by menhir), %d failures in %d clusters.@." t.runs
      t.accepted (failures t) (List.length keys);
    print_distances ppf t
  end;
  let keys =
    List.sort
      (fun k1 k2 ->
        compare (Hashtbl.find t.clusters k2).count
          (Hashtbl.find t.clusters k1).count)
      keys
  in
  let shown =
    List.filteri (fun i _ -> i < max_clusters) keys
    |> List.map (fun key ->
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
        key, c, input, detail)
  in
  let print_cluster ~full (_, c, input, detail) =
    let case = c.smallest in
    let (E e) = case.entry in
    Format.fprintf ppf
      "%s@.  %s@.%d occurrence%s; entry: %s%s, %s@.examples from: \
       %s@.minimised input:@.%s@."
      case.failure.kind case.failure.key c.count
      (if c.count = 1 then "" else "s")
      (entry_name e)
      (if case.phrases then " (as read by the toplevel)" else "")
      (config_name case.config)
      (String.concat ", " (List.rev c.sources))
      (indent (input_text input));
    (match input with
    | Tokens toks ->
      Format.fprintf ppf "tokens:@.%s@." (indent (token_names toks))
    | Text _ -> ());
    Format.fprintf ppf "details:@.%s@."
      (indent (if full then detail else first_lines 12 detail))
  in
  List.iteri
    (fun i (rep, members) ->
      let all = rep :: members in
      let occ = List.fold_left (fun n (_, c, _, _) -> n + c.count) 0 all in
      Format.fprintf ppf "@.=== Group %d: %d cluster%s, %d occurrence%s@."
        (i + 1) (List.length all)
        (if List.length all = 1 then "" else "s")
        occ
        (if occ = 1 then "" else "s");
      print_cluster ~full:true rep;
      List.iteri
        (fun j m ->
          Format.fprintf ppf "@.--- Group %d, related cluster %d:@." (i + 1)
            (j + 1);
          print_cluster ~full:false m)
        members)
    (group shown);
  if List.length keys > max_clusters
  then
    Format.fprintf ppf "@.(%d more clusters not shown)@."
      (List.length keys - max_clusters)
