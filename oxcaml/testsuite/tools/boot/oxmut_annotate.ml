(* oxmut_annotate: the coverage of the boot compilers (configure --with-oxmut,
   see "Coverage" in HACKING.ox.adoc) as annotated source.

   Usage: oxmut_annotate (-html DIR | -unhit) POINTS HITS...

   POINTS is the output of [oxmut list] on the instrumented executables: every
   point, with its region, its parent and its kind. HITS are the tests'
   coverage records (<test>.hits). The source files that the points are in are
   read relative to the current directory.

   Each character of a source file is coloured by the innermost point whose
   region contains it: hit (by some test) or unhit. Code that is no point's
   (outside the regions, or excluded with [@untested] or by being exactly
   [assert false]), attributes, comments
   and indentation are not coloured. An implicit else, which has no source of
   its own, is a marker after its [if].

   -html DIR writes DIR/index.html, with the coverage of each file, worst
   first, and a page per file, where hovering over a hit point shows how many
   tests hit it and some of those that hit fewest points. -unhit prints the
   unhit points, as a compiler prints errors, or just the total if there are
   none. *)

(* Points *)

type point =
  { id : int;
    file : string;
    start_line : int;
    start_col : int;
    end_line : int;
    end_col : int;
    parent : int option;
    implicit_else : bool;
    mutable start_ofs : int;
    mutable end_ofs : int;
    mutable hits : int;
    (* Some of the tests that hit the point, those that hit fewest points
       first, with how many they hit *)
    mutable examples : (int * string) list
  }

let parse_point line =
  let fail () = failwith ("oxmut_annotate: bad point: " ^ line) in
  match String.split_on_char ' ' line with
  | "point" :: id :: loc :: parent :: kind ->
    let file, range =
      match String.rindex_opt loc ':' with
      | None -> fail ()
      | Some _ -> (
        (* FILE:L:C-L:C, the file name may contain ':' *)
        match String.split_on_char '-' loc with
        | [start; stop] -> (
          match List.rev (String.split_on_char ':' start) with
          | c :: l :: rev_file ->
            ( String.concat ":" (List.rev rev_file),
              (int_of_string l, int_of_string c, stop) )
          | _ -> fail ())
        | _ -> fail ())
    in
    let start_line, start_col, stop = range in
    let end_line, end_col =
      match String.split_on_char ':' stop with
      | [l; c] -> int_of_string l, int_of_string c
      | _ -> fail ()
    in
    let parent =
      match String.split_on_char '=' parent with
      | ["parent"; "-"] -> None
      | ["parent"; p] -> Some (int_of_string ("0x" ^ p))
      | _ -> fail ()
    in
    { id = int_of_string ("0x" ^ id);
      file;
      start_line;
      start_col;
      end_line;
      end_col;
      parent;
      implicit_else = kind = ["implicit-else"];
      start_ofs = 0;
      end_ofs = 0;
      hits = 0;
      examples = []
    }
  | _ -> fail ()

let read_points path =
  In_channel.with_open_bin path In_channel.input_lines
  |> List.filter (String.starts_with ~prefix:"point ")
  |> List.map parse_point |> Array.of_list

(* Hits: a record is "oxmut2", a checksum, the command line, the points hit
   (comma-separated hexadecimal ids) and the mutants applied, separated by
   tabs. The first line names the test. *)

let max_examples = 8

let rec insert_example ex = function
  | [] -> [ex]
  | x :: l ->
    if compare ex x <= 0 then ex :: x :: l else x :: insert_example ex l

let read_hits points path =
  let index = Hashtbl.create (Array.length points) in
  Array.iteri (fun i p -> Hashtbl.replace index p.id i) points;
  let seen = Array.make (Array.length points) (-1) in
  List.iteri
    (fun n path ->
      let lines = In_channel.with_open_bin path In_channel.input_lines in
      let test = ref (Filename.basename path) in
      let hit = ref [] in
      List.iter
        (fun line ->
          match String.split_on_char '\t' line with
          | ["#test"; t] -> test := t
          | ["oxmut2"; _; _; ids; _] ->
            let record id =
              match Hashtbl.find_opt index id with
              | Some i when seen.(i) <> n ->
                seen.(i) <- n;
                hit := i :: !hit
              | Some _ | None -> ()
            in
            let id = ref 0 and digits = ref 0 in
            String.iter
              (fun c ->
                match c with
                | '0' .. '9' | 'a' .. 'f' ->
                  let d =
                    if c <= '9' then Char.code c - 48 else Char.code c - 87
                  in
                  id := (!id lsl 4) lor d;
                  incr digits
                | _ ->
                  if !digits > 0 then record !id;
                  id := 0;
                  digits := 0)
              ids;
            if !digits > 0 then record !id
          | _ -> ())
        lines;
      let size = List.length !hit in
      List.iter
        (fun i ->
          let p = points.(i) in
          p.hits <- p.hits + 1;
          let examples = insert_example (size, !test) p.examples in
          p.examples <-
            List.filteri (fun k _ -> k < max_examples) examples)
        !hit)
    path

(* Source files *)

type source =
  { name : string;
    text : string;
    line_starts : int array;
    (* The innermost point of each character, -1 if none *)
    owner : int array;
    (* The implicit elses that end at each offset *)
    elses : (int, int) Hashtbl.t;
    points : int list (* in source order *)
  }

let line_starts text =
  let starts = ref [0] in
  String.iteri (fun i c -> if c = '\n' then starts := (i + 1) :: !starts) text;
  Array.of_list (List.rev !starts)

let offset starts ~line ~col =
  if line - 1 < Array.length starts then starts.(line - 1) + col else max_int

(* The regions excluded with [@untested] or by being exactly [assert false]
   (as oxcov excludes them), the attributes and the comments *)
let uncoloured name text =
  let ranges = ref [] in
  let add (loc : Location.t) =
    ranges := (loc.loc_start.pos_cnum, loc.loc_end.pos_cnum) :: !ranges
  in
  let untested attrs =
    List.exists
      (fun (a : Parsetree.attribute) -> a.attr_name.txt = "untested")
      attrs
  in
  let assert_false (e : Parsetree.expression) =
    match e.pexp_desc with
    | Pexp_assert
        { pexp_desc = Pexp_construct ({ txt = Lident "false"; _ }, None); _ }
      ->
      true
    | _ -> false
  in
  let open Ast_iterator in
  let iterator =
    { default_iterator with
      (* Attributes are not code *)
      attribute =
        (fun self a ->
          add a.attr_loc;
          default_iterator.attribute self a);
      expr =
        (fun self e ->
          if untested e.pexp_attributes || assert_false e then add e.pexp_loc;
          default_iterator.expr self e);
      value_binding =
        (fun self vb ->
          if untested vb.pvb_attributes then add vb.pvb_loc;
          default_iterator.value_binding self vb);
      module_binding =
        (fun self mb ->
          if untested mb.pmb_attributes then add mb.pmb_loc;
          default_iterator.module_binding self mb);
      module_expr =
        (fun self me ->
          if untested me.pmod_attributes then add me.pmod_loc;
          default_iterator.module_expr self me);
      structure =
        (fun self items ->
          (* [@@@untested] excludes the rest of the structure *)
          let rec floating = function
            | [] -> ()
            | ({ Parsetree.pstr_desc = Pstr_attribute a; pstr_loc } :: _ as l)
              when untested [a] ->
              let last = List.nth l (List.length l - 1) in
              add { pstr_loc with loc_end = last.Parsetree.pstr_loc.loc_end }
            | _ :: l -> floating l
          in
          floating items;
          default_iterator.structure self items)
    }
  in
  (match
     let lexbuf = Lexing.from_string text in
     Location.init lexbuf name;
     let ast = Parse.implementation lexbuf in
     ast, Lexer.comments ()
   with
  | ast, comments ->
    iterator.structure iterator ast;
    List.iter (fun (_, loc) -> add loc) comments
  | exception exn ->
    Printf.eprintf
      "oxmut_annotate: %s: cannot parse it (%s), so its excluded code and \
       comments are coloured\n"
      name (Printexc.to_string exn));
  !ranges

let load_source points name indices =
  match In_channel.with_open_bin name In_channel.input_all with
  | exception Sys_error msg ->
    Printf.eprintf "oxmut_annotate: %s\n" msg;
    None
  | text ->
    let starts = line_starts text in
    let len = String.length text in
    List.iter
      (fun i ->
        let p = points.(i) in
        p.start_ofs <-
          min len (offset starts ~line:p.start_line ~col:p.start_col);
        p.end_ofs <- min len (offset starts ~line:p.end_line ~col:p.end_col))
      indices;
    let owner = Array.make len (-1) in
    (* Points nest: painting the larger regions first leaves each character
       with its innermost point. *)
    let regions =
      List.filter (fun i -> not points.(i).implicit_else) indices
      |> List.stable_sort (fun i j ->
             let size i = points.(i).end_ofs - points.(i).start_ofs in
             compare (size j) (size i))
    in
    List.iter
      (fun i ->
        let p = points.(i) in
        Array.fill owner p.start_ofs (p.end_ofs - p.start_ofs) i)
      regions;
    List.iter
      (fun (s, e) ->
        let s = max 0 (min len s) and e = max 0 (min len e) in
        if e > s then Array.fill owner s (e - s) (-1))
      (uncoloured name text);
    (* Nor are indentation and line ends *)
    let bol = ref true in
    String.iteri
      (fun i c ->
        if c = '\n'
        then (
          owner.(i) <- -1;
          bol := true)
        else if !bol && (c = ' ' || c = '\t')
        then owner.(i) <- -1
        else bol := false)
      text;
    let elses = Hashtbl.create 16 in
    List.iter
      (fun i ->
        if points.(i).implicit_else then Hashtbl.add elses points.(i).end_ofs i)
      indices;
    let points_in_order =
      List.sort
        (fun i j ->
          compare
            (points.(i).start_ofs, points.(j).end_ofs)
            (points.(j).start_ofs, points.(i).end_ofs))
        indices
    in
    Some
      { name;
        text;
        line_starts = starts;
        owner;
        elses;
        points = points_in_order
      }

let sources points =
  let by_file = Hashtbl.create 64 in
  Array.iteri
    (fun i p ->
      Hashtbl.replace by_file p.file
        (i :: Option.value ~default:[] (Hashtbl.find_opt by_file p.file)))
    points;
  Hashtbl.fold (fun f is acc -> (f, is) :: acc) by_file []
  |> List.sort compare
  |> List.filter_map (fun (f, is) -> load_source points f is)

let counts points (src : source) =
  List.fold_left
    (fun (hit, total) i ->
      (if points.(i).hits > 0 then hit + 1 else hit), total + 1)
    (0, 0) src.points

let string_of_range p =
  if p.start_line = p.end_line
  then
    Printf.sprintf "line %d, characters %d-%d" p.start_line p.start_col
      p.end_col
  else
    Printf.sprintf "lines %d-%d, characters %d-%d" p.start_line p.end_line
      p.start_col p.end_col

(* Renders the characters [first, last) of a source file, line by line:
   [line n] starts line [n], [span ~point ~text] renders a run of characters
   of the same point (-1 for none), [marker point] an implicit else. *)
let render (src : source) ~first ~last ~line ~span ~marker =
  let rec line_of k =
    if k + 1 < Array.length src.line_starts && src.line_starts.(k + 1) <= first
    then line_of (k + 1)
    else k
  in
  let ln = ref (line_of 0) in
  line (!ln + 1);
  let i = ref first in
  while !i < last do
    List.iter marker (Hashtbl.find_all src.elses !i);
    let owner = src.owner.(!i) in
    let j = ref (!i + 1) in
    while
      !j < last
      && src.owner.(!j) = owner
      && src.text.[!j - 1] <> '\n'
      && not (Hashtbl.mem src.elses !j)
    do
      incr j
    done;
    let text = String.sub src.text !i (!j - !i) in
    (* Nor are runs of blanks *)
    let blank = String.for_all (fun c -> c = ' ' || c = '\n') text in
    span ~point:(if blank then -1 else owner) ~text;
    if src.text.[!j - 1] = '\n' && !j < last
    then (
      incr ln;
      line (!ln + 1));
    i := !j
  done;
  List.iter marker (Hashtbl.find_all src.elses last)

(* HTML *)

let html_escape s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '&' -> Buffer.add_string b "&amp;"
      | '"' -> Buffer.add_string b "&quot;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let js_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '<' -> Buffer.add_string b "\\u003c"
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let style =
  {|body { font-family: sans-serif; margin: 1em 2em; }
table { border-collapse: collapse; }
td, th { padding: 2px 10px; text-align: left; }
td.n { text-align: right; font-family: monospace; }
tr:nth-child(even) { background: #f4f4f4; }
pre { font-size: 13px; line-height: 1.35; }
.ln { color: #999; user-select: none; }
.h { background: #d9f5d9; }
.u { background: #ffc8c8; }
.e { font-size: 10px; padding: 0 2px; border-radius: 3px; margin-left: 1px; }
.e.h { background: #9ad99a; } .e.u { background: #ff8080; }
.full { color: #2a7a2a; }
.legend span { padding: 0 6px; margin-right: 8px; }
|}

let page title body =
  Printf.sprintf
    "<!DOCTYPE html>\n\
     <html><head><meta charset=\"utf-8\"><title>%s</title>\n\
     <style>\n\
     %s</style></head>\n\
     <body>\n\
     %s</body></html>\n"
    (html_escape title) style body

let percent hit total =
  if total = 0 then 100. else 100. *. float hit /. float total

let page_name file = file ^ ".html"

let rec mkdir_p d =
  if not (Sys.file_exists d)
  then (
    mkdir_p (Filename.dirname d);
    Sys.mkdir d 0o755)

let title_of p =
  let where = Printf.sprintf "%s, %s" p.file (string_of_range p) in
  let what = if p.implicit_else then "Implicit else" else "Point" in
  if p.hits = 0
  then Printf.sprintf "%s at %s: not hit by any test" what where
  else
    Printf.sprintf
      "%s at %s: hit by %d test%s, e.g. (hitting fewest points)\n%s"
      what where p.hits
      (if p.hits = 1 then "" else "s")
      (String.concat "\n"
         (List.map
            (fun (n, t) -> Printf.sprintf "  %s (%d points)" t n)
            p.examples))

let html_file points dir (src : source) =
  let b = Buffer.create (String.length src.text * 2) in
  let hit, total = counts points src in
  let depth = List.length (String.split_on_char '/' src.name) - 1 in
  let root = String.concat "" (List.init depth (fun _ -> "../")) in
  Printf.bprintf b
    "<p><a href=\"%sindex.html\">All files</a></p>\n\
     <h1>%s</h1>\n\
     <p>%d/%d points hit (%.2f%%)</p>\n\
     <p class=\"legend\"><span class=\"h\">hit</span><span \
     class=\"u\">unhit</span>uncoloured: not a point (including \
     [@untested] code and assert false)</p>\n"
    root (html_escape src.name) hit total (percent hit total);
  let unhit = List.filter (fun i -> points.(i).hits = 0) src.points in
  if unhit <> []
  then (
    Buffer.add_string b "<p>Unhit points:</p><ul>\n";
    List.iter
      (fun i ->
        let p = points.(i) in
        Printf.bprintf b "<li><a href=\"#L%d\">%s</a>%s</li>\n" p.start_line
          (string_of_range p)
          (if p.implicit_else then " (implicit else)" else ""))
      unhit;
    Buffer.add_string b "</ul>\n");
  Buffer.add_string b "<pre>";
  (* The points described in the page, numbered *)
  let numbers = Hashtbl.create 64 and titled = ref [] in
  let index i =
    match Hashtbl.find_opt numbers i with
    | Some n -> n
    | None ->
      let n = Hashtbl.length numbers in
      Hashtbl.replace numbers i n;
      titled := i :: !titled;
      n
  in
  let open_line = ref false in
  render src ~first:0 ~last:(String.length src.text)
    ~line:(fun n ->
      if !open_line then Buffer.add_string b "\n";
      open_line := true;
      Printf.bprintf b "<span class=\"ln\" id=\"L%d\">%6d  </span>" n n)
    ~span:(fun ~point ~text ->
      let text =
        if String.ends_with ~suffix:"\n" text
        then String.sub text 0 (String.length text - 1)
        else text
      in
      if point < 0
      then Buffer.add_string b (html_escape text)
      else
        Printf.bprintf b "<span class=\"%s\" data-p=\"%d\">%s</span>"
          (if points.(point).hits > 0 then "h" else "u")
          (index point) (html_escape text))
    ~marker:(fun i ->
      Printf.bprintf b "<span class=\"e %s\" data-p=\"%d\">else</span>"
        (if points.(i).hits > 0 then "h" else "u")
        (index i));
  Buffer.add_string b "</pre>\n";
  (* The descriptions of the points, shown on hovering *)
  Buffer.add_string b "<script>\nconst T = [\n";
  List.iter
    (fun i -> Printf.bprintf b "%s,\n" (js_string (title_of points.(i))))
    (List.rev !titled);
  Buffer.add_string b
    "];\n\
     document.addEventListener('mouseover', e => {\n\
    \  const p = e.target.dataset && e.target.dataset.p;\n\
    \  if (p !== undefined && !e.target.title) e.target.title = T[p];\n\
     });\n\
     </script>\n";
  let path = Filename.concat dir (page_name src.name) in
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc ->
      output_string oc (page src.name (Buffer.contents b)))

let html points dir sources =
  mkdir_p dir;
  List.iter (html_file points dir) sources;
  let rows =
    List.map (fun src -> src, counts points src) sources
    |> List.sort (fun (a, (ha, ta)) (b, (hb, tb)) ->
           compare
             (percent ha ta, hb - tb, a.name)
             (percent hb tb, ha - ta, b.name))
  in
  let hit, total =
    List.fold_left (fun (h, t) (_, (h', t')) -> h + h', t + t') (0, 0) rows
  in
  let b = Buffer.create 4096 in
  Printf.bprintf b
    "<h1>Coverage of the boot compilers</h1>\n\
     <p>%d/%d points hit (%.2f%%), %d unhit</p>\n\
     <table><tr><th>File</th><th>Hit</th><th>Points</th><th>%%</th></tr>\n"
    hit total (percent hit total) (total - hit);
  List.iter
    (fun (src, (h, t)) ->
      Printf.bprintf b
        "<tr><td><a href=\"%s\">%s</a></td><td class=\"n\">%d</td><td \
         class=\"n\">%d</td><td class=\"n\">%s</td></tr>\n"
        (html_escape (page_name src.name))
        (html_escape src.name) h t
        (if h = t
         then "<span class=\"full\">100% &#10003;</span>"
         else Printf.sprintf "%.2f%%" (percent h t)))
    rows;
  Buffer.add_string b "</table>\n";
  Out_channel.with_open_bin (Filename.concat dir "index.html") (fun oc ->
      output_string oc (page "Coverage" (Buffer.contents b)))

(* Terminal *)

let context = 2

(* Points longer than this many lines are shown by their first and last
   lines *)
let max_lines = 12

let unhit points sources =
  let total = Array.length points in
  let unhit_count =
    Array.fold_left (fun n p -> if p.hits = 0 then n + 1 else n) 0 points
  in
  let id_index = Hashtbl.create total in
  Array.iteri (fun i p -> Hashtbl.replace id_index p.id i) points;
  let parent_hit p =
    match p.parent with
    | None -> true
    | Some id -> (
      match Hashtbl.find_opt id_index id with
      | Some j -> points.(j).hits > 0
      | None -> true)
  in
  (* The points inside each unhit point (their parents unhit) *)
  let nested = Hashtbl.create 16 in
  Array.iter
    (fun p ->
      if p.hits = 0 && not (parent_hit p)
      then (
        let rec top id =
          match Hashtbl.find_opt id_index id with
          | Some j when not (parent_hit points.(j)) -> (
            match points.(j).parent with Some q -> top q | None -> j)
          | Some j -> j
          | None -> -1
        in
        match p.parent with
        | Some q ->
          let t = top q in
          Hashtbl.replace nested t
            (1 + Option.value ~default:0 (Hashtbl.find_opt nested t))
        | None -> ()))
    points;
  let red = "\027[1;31m" and green = "\027[32m" and bold = "\027[1m"
  and reset = "\027[0m" in
  let files = ref 0 in
  List.iter
    (fun (src : source) ->
      let tops =
        List.filter
          (fun i -> points.(i).hits = 0 && parent_hit points.(i))
          src.points
      in
      if tops <> [] then incr files;
      (* Groups of points whose snippets overlap *)
      let window i =
        let p = points.(i) in
        max 1 (p.start_line - context), p.end_line + context
      in
      let groups =
        List.fold_left
          (fun groups i ->
            let s, e = window i in
            match groups with
            | (gs, ge, is) :: rest when s <= ge + 1 ->
              (gs, max ge e, i :: is) :: rest
            | _ -> (s, e, [i]) :: groups)
          [] tops
        |> List.rev_map (fun (s, e, is) -> s, e, List.rev is)
      in
      List.iter
        (fun (s, e, is) ->
          List.iter
            (fun i ->
              let p = points.(i) in
              Printf.printf "%sFile \"%s\", %s:%s %s%s%s%s\n" bold src.name
                (string_of_range p) reset red
                (if p.implicit_else
                 then "implicit else never taken"
                 else "not hit by any test")
                reset
                (match Hashtbl.find_opt nested i with
                | Some n ->
                  Printf.sprintf " (nor the %d point%s inside)" n
                    (if n = 1 then "" else "s")
                | None -> ""))
            is;
          let last_line = Array.length src.line_starts in
          let e = min e last_line in
          (* Lines to show: all of the window, unless a point in it is long *)
          let shown l =
            List.exists
              (fun i ->
                let p = points.(i) in
                let ws = max 1 (p.start_line - context) in
                let we = p.end_line + context in
                l >= ws && l <= we
                && (p.end_line - p.start_line < max_lines
                   || l < p.start_line + (max_lines / 2)
                   || l > p.end_line - (max_lines / 2)))
              is
          in
          let elided = ref false in
          for l = s to e do
            if shown l
            then (
              elided := false;
              let first = src.line_starts.(l - 1) in
              let last =
                if l < last_line
                then src.line_starts.(l) - 1
                else String.length src.text
              in
              Printf.printf "%5d | " l;
              render src ~first ~last
                ~line:(fun _ -> ())
                ~span:(fun ~point ~text ->
                  if point < 0
                  then print_string text
                  else
                    Printf.printf "%s%s%s"
                      (if points.(point).hits > 0 then green else red)
                      text reset)
                ~marker:(fun i ->
                  Printf.printf "%s<else>%s"
                    (if points.(i).hits > 0 then green else red)
                    reset);
              print_newline ())
            else if not !elided
            then (
              elided := true;
              print_endline "  ... |")
          done;
          print_newline ())
        groups)
    sources;
  if unhit_count = 0
  then Printf.printf "Coverage: all %d points hit\n" total
  else
    Printf.printf "Coverage: %d/%d points hit, %d unhit in %d file%s\n"
      (total - unhit_count) total unhit_count !files
      (if !files = 1 then "" else "s")

let () =
  match List.tl (Array.to_list Sys.argv) with
  | "-html" :: dir :: points_file :: hits ->
    let points = read_points points_file in
    read_hits points hits;
    html points dir (sources points)
  | "-unhit" :: points_file :: hits ->
    let points = read_points points_file in
    read_hits points hits;
    unhit points (sources points)
  | _ ->
    prerr_endline "usage: oxmut_annotate (-html DIR | -unhit) POINTS HITS...";
    exit 2
