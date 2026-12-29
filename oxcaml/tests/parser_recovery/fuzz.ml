(* fuzz.exe [-seed N] [-mutants N] [-soups N] [-depth N] [-quality] [-v] [-only
   FILE:K] FILES...

   Checks the recovering parser on broken inputs: mutants of the given files
   (which must be valid), where random tokens are deleted, inserted, swapped or
   replaced, and random sequences of tokens, for every entry point. Each input
   must satisfy the properties checked by [Harness]: the parser terminates,
   doesn't raise, holes are ghost, errors are in order, and there are errors if
   and only if the strict parser fails. The unmodified files must parse without
   errors, to the same parsetree as with the strict parser.

   Everything is deterministic: mutant K of FILE only depends on the seed, the
   base name of FILE and K, and [-only FILE:K -v] shows it (FILE is soup-ENTRY
   for the random sequences of tokens). The output only depends on the
   arguments, unless there are failures. [-quality] also prints statistics about
   the quality of the recovery, which depend on the parser. *)

open Harness

(* Match testsuite/tests/parsetree/test.ml: source.ml uses effect patterns. *)
let keyword_edition = "5.3"

let seed = ref 0

let mutants = ref 20

let soups = ref 50

let depth = ref 1000

let timeout = ref 10

let quality = ref false

let skip_invalid = ref false

let skipped = ref 0

let verbose = ref false

let only = ref None

let files = ref []

(* A deterministic generator, independent of the version of [Random] *)
module Rng = struct
  type t = { mutable state : int64 }

  let make values =
    { state = Int64.of_int (Hashtbl.hash (List.map Hashtbl.hash values)) }

  let multiplier = 6364136223846793005L

  let increment = 1442695040888963407L

  let bits g =
    g.state <- Int64.add (Int64.mul g.state multiplier) increment;
    Int64.to_int (Int64.shift_right_logical g.state 33)

  let int g n = if n <= 0 then 0 else bits g mod n

  let pick g a = a.(int g (Array.length a))
end

(* Some text that is likely to be a problem somewhere *)
let vocabulary =
  Array.of_list
    (String.split_on_char ' '
       "let in = ( ) [ ] { } [| |] begin end struct sig object match with | -> \
        fun function if then else type module val external open include class \
        method inherit ; ;; , : :: . 'a `A ~x: ?x: ~ ? * + - and rec of when \
        as try do done for while to exception lazy assert new mutable private \
        virtual constraint functor # [@ [@@ [@@@ [% [%% @ local_ stack_ \
        exclave_ mod \"s\" 1 x M _ < > <- := ! .( .{ #( #{ {< >} ' kind_ let* \
        and* % nonrec unboxed_"
    @
    (* Lexer errors *)
    ["\""; "(*"; "\001"; "'\\q'"; "{|"; "1x"; "\\"])

type mutation =
  | Delete of int * int  (** Tokens from the first to the second *)
  | Insert of int * string  (** Before this token *)
  | Swap of int
  | Replace of int * string
  | Truncate of int

let describe_mutation tokens text = function
  | Delete (i, j) ->
    let a, _ = tokens.(i) and _, b = tokens.(j) in
    Printf.sprintf "delete %S at %d" (String.sub text a (b - a)) a
  | Insert (i, s) -> Printf.sprintf "insert %S at %d" s (fst tokens.(i))
  | Swap i ->
    let a, b = tokens.(i) and c, d = tokens.(i + 1) in
    Printf.sprintf "swap %S and %S at %d"
      (String.sub text a (b - a))
      (String.sub text c (d - c))
      a
  | Replace (i, s) ->
    let a, b = tokens.(i) in
    Printf.sprintf "replace %S by %S at %d" (String.sub text a (b - a)) s a
  | Truncate i -> Printf.sprintf "truncate at %d" (fst tokens.(i))

let apply tokens text mutation =
  let cut a b insert =
    String.concat ""
      [String.sub text 0 a; insert; String.sub text b (String.length text - b)]
  in
  match mutation with
  | Delete (i, j) -> cut (fst tokens.(i)) (snd tokens.(j)) ""
  | Insert (i, s) ->
    let a = fst tokens.(i) in
    cut a a (s ^ " ")
  | Swap i ->
    let a, b = tokens.(i) and c, d = tokens.(i + 1) in
    cut a d
      (String.sub text c (d - c)
      ^ String.sub text b (c - b)
      ^ String.sub text a (b - a))
  | Replace (i, s) ->
    let a, b = tokens.(i) in
    cut a b s
  | Truncate i -> String.sub text 0 (fst tokens.(i))

let random_mutation g tokens text =
  let n = Array.length tokens in
  let i = Rng.int g n in
  let some_text () =
    if Rng.int g 2 = 0
    then Rng.pick g vocabulary
    else
      let a, b = Rng.pick g tokens in
      String.sub text a (b - a)
  in
  match Rng.int g 10 with
  | 0 | 1 | 2 -> Delete (i, i)
  | 3 -> Delete (i, min (n - 1) (i + 1 + Rng.int g 8))
  | 4 | 5 -> Insert (i, some_text ())
  | 6 when i + 1 < n -> Swap i
  | 6 | 7 | 8 -> Replace (i, some_text ())
  | _ -> Truncate i

(* The spans of the tokens of a text, or [None] if it can't be lexed *)
let tokenize ~file text =
  let lexbuf = lexbuf_of (whole_file ~file text) in
  Lexer.init ~keyword_edition:(Clflags.parse_keyword_edition keyword_edition) ();
  let rec loop acc =
    match Lexer.token lexbuf with
    | Parser.EOF -> Some (Array.of_list (List.rev acc))
    | _ ->
      loop ((lexbuf.lex_start_p.pos_cnum, lexbuf.lex_curr_p.pos_cnum) :: acc)
    | exception _ -> None
  in
  loop []

(* Results *)

let inputs = ref 0

let failures = ref 0

let fail ~what input fmt =
  Printf.ksprintf
    (fun message ->
      incr failures;
      Printf.printf "!!! %s: %s\n" what message;
      if !verbose
      then
        Printf.printf "--- input:\n%s\n---\n"
          (String.sub input.text input.start.pos_cnum
             (input.stop - input.start.pos_cnum)))
    fmt

let check_exn : type a.
    valid:bool -> what:string -> a entry -> input -> (a * exn list) option =
 fun ~valid ~what entry input ->
  incr inputs;
  match run_recovering ~timeout:!timeout entry input with
  | Raised exn ->
    fail ~what input "%s: raised %s" entry.name (exn_to_string exn);
    None
  | Parsed (tree, errors) ->
    let report = fail ~what input "%s: %s" entry.name in
    List.iter report (check_errors input errors);
    List.iter report (check_tree entry input tree);
    (match errors with
    | first :: _ when valid ->
      fail ~what input "%s: %d errors in a valid input, the first: %s"
        entry.name (List.length errors) (error_to_string first)
    | _ -> ());
    (match compare_with_strict ~timeout:!timeout entry input tree errors with
    | Same | Both_fail _ -> ()
    | Different message -> fail ~what input "%s: %s" entry.name message);
    if !verbose
    then (
      Printf.printf "--- %s: %s: %d errors\n" what entry.name
        (List.length errors);
      List.iter (fun e -> print_string (error_to_string e)) errors);
    Some (tree, errors)

(* Checks [input] with [entry]. [~valid] if there must be no errors. Returns the
   result, if any. *)
let check (type a) ?(valid = false) ~what (entry : a entry) input :
    (a * exn list) option =
  match check_exn ~valid ~what entry input with
  | result -> result
  | exception Stack_overflow ->
    fail ~what input "%s: stack overflow in the checks" entry.name;
    None

let entry name =
  match find_entry name with Some e -> e | None -> failwith name

(* Quality statistics, for [-quality] *)

let deletions = ref 0

let single_error = ref 0

let total_errors = ref 0

let suffix_kept = ref 0

(* Pprintast loops on some parsetrees, e.g. [let () x = 1] *)
let item_strings items =
  List.map
    (fun item ->
      match
        with_timeout 5 (fun () ->
            Format.asprintf "%a" Pprintast.structure_item item)
      with
      | s -> s
      | exception (Timeout | Stack_overflow) -> "")
    items

(* Whether the items after the one that contains the mutation (at [offset]) are
   kept in the recovered parsetree. *)
let keeps_suffix original mutant ~offset =
  let after =
    List.filter
      (fun (item : Parsetree.structure_item) ->
        item.pstr_loc.loc_start.pos_cnum > offset)
      original
  in
  match after with
  | [] -> true
  | _ :: later ->
    let later = item_strings later and mutant = item_strings mutant in
    let n = List.length later and m = List.length mutant in
    n <= m && List.filteri (fun i _ -> i >= m - n) mutant = later

let fuzz_file_with (type a) (e : a entry)
    ~(items : a -> Parsetree.structure option) ~file text =
  let original =
    check ~valid:true ~what:(file ^ " (unmodified)") e (whole_file ~file text)
  in
  match tokenize ~file text with
  | None -> fail ~what:file (whole_file ~file text) "can't be lexed"
  | Some [||] -> ()
  | Some tokens ->
    for k = 0 to !mutants - 1 do
      let selected =
        match !only with
        | None -> true
        | Some (f, k') -> Filename.basename f = Filename.basename file && k = k'
      in
      let g =
        Rng.make [string_of_int !seed; Filename.basename file; string_of_int k]
      in
      let mutation = random_mutation g tokens text in
      if selected
      then (
        let mutant = apply tokens text mutation in
        let what =
          Printf.sprintf "%s:%d (%s)" file k
            (describe_mutation tokens text mutation)
        in
        let input = whole_file ~file mutant in
        if !verbose then Printf.printf "--- %s:\n%s\n---\n%!" what mutant;
        let result = check ~what e input in
        if k mod 5 = 0 && e.name = "impl"
        then (
          let (Entry use) = entry "use" in
          ignore (check ~what use input);
          let (Entry top) = entry "top" in
          ignore (check ~what top input));
        match mutation, result, original with
        | Delete (i, i'), Some (tree, errors), Some (original, _) when i = i'
          -> (
          incr deletions;
          total_errors := !total_errors + List.length errors;
          if List.length errors = 1 then incr single_error;
          match items original, items tree with
          | Some original, Some tree ->
            if keeps_suffix original tree ~offset:(fst tokens.(i))
            then incr suffix_kept
          | _ -> ())
        | _ -> ())
    done

let accepts_strict (type a) (e : a entry) ~file text =
  match e.strict (lexbuf_of (whole_file ~file text)) with
  | _ -> true
  | exception _ -> false

let fuzz_file file =
  let text = In_channel.with_open_bin file In_channel.input_all in
  let fuzz (type a) (e : a entry) ~items =
    if !skip_invalid && not (accepts_strict e ~file text)
    then incr skipped
    else fuzz_file_with e ~items ~file text
  in
  if Filename.check_suffix file ".mli"
  then fuzz interface ~items:(fun _ -> None)
  else fuzz implementation ~items:Option.some

(* Random sequences of tokens, for every entry point *)
let fuzz_soups () =
  List.iter
    (fun (name, Entry e) ->
      for k = 0 to !soups - 1 do
        let g = Rng.make [string_of_int !seed; "soup"; name; string_of_int k] in
        let length = 1 + Rng.int g 30 in
        let text =
          String.concat " " (List.init length (fun _ -> Rng.pick g vocabulary))
        in
        let file = Printf.sprintf "soup-%s" name in
        let selected =
          match !only with None -> true | Some (f, k') -> f = file && k = k'
        in
        if selected
        then
          ignore
            (check
               ~what:(Printf.sprintf "%s:%d" file k)
               e (whole_file ~file text))
      done)
    entries

(* Deeply nested constructs, closed or not *)
let fuzz_depth () =
  let nest ~opening ~closing ~inner =
    let b = Buffer.create (!depth * 10) in
    for _ = 1 to !depth do
      Buffer.add_string b opening
    done;
    Buffer.add_string b inner;
    for _ = 1 to !depth do
      Buffer.add_string b closing
    done;
    Buffer.contents b
  in
  List.iter
    (fun (entry_name, text) ->
      let file = Printf.sprintf "depth-%s" entry_name in
      let (Entry e) = entry entry_name in
      ignore (check ~what:file e (whole_file ~file text)))
    [ "expr", nest ~opening:"(" ~closing:")" ~inner:"1";
      "expr", nest ~opening:"(" ~closing:"" ~inner:"1";
      "expr", nest ~opening:"[" ~closing:"]" ~inner:"";
      "expr", nest ~opening:"let x = " ~closing:" in x" ~inner:"1";
      "expr", nest ~opening:"f (" ~closing:")" ~inner:"x";
      "expr", nest ~opening:"1 :: " ~closing:"" ~inner:"[]";
      "expr", nest ~opening:"x; " ~closing:"" ~inner:"x";
      "expr", nest ~opening:"if x then " ~closing:" else y" ~inner:"z";
      "expr", nest ~opening:"match x with _ -> " ~closing:"" ~inner:"y";
      "pat", nest ~opening:"(" ~closing:")" ~inner:"x";
      "pat", nest ~opening:"x :: " ~closing:"" ~inner:"y";
      "type", nest ~opening:"(" ~closing:")" ~inner:"t";
      "type", nest ~opening:"a -> " ~closing:"" ~inner:"b";
      "impl", nest ~opening:"module M = struct " ~closing:" end" ~inner:"";
      "impl", nest ~opening:"module M = struct " ~closing:"" ~inner:"";
      "intf", nest ~opening:"module M : sig " ~closing:" end" ~inner:"" ]

let () =
  Arg.parse
    [ "-seed", Arg.Set_int seed, "N seed (default 0)";
      "-mutants", Arg.Set_int mutants, "N mutants per file (default 20)";
      ( "-soups",
        Arg.Set_int soups,
        "N random inputs per entry point (default 50)" );
      "-depth", Arg.Set_int depth, "N nesting depth (default 1000, 0: none)";
      "-timeout", Arg.Set_int timeout, "S timeout per parse (default 10)";
      "-quality", Arg.Set quality, " print statistics about the recovery";
      ( "-skip-invalid",
        Arg.Set skip_invalid,
        " skip the files that the strict parser rejects" );
      "-v", Arg.Set verbose, " print the inputs that fail, and all errors";
      ( "-only",
        Arg.String
          (fun s ->
            match String.rindex_opt s ':' with
            | Some i ->
              only
                := Some
                     ( String.sub s 0 i,
                       int_of_string
                         (String.sub s (i + 1) (String.length s - i - 1)) )
            | None -> raise (Arg.Bad "-only FILE:K")),
        "FILE:K only mutant K of FILE" );
      ( "-files-from",
        Arg.String
          (fun l ->
            files
              := List.rev_append
                   (List.filter (( <> ) "")
                      (String.split_on_char '\n'
                         (In_channel.with_open_bin l In_channel.input_all)))
                   !files),
        "LIST read the file names from LIST" ) ]
    (fun f -> files := f :: !files)
    "fuzz.exe [options] FILES...";
  Clflags.keyword_edition := Some keyword_edition;
  setup ();
  List.iter fuzz_file (List.rev !files);
  fuzz_soups ();
  if !only = None && !depth > 0 then fuzz_depth ();
  Printf.printf "fuzz: %d files, %d mutants each, %d parses, %d failures\n"
    (List.length !files) !mutants !inputs !failures;
  if !skipped > 0 then Printf.printf "fuzz: %d invalid files\n" !skipped;
  if !quality && !deletions > 0
  then
    Printf.printf
      "quality: %d single-token deletions: %.1f%% with exactly one error, %.2f \
       errors on average, %.1f%% keep the later items\n"
      !deletions
      (100. *. float !single_error /. float !deletions)
      (float !total_errors /. float !deletions)
      (100. *. float !suffix_kept /. float !deletions)
