(* Equivalence tests of the hand-written parser (parsing/parser.ml) with the
   Menhir grammar (parsing/parser.mly, built as [Menhir_parser]).

   What is compared. Both parsers are run on the same input, for each of the 16
   entry points, and must agree on: - accepting or rejecting it, including the
   rejections made by semantic actions (e.g. [let mutable] in a structure,
   [s.[i] <- c]); - when they accept, the parsetree, compared with structural
   equality, so that all locations (with [loc_ghost] and [loc_stack]),
   attributes and docstring attributes count; differences are shown as a diff of
   the Printast outputs, or as the path to the first difference when Printast
   does not show it; - the warnings emitted (unexpected docstrings, ...), and
   the number of tokens read, which matters for [toplevel_phrase] in the
   toplevel; - the hand-written parser raising [Syntaxerr.Error] (and not
   another exception) on errors. When both reject, the distance between the
   positions of the errors, in tokens, is reported as a statistic (messages are
   meant to differ). The recovering entry points must never raise, terminate,
   return no errors iff the strict entry point accepts (and then the same tree),
   errors in source order, the first one being the strict one. The flags read by
   the semantic actions ([-no-app-funct], [-unsafe], the layouts extension) are
   varied.

   Inputs. - Corpus: files read through the real lexer, so that docstrings and
   comments are attached as in the compiler. .ml files are parsed as
   implementations, as [use_file], and as the toplevel reads them (phrase after
   phrase, going on after errors, with [Parse.toplevel_phrase] for the
   hand-written parser), comparing the phrases, where reading resumes, and the
   comments and warnings of each phrase, also reading the input in chunks of a
   few bytes (always for snippets, with [-chunked] for files); .mli files as
   interfaces. - Sentences generated from the LR(1) automaton of the grammar
   (see [Generate]), which menhir describes in grammar.automaton. Generation
   aims at covering every decision of the automaton: each (state, lookahead)
   pair with an action in the states that consult the lookahead, each state with
   a default reduction, and in particular every decision that was resolved by a
   precedence declaration. Coverage is measured and printed. Random walks of the
   automaton add longer sentences. Tokens are given synthetic positions, laid
   out as concrete syntax, and payloads (identifiers, operators, literals) are
   varied over the values that semantic actions test (see [Tok]). - A few
   hand-written snippets for the semantic checks that generation is unlikely to
   hit (e.g. the [jane.non_erasable.instances] attribute). - Mutations of the
   above: insertion, deletion, replacement, swap and splicing of tokens,
   including tokens that the grammar never uses, and for texts, insertion of
   docstrings, comments and blank lines.

   Failures are clustered by a key: the kind of difference and, for acceptance
   mismatches, the state of the automaton where the parsers diverge; for trees,
   the first differing Printast lines without numbers. One example per cluster
   is minimised (removing chunks of tokens while the failure keeps its key) and
   printed as concrete syntax with its tokens.

   Known differences are reported as information, with a count per class, and as
   failures with [-known-as-failures]; the predicates that recognise them are
   narrow, and checked by [selftest] (see [Harness]): (C) Menhir crashing on
   duplicate instance arguments of a compilation unit; (R3) the recovering
   parser ending an unclosed construct at a line start, before the error that
   the strict parser reports at the end of the input or at [;;], or that the
   recovering parser also reports, or that is in a definition that starts the
   line and is valid on its own. Counts are also given per entry point and kind
   of input.

   Limits. Coverage of the automaton is not exhaustive: some decisions are only
   reachable in contexts that the bounded exploration does not build, and LALR
   lookaheads include some that no sentence can use. Covering every decision of
   the automaton does not imply equivalence (a hand-written parser can depend on
   more context than an LR state), so corpus and mutation tests complement
   generation. Synthetic token streams bypass the lexer: behaviours that depend
   on the lexer (docstrings, line directives) are only exercised by textual
   inputs. Semantic actions are compared on the payload values listed in [Tok]
   only. The interactive toplevel also discards the rest of the line after an
   error, which is not modelled. *)

(** Running. [make runtest] runs the bounded run (mode [ci], about 20s). The
    other modes, from the root of the tree (see [-help] for the options):
    {v
    B=_build/default/oxcaml/tests/parser_equivalence
    dune build $B/parser_equivalence.exe $B/grammar.automaton
    P="$B/parser_equivalence.exe"; A="-automaton $B/grammar.automaton"
    # The long run (a few minutes each):
    $P corpus $A -chunked .
    $P corpus $A -chunked -mutations 3 testsuite/tests
    $P generate $A -search 50 -random 20000 -random-length 80 \
      -mutations 100000 -configs all
    # One input:
    $P text $A -entry implementation 'let x = 1'
    # Checks of the tests themselves (Menhir against itself and broken
    # variants), also the alias parser-equivalence-selftest:
    $P selftest $A testsuite/tests/parsing
    # Coverage of generation, and the decisions not covered:
    $P coverage $A -uncovered
    v} *)

open Harness

let automaton = ref "grammar.automaton"

let subject_name = ref "hand"

let recovering_flag = ref None

let depth = ref 1

let max_nodes = ref max_int

let search = ref 0

let random_count = ref 2000

let random_len = ref 40

let mutations = ref 5000

let seed = ref 42

let configs = ref "both"

let max_clusters = ref 50

let budget = ref 2000

let text_entry = ref "implementation"

let show_uncovered = ref false

let quiet = ref false

let chunked = ref false

let subjects =
  [ "hand", hand;
    "menhir", Variants.menhir_strict;
    "mutant-grammar", Variants.mutant_grammar;
    "tree-bugs", Variants.tree_bug;
    "token-bugs", Variants.token_bug;
    "lookahead-bugs", Variants.lookahead_bug;
    "toplevel-skips-lexer-errors", Variants.toplevel_skips_lexer_errors;
    "toplevel-loses-phrase", Variants.toplevel_loses_phrase;
    "toplevel-forgets-comments", Variants.toplevel_forgets_comments ]

let recoverings =
  [ ("hand", fun () -> hand_recovering);
    ("menhir", fun () -> Variants.recovering_of_strict Variants.menhir_strict);
    ("buggy", fun () -> Variants.buggy_recovering Variants.menhir_strict) ]

type ctx =
  { a : Automaton.t;
    subject : subject;
    recovering : recovering option;
    report : Report.t;
    info : Report.t (* differences of error positions *)
  }

let compare_input ctx (E e) ~config ~phrases input =
  let m, s =
    match e with
    | Toplevel_phrase when phrases ->
      let subject_driver =
        let p = ctx.subject.parse Toplevel_phrase in
        match ctx.subject.name with
        | "hand" -> Parse.toplevel_phrase
        | "toplevel-skips-lexer-errors" ->
          toplevel_driver ~skip_lexer_errors:true p
        | "toplevel-loses-phrase" ->
          toplevel_driver ~skip_lexer_errors:true ~extra_phrases:1 p
        | "toplevel-forgets-comments" -> toplevel_driver ~forget_comments:true p
        | _ -> toplevel_driver p
      in
      ( run_toplevel ~config (toplevel_driver (menhir.parse e)) input,
        run_toplevel ~config subject_driver input )
    | _ ->
      ( run_parser ~config e (menhir.parse e) input,
        run_parser ~config e (ctx.subject.parse e) input )
  in
  let f, dist =
    compare_runs ctx.a ~name:ctx.subject.name e ~menhir:m ~subject:s
  in
  let r, r_info =
    match ctx.recovering with
    | Some r when not phrases -> check_recovering ~config e r ctx.subject input
    | Some _ | None -> None, None
  in
  (* Accepted differences, reported as information. *)
  let accepted_info =
    match f, known_difference e m s with
    | Some f, Some (key, kind) -> Some { f with kind; key }
    | _ -> None
  in
  let f = match accepted_info with Some _ -> None | None -> f in
  let info =
    match dist, m.outcome, s.outcome with
    | Some d, Reject em, Reject es when d <> 0 ->
      Some
        { kind =
            (if d > 0
             then "subject reports the error later"
             else "subject reports the error earlier");
          key = lr_context ctx.a e m.tokens (m.consumed - 1);
          detail =
            Printf.sprintf
              "menhir: %s, after reading %d tokens\n%s: %s, after reading %d"
              (describe_exn em) m.consumed ctx.subject.name (describe_exn es)
              s.consumed
        }
    | _ -> None
  in
  ( m,
    List.filter_map Fun.id [f; r],
    List.filter_map Fun.id [info; accepted_info; r_info],
    dist )

let test ctx ~source ?(phrases = false) entry config input =
  let m, failures, infos, dist =
    compare_input ctx entry ~config ~phrases input
  in
  let report = ctx.report in
  report.runs <- report.runs + 1;
  (match m.outcome with
  | Accept _ -> report.accepted <- report.accepted + 1
  | Eof | Reject _ | Crash _ -> ());
  Option.iter (Report.add_distance report) dist;
  let add r failure =
    Report.add r { Report.entry; config; phrases; input; source; failure }
  in
  List.iter (add report) failures;
  List.iter (add ctx.info) infos

let recheck ctx (case : Report.case) input =
  let _, failures, infos, _ =
    compare_input ctx case.entry ~config:case.config ~phrases:case.phrases input
  in
  failures @ infos

let the_configs () =
  match !configs with
  | "default" -> [default_config]
  | "both" -> [default_config; alt_config]
  | "all" ->
    List.concat_map
      (fun app_funct ->
        List.concat_map
          (fun unsafe ->
            List.map
              (fun layouts -> { app_funct; unsafe; layouts; chunk = None })
              [true; false])
          [true; false])
      [true; false]
  | s -> failwith ("unknown -configs " ^ s)

let progress fmt =
  Printf.ksprintf (fun s -> if not !quiet then prerr_endline s) fmt

(* Sentences. *)

let tokens_of_sentence (a : Automaton.t) ?(rotate = None) terms =
  List.mapi
    (fun j t ->
      let n = a.terminals.(t) in
      let v =
        match rotate with None -> 0 | Some i -> (i + j) mod Tok.variants n
      in
      Tok.make n v)
    terms

let test_sentences ctx ~source sentences =
  let configs = the_configs () in
  List.iteri
    (fun i (s : Generate.sentence) ->
      let entry = entry_of_name s.entry in
      let plain = tokens_of_sentence ctx.a s.terms in
      let rotated = tokens_of_sentence ctx.a ~rotate:(Some i) s.terms in
      List.iter
        (fun config ->
          test ctx ~source entry config (of_tokens plain);
          if rotated <> plain
          then
            test ctx ~source:(source ^ " (payloads)") entry config
              (of_tokens rotated))
        configs)
    sentences

let generate ctx =
  let cov = Generate.targets ctx.a in
  let t0 = Sys.time () in
  let directed =
    Generate.coverage_directed ctx.a ~depth:!depth ~max_nodes:!max_nodes
      ~search:!search cov
  in
  progress "coverage-directed generation: %d sentences in %.1fs"
    (List.length directed)
    (Sys.time () -. t0);
  let random =
    Generate.random ctx.a ~seed:!seed ~count:!random_count ~max_len:!random_len
      cov
  in
  cov, directed, random

let print_coverage ctx cov =
  Generate.report_coverage Format.std_formatter ctx.a cov;
  if !show_uncovered then List.iter print_endline (Generate.uncovered ctx.a cov)

let mutate_sentences ctx sentences =
  let rs = Random.State.make [| !seed; 1 |] in
  let arr = Array.of_list sentences in
  let n = Array.length arr in
  if n > 0
  then
    for _ = 1 to !mutations do
      let s : Generate.sentence = arr.(Random.State.int rs n) in
      let o : Generate.sentence = arr.(Random.State.int rs n) in
      let toks = Array.of_list (tokens_of_sentence ctx.a s.terms) in
      let other = Array.of_list (tokens_of_sentence ctx.a o.terms) in
      let toks = ref toks in
      for _ = 0 to Random.State.int rs 3 do
        toks := Mutate.tokens rs ~other !toks
      done;
      test ctx ~source:"mutated sentence" (entry_of_name s.entry) default_config
        (of_tokens (Array.to_list !toks))
    done

(* Textual inputs. *)

let snippets =
  [ ( "implementation",
      [ "let mutable x = 1";
        "let f () = let mutable x = 1 in x <- 2; x";
        "let f () = let mutable g x = x in g";
        "class c = let mutable x = 1 in object end";
        "let _ = s.[i] <- c";
        "let _ = a.(i) <- x; a.{i} <- x; a.{i,j} <- x; a.%(i) <- x";
        "let _ = a.M.%{i;j} <- x; a.%[i]";
        "let x = #1";
        "let x = #1l + -#2L - +#3n";
        "let x = #1.0 +. -#2.0s";
        "let f = function #1 -> 0 | -#2 -> 1 | #3l -> 2";
        "type +!'a t";
        "type -!'a t";
        "type +-'a t";
        "type -+'a t";
        "type +-!'a t";
        "type !+'a t";
        "type !-'a t";
        "type !+-'a t";
        "type ++'a t";
        "type !!'a t";
        "type +'a t and !'b u and -!'c v";
        "let _ = x.idx_imm(1); x.idx_mut(1); x.idx_atomic(1)";
        "let _ = x.foo(1)";
        "let _ = x.idx_imm(1) <- 2";
        "module M = F (X) [@jane.non_erasable.instances]";
        "module M = (F (X) [@jane.non_erasable.instances x])";
        "module M = F (X) [@jane.non_erasable]";
        "type t = F(X).t";
        "module M = F(X)";
        "type t = M.F(X).t";
        "let _ = (x : t :> u)";
        "let _ = (x : t @ local :> u)";
        "let _ = (x :> u @ local)";
        "let f (x @ local) = x";
        "let f : type a. a -> a = fun x -> x";
        "let f (type a b) (x : a) = x";
        "let x : 'a. 'a list = []";
        "module type S = sig type t := int module M := N end";
        "let _ = {%foo|x|} let _ = {%foo.bar d|x|d}";
        "{%%foo|x|}";
        "let _ = -1 - -1.0 + +2 - - x - -. y";
        "let x = -1L let y = - (1) let z = ~- x let w = -.1.0";
        "let _ = x.#y; #(1, 2); #{ x = 1 }";
        "type t = int# type u = M.t# list";
        "let (let*) = f let _ = let* x = 1 and* y = 2 in x";
        "let _ = f ~x ?y ~(z:int) ~l:1 ?m:None";
        "let f ?(x = 1) ~y:(z, w) = x";
        "let _ = [%e 1] [@@@foo] let x = 1 [@@bar] [@@baz]";
        "external f : int -> int = \"f\" \"g\" [@@noalloc]";
        "let f = function | A | B -> 1 | C x when x -> 2";
        "let _ = .< x >. let _ = .~ x";
        "let _ = <[ x ]> let _ = $x";
        "type t : immediate type ('a : float64) u = 'a";
        "type t = (('a : value, string) result [@test])";
        "type t = int -> (('x : float64, bool, 'y : value) triple)";
        "type t = int -> int @ local val f : int @ local -> int";
        "let f x = match x with exception E -> 1 | effect E, k -> 2";
        "let _ = M.(x) let _ = M.[x] let _ = M.{x} let _ = M.(+)";
        "let _ = x#m let _ = object (self) method m = 1 end";
        "let _ = new c let _ = {< x = 1 >}";
        "let rec f = fun x -> x and g = 1";
        "[%%foo let x = 1]";
        "module rec A : S = struct end and B : S = struct end";
        "include functor F module type T = module type of M";
        "module M : S with type t = int and module N = P = struct end";
        "let _ = [: 1; 2 :] let _ = [| |] let _ = [||]";
        "let _ = assert false let _ = lazy x";
        "let _ = for i = 1 to 10 do () done; while true do () done";
        "let _ = if a then b else c; d";
        "let _ = stack_ (1, 2) let f x = exclave_ x";
        "let _ = fun (local_ x) -> x";
        "let f = fun x : int -> x";
        "let x = 1;; let y = 2;; 3";
        "let _ = x <- y <- z";
        "let _ = x := y := z";
        "let _ = a < b < c";
        "let _ = a :: b :: c";
        "let _ = a, b, c";
        "let _ = ~x:1, ~y, ~(z:int)";
        "let _ = 'a' let _ = #'a'";
        "let _ = 1_000 + 0x1F + 0o17 + 0b101 + 1e3 + 0x1p3";
        "type t = [ `A | `B of int ] type u = [< `A > `B ] type v = [> `A ]";
        "type t = { mutable x : int; y : int [@global] }";
        "type t = A of { x : int } | B : int -> t | C";
        "type t = ..  type t += A";
        "exception E of int  exception F = E";
        "open! M  open M.N  include M";
        "class virtual c = object method virtual m : int end";
        "class type c = object method m : int end";
        "let _ = try x with E -> y | F -> z";
        "let _ = match x with | A -> (match y with B -> 1) | C -> 2";
        "let _ = function x -> function y -> x";
        "let _ = (module M : S) let f (module M : S) = 1";
        "module F (X : S) (_ : T) () = struct end";
        "module M = functor (X : S) -> struct end";
        "let _ = x [@attr] let _ = (x [@attr])";
        "let%foo x = 1 let _ = begin%foo x end";
        "let _ = if%foo a then b";
        "(* comment *) let x = (* inner *) 1";
        "(** doc *)\n\
         let x = 1\n\
         (** after *)\n\n\
         (** floating *)\n\n\
         let y = 2 (** post *)\n";
        "type t =\n  | A (** a *)\n  | B (** b *)\n(** t *)\n";
        "type r = {\n  x : int; (** x *)\n  y : int (** y *)\n}\n";
        "(** a *)\n(** b *)\nlet x = 1\n";
        "module M : sig\n\
        \  (** doc *)\n\
        \  val x : int\n\
        \  (** after *)\n\
         end = struct\n\
         end\n";
        "class c = object\n\
        \  (** m *)\n\
        \  method m = 1\n\
        \  (** n *)\n\n\
        \  method n = 2\n\
         end\n";
        "let f x =\n  (** misplaced *)\n  x\n";
        "(**/**)\nlet x = 1\n(**/**)\n";
        "# 1 \"file.ml\"\nlet x = 1\n";
        "let x = 1\n#2 \"other.ml\"\nlet y = 2\n";
        "let _ = f x\n  ~y\n  (* c *)\n  z\n" ] );
    ( "interface",
      [ "val x : int";
        "val f : int @ local -> int @@ portable";
        "type t := int";
        "module M : S";
        "module type S = sig end";
        "external f : int -> int = \"f\"";
        "(** doc *)\nval x : int\n(** after *)\n";
        "include sig end";
        "module M := N";
        "type t : value mod portable";
        "val x : 'a. 'a -> 'a";
        (* The same prefix can introduce a binder or a type argument. *)
        "val f : ('a : value). 'a -> 'a";
        "val f : ('a : value) 'b. ('a, 'b) result";
        "val f : ('a : value) list";
        "val f : ('a : value, string) result";
        "val f : ('a : value mod portable, int) result list -> bool";
        "class c : object end";
        "module F : functor (X : S) -> S";
        "val f : ?x:int -> ~y:int -> unit";
        "val x : int [@@deprecated]";
        "type t = private int";
        "let x = 1" ] );
    ( "use_file",
      [ "#use \"f.ml\";; let x = 1;; #show x;;";
        "#1 2 3;;";
        "1;; 2;;";
        "#directive true;;";
        "let x = 1 ;; # x;;";
        "#foo M.N;;" ] );
    ( "toplevel_phrase",
      [ "let x = 1;;";
        "1 + 2;;";
        "#use \"f\";;";
        "let x = 1;; let y = 2;;";
        "type t;;";
        "(** doc *) let x = 1;;";
        "let x = 1";
        "x;; y";
        (* Resumption after errors, as in the toplevel. *)
        "let x = 1;;\nlet y = ;;\nlet z = 2;;\n";
        "1 +;; 2;; let = ;; 3;;";
        "let x = 1 let y = ;; let z = 3;;";
        "let x = (1;; 2;;";
        "let x = (1 ;; 2) ;; 3;;";
        "type t = A | ;; type u = B;;";
        "let x = 1;; ;; ;; 2;;";
        "let f x = x\n\nlet g = f 1 2 3 + ;;\nlet h = 3;;";
        "1 \001 2;; 3;;";
        "let x = 1 in;; 2;;";
        "x.;; y;;";
        "let x = 'a;; 2;;";
        "let s = \"abc;; 1;;";
        "(* unterminated comment ;; 1;;";
        "let x = 1 (* c *) ;; let y = (* ;; *) 2;;";
        "#use \"a\";; let x = ;; #show x;;";
        "#show;; let x = ;; #2 \"f.ml\";; 3;;";
        "let x = begin 1;; 2 end;; 3;;";
        "let x = [1; 2;; 3];; 4;;";
        "let module M = struct let x = ;; end in 1;; 2;;";
        "let x = 1 and;; let y = 2;;";
        "(** doc *)\nlet x = ;;\n(** doc2 *)\nlet y = 2;;";
        "let x = .< 1 >.;; let y = .~ ;; 3;;";
        "1;; let mutable x = 2;; 3;;";
        "type t = { x : int; ;; } ;; 1;;";
        "let f = function | A -> ;; | B -> 2;; 3;;";
        "1 2 3 4 5 6 7 8 9 10 ;; ) ;; 11;;";
        (* A lexer error between a syntax error and the next [;;]. *)
        "(= (\n2end;;\nlet x = 1;;\n";
        (* The toplevel resumes after the lexer error, not at the [;;]. *)
        "(= (\n2end\nlet x = 1\nlet y = 2;;\nlet z = 3\n";
        (* A [;;] in an unclosed extension ends the phrase. *)
        "let x : type x . ( x [%% ;; [%%";
        "(= (\n2end\nlet x = 1\nlet y = 2;;\n1;;";
        "(= (\n2end;;\n1;;";
        "let x : type x . ( x [%% ;; [%%\n;;1;;";
        (* Comments and docstrings between the errors. *)
        "let x = ) (* c *) (** d *)\n2end (* e *)\nlet y = 1;;\n(** f *) 2;;";
        "let x = ) (* c *)\n(** d *) let y = 1;; (* e *) 2;;";
        (* Lexer errors that the skipping goes over. *)
        "let x = ) \001 let y = 1;;\n2;;";
        "let x = ) \"abc;; 1;;";
        "let x = ) (* abc;; 1;;";
        "let x = ) (* \"abc *) 2;; 3;;";
        "[%%foo let x = ;; let y = 1;;";
        "1 +;; (= (\n2end;; let y = 2;; 3;;";
        "let x = (1;; 2end ;; let y = 2;;" ] );
    ( "parse_expression",
      [ "x + y * z";
        "f x ~y";
        "let x = 1 in x";
        (* An infix operator after [function ... -> .] in a chain. *)
        "x || y || function _ -> . + z";
        "x :: y :: function _ -> . ^ z";
        "(x : int)";
        "x.y <- z";
        "-1";
        "#1";
        "fun x -> x" ] );
    "parse_pattern", ["x :: y"; "(x : int)"; "A (x, y)"; "-1"; "#1l"];
    ( "parse_core_type",
      ["int -> int"; "'a list"; "< m : int >"; "(int, 'a) t"; "x:int -> y"] );
    "parse_module_type", ["S with type t = int"; "sig end"; "functor () -> S"];
    "parse_module_expr", ["F (X)"; "struct end"; "(val x : S)"];
    "parse_constr_longident", ["A"; "M.A"; "()"; "[]"; "(::)"; "true"];
    "parse_val_longident", ["x"; "M.x"; "( + )"; "M.( mod )"];
    "parse_mty_longident", ["S"; "M.S"; "F(X).S"; "s"];
    "parse_mod_ext_longident", ["M"; "F(X)"; "M.F(X).G(Y)"];
    "parse_mod_longident", ["M"; "M.N"; "F(X)"];
    "parse_any_longident", ["x"; "M.x"; "A"; "M.(+)"; "F(X).t"];
    "parse_unprefixed_compilation_unit", ["M"; "M.N"; "M[X]"; "m"] ]

(* A configuration, and the same reading the toplevel input in chunks. *)
let with_chunks config =
  config :: List.map (fun n -> { config with chunk = Some n }) [1; 2; 3; 7]

let test_snippets ctx =
  let configs = the_configs () in
  List.iter
    (fun (ename, texts) ->
      let (E e as entry) = entry_of_name ename in
      List.iteri
        (fun i contents ->
          let input =
            Text { name = Printf.sprintf "snippet%d.ml" i; contents }
          in
          List.iter
            (fun config ->
              test ctx ~source:("snippet: " ^ ename) entry config input;
              match e with
              | Toplevel_phrase ->
                List.iter
                  (fun config ->
                    test ctx ~source:("snippet: " ^ ename) ~phrases:true entry
                      config input)
                  (with_chunks config)
              | _ -> ())
            configs)
        texts)
    snippets

let read_file f =
  let ic = open_in_bin f in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let rec files_of path =
  if Sys.is_directory path
  then
    Sys.readdir path |> Array.to_list |> List.sort compare
    |> List.concat_map (fun f ->
        if f <> "" && (f.[0] = '.' || f.[0] = '_')
        then []
        else files_of (Filename.concat path f))
  else if Filename.check_suffix path ".ml" || Filename.check_suffix path ".mli"
  then [path]
  else []

let test_file ctx ?(source = "corpus") ~mutate rs path =
  let contents = read_file path in
  let configs =
    match !configs with "default" -> [default_config] | _ -> [default_config]
  in
  let entries =
    if Filename.check_suffix path ".mli"
    then [E Interface, false]
    else [E Implementation, false; E Use_file, false; E Toplevel_phrase, true]
  in
  let run contents source =
    let input = Text { name = path; contents } in
    List.iter
      (fun config ->
        List.iter
          (fun (entry, phrases) ->
            List.iter
              (fun config -> test ctx ~source ~phrases entry config input)
              (if phrases && !chunked then with_chunks config else [config]))
          entries)
      configs
  in
  run contents (source ^ ": " ^ path);
  if mutate > 0
  then begin
    let lx = Mutate.lexemes contents in
    for _ = 1 to mutate do
      let m = ref lx in
      for _ = 0 to Random.State.int rs 2 do
        m := Mutate.text rs ~other:lx !m
      done;
      run
        (String.concat "" (Array.to_list !m))
        ("mutated " ^ source ^ ": " ^ path)
    done
  end

let test_corpus ctx ~mutate paths =
  let files = List.concat_map files_of paths in
  progress "corpus: %d files" (List.length files);
  List.iteri
    (fun i f ->
      if i mod 500 = 0 && i > 0 then progress "  %d files done" i;
      (* The mutations of a file do not depend on the other files. *)
      let rs = Random.State.make [| !seed; 2; Hashtbl.hash (read_file f) |] in
      test_file ctx ~mutate rs f)
    files

(* The number of occurrences of each class of known differences, in total and by
   entry point and kind of source. *)
let print_known_counts (info : Report.t) =
  let total cls =
    Hashtbl.fold
      (fun (c, _, _) n acc -> if c = cls then acc + n else acc)
      info.known 0
  in
  Format.printf "Known differences (accepted, as information): %s@."
    (String.concat ", "
       (List.map (fun c -> Printf.sprintf "%s: %d" c (total c)) ["C"; "R3"]));
  Hashtbl.fold (fun k n acc -> (k, n) :: acc) info.known []
  |> List.sort compare
  |> List.iter (fun ((c, entry, source), n) ->
      Format.printf "  %s: %d in %s, from %s@." c n entry source)

let print_report ctx =
  Report.print Format.std_formatter ~recheck:(recheck ctx) ~budget:!budget
    ~max_clusters:!max_clusters ctx.report;
  print_known_counts ctx.info;
  if Report.failures ctx.info > 0
  then begin
    Format.printf
      "@.######## Information, not failures (differences of error positions, \
       accepted differences): %d in %d clusters@."
      (Report.failures ctx.info)
      (Hashtbl.length ctx.info.clusters);
    Report.print Format.std_formatter ~recheck:(recheck ctx) ~budget:!budget
      ~max_clusters:!max_clusters ~summary:false ctx.info
  end

let make_ctx name =
  let a =
    Automaton.load ~unresolved:!automaton ~resolved:(!automaton ^ ".resolved")
  in
  let subject =
    match List.assoc_opt name subjects with
    | Some s -> s
    | None -> failwith ("unknown subject " ^ name)
  in
  let recovering =
    match !recovering_flag with
    | Some "none" -> None
    | Some r -> Some ((List.assoc r recoverings) ())
    | None -> if name = "hand" then Some hand_recovering else None
  in
  { a; subject; recovering; report = Report.create (); info = Report.create () }

(* The bounded run of the dune test. *)
let ci ctx paths =
  let cov, directed, random = generate ctx in
  print_coverage ctx cov;
  test_sentences ctx ~source:"generated" directed;
  test_sentences ctx ~source:"random" random;
  mutate_sentences ctx (directed @ random);
  test_snippets ctx;
  test_corpus ctx ~mutate:2 paths

(* Run all the variants on the same inputs, and check that Menhir agrees with
   itself and that every broken variant is caught. *)
(* Checks of the predicates that accept known differences, on constructed
   runs. *)
let check_known_differences () =
  let pos n = { Tok.start_pos with pos_cnum = n } in
  let loc a b =
    { Location.loc_start = pos a; loc_end = pos b; loc_ghost = false }
  in
  let syntax_error a = Syntaxerr.Error (Syntaxerr.Other (loc a (a + 1))) in
  let run ?(stderr = "") outcome =
    { outcome; consumed = 0; tokens = []; stderr }
  in
  let fatal =
    run ~stderr:">> Fatal error: Names of instance arguments must be unique"
      (Crash Misc.Fatal_error)
  in
  let rejects = run (Reject (syntax_error 0)) in
  (* Tokens on lines: (token, length, line, column), lines of 20 characters. *)
  let lines toks =
    List.map
      (fun (tok, len, line, col) ->
        let p c =
          { Tok.start_pos with
            pos_lnum = line;
            pos_bol = 20 * (line - 1);
            pos_cnum = (20 * (line - 1)) + c
          }
        in
        { Tok.tok; startp = p col; endp = p (col + len) })
      toks
  in
  let open struct
    open Parser_token

    let let_x = [LET, 3, 1, 0; LIDENT "x", 1, 1, 4; EQUAL, 1, 1, 6]

    (* let x = let *)
    let unclosed = lines (let_x @ [LET, 3, 2, 0; EOF, 0, 2, 3])

    (* let x = let ;; *)
    let semisemi =
      lines (let_x @ [LET, 3, 2, 0; SEMISEMI, 2, 3, 0; EOF, 0, 3, 2])

    (* let x = let ) *)
    let other_token =
      lines (let_x @ [LET, 3, 2, 0; RPAREN, 1, 3, 0; EOF, 0, 3, 1])

    (* let x = let *)
    let same_line = lines (let_x @ [LET, 3, 1, 8; EOF, 0, 1, 11])

    (* x = let y = 1 type t *)
    let valid_inside =
      lines
        [ LIDENT "x", 1, 1, 0;
          EQUAL, 1, 1, 2;
          LET, 3, 2, 0;
          LIDENT "y", 1, 2, 4;
          EQUAL, 1, 2, 6;
          INT ("1", None), 1, 2, 8;
          TYPE, 4, 3, 0;
          LIDENT "t", 1, 3, 5;
          EOF, 0, 3, 6 ]

    (* ;; let x = let ) *)
    let earlier_semisemi =
      lines
        [ SEMISEMI, 2, 1, 0;
          LET, 3, 1, 3;
          LIDENT "x", 1, 1, 7;
          EQUAL, 1, 1, 9;
          LET, 3, 2, 0;
          RPAREN, 1, 3, 0;
          EOF, 0, 3, 1 ]

    (* let x = y *)
    let indented = lines (let_x @ [LIDENT "y", 1, 2, 2; EOF, 0, 2, 3])

    (* let x = y *)
    let not_indented = lines (let_x @ [LIDENT "y", 1, 2, 0; EOF, 0, 2, 1])

    (* f ( let y = 1 *)
    let valid =
      lines
        [ LIDENT "f", 1, 1, 0;
          LPAREN, 1, 1, 2;
          LET, 3, 2, 0;
          LIDENT "y", 1, 2, 4;
          EQUAL, 1, 2, 6;
          INT ("1", None), 1, 2, 8;
          EOF, 0, 2, 9 ]
  end in
  let r3 ?(e = E Implementation) ?(later = []) tokens ~strict ~first =
    let (E e) = e in
    Option.is_some
      (line_start_recovery ~config:default_config e
         ~input:
           (Tokens
              (Array.of_list
                 (List.filter
                    (fun (t : Tok.located) -> t.tok <> Parser_token.EOF)
                    tokens)))
         ~tokens ~strict_error:(syntax_error strict)
         ~errors:(List.map syntax_error (first :: later)))
  in
  let checks =
    [ ( "duplicate instances in a compilation unit: accepted",
        true,
        Option.is_some
          (known_difference Unprefixed_compilation_unit fatal rejects) );
      ( "Misc.Fatal_error in another entry point: failure",
        false,
        Option.is_some (known_difference Implementation fatal rejects) );
      ( "another Misc.Fatal_error in a compilation unit: failure",
        false,
        Option.is_some
          (known_difference Unprefixed_compilation_unit
             (run ~stderr:">> Fatal error: other" (Crash Misc.Fatal_error))
             rejects) );
      ( "recovery at a line start, strict error at the end: accepted",
        true,
        r3 unclosed ~strict:23 ~first:20 );
      ( "recovery at a line start, strict error at ;;: accepted",
        true,
        r3 semisemi ~strict:40 ~first:20 );
      ( "recovery at a line start in a file read by #use: accepted",
        true,
        r3 ~e:(E Use_file) unclosed ~strict:23 ~first:20 );
      ( "recovery at a line start in an expression: failure",
        false,
        r3 ~e:(E Expression) unclosed ~strict:23 ~first:20 );
      ( "strict error at another token: failure",
        false,
        r3 other_token ~strict:40 ~first:20 ~later:[30] );
      ( "strict error at another token, also reported later: accepted",
        true,
        r3 other_token ~strict:40 ~first:20 ~later:[30; 40] );
      ( "recovery not at a line start: failure",
        false,
        r3 same_line ~strict:11 ~first:8 );
      ( "recovery after the strict error: failure",
        false,
        r3 unclosed ~strict:20 ~first:23 );
      ( "an invalid definition at the line start, after a ;;: failure",
        false,
        r3 earlier_semisemi ~strict:40 ~first:20 );
      ( "strict error in a valid definition at the line start: accepted",
        true,
        r3 valid_inside ~strict:40 ~first:20 );
      ( "a valid definition at the line start: accepted",
        true,
        r3 valid ~strict:29 ~first:20 );
      ( "a token not indented more than the definition: accepted",
        true,
        r3 not_indented ~strict:21 ~first:20 );
      ( "a token indented more than the definition: failure",
        false,
        r3 indented ~strict:23 ~first:22 ) ]
  in
  let ok = ref true in
  List.iter
    (fun (name, expected, got) ->
      Printf.printf "check: %s: %s\n" name
        (if expected = got then "OK" else "UNEXPECTED");
      if expected <> got then ok := false)
    checks;
  known_as_failures := true;
  let strict =
    known_difference Unprefixed_compilation_unit fatal rejects = None
    && not (r3 unclosed ~strict:23 ~first:20)
  in
  known_as_failures := false;
  Printf.printf "check: -known-as-failures makes them failures: %s\n%!"
    (if strict then "OK" else "UNEXPECTED");
  !ok && strict

(* Run variants on the same inputs, and check that Menhir agrees with itself,
   that every broken variant is caught, and that the known differences are
   accepted only as described. *)
let selftest paths =
  let checks_ok = check_known_differences () in
  let base = make_ctx "menhir" in
  let cov, directed, random = generate base in
  print_coverage base cov;
  (* subject, recovering parser, known differences as failures, expected:
     whether there are failures, and the key of information that must be
     present. *)
  let runs =
    [ "menhir", None, false, false, None;
      "menhir", Some "menhir", false, false, None;
      "mutant-grammar", Some "none", false, true, None;
      "tree-bugs", Some "none", false, true, None;
      "token-bugs", Some "none", false, true, None;
      "lookahead-bugs", Some "none", false, true, None;
      "menhir", Some "buggy", false, true, None;
      "toplevel-skips-lexer-errors", Some "none", false, true, None;
      "toplevel-loses-phrase", Some "none", false, true, None;
      "toplevel-forgets-comments", Some "none", false, true, None ]
  in
  let ok = ref checks_ok in
  List.iter
    (fun (name, recov, strict, expect_failures, expect_info) ->
      recovering_flag := recov;
      known_as_failures := strict;
      let ctx = { (make_ctx name) with a = base.a } in
      let ctx =
        { ctx with report = Report.create (); info = Report.create () }
      in
      test_sentences ctx ~source:"generated" directed;
      test_sentences ctx ~source:"random" random;
      mutate_sentences ctx (directed @ random);
      test_snippets ctx;
      test_corpus ctx ~mutate:1 paths;
      known_as_failures := false;
      let n = Report.failures ctx.report in
      let info_ok =
        match expect_info with
        | None -> true
        | Some key ->
          Hashtbl.fold
            (fun _ (c : Report.cluster) found ->
              found || c.first.failure.key = key)
            ctx.info.clusters false
      in
      let good = expect_failures = (n > 0) && info_ok in
      Printf.printf
        "\n######## subject %s, recovering %s%s: %d failures (%s)\n%!" name
        (Option.value recov ~default:"none")
        (if strict then ", -known-as-failures" else "")
        n
        (if good
         then
           if expect_failures then "OK, bugs detected" else "OK, none expected"
         else if expect_failures
         then "UNEXPECTED, bugs not detected"
         else if n > 0
         then "UNEXPECTED"
         else "UNEXPECTED, expected information missing");
      if not good then ok := false;
      print_report ctx)
    runs;
  if not !ok then exit 1

let () =
  let anon = ref [] in
  let spec =
    Arg.align
      [ ( "-automaton",
          Arg.Set_string automaton,
          "FILE the .automaton file written by menhir --dump (and \
           FILE.resolved, by --dump-resolved)" );
        ( "-subject",
          Arg.Set_string subject_name,
          "NAME parser to compare with Menhir: hand (default), menhir, \
           mutant-grammar, tree-bugs, token-bugs, lookahead-bugs" );
        ( "-recovering",
          Arg.String (fun s -> recovering_flag := Some s),
          "NAME recovering parser to check: hand (default for -subject hand), \
           menhir, buggy, none" );
        ( "-depth",
          Arg.Set_int depth,
          "N depth of the stack contexts that generation distinguishes \
           (default 1)" );
        ( "-max-nodes",
          Arg.Set_int max_nodes,
          "N maximum number of configurations explored per entry point" );
        ( "-search",
          Arg.Set_int search,
          "N expansions of the search for a completion, when the shortest one \
           is rejected (default 0)" );
        "-random", Arg.Set_int random_count, "N number of random sentences";
        ( "-random-length",
          Arg.Set_int random_len,
          "N maximum length of the random walks" );
        ( "-mutations",
          Arg.Set_int mutations,
          "N number of mutations of generated sentences" );
        "-seed", Arg.Set_int seed, "N random seed";
        ( "-configs",
          Arg.Set_string configs,
          "default|both|all flag configurations for generated inputs" );
        "-max-clusters", Arg.Set_int max_clusters, "N clusters to print";
        ( "-shrink-budget",
          Arg.Set_int budget,
          "N maximum number of runs to minimise an example" );
        ( "-timeout",
          Arg.Set_int timeout,
          "N seconds after which a parse is considered not to terminate" );
        ( "-entry",
          Arg.Set_string text_entry,
          "NAME entry point for the text mode" );
        ( "-uncovered",
          Arg.Set show_uncovered,
          " print the decisions not covered by accepted sentences" );
        ( "-known-as-failures",
          Arg.Set known_as_failures,
          " report the known, accepted differences as failures" );
        ( "-chunked",
          Arg.Set chunked,
          " also read files as the toplevel does in chunks of 1, 2, 3 and 7 \
           bytes (always done for the snippets)" );
        "-quiet", Arg.Set quiet, " no progress messages" ]
  in
  let usage =
    "parser_equivalence MODE [OPTIONS] [PATHS]\n\
     Modes:\n\
    \  ci PATHS        the bounded run of the dune test: generation, random\n\
    \                  sentences, mutations, snippets, corpus PATHS\n\
    \  generate        generated, random and mutated sentences only\n\
    \  corpus PATHS    files (and directories, recursively), with -mutations\n\
    \                  mutations per file\n\
    \  text STRING     one input, for the entry point given by -entry\n\
    \  coverage        print the coverage of generation only\n\
    \  selftest PATHS  check that Menhir agrees with itself and that broken\n\
    \                  variants of it are caught\n\
     Options:"
  in
  Arg.parse spec (fun s -> anon := s :: !anon) usage;
  Clflags.locations := true;
  ignore (Warnings.parse_options false "+a" : Warnings.alert option);
  match List.rev !anon with
  | "ci" :: paths ->
    let ctx = make_ctx !subject_name in
    ci ctx paths;
    print_report ctx;
    if Report.failures ctx.report > 0 then exit 1
  | ["generate"] ->
    let ctx = make_ctx !subject_name in
    let cov, directed, random = generate ctx in
    print_coverage ctx cov;
    test_sentences ctx ~source:"generated" directed;
    test_sentences ctx ~source:"random" random;
    mutate_sentences ctx (directed @ random);
    test_snippets ctx;
    print_report ctx;
    if Report.failures ctx.report > 0 then exit 1
  | "corpus" :: paths ->
    let ctx = make_ctx !subject_name in
    test_corpus ctx ~mutate:(if !mutations = 5000 then 0 else !mutations) paths;
    print_report ctx;
    if Report.failures ctx.report > 0 then exit 1
  | ["text"; contents] ->
    let ctx = make_ctx !subject_name in
    let (E e as entry) = entry_of_name !text_entry in
    let input = Text { name = "text"; contents } in
    List.iter
      (fun config ->
        let m, _, _, _ = compare_input ctx entry ~config ~phrases:false input in
        let s = run_parser ~config e (ctx.subject.parse e) input in
        Printf.printf "%s: menhir %s, %s %s\n" (config_name config)
          (describe_outcome m.outcome)
          ctx.subject.name
          (describe_outcome s.outcome);
        (match m.outcome with
        | Accept { print; _ } -> Format.printf "%t@." print
        | Eof | Reject _ | Crash _ -> ());
        test ctx ~source:"text" entry config input)
      (the_configs ());
    print_report ctx
  | ["coverage"] ->
    let ctx = make_ctx "menhir" in
    let cov, _, _ = generate ctx in
    print_coverage ctx cov
  | "selftest" :: paths -> selftest paths
  | _ ->
    Arg.usage spec usage;
    exit 2
