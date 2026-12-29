(* The LR(1) automaton of parser.mly, read from the descriptions that [menhir
   --dump --dump-resolved] writes: [.automaton] is the automaton before
   conflicts are resolved, [.automaton.resolved] after conflict resolution and
   the introduction of default reductions. *)

type symbol =
  | T of int
  | N of int

type production =
  { index : int;
    lhs : int;
    rhs : symbol array;
    text : string
  }

type default =
  | Reduce_after_reading of int
  | Reduce_without_reading of int
  | Accept

type candidate =
  | C_shift of int
  | C_reduce of int
  | C_accept

type state =
  { number : int;
    kernel : (int * int * int list) list;
        (* production, position of the dot, lookahead terminals *)
    shift : int array; (* terminal -> target state, or -1 *)
    goto : (int, int) Hashtbl.t; (* nonterminal -> target state *)
    reduce : int array; (* terminal -> production, or -1 (resolved) *)
    default : default option;
    candidates : (int * candidate list) list
        (* terminal -> actions before conflict resolution *)
  }

type t =
  { terminals : string array;
    nonterminals : string array;
    term_index : (string, int) Hashtbl.t;
    productions : production array;
    states : state array;
    entries : (string * int) list; (* entry point, initial state *)
    error_terminal : int;
    end_terminal : int (* the pseudo-terminal [#] *)
  }

let is_terminal s =
  s = "#" || s = "error"
  || s <> ""
     && Char.uppercase_ascii s.[0] = s.[0]
     && Char.lowercase_ascii s.[0] <> s.[0]

let words s = String.split_on_char ' ' s |> List.filter (( <> ) "")

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let after ~prefix s =
  String.sub s (String.length prefix) (String.length s - String.length prefix)

type raw =
  { mutable items : string list;
    mutable trans : (string * int) list;
    mutable reds : (string list * string) list; (* terminals, action *)
    mutable dflt : (bool * string) option (* reads the next token, action *)
  }

let read_raw file =
  let ic = open_in file in
  let states = ref [] in
  let cur = ref None in
  let pending_terms = ref [] in
  let section = ref `None in
  let finish () =
    match !cur with
    | Some (n, r) ->
      states := (n, r) :: !states;
      cur := None
    | None -> ()
  in
  (try
     while true do
       let line = input_line ic in
       if starts_with ~prefix:"State " line
       then begin
         finish ();
         let n =
           int_of_string (String.sub line 6 (String.index line ':' - 6))
         in
         cur := Some (n, { items = []; trans = []; reds = []; dflt = None });
         section := `None
       end
       else
         match !cur with
         | None -> ()
         | Some (_, r) -> (
           if line = "## LR(1) items:"
           then section := `Items
           else if line = "## Transitions:"
           then section := `Trans
           else if line = "## Reductions:"
           then section := `Reds
           else if line = "## Default reduction:"
           then section := `Default
           else if starts_with ~prefix:"##" line || line = ""
           then ()
           else
             match !section with
             | `None -> ()
             | `Items -> r.items <- line :: r.items
             | `Trans -> (
               match words line with
               | ["--"; "On"; sym; "shift"; "to"; "state"; n] ->
                 r.trans <- (sym, int_of_string n) :: r.trans
               | _ -> failwith ("unexpected transition: " ^ line))
             | `Reds ->
               if starts_with ~prefix:"--   " line
               then
                 r.reds
                   <- (!pending_terms, after ~prefix:"--   " line) :: r.reds
               else if starts_with ~prefix:"-- On " line
               then pending_terms := words (after ~prefix:"-- On " line)
               else failwith ("unexpected reduction: " ^ line)
             | `Default ->
               let reading = "-- After reading the next token, " in
               let not_reading = "-- Without reading the next token, " in
               if starts_with ~prefix:reading line
               then r.dflt <- Some (true, after ~prefix:reading line)
               else if starts_with ~prefix:not_reading line
               then r.dflt <- Some (false, after ~prefix:not_reading line)
               else failwith ("unexpected default reduction: " ^ line))
     done
   with End_of_file -> ());
  finish ();
  close_in ic;
  let a = Array.make (List.length !states) None in
  List.iter (fun (n, r) -> a.(n) <- Some r) !states;
  Array.map (function Some r -> r | None -> failwith "missing state") a

let load ~unresolved ~resolved =
  let raw_u = read_raw unresolved and raw_r = read_raw resolved in
  if Array.length raw_u <> Array.length raw_r
  then failwith "the two automata have different numbers of states";
  let term_index = Hashtbl.create 200 and terms = ref [] in
  let nonterm_index = Hashtbl.create 1000 and nonterms = ref [] in
  let intern_t s =
    match Hashtbl.find_opt term_index s with
    | Some i -> i
    | None ->
      let i = Hashtbl.length term_index in
      Hashtbl.add term_index s i;
      terms := s :: !terms;
      i
  in
  let intern_n s =
    match Hashtbl.find_opt nonterm_index s with
    | Some i -> i
    | None ->
      let i = Hashtbl.length nonterm_index in
      Hashtbl.add nonterm_index s i;
      nonterms := s :: !nonterms;
      i
  in
  let symbol s = if is_terminal s then T (intern_t s) else N (intern_n s) in
  let prod_index = Hashtbl.create 3000 and prods = ref [] in
  let production ws =
    match ws with
    | lhs :: "->" :: rhs -> (
      let text = String.concat " " ws in
      match Hashtbl.find_opt prod_index text with
      | Some p -> p
      | None ->
        let index = Hashtbl.length prod_index in
        let p =
          { index;
            lhs = intern_n lhs;
            rhs = Array.of_list (List.map symbol rhs);
            text
          }
        in
        Hashtbl.add prod_index text p;
        prods := p :: !prods;
        p)
    | _ -> failwith ("bad production: " ^ String.concat " " ws)
  in
  let end_terminal = intern_t "#" and error_terminal = intern_t "error" in
  (* Intern all the symbols first, so that arrays have the right size. *)
  let parse_item line =
    let i = String.index line '[' in
    let body = words (String.sub line 0 i) in
    let las =
      words (String.sub line (i + 1) (String.length line - i - 1))
      |> List.filter (( <> ) "]")
    in
    let rec split k acc = function
      | "." :: rest -> k, List.rev_append acc rest
      | w :: rest -> split (if w = "->" then 0 else k + 1) (w :: acc) rest
      | [] -> failwith ("no dot in item: " ^ line)
    in
    let dot, ws = split 0 [] body in
    let p = production ws in
    p.index, dot, List.map intern_t las
  in
  let parse_action s =
    match words s with
    | "reduce" :: "production" :: ws -> `Reduce (production ws).index
    | ["accept"; _] -> `Accept
    | _ -> failwith ("bad action: " ^ s)
  in
  let pre =
    Array.map
      (fun r ->
        let kernel = List.rev_map parse_item r.items in
        let trans = List.map (fun (s, n) -> symbol s, n) r.trans in
        let reds =
          List.map (fun (ts, a) -> List.map intern_t ts, parse_action a) r.reds
        in
        kernel, trans, reds)
      raw_u
  in
  let pre_r =
    Array.map
      (fun r ->
        let trans = List.map (fun (s, n) -> symbol s, n) r.trans in
        let reds =
          List.map (fun (ts, a) -> List.map intern_t ts, parse_action a) r.reds
        in
        let dflt =
          Option.map
            (fun (reading, a) ->
              match parse_action a, reading with
              | `Reduce p, true -> Reduce_after_reading p
              | `Reduce p, false -> Reduce_without_reading p
              | `Accept, _ -> Accept)
            r.dflt
        in
        trans, reds, dflt)
      raw_r
  in
  let nt = Hashtbl.length term_index in
  let states =
    Array.mapi
      (fun number (kernel, trans_u, reds_u) ->
        let trans, reds, default = pre_r.(number) in
        let shift = Array.make nt (-1) and reduce = Array.make nt (-1) in
        let goto = Hashtbl.create 8 in
        List.iter
          (function
            | T t, n -> shift.(t) <- n | N a, n -> Hashtbl.replace goto a n)
          trans;
        List.iter
          (fun (ts, a) ->
            match a with
            | `Reduce p -> List.iter (fun t -> reduce.(t) <- p) ts
            | `Accept -> ())
          reds;
        let cands = Hashtbl.create 16 in
        let add t c =
          Hashtbl.replace cands t
            (c :: Option.value (Hashtbl.find_opt cands t) ~default:[])
        in
        List.iter
          (function T t, n -> add t (C_shift n) | N _, _ -> ())
          trans_u;
        List.iter
          (fun (ts, a) ->
            List.iter
              (fun t ->
                add t
                  (match a with `Reduce p -> C_reduce p | `Accept -> C_accept))
              ts)
          reds_u;
        let candidates =
          Hashtbl.fold (fun t cs acc -> (t, cs) :: acc) cands []
          |> List.sort compare
        in
        { number; kernel; shift; goto; reduce; default; candidates })
      pre
  in
  let productions = Array.make (Hashtbl.length prod_index) (List.hd !prods) in
  List.iter (fun p -> productions.(p.index) <- p) !prods;
  let terminals = Array.of_list (List.rev !terms) in
  let nonterminals = Array.of_list (List.rev !nonterms) in
  let entries =
    Array.to_list states
    |> List.filter_map (fun s ->
        match s.kernel with
        | [(p, 0, _)] ->
          let lhs = nonterminals.(productions.(p).lhs) in
          let n = String.length lhs in
          if n > 0 && lhs.[n - 1] = '\''
          then Some (String.sub lhs 0 (n - 1), s.number)
          else None
        | _ -> None)
  in
  { terminals;
    nonterminals;
    term_index;
    productions;
    states;
    entries;
    error_terminal;
    end_terminal
  }

(* The dumps show the automaton after conflict resolution. To find which
   decisions were resolved by precedence, recompute the actions that the LR(1)
   items of each state allow: shifts for items [A -> a . t b] and reductions for
   items [A -> a .] on their lookaheads, the lookaheads of the items of the
   closure being computed from those of the kernel items. Returns, for each
   state, the terminals on which several actions were possible. *)
let conflicts (a : t) =
  let nt = Array.length a.terminals and nn = Array.length a.nonterminals in
  let nullable = Array.make nn false in
  let first = Array.init nn (fun _ -> Bytes.make nt '\000') in
  let changed = ref true in
  while !changed do
    changed := false;
    Array.iter
      (fun p ->
        let rec go i =
          if i = Array.length p.rhs
          then
            begin if not nullable.(p.lhs)
            then begin
              nullable.(p.lhs) <- true;
              changed := true
            end
            end
          else
            match p.rhs.(i) with
            | T t ->
              if Bytes.get first.(p.lhs) t = '\000'
              then begin
                Bytes.set first.(p.lhs) t '\001';
                changed := true
              end
            | N x ->
              Bytes.iteri
                (fun t c ->
                  if c <> '\000' && Bytes.get first.(p.lhs) t = '\000'
                  then begin
                    Bytes.set first.(p.lhs) t '\001';
                    changed := true
                  end)
                first.(x);
              if nullable.(x) then go (i + 1)
        in
        go 0)
      a.productions
  done;
  let by_lhs = Array.make nn [] in
  Array.iter (fun p -> by_lhs.(p.lhs) <- p :: by_lhs.(p.lhs)) a.productions;
  Array.map
    (fun st ->
      (* Closure: lookahead sets of the items [B -> . g] per nonterminal. *)
      let la = Hashtbl.create 16 in
      let work = Queue.create () in
      let add_la x set =
        let cur =
          match Hashtbl.find_opt la x with
          | Some s -> s
          | None ->
            let s = Bytes.make nt '\000' in
            Hashtbl.add la x s;
            s
        in
        let grew = ref false in
        Bytes.iteri
          (fun t c ->
            if c <> '\000' && Bytes.get cur t = '\000'
            then begin
              Bytes.set cur t '\001';
              grew := true
            end)
          set;
        if !grew then Queue.add x work
      in
      (* FIRST(rhs[i..] L) as a set. *)
      let first_of rhs i l =
        let s = Bytes.make nt '\000' in
        let rec go i =
          if i = Array.length rhs
          then Bytes.iteri (fun t c -> if c <> '\000' then Bytes.set s t c) l
          else
            match rhs.(i) with
            | T t -> Bytes.set s t '\001'
            | N x ->
              Bytes.iteri
                (fun t c -> if c <> '\000' then Bytes.set s t c)
                first.(x);
              if nullable.(x) then go (i + 1)
        in
        go i;
        s
      in
      let set_of l =
        let s = Bytes.make nt '\000' in
        List.iter (fun t -> Bytes.set s t '\001') l;
        s
      in
      let actions = Hashtbl.create 16 in
      let add_action t act =
        let l = Option.value (Hashtbl.find_opt actions t) ~default:[] in
        if not (List.mem act l) then Hashtbl.replace actions t (act :: l)
      in
      let item_actions rhs dot l prod =
        if dot = Array.length rhs
        then
          Bytes.iteri
            (fun t c -> if c <> '\000' then add_action t (`Reduce prod))
            l
        else
          match rhs.(dot) with
          | T t -> add_action t `Shift
          | N x -> add_la x (first_of rhs (dot + 1) l)
      in
      List.iter
        (fun (p, dot, l) -> item_actions a.productions.(p).rhs dot (set_of l) p)
        st.kernel;
      while not (Queue.is_empty work) do
        let x = Queue.pop work in
        let l = Hashtbl.find la x in
        List.iter (fun p -> item_actions p.rhs 0 l p.index) by_lhs.(x)
      done;
      Hashtbl.fold
        (fun t acts acc ->
          if List.length acts > 1 && t <> a.error_terminal
          then t :: acc
          else acc)
        actions [])
    a.states

let terminal a name = Hashtbl.find a.term_index name

let symbol_name a = function
  | T t -> a.terminals.(t)
  | N n -> a.nonterminals.(n)

let item_text a (p, dot, _) =
  let p = a.productions.(p) in
  let rhs = Array.to_list (Array.map (symbol_name a) p.rhs) in
  let rec insert k = function
    | l when k = 0 -> "." :: l
    | x :: l -> x :: insert (k - 1) l
    | [] -> ["."]
  in
  String.concat " " (a.nonterminals.(p.lhs) :: "->" :: insert dot rhs)

(* A short description of a state: its first kernel item. *)
let describe_state a s =
  match a.states.(s).kernel with
  | [] -> Printf.sprintf "state %d" s
  | it :: rest ->
    Printf.sprintf "state %d [%s%s]" s (item_text a it)
      (if rest = []
       then ""
       else Printf.sprintf " (+%d items)" (List.length rest))
